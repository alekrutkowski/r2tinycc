# Scripts, closures and R data structures

[r2tinycc](../../README.md) · [Tutorial source](../../vignettes/programs.Rmd)

The output below is from a local run. Timings and library names can vary.

R programs use values that have no simple C scalar equivalent. This guide
builds a small script with a captured calibration constant, a numeric loop,
a data frame, and a list result. Then it separates the operations handled
by C from the ones that keep R's normal evaluation rules.

``` r
library(r2tinycc)
```

## Choose the input form

A character vector represents source lines. A language object represents
syntax you already have. A function supplied as an object keeps its
enclosing environment. Each choice affects where the program looks up
its variables.

``` r
work <- new.env(parent = baseenv())
work$x <- c(1, 2, 4)
stopifnot(identical(run_r("x * 3", work), run_r(quote(x * 3), work)))
run_r(expression(y <- x * 3, y + x), work)
#> [1]  4  8 16
work$y
#> [1]  3  6 12

# A string constant is different from text containing a program.
run_r(expression("x * 3"), work)
#> [1] "x * 3"
```

The environment above has base R as its parent. It can reach explicitly
qualified names such as `stats::median`. A separate environment avoids
accidental assignments to the global workspace. Trusted code can still
access files, other environments and native libraries.

## Compile a file once and run it in two environments

Imagine two instruments with the same software but different gain factors.
The script defines a function whose default value uses `gain`. A small
helper constructs the two workspaces.

``` r
lines <- c(
    "calibrate <- function(x, k = gain) {",
    "  result <- numeric(length(x))",
    "  for (i in seq_along(x)) result[i] <- k * x[i]",
    "  result",
    "}",
    "adjusted <- calibrate(measurements$raw)",
    "list(sensor = measurements$id, adjusted = adjusted,",
    "     center = stats::median(adjusted))"
)
path <- tempfile(fileext = ".R")
writeLines(lines, path)
program <- transpile_file(path)
unlink(path)
runner <- compile_r(program)

instrument <- function(gain) {
    e <- new.env(parent = baseenv())
    e$gain <- gain
    e$measurements <- data.frame(id = c("A", "B", "C"), raw = c(2, 3, 5))
    e
}
first <- instrument(2)
second <- instrument(0.5)
result1 <- runner(first)
result2 <- runner(second)
result1
#> $sensor
#> [1] "A" "B" "C"
#>
#> $adjusted
#> [1]  4  6 10
#>
#> $center
#> [1] 6
result2
#> $sensor
#> [1] "A" "B" "C"
#>
#> $adjusted
#> [1] 1.0 1.5 2.5
#>
#> $center
#> [1] 1.5
```

The file was needed only during translation. The two invocations created
functions with the same generated code and different enclosing environments.

``` r
stopifnot(identical(environment(first$calibrate), first),
          identical(environment(second$calibrate), second),
          identical(first$calibrate(4), 8),
          identical(second$calibrate(4), 2))
first$gain <- 3
first$calibrate(4)
#> [1] 12
second$calibrate(4)
#> [1] 2
```

The update affects the next call because R evaluates the default when it
is needed. Inspect the script and the first child separately.

``` r
explain(program)
#>      kind
#> 1 closure
#> 2 runtime
#> 3 runtime
#>                                                                         expression
#> 1                                             calibrate <- function(x, k = gain) {
#> 2                                          adjusted <- calibrate(measurements$raw)
#> 3 list(sensor = measurements$id, adjusted = adjusted, center = stats::median(adjus
#>            detail
#> 1 child program 1
#> 2    R evaluation
#> 3    R evaluation
explain(program$children[[1L]])
#>         kind                                    expression
#> 1 allocation                  result <- numeric(length(x))
#> 2       loop for (i in seq_along(x)) result[i] <- k * x[i]
#> 3       read                                        result
#>                                                         detail
#> 1                                                     kernel 1
#> 2 kernel 2 with double specialization and guarded buffer reuse
#> 3                                                     R object
execution_stats(first$calibrate)
#>       calls     kernels   fallbacks evaluations specialized      reused
#>           6          12           0           0           6           6
#>       fused list_writes list_copies
#>           0           0           0
```

The child counters combine executions across instances of the same
template. Captured state belongs to each closure individually.

### Verify the entire script

Create a fresh reference environment so that assignments from the compiled
run do not contaminate the comparison. Compare the returned list and the
important output bindings separately.

``` r
reference <- instrument(2)
original <- eval(parse(text = lines, keep.source = FALSE), reference)
stopifnot(identical(original, result1),
          identical(reference$adjusted, result1$adjusted),
          identical(reference$calibrate(6), 12))
```

## Keep the types that carry meaning

Values cross the boundary as R objects. Types and attributes can affect
the meaning of an expression. In particular, a factor uses integer storage
but its levels are part of the result. A timestamp carries a time zone.
A language object may represent a computation that should never be run.

``` r
record <- list(
    group = ordered(c("low", "high"), levels = c("low", "high")),
    at = as.POSIXct("2024-01-02 12:00:00", tz = "UTC"),
    payload = as.raw(c(0, 127, 255)),
    signal = c(1 + 2i, 3 - 4i),
    formula_text = quote(a * x + b),
    grid = array(1:8, c(2, 2, 2))
)
extract <- compile_r(function(record, i) record[[i]])
for (i in seq_along(record)) {
    stopifnot(identical(extract(record, i), record[[i]]))
}
execution_stats(extract)
#>       calls     kernels   fallbacks evaluations specialized      reused
#>           6           6           0           0           0           0
#>       fused list_writes list_copies
#>           0           0           0
```

Double brackets retrieve the object itself. Single brackets on a list
return a smaller list. The generated accessor for a positive scalar index
checks the bound and storage type. More complex indexing, class dispatch
and name preservation can run through R.

## Extract a field from every record

Imagine receiving a list of reports from several locations. Each report
has a score inside a smaller list called `summary`. Some have the fields
in a different order. A field name is a safer description of the data
you want than a fixed position.

``` r
reports <- list(
    north = list(summary = list(score = 8, label = "ok"), id = 1L),
    south = list(id = 2L, summary = list(label = "check", score = 4)),
    east = list(summary = list(score = 7, label = "ok"), id = 3L)
)
scores <- function(reports) {
    vapply(reports, function(item) item$summary$score, numeric(1))
}
scores_c <- compile_r(scores)
scores_c(reports)
#> north south  east
#>     8     4     7
stopifnot(identical(scores(reports), scores_c(reports)))
explain(scores_c)
#>       kind                                                     expression
#> 1 list_map vapply(reports, function(item) item$summary$score, numeric(1))
#>     detail
#> 1 kernel 1
```

The `numeric(1)` argument tells `vapply()` to return one double per report.
The compiler allocates the result once, looks up the path in each record
and fills the vector. The names come from the outer list. A different
prototype or field type can require R's own conversion or error message.

Use `lapply()` when you want to keep each result in its original form.
For example, the following function keeps a list of summaries.

``` r
summaries <- function(reports) lapply(reports, "[[", "summary")
summaries_c <- compile_r(summaries)
stopifnot(identical(summaries(reports), summaries_c(reports)))
summaries_c(reports)$north
#> $score
#> [1] 8
#>
#> $label
#> [1] "ok"
```

Only direct lookups on plain list records and selected length queries
use this mapping kernel. A callback that performs other work, a changing
key, a custom method or a missing field can require the original R call.
The compiler does not execute an unfamiliar callback to guess what it does.

## Keep labels on a matrix

Imagine rows for two stations and columns for three days. The target
reading is ten. Squaring the difference from that target gives the same
score to equal deviations on either side.

``` r
readings <- matrix(c(9, 12, 10, 7, 11, 13), nrow = 2,
                   dimnames = list(station = c("North", "South"),
                                   day = c("Mon", "Tue", "Wed")))
deviation <- function(x) {
    delta <- x - 10
    squared <- delta * delta
    squared
}
deviation_c <- compile_r(deviation, mode = "native")
result <- deviation_c(readings)
stopifnot(identical(result, deviation(readings)),
          identical(dimnames(result), dimnames(readings)))
result
#>        day
#> station Mon Tue Wed
#>   North   1   0   1
#>   South   4   9   9
result["North", "Mon"]
#> [1] 1
```

All the intermediate values use the same positions, so one traversal can
compute the answer and restore the row and column labels. With multiple
inputs, R may prefer one set of names or reject incompatible dimensions.
Use automatic mode for those cases. It can also handle class methods,
custom attributes and one-dimensional arrays with special naming rules.

## Combine storage types with ordinary R methods

``` r
amplitude <- compile_r(function(z) Mod(z))
amplitude(record$signal)
#> [1] 2.236068 5.000000
stopifnot(isTRUE(all.equal(amplitude(record$signal), Mod(record$signal))))
```

Consider a workflow with a classed input and an ordinary numeric section.

``` r
describe <- function(d) {
    prices <- d$price
    fees <- prices * 0.02 + 1
    data.frame(day = d$day, fee = fees)
}
d <- data.frame(day = as.Date("2024-01-01") + 0:2, price = c(20, 50, 80))
compiled <- compile_r(describe)
explain(compiled)
#>        kind                          expression
#> 1 list_read                   prices <- d$price
#> 2    vector           fees <- prices * 0.02 + 1
#> 3   runtime data.frame(day = d$day, fee = fees)
#>                                detail
#> 1                            kernel 1
#> 2 kernel 2 with double specialization
#> 3                        R evaluation
stopifnot(identical(compiled(d), describe(d)))
str(compiled(d))
#> 'data.frame':	3 obs. of  2 variables:
#>  $ day: Date, format: "2024-01-01" "2024-01-02" ...
#>  $ fee: num  1.4 2 2.6
```

The price calculation has a vector kernel. The data frame constructor
continues to handle column names, row names and the Date class.

## Leave quoted and delayed expressions intact

``` r
choose_value <- function(x, use = FALSE) {
    if (use) x else substitute(x)
}
pick <- compile_r(choose_value)
pick(stop("this expression was captured"))
#> stop("this expression was captured")
pick(1 + 2, use = TRUE)
#> [1] 3
```

The first call returns the expression. Forcing all arguments on entry
would have signalled an error. For this reason, arbitrary arguments to
functions such as `quote` are left alone. Literal definitions in script
statements are translated by default. To keep their original R bodies for
inspection, use `nested = FALSE`. For existing closures opt into translating
their local definitions with `nested = TRUE`.

## Exercise

Create a factory that returns a locally defined function. Verify that two
instances remember separate values, and then restore one after serialization.

``` r
factory <- compile_r(function(offset) function(x) x + offset, nested = TRUE)
left <- factory(3)
right <- factory(10)
restored <- unserialize(serialize(left, NULL))
stopifnot(identical(restored(2), 5), identical(right(2), 12))
```

TinyCC code addresses are process-local. A restored wrapper relinks its
own entry point when necessary. In a separate process install the same
packages and recreate external resources such as connections. Save source
and ordinary data alongside long-lived analyses.
