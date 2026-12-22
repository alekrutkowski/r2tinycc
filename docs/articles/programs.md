# Records, labelled data and reusable scripts

[r2tinycc](../../README.md) · [Tutorial source](../../vignettes/programs.Rmd)

Three sites send reports. Start by collecting one score from each site.
Then work with a labelled matrix or run a calibration script with
different settings. Each section uses ordinary R objects.

## Get one value from every report

``` r
library(r2tinycc)

reports <- list(
    north = list(meta = list(score = 8, label = "ok"), id = 1L),
    south = list(id = 2L, meta = list(label = "check", score = 4)),
    east  = list(meta = list(score = 7, label = "ok"), id = 3L)
)

scores <- function(reports) {
    vapply(reports, function(r) r$meta$score, numeric(1))
}
scores_c <- compile_r(scores)
scores_c(reports)
#> north south  east
#>     8     4     7
```

The southern site puts its fields in a different order. The names
`meta` and `score` tell us where to look. `numeric(1)` asks for a
single double per site. The outer list supplies the site names.

``` r
identical(scores_c(reports), scores(reports))
#> [1] TRUE
explain(scores_c)$kind
#> [1] "list_map"
execution_stats(scores_c)[c("kernels", "fallbacks")]
#>   kernels fallbacks
#>         2         0
```

`list_map` means C can allocate one result and fill it by following
the same path in each record. If you want the whole metadata object,
use `lapply()` to return a list instead.

``` r
metadata <- function(reports) lapply(reports, "[[", "meta")
metadata_c <- compile_r(metadata)
metadata_c(reports)$south
#> $label
#> [1] "check"
#>
#> $score
#> [1] 4
```

This shortcut covers direct lookups on plain lists and selected length
queries such as `vapply(reports, length, integer(1))`. A missing field,
a type conversion, a changing key, a custom method or a more elaborate
callback can require R. R can then return its usual result or error.

## Keep the labels on a matrix

Rows are sites, columns are days and the target reading is 10.
A reading of 9 and a reading of 11 should each score 1.

``` r
readings <- matrix(c(9, 12, 10, 7, 11, 13), nrow = 2,
                   dimnames = list(site = c("north", "south"),
                                   day = c("Mon", "Tue", "Wed")))
squared_error <- function(x) {
    difference <- x - 10
    difference * difference
}

error_c <- compile_r(squared_error)
result <- error_c(readings)
result
#>        day
#> site    Mon Tue Wed
#>   north   1   0   1
#>   south   4   9   9
result["north", "Mon"]
#> [1] 1
```

One input supplies all the positions and labels. The calculation can
run in one pass and keep the dimension names. With several inputs, R
may need to choose which labels to use or reject incompatible shapes.
Automatic mode also handles custom attributes, class methods and
special naming rules for one-dimensional arrays.

## Run the same script with two settings

Suppose two instruments need different multipliers. Each gets its own
environment, a workspace for input data, settings and results.

``` r
lines <- c(
    "calibrate <- function(x, k = gain) x * k",
    "adjusted <- calibrate(raw)",
    "list(values = adjusted, center = stats::median(adjusted))"
)
run <- compile_r(lines)
```

The script multiplies each reading by `gain` and returns the adjusted
values and their median. Supply `gain` and `raw` in each workspace.

``` r
instrument <- function(gain) {
    work <- new.env(parent = baseenv())
    work$gain <- gain
    work$raw <- c(2, 3, 5)
    work
}

first <- instrument(2)
second <- instrument(0.5)
```

Run the same compiled script in both workspaces.

``` r
result1 <- run(first)
result2 <- run(second)
result1$values
#> [1]  4  6 10
result2$values
#> [1] 1.0 1.5 2.5
```

The call returns the last expression. Assignments such as `adjusted`
stay in the workspace. Its parent, `baseenv()`, supplies base R
functions. Use `stats::median` to reach a function in another package.

``` r
first$adjusted
#> [1]  4  6 10
result1$center
#> [1] 6
first$gain <- 3
first$calibrate(4)
#> [1] 12
second$calibrate(4)
#> [1] 2
```

Why 12 and 2? Each `calibrate` remembers the workspace that created it.
R looks up the default `gain` when the call needs it. Changing `first$gain`
affects future calls there and leaves the second instrument alone.

### Read a file and verify the whole result

``` r
path <- tempfile(fileext = ".R")
writeLines(lines, path)
program <- transpile_file(path)
unlink(path)
from_file <- compile_r(program)

reference <- instrument(2)
expected <- eval(parse(text = lines), reference)
identical(from_file(instrument(2)), expected)
#> [1] TRUE
```

The file is needed only for translation. Run the reference in a fresh
workspace so previous assignments cannot influence the comparison.
Also check outputs stored in the workspace when you depend on them.

``` r
explain(program)$kind
#> [1] "closure" "runtime" "runtime"
explain(program$children[[1]])$kind
#> [1] "vector"
```

The script and its `calibrate` function have separate plans. Functions
created from the same compiled template share execution counters.
Their settings still belong to separate environments.

### Choose an input form

``` r
work <- instrument(2)
run_r("raw * gain", work)        # source text
#> [1]  4  6 10
run_r(quote(raw * gain), work)   # an existing R call
#> [1]  4  6 10
run_r(expression("raw * gain"), work)  # a string value
#> [1] "raw * gain"
```

Use `expression(y <- raw * gain, y + raw)` for several expressions.
An existing function keeps its enclosing environment. Run only trusted
scripts. A separate workspace still has access to files, other
environments and native libraries.

## Keep dates and other R objects intact

A data frame can mix calculations with class-specific behavior. Here C
can scale the readings while R builds the data frame and keeps the dates.

``` r
adjust <- function(d) {
    raw <- d$raw
    degrees <- raw * 0.5
    data.frame(day = d$day, degrees)
}
weather <- data.frame(day = as.Date("2024-06-01") + 0:2, raw = c(30, 32, 34))
adjust_c <- compile_r(adjust)
adjust_c(weather)
#>          day degrees
#> 1 2024-06-01      15
#> 2 2024-06-02      16
#> 3 2024-06-03      17
explain(adjust_c)$kind
#> [1] "list_read" "vector"    "runtime"
```

A list can carry factors, timestamps, bytes, complex numbers, quoted
code and arrays. `[[` retrieves an object. `[` returns a smaller list.

``` r
record <- list(
    group = ordered(c("low", "high"), levels = c("low", "high")),
    at = as.POSIXct("2024-01-02 12:00:00", tz = "UTC"),
    payload = as.raw(c(0, 127, 255)),
    signal = c(1 + 2i, 3 - 4i),
    formula_text = quote(a * x + b),
    grid = array(1:8, c(2, 2, 2))
)
```

Compare the first item with its original, then take the magnitudes of
the complex values.

``` r
extract <- compile_r(function(record, i) record[[i]])
identical(extract(record, 1L), record$group)
#> [1] TRUE
amplitude <- compile_r(function(z) Mod(z))
amplitude(record$signal)
#> [1] 2.236068 5.000000
```

A compiled lookup checks the type and bounds of a positive scalar index.
R can take over for more complex indexing and method dispatch. Check
attributes too. The levels of a factor and the time zone of a timestamp
are part of their meaning.

## When does an argument get evaluated?

``` r
pick <- compile_r(function(x, use = FALSE) {
    if (use) x else substitute(x)
})
pick(stop("captured"))
#> stop("captured")
pick(1 + 2, use = TRUE)
#> [1] 3
```

The first call returns the expression without running `stop()`. The
second computes the value. The compiler leaves arbitrary call arguments
alone because R may quote them or delay their evaluation.

Script statements that define functions are translated by default.
Use `nested = FALSE` to keep their R bodies. For local definitions in
an existing function, opt in with `nested = TRUE`.

``` r
factory <- compile_r(function(offset) function(x) x + offset, nested = TRUE)
left <- factory(3)
right <- factory(10)
restored <- unserialize(serialize(left, NULL))
c(restored(2), right(2))
#> [1]  5 12
```

The restored function remembers its offset. TinyCC addresses belong
to one process, so a restored wrapper relinks when needed. In a new
session, install the same packages and recreate external resources
such as connections. Keep the original R source and data too.
