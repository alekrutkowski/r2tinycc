# Using less memory in R calculations

[r2tinycc](../../README.md) · [Tutorial source](../../vignettes/memory.Rmd)

A million doubles take about 8 MB plus an object header. A calculation
that creates three such vectors allocates about 24 MB. Which of those
vectors do you actually need to keep?

| If your function… | Try this | Check with `execution_stats()` |
|:--|:--|:--|
| Computes several steps on the same vector | Combine the steps in one pass | `fused` |
| Edits a small part of a large record | Share the untouched data | `list_writes` and `list_copies` |
| Allocates a result and then fills it | Reuse the new storage | `reused` |

## Combine vector calculations

Consider a score that increases with distance from 0.5. Subtract the
target, square the difference and add one. Keeping names for the steps
makes the formula easy to check.

``` r
library(r2tinycc)
x <- c(0, 0.25, 0.5, 0.75, 1)

score <- function(x) {
    adjusted <- x - 0.5
    power <- adjusted * adjusted
    shifted <- power + 1
    shifted
}
score_c <- compile_r(score)
score_c(x)
#> [1] 1.2500 1.0625 1.0000 1.0625 1.2500
```

For the first value, C can keep `-0.5` and its square, `0.25`, in
local variables. It writes `1.25` to the result and moves on.
**Fusion** combines these steps so only the answer needs a whole vector.

``` r
explain(score_c)$kind
#> [1] "fusion"
execution_stats(score_c)[["fused"]]
#> [1] 1
identical(score_c(x), score(x))
#> [1] TRUE
```

`fusion` in the plan means the compiler prepared a combined routine.
`fused` counts how many times it finished.

### When you only need one number

Replace the last line with `max(shifted)`. Now the function only needs
to remember the largest score so far. This is called a **reduction**.

``` r
largest <- function(x) {
    adjusted <- x - 0.5
    power <- adjusted * adjusted
    shifted <- power + 1
    max(shifted)
}
largest_c <- compile_r(largest)
largest_c(x)
#> [1] 1.25
```

This path needs no full-size vector. With `sum()` or `prod()`, R may
use a wider accumulator than TinyCC. The compiled code can create one
last vector for R's own summary to preserve rounding during cancellation
or underflow.

### When you need the intermediate values

Return both the squared differences and the scores. Predict what
will happen to `fused`.

``` r
keep_steps <- function(x) {
    adjusted <- x - 0.5
    power <- adjusted * adjusted
    shifted <- power + 1
    list(power = power, shifted = shifted)
}
both <- compile_r(keep_steps)
both(x)
#> $power
#> [1] 0.2500 0.0625 0.0000 0.0625 0.2500
#>
#> $shifted
#> [1] 1.2500 1.0625 1.0000 1.0625 1.2500
execution_stats(both)[["fused"]]
#> [1] 0
```

The caller now needs both vectors. Fusion across statements requires
a sequence of private steps in a function that contribute to one result.
Scripts keep assignments in their workspace. Introducing a new argument
midway can also prevent fusion if evaluating it could observe an earlier
assignment.

The calculation can still branch. Here both sides use `x`, and both
are needed only for the final product.

``` r
contrast <- function(x) {
    above <- x + 1
    below <- x - 1
    above * below
}
explain(contrast)$kind
#> [1] "fusion"
```

The compiler keeps the original arithmetic order. Rewriting the formula
as `x * x - 1` could change the last bits of the answer.

## Edit a report and keep the original

A report contains a small set of labels and a potentially large table
of observations. Change the labels, then look at how much was copied.

``` r
report <- list(
    meta = list(title = "raw", status = "new", valid = FALSE),
    observations = data.frame(measurement = x)
)
```

All three edits go through `meta`. The observations stay untouched.

``` r
publish <- function(record, title) {
    record$meta$title <- title
    record$meta$status <- "ready"
    record$meta$valid <- TRUE
    record
}

publish_c <- compile_r(publish)
published <- publish_c(report, "Sensor A")
c(before = report$meta$title, after = published$meta$title)
#>     before      after
#>      "raw" "Sensor A"
execution_stats(publish_c)[c("list_writes", "list_copies")]
#> list_writes list_copies
#>           3           2
```

Three writes need only two shallow copies, one for the outer list
and one for `meta`. Both versions still point to the same observations.
This is **structural sharing**.

```text
Original report                        Published report
    |--- original metadata                  |--- new metadata
    +--------> one observations table <-----+
```

A shallow copy duplicates the list of references. Its cost depends on
the widths of all the lists copied along the path. Sharing a large table
is cheap. Copying a wide outer list or scanning it for a name can still
be expensive. R also shares objects, so measure before assuming a saving.

### What if you change the table later?

``` r
published$observations$measurement[1] <- 99
report$observations$measurement[1]
#> [1] 0
```

The original still starts with zero. R's copy-on-modify rules protect
the old data frame. Reference objects such as environments work
differently. Changing an environment shared by the two versions affects
both.

### Two branches can start from the same object

``` r
settings <- list(label = "new", enabled = FALSE)
pair <- list(left = settings, right = settings)
```

Rename both sensors, then enable only the first one.

``` r
configure <- function(x) {
    x$left$label <- "North"
    x$right$label <- "South"
    x[[1L]]$enabled <- TRUE
    x
}

configure_c <- compile_r(configure, mode = "native")
configured <- configure_c(pair)
c(configured$left$enabled, configured$right$enabled)
#> [1]  TRUE FALSE
execution_stats(configure_c)[["list_copies"]]
#> [1] 3
```

The three copies are the outer pair and one set of settings per side.
The last edit reaches the left side again through `[[1L]]`. C can reuse
that private copy. Sharing the edited settings between sides would have
enabled both sensors.

### Several edits can share a path

Change the second item, then the third, then the second again.

``` r
apply_edits <- function(record, at, values) {
    for (i in seq_along(at)) record$items[[at[i]]] <- values[[i]]
    record
}

before <- list(items = list("a", "b", "c"), measurements = x)
at <- c(2L, 3L, 2L)
values <- list("first", TRUE, "last")
apply_c <- compile_r(apply_edits)
after <- apply_c(before, at, values)
after$items[[2]]
#> [1] "last"
execution_stats(apply_c)[c("list_writes", "list_copies")]
#> list_writes list_copies
#>           3           2
```

The last write wins. The two containers serve all three edits. The
counters cover successful generated work, excluding abandoned changes
and any copying inside R.

What happens if the replacement is `NULL`? R may delete an item,
shifting later positions. Automatic mode can discard the private edits
and retry the loop in R.

``` r
removed <- apply_c(before, c(1L, 2L), list("new", NULL))
removed$items
#> [[1]]
#> [1] "new"
#>
#> [[2]]
#> [1] "c"
execution_stats(apply_c)[["fallbacks"]]
#> [1] 1
```

Generated updates cover existing entries in ordinary lists with exact
names or supported indices. Extensions, deletions and replacement
methods can need R. A new argument that could observe an earlier change
can also split edits into separate operations.

## Fill a new vector directly

Sometimes you already know the result size. Here the function allocates
`y` and writes each position once.

``` r
fill <- function(x) {
    y <- numeric(length(x))
    for (i in seq_along(x)) y[i] <- x[i] + 1
    y
}
fill_c <- compile_r(fill)
fill_c(x)
#> [1] 1.00 1.25 1.50 1.75 2.00
execution_stats(fill_c)[["reused"]]
#> [1] 1
```

`reused` counts loops that filled the new vector directly. Three checks
protect existing values.

1. The function just allocated a double, integer or logical output.
2. The next loop covers the output with checked lengths and writes,
   without reading an old value before replacing it.
3. After evaluating the inputs, the same fresh vector is still present
   and R gives no indication that another binding shares it.

The compiler never infers that a caller's input is scratch space from
its reference count alone. After a failed write it can restore the
fresh zeros before retrying in R.

### Preserve the output type

``` r
usable <- function(x) {
    ok <- logical(length(x))
    for (i in seq_along(x)) ok[i] <- is.finite(x[i])
    ok
}
usable_c <- compile_r(usable, mode = "native")
readings <- c(5, NA_real_, Inf, -2)
usable_c(readings)
#> [1]  TRUE FALSE FALSE  TRUE
execution_stats(usable_c)[["reused"]]
#> [1] 1
```

For a single unconditional assignment that fills a typed output, C
checks each write. Putting a double in an integer vector can change
the type of the whole result. Automatic mode lets R handle that case.

### What if another name refers to the output?

This default argument saves a reference to `y` before the loop writes
into it. The saved version must keep its zeros.

``` r
holder <- new.env(parent = emptyenv())
capture <- function(x, scale = { holder$original <- y; 2 }) {
    y <- numeric(length(x))
    for (i in seq_along(x)) y[i] <- x[i] * scale
    y
}
capture_c <- compile_r(capture)
capture_c(x)
#> [1] 0.0 0.5 1.0 1.5 2.0
holder$original
#> [1] 0 0 0 0 0
execution_stats(capture_c)[["reused"]]
#> [1] 0
```

The default refers to `y`, so the compiler can leave this call to R.
Passing `scale = 3` avoids the capture. The generated loop still checks
for other references after evaluating arguments.

``` r
capture_c(x, scale = 3)
#> [1] 0.00 0.75 1.50 2.25 3.00
holder$original
#> [1] 0 0 0 0 0
```

## Measure allocations separately from speed

The repository's `benchmarks/allocations.R` uses `Rprofmem` on R builds
with memory profiling. After warm-up it counts allocations at least as
large as a complete vector. These local runs used one million doubles.

| Calculation | Full-size allocations |
|:--|--:|
| Three original vector steps | 3 |
| Three fused steps | 1 |
| Fused steps ending in a maximum | 0 |
| Fill with separate generated buffers | 2 |
| Fill with verified reuse | 1 |

Counting missing readings with `sum(is.na(x))` allocated one full-length
logical vector in R and zero in the combined calculation. Interleaving
edits to a million-entry list with a change to its sibling needed one
copy of the large list.

Peak memory and elapsed time need separate measurements. Use
`accelerate()` for timing repeatable functions. The `capture` example
writes to `holder`, so keep it out of repeated timing.
