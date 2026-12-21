# Saving memory with fusion, reuse and structural sharing

[r2tinycc](../../README.md) · [Tutorial source](../../vignettes/memory.Rmd)

The output below is from a local run. Timings and library names can vary.

Every full-length double vector needs about eight bytes per element, plus
an object header. A formula that creates three vectors of a million numbers
can therefore allocate around 24 MB. This tutorial shows how to reduce
that cost while keeping the original R calculation as a check.

``` r
library(r2tinycc)
x <- c(0, 0.25, 0.5, 0.75, 1)
```

## Fusion across assignments

It is often easier to read a calculation when intermediate values have
names. Each line in this example has a clear job.

``` r
score <- function(x) {
    adjusted <- x - 0.5
    power <- adjusted * adjusted
    shifted <- power + 1
    shifted
}
score(x)
#> [1] 1.2500 1.0625 1.0000 1.0625 1.2500
```

For the first observation, subtracting 0.5 produces -0.5. Squaring that
gives 0.25. Adding one produces the first result, 1.25. To do the same
work for the second observation, we no longer need the first observation's
intermediate values.

**Fusion** uses that fact. One traversal computes the stages for each
observation in sequence and writes just the final value. A short calculation
used once can go directly into the next step. A value used twice, such as
`adjusted`, can stay in a scalar variable.

``` r
fast_score <- compile_r(score)
explain(fast_score)
#>     kind expression                                                     detail
#> 1 fusion    shifted kernel 1 fusing 3 assignment(s) with double specialization
stopifnot(identical(score(x), fast_score(x)))
execution_stats(fast_score)
#>       calls     kernels   fallbacks evaluations specialized      reused
#>           1           1           0           0           1           0
#>       fused list_writes list_copies
#>           1           0           0
```

Look for `fusion` in the plan and `fused` in the counters. The first
describes what the compiler prepared. The second counts how often a
combined kernel actually completed.

### Combine branches of a calculation

These two intermediate vectors use the same input. One result does not
depend on the other until the final line. Both can stay in the same loop.

``` r
contrast <- function(x) {
    above <- x + 1
    below <- x - 1
    above * below
}
contrast_c <- compile_r(contrast)
stopifnot(identical(contrast(x), contrast_c(x)))
explain(contrast_c)
#>     kind    expression
#> 1 fusion above * below
#>                                                       detail
#> 1 kernel 1 fusing 2 assignment(s) with double specialization
```

For each element the kernel can evaluate both sides and multiply them
immediately. It preserves the order of arithmetic within the expressions.
Although the formula is algebraically equivalent to `x * x - 1`, that
rewrite could change the last bits of the answer.

### Eliminate the output vector too

If you need only the largest score, the loop can remember the best value
so far. A **reduction** turns a collection of values into one summary.

``` r
largest <- function(x) {
    adjusted <- x - 0.5
    power <- adjusted * adjusted
    shifted <- power + 1
    max(shifted)
}
fast_largest <- compile_r(largest)
stopifnot(identical(fast_largest(x), max(score(x))))
execution_stats(fast_largest)
#>       calls     kernels   fallbacks evaluations specialized      reused
#>           1           1           0           0           1           0
#>       fused list_writes list_copies
#>           1           0           0
```

On a successful path the calculation above needs no full-length temporary.
Other summaries have different precision requirements. On systems where
TinyCC has a narrower accumulator than R, a fused sum or product may create
one final vector for R's own summary primitive. This preserves R's rounding
behavior when cancellation or underflow matters.

### When a vector must survive

``` r
keep_steps <- function(x) {
    adjusted <- x - 0.5
    power <- adjusted * adjusted
    list(adjusted = adjusted, power = power)
}
both <- compile_r(keep_steps)
explain(both)
#>          kind                               expression
#> 1      vector                      adjusted <- x - 0.5
#> 2      vector             power <- adjusted * adjusted
#> 3 list_create list(adjusted = adjusted, power = power)
#>                                detail
#> 1 kernel 1 with double specialization
#> 2 kernel 2 with double specialization
#> 3                            kernel 3
stopifnot(identical(keep_steps(x), both(x)))
```

The list exposes both vectors to the caller. The compiler preserves their
identities and contents. Scripts also keep their assignments in the chosen
environment. The cross-statement optimization applies only to a straight
sequence in a function whose intermediate values remain private and
contribute to the final result. Introducing a new input midway through
a calculation can force an argument that depends on
an earlier assignment, so the compiler leaves such steps separate.

## Reuse a fresh output buffer

Consider a different pattern. The function explicitly makes room for the
result before starting the loop.

``` r
fill <- function(x) {
    y <- numeric(length(x))
    for (i in seq_along(x)) y[i] <- x[i] + 1
    y
}
fill_c <- compile_r(fill)
saved <- x
stopifnot(identical(fill_c(x), fill(x)), identical(x, saved))
explain(fill_c)
#>         kind                               expression
#> 1 allocation                  y <- numeric(length(x))
#> 2       loop for (i in seq_along(x)) y[i] <- x[i] + 1
#> 3       read                                        y
#>                                                         detail
#> 1                                                     kernel 1
#> 2 kernel 2 with double specialization and guarded buffer reuse
#> 3                                                     R object
execution_stats(fill_c)
#>       calls     kernels   fallbacks evaluations specialized      reused
#>           1           2           0           0           1           1
#>       fused list_writes list_copies
#>           0           0           0
```

`reused` counts loops that wrote directly to the new, unshared output.
Eligibility requires all of the following.

* A generated constructor just created a double, integer or logical vector.
* The next loop covers the output, with checked lengths and straight-line
  assignments. It does not depend on the old contents before a write.
* The same fresh object is still present after input evaluation. R has
  no indication that another binding shares it.

The code never treats a caller's input as scratch space based on its
reference count alone. If a checked write fails after some updates, the
generated code restores the freshly initialized zeros before retrying in R.

For an example with mixed input and output types, create a logical vector
that marks usable readings. The input includes a missing value and infinity.

``` r
usable <- function(x) {
    ok <- logical(length(x))
    for (i in seq_along(x)) ok[i] <- is.finite(x[i])
    ok
}
usable_c <- compile_r(usable, mode = "native")
readings <- c(5, NA_real_, Inf, -2)
stopifnot(identical(usable_c(readings), usable(readings)))
execution_stats(usable_c)[["reused"]]
#> [1] 1
```

The general typed loop can reuse storage for a single unconditional
assignment that covers the output. It checks every write. For example,
putting a double in an integer vector can turn the whole vector into a
double vector. In automatic mode the compiler lets R handle that change.

### Observe an alias veto

A default argument can capture a reference to an output vector before
the first iteration writes into it. R must preserve the saved copy.

``` r
holder <- new.env(parent = emptyenv())
capture <- function(x, scale = { holder$original <- y; 2 }) {
    y <- numeric(length(x))
    for (i in seq_along(x)) y[i] <- x[i] * scale
    y
}
capture_c <- compile_r(capture)
stopifnot(identical(capture_c(x), x * 2),
          identical(holder$original, numeric(length(x))),
          execution_stats(capture_c)[["reused"]] == 0)
```

Here the compiler sees that the default refers to `y`. It can leave the
whole call to R when the default is needed. A second check in the generated
loop tests for other references to the buffer after forcing arguments.
Passing an explicit scale avoids the capture. The previous saved copy
must still contain only zeros.

``` r
stopifnot(identical(capture_c(x, 3), x * 3),
          identical(holder$original, numeric(length(x))))
execution_stats(capture_c)
#>       calls     kernels   fallbacks evaluations specialized      reused
#>           2           2           1           1           1           1
#>       fused list_writes list_copies
#>           0           0           0
```

## Edit a nested list without copying its payload

Suppose a report has two parts. The first is a little metadata and the
second is a large table of observations. Correcting a label should not
require another copy of all the observations.

``` r
report <- list(
    meta = list(title = "raw", status = "new", valid = FALSE),
    observations = data.frame(id = seq_along(x), measurement = x)
)
publish <- function(record, title) {
    record$meta$title <- title
    record$meta$status <- "ready"
    record$meta$valid <- TRUE
    record
}
publish_c <- compile_r(publish)
published <- publish_c(report, "Sensor A")
stopifnot(identical(published, publish(report, "Sensor A")))
explain(publish_c)
#>          kind                 expression
#> 1 list_update record$meta$title <- title
#> 2        read                     record
#>                                       detail
#> 1 kernel 1 with 3 edits and 2 shallow copies
#> 2                                   R object
execution_stats(publish_c)[c("list_writes", "list_copies")]
#> list_writes list_copies
#>           3           2
```

**Path copying** is a structural sharing technique from persistent data
structures. Here, persistent means you can keep both the old and new
versions. To reach the title from the record you pass through two lists,
the outer record and its metadata. Each gets one private, shallow copy.
The new outer list still points to the original observations.

```text
Original record                           Published record
    |--- meta (old)                           |--- meta (new)
    |                                         |
    +----------> one observations table <-----+
```

All three assignments target the same pair of list containers, so the
compiler can keep their private copies for the next edit. The counters
report three writes and two copies. They count completed C work. They do
not include copies made by R or provisional work that was discarded.

Now edit the shared data through one of the versions in R.

``` r
published$observations$measurement[1] <- 99
stopifnot(identical(report$meta$title, "raw"),
          identical(report$observations$measurement, x),
          published$observations$measurement[1] == 99)
```

R's ordinary copy-on-modify rules protect the old data frame. Reference
objects, such as environments, still have their usual shared state. An
environment stored in both versions will reflect changes to its contents
through either version.

### Return to a branch after editing a sibling

Imagine two sensors that start with the same settings. You want to rename
each one and then enable just the first one. Both entries of the original
list point to the same settings.

``` r
settings <- list(label = "new", enabled = FALSE)
pair <- list(left = settings, right = settings)
configure <- function(x) {
    x$left$label <- "North"
    x$right$label <- "South"
    x[[1L]]$enabled <- TRUE
    x
}
configure_c <- compile_r(configure, "native")
configured <- configure_c(pair)
stopifnot(identical(configured, configure(pair)),
          configured$left$enabled, !configured$right$enabled,
          identical(pair$left, settings), identical(pair$right, settings))
execution_stats(configure_c)[c("list_writes", "list_copies")]
#> list_writes list_copies
#>           3           3
```

There are three copies. One holds the new pair, one holds the northern
settings and one holds the southern settings. Reusing the same copy for
both sensors would accidentally enable them both. The compiler keeps
track of the private lists it has created during this batch of edits.
When the third line reaches the left settings again through `[[1L]]`,
it can recognize its own copy and change that copy safely.

### Many edits, one path

A common variation is to change a selection of list entries. The kernel
prepares one private path for all the iterations. The order matters if
the same position appears twice.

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
stopifnot(identical(after, apply_edits(before, at, values)),
          identical(before$items, list("a", "b", "c")))
after$items
#> [[1]]
#> [1] "a"
#>
#> [[2]]
#> [1] "last"
#>
#> [[3]]
#> [1] TRUE
execution_stats(apply_c)[c("list_writes", "list_copies")]
#> list_writes list_copies
#>           3           2
```

The second item becomes `"last"`. If a replacement is `NULL`, R may remove
an entry and shift later positions. The generated kernel discards its
private edits and lets R execute the loop in that case.

``` r
remove_one <- list("new", NULL)
stopifnot(identical(apply_c(before, c(1L, 2L), remove_one),
                    apply_edits(before, c(1L, 2L), remove_one)))
execution_stats(apply_c)[["fallbacks"]]
#> [1] 1
```

### What this saves

Each ordinary list is a flat vector of references. Copying it costs work
proportional to its width, even if a single entry changes. Total copying
depends on the **sum of the widths of the copied parents**. A large
unchanged child such as a table is cheap to share. A very wide root list
still costs a full shallow copy. Name lookup may also scan a list.

The compiler keeps the normal R representation, so callers can keep using
`$`, `[[`, `names()` and package methods. R itself already shares children
and can reuse a local copy. Measure the effect on your own data.
The generated paths cover existing entries of ordinary lists. Names must
match exactly. The compiler separates edits before forcing a new argument
that might observe an earlier change. It delegates extension, deletion,
custom replacement methods and unsupported indices to R in automatic mode.

## Measure memory and speed separately

The repository includes `benchmarks/allocations.R`. It uses `Rprofmem`
on builds of R that support memory profiling. After a warm-up call it
counts allocations the size of one complete output or larger. In local
runs with a million doubles, the counts were as follows.

| Calculation | Full-size allocations |
|:--|--:|
| Fill with separate generated buffers | 2 |
| Fill with verified reuse | 1 |
| Three original vector stages | 3 |
| Three fused stages | 1 |
| Fused stages ending in a maximum | 0 |

The same script counts the missing observations among a million readings.
It recorded one full-length logical vector for `sum(is.na(x))` in R and
zero in the combined loop. Interleaving edits to a million-entry list
with a change to its sibling allocated one copy of the large list.

These counts measure allocations. Peak memory and elapsed time need
separate measurements. A fast vectorized R operation can still win on time. Use
`accelerate()` on the pure versions of the calculations for that decision.
The example that records a reference in `holder` has a side effect and is
unsuitable for repeated timing.

## Exercise

Move `power` into a returned list alongside `shifted`. Inspect the new
plan. Why did the original combined kernel disappear?

``` r
inspectable <- function(x) {
    adjusted <- x - 0.5
    power <- adjusted * adjusted
    shifted <- power + 1
    list(power = power, shifted = shifted)
}
h <- compile_r(inspectable)
stopifnot(identical(inspectable(x), h(x)), execution_stats(h)[["fused"]] == 0)
```

The caller now needs an entire vector of powers after the function
returns. Dropping every intermediate would change the result.
