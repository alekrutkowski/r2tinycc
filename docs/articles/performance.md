# Choosing the faster implementation

[r2tinycc](../../README.md) · [Tutorial source](../../vignettes/performance.Rmd)

The output below is from a local run. Timings and library names can vary.

How do you decide whether to use the compiled function tomorrow? Measure
the calls you plan to make, include the inputs that might be slow, and
keep the original function whenever the evidence is inconclusive.

## Define the unit of work

We measure one call with its inputs already available. Translation, linking,
input generation, preliminary checks and warm-up happen before timing.
Within each timed batch we include argument binding, loop execution,
the creation of result objects and any garbage collection that occurs.

``` r
library(r2tinycc)
energy <- function(x) {
    total <- 0
    for (i in seq_along(x)) total <- total + x[i] * x[i]
    total
}
x <- seq(-1, 1, length.out = 25000)
cases <- list(short = list(x[1:20]), typical = list(x), large = list(rep(x, 2)))
```

Each inner list is the set of arguments for one call. A function with
two arguments might use `list(typical = list(x = x, scale = 2))`.
Use the same argument distributions, lengths, classes, missing values
and names that your application encounters.

## Check correctness before optimizing

``` r
g <- compile_r(energy)
for (case in cases) {
    original <- withVisible(do.call(energy, case))
    generated <- withVisible(do.call(g, case))
    stopifnot(identical(original, generated, num.eq = FALSE))
}
execution_stats(g)
#>       calls     kernels   fallbacks evaluations specialized      reused
#>           3           3           0           0           3           0
#>       fused list_writes list_copies
#>           0           0           0
```

Equality includes the R storage type, attributes and whether the function
prints its return value at the console. The stricter numerical setting can
also distinguish positive from negative zero. For scientific comparisons
you might separately define an appropriate tolerance for the problem.
The automatic selector uses strict comparison and can therefore keep R
even when an approximate answer would be acceptable.

## Run a paired experiment

``` r
result <- accelerate(energy, cases, min_speedup = 1.10,
                     rounds = 3, batch_time = 0.005, report = TRUE)
result$timings
#>      case    r_seconds    c_seconds    speedup worst_speedup eligible
#> 1   short 3.068905e-06 8.774526e-06  0.3497517     0.2817435    FALSE
#> 2 typical 1.801014e-03 1.220868e-04 14.7519192    13.0214641     TRUE
#> 3   large 3.743410e-03 2.565572e-04 14.5909369    13.1789347     TRUE
result$reason
#> [1] "At least one case missed the speed threshold."
```

Each row describes one input case. `r_seconds` and `c_seconds` are median
elapsed seconds per call across batches. Divide the first by the second
to get `speedup`. A ratio of 3 means the generated version used one third
of the elapsed time. A ratio of 0.5 means it needed twice as long.

The selection is deliberately stricter than a comparison of medians.
Within each case it compares the fastest original batch with the slowest
compiled batch using seconds per call.

``` r
typical <- result$trials$typical
typical
#>   round   r_seconds    c_seconds r_batch c_batch
#> 1     1 0.001801014 0.0001122417       3      58
#> 2     2 0.001660029 0.0001274841       3      58
#> 3     3 0.001902660 0.0001220868       3      58
if (all(typical$r_seconds > 0) && all(typical$c_seconds > 0)) {
    min(typical$r_seconds) / max(typical$c_seconds)
}
#> [1] 13.02146
```

This is `worst_speedup`. **Every** input case must clear the threshold.
A slow short-vector case can rule out a compiled function that is much
faster on a million elements. If your application uses both sizes, keep
both cases. If it only uses large vectors, measure that workload separately.

``` r
use_in_application <- result$fun
stopifnot(identical(use_in_application(x), energy(x)))
if (result$choice == "R") {
    stopifnot(identical(use_in_application, energy))
}
```

There is no timing or conditional dispatch on subsequent calls to the
selected function. The measurements describe the supplied cases on the
current machine. No measurement can prove a speed bound on future calls.

## Account for existing optimized code

Consider the same mathematical goal expressed using vector operations.
`sum` may accumulate with a wider type than a scalar R loop, so compare
each candidate with its **own** original implementation.

``` r
vector_energy <- function(x) sum(x * x)
vector_decision <- accelerate(vector_energy, list(typical = list(x)),
                              rounds = 3, batch_time = 0.005, report = TRUE)
vector_decision$choice
#> [1] "C"
vector_decision$timings
#>      case    r_seconds    c_seconds  speedup worst_speedup eligible
#> 1 typical 0.0001667738 8.370082e-05 1.992499      1.437229     TRUE
stopifnot(identical(vector_decision$fun(x), vector_energy(x)))
```

R already implements many vector operations in native libraries. In
addition, some builds of TinyCC have narrower floating-point accumulators
than R. A guard may give that work back to R to preserve precision.
Checking inputs, calling the generated code and returning to the evaluator
all take time. Even a function with many successful kernels can be slower.

## What to do when selection keeps R

1. Read `result$reason`. A warning, error, message or result mismatch
   stops selection before it can produce a reliable comparison.
2. Inspect `explain(g)` and `execution_stats(g)` for unnecessary calls
   or guard failures.
3. Confirm that the proposed workload is representative. Never remove a
   troublesome case merely to make a benchmark look better.
4. For a publication or deployment benchmark, repeat on an idle machine
   with longer batches, more rounds and the actual R version.

``` r
decision <- accelerate(energy, cases, rounds = 9, batch_time = 0.1,
                       report = TRUE)
decision$timings
sessionInfo()
```

### Exercise

What happens if a function emits a warning on one input? Use a harmless
example so that running it has no external effects.

``` r
bounded <- function(x) {
    if (x < 0) warning("negative value")
    abs(x)
}
decision <- accelerate(bounded, list(good = list(2), bad = list(-1)),
                       report = TRUE)
decision$reason
#> [1] "Warning during checking case bad - negative value"
stopifnot(identical(decision$fun, bounded), nrow(decision$timings) == 0L)
```

Avoid timing functions that write to a database, mutate their arguments,
consume random numbers or have other effects. The selector executes
candidate functions repeatedly. It cannot undo their effects. Instead,
factor out a pure calculation and check the surrounding workflow with
a dedicated integration test.
