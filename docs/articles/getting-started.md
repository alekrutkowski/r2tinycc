# First steps with a running filter

[r2tinycc](../../README.md) · [Tutorial source](../../vignettes/getting-started.Rmd)

The output below is from a local run. Timings and library names can vary.

Suppose a sensor records a noisy signal. We want a running value that gives
each new reading one quarter of the weight and carries forward three
quarters of the previous result. Each step depends on the one before it.
That dependence makes a short R loop a good place to investigate compilation.

You will need R 4.5 or later, **Rtinycc** and **r2tinycc**. All examples
in this tutorial run locally, without a network connection or data files.

## Start with a reference result

``` r
library(r2tinycc)

smooth_signal <- function(samples, weight = 0.25) {
    last <- 0
    out <- numeric(length(samples))
    for (i in seq_along(samples)) {
        last <- last + weight * (samples[i] - last)
        out[i] <- last
    }
    out
}

readings <- c(8, 8, 0, 4)
smooth_signal(readings)
#> [1] 2.00000 3.50000 2.62500 2.96875
```

Work through the first two updates by hand. At first, `last` is zero. One
quarter of the difference from eight is two. On the second update the
difference is six, so the state increases by another 1.5. We expect
`c(2, 3.5, 2.625, 2.96875)`.

``` r
stopifnot(identical(smooth_signal(readings), c(2, 3.5, 2.625, 2.96875)))
```

## Separate translation from execution

``` r
program <- transpile(smooth_signal)
explain(program)
#>         kind                      expression
#> 1    binding                       last <- 0
#> 2 allocation out <- numeric(length(samples))
#> 3       loop for (i in seq_along(samples)) {
#> 4       read                             out
#>                                                         detail
#> 1                                             local assignment
#> 2                                                     kernel 1
#> 3 kernel 2 with double specialization and guarded buffer reuse
#> 4                                                     R object
```

Read the rows in order. A **binding** installs the starting value in the
function frame. An **allocation** creates a numeric output vector. A
**loop** carries the state across observations. A **read** returns the
result. A *kernel* is a generated C function for one such operation. The
number in the detail column identifies the corresponding function in
the emitted source.

At this point no sensor values have been processed. The next step uses
TinyCC to compile and link the program in the R process.

``` r
smooth_c <- compile_r(program)
estimate <- smooth_c(readings)
stopifnot(identical(estimate, smooth_signal(readings)))
execution_stats(smooth_c)
#>       calls     kernels   fallbacks evaluations specialized      reused
#>           1           2           0           0           1           1
#>       fused list_writes list_copies
#>           0           0           0
```

The counts describe the code path taken by this particular call. A
specialized traversal processes ordinary double vectors without testing the
storage type at each element. The `specialized` count is a subset of
`kernels`. Neither counter measures elapsed time.

## Test several shapes before trusting the result

``` r
inputs <- list(empty = numeric(), single = 5, integer = 1:10,
               double = readings, named = c(A = 2, B = 3),
               missing = c(4, NA_real_, 8))
check_one <- function(values) {
    invisible(execution_stats(smooth_c, reset = TRUE))
    actual <- smooth_c(values)
    expected <- smooth_signal(values)
    stopifnot(identical(actual, expected))
    execution_stats(smooth_c)
}
t(vapply(inputs, check_one, numeric(9)))
#>         calls kernels fallbacks evaluations specialized reused fused
#> empty       1       2         0           0           0      0     0
#> single      1       2         0           0           1      1     0
#> integer     1       2         0           0           0      0     0
#> double      1       2         0           0           1      1     0
#> named       1       1         1           1           0      0     0
#> missing     1       1         1           1           0      0     0
#>         list_writes list_copies
#> empty             0           0
#> single            0           0
#> integer           0           0
#> double            0           0
#> named             0           0
#> missing           0           0
```

**Predict the missing-value case.** Once `last` is missing, every subsequent
update also has a missing result. A fast loop can detect this halfway
through its work. The generated code keeps its modifications private
until the loop succeeds. In automatic mode it can then discard the
temporary state and hand the original loop to R.

An empty input is a separate case. No element should be read, and the
result must be a double vector of length zero. The normal R loop variable
is also left bound to `NULL`.

``` r
stopifnot(identical(smooth_c(numeric()), numeric()))
smooth_c(c(4, NA_real_, 8))
#> [1]  1 NA NA
```

## Try a strict run

Use `mode = "native"` to test whether a particular workload stays within
the generated operations. This is especially helpful during development.
R still creates the frame, manages memory and forces argument promises.

``` r
strict <- compile_r(smooth_signal, mode = "native")
stopifnot(identical(strict(readings), smooth_signal(readings)))
tryCatch(strict(c(1, NA_real_)), error = conditionMessage)
#> [1] "Native kernel 2 declined input (non-finite output)."
```

A strict guard failure identifies an input for which the optimized code
cannot promise the desired behavior. Ordinary `compile_r()` uses automatic
mode and retains the R path.

## Choose what missing readings mean

The first filter lets a missing reading affect all later estimates. If a
failed sensor should leave the last estimate unchanged, express that rule
before doing arithmetic. The following version returns just the final
estimate. It skips missing values, `NaN` and either infinity.

``` r
last_estimate <- function(samples, weight = 0.25) {
    last <- 0
    for (i in seq_along(samples)) {
        if (!is.finite(samples[i])) next
        last <- last + weight * (samples[i] - last)
    }
    last
}

signal <- c(8, NA_real_, Inf, 8, NaN)
estimate_c <- compile_r(last_estimate, mode = "native")
stopifnot(identical(estimate_c(signal), last_estimate(signal)),
          identical(estimate_c(signal), 3.5))
estimate_c(signal)
#> [1] 3.5
```

Only the two eights contributed, exactly as in the first two updates of
the example. To count the excluded readings, use a predicate (a test with
a true or false answer) inside `sum()`.

``` r
count_excluded <- compile_r(function(x) sum(!is.finite(x)), "native")
stopifnot(identical(count_excluded(signal), 3L))
explain(count_excluded)
#>        kind         expression   detail
#> 1 predicate sum(!is.finite(x)) kernel 1
```

In this case the generated loop increments a counter directly. It needs no
extra vector of true or false values. The test matters here. `is.na()`
counts both `NA` and `NaN`, leaving infinities out. `is.nan()` counts
only `NaN`.

## Choose a function for repeated calls

If your function is deterministic and safe to call many times, pass
representative **argument lists** to `accelerate()`. The selector checks
results before timing. A result mismatch, warning, error, message or
inconclusive timing keeps the original R function. The following example
uses short batches to keep this tutorial quick.

``` r
samples <- rep(readings, 2500L)
selection <- accelerate(
    smooth_signal,
    cases = list(normal = list(samples),
                 slow_update = list(samples = samples, weight = 0.05)),
    rounds = 3, batch_time = 0.005, report = TRUE
)
selection$choice
#> [1] "C"
selection$timings
#>          case   r_seconds    c_seconds  speedup worst_speedup eligible
#> 1      normal 0.001477997 0.0001518197 9.735212      9.477239     TRUE
#> 2 slow_update 0.001307527 0.0001436580 9.101665      8.377958     TRUE
chosen <- selection$fun
stopifnot(identical(chosen(samples), smooth_signal(samples)))
```

The winning implementation depends on the machine and the inputs. You
can keep `chosen` and call it directly. No timing code runs on its future
calls. If the typical number of readings changes substantially, measure
again. See `vignette("performance", package = "r2tinycc")` for a longer
benchmark design.

## Exercise

Predict the answer for weight zero, then for weight one. Verify each using
the same linked function. Why can you change the weight without compiling
again?

``` r
stopifnot(identical(smooth_c(readings, 0), numeric(length(readings))),
          identical(smooth_c(readings, 1), readings))
```

The generated code reads the current argument from the call frame. It
specializes on the operations and checks the value's storage type at run
time. The value 0.25 is a default argument, so an explicit weight replaces
it in the usual R way.
