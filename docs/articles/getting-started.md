# First steps with sensor readings

[r2tinycc](../../README.md) · [Tutorial source](../../vignettes/getting-started.Rmd)

A sensor sends five readings. Two are usable. First count the problems,
then decide what to do with them in a running average. Both examples
use the same three steps. **Write an R function, compile it once and
check the result against R.**

You'll need R 4.5 or later, Rtinycc 0.1.16 or later and r2tinycc.
All the data are here.

## Count the unusable readings

``` r
library(r2tinycc)

signal <- c(8, NA_real_, Inf, 8, NaN)
count_bad <- function(x) sum(!is.finite(x))

count_c <- compile_r(count_bad)
count_c(signal)
#> [1] 3
identical(count_c(signal), count_bad(signal))
#> [1] TRUE
```

The count is three. `is.finite()` rejects `NA`, `NaN` and both infinities.
The `!` turns each rejection into `TRUE` and `sum()` counts those values.
If you only care about missing values, the answer changes.

``` r
sum(is.na(signal))    # NA and NaN
#> [1] 2
sum(is.nan(signal))   # NaN alone
#> [1] 1
```

### What did compilation change?

``` r
explain(count_c)
#>        kind         expression   detail
#> 1 predicate sum(!is.finite(x)) kernel 1
```

`predicate` means a true-or-false test. Here one generated C routine
(a **kernel**) tests and counts as it reads. It can skip allocating a
logical vector the size of the input. That saves space. Whether it saves
time depends on your data and machine.

## Smooth the good readings

A running estimate starts at zero and moves a quarter of the way toward
each new reading. Here a loop is useful because the next estimate needs
the previous one.

``` r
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

The first estimate is `0 + 0.25 * 8 = 2`. The next reading is also 8,
so the gap is now 6. The estimate rises by 1.5 to 3.5.

``` r
smooth_c <- compile_r(smooth_signal)
identical(smooth_c(readings), smooth_signal(readings))
#> [1] TRUE
execution_stats(smooth_c)[c("kernels", "specialized", "fallbacks")]
#>     kernels specialized   fallbacks
#>           2           1           0
```

`explain()` describes the plan. `execution_stats()` counts what ran since
compilation or the last reset. A `specialized` traversal reads plain
doubles without checking the type at every step. It also counts toward
`kernels`. Neither count measures elapsed time.

### Read the plan before compiling

``` r
program <- transpile(smooth_signal)
explain(program)[c("kind", "expression")]
#>         kind                      expression
#> 1    binding                       last <- 0
#> 2 allocation out <- numeric(length(samples))
#> 3       loop for (i in seq_along(samples)) {
#> 4       read                             out
```

Read down the rows. The function sets `last`, allocates `out`, runs the
loop and returns `out`. The full `explain(program)` also gives kernel
numbers for use with `c_source()`. Translation alone processes no
readings. `compile_r(program)` links that plan for use in R.

## Decide what missing data should mean

``` r
smooth_c(numeric())
#> numeric(0)
smooth_c(c(4, NA_real_, 8))
#> [1]  1 NA NA
execution_stats(smooth_c)[["fallbacks"]]
#> [1] 1
```

Empty input gives an empty double vector. In the second call, the
missing reading makes `last` missing, so the final 8 cannot restore it.
In automatic mode the compiled loop can discard its partial writes and
let R run the original loop. This is a **fallback**. It preserves the
rule you wrote.

To keep the last good estimate instead, skip unusable readings before
the arithmetic. This version returns just the final estimate.

``` r
last_estimate <- function(samples, weight = 0.25) {
    last <- 0
    for (i in seq_along(samples)) {
        if (!is.finite(samples[i])) next
        last <- last + weight * (samples[i] - last)
    }
    last
}

estimate_c <- compile_r(last_estimate)
estimate_c(signal)
#> [1] 3.5
```

Only the two eights contributed. We already worked out the answer, 3.5.

### Diagnose a fallback

To find the check that failed, try the original filter in strict mode.

``` r
strict <- compile_r(smooth_signal, mode = "native")
tryCatch(strict(c(4, NA_real_, 8)), error = conditionMessage)
#> [1] "Native kernel 2 declined input (non-finite output)."
```

Strict mode reports unsupported operations or inputs. R still supplies
the call environment, manages memory and evaluates arguments as needed.
Use the default automatic mode when you want R to handle these cases.

## Try a different weight

Predict the results for weights zero and one, then reuse the same
compiled function.

``` r
smooth_c(readings, weight = 0)
#> [1] 0 0 0 0
smooth_c(readings, weight = 1)
#> [1] 8 8 0 4
```

Zero ignores every new reading. One follows each reading exactly. The
function reads the weight on each call, so you can change the default
by supplying an argument.

For a repeatable calculation, `accelerate()` can check results and time
both versions on typical inputs. For help choosing cases and interpreting
the decision, see `vignette("performance", package = "r2tinycc")`.
