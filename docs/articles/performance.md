# Should I use the compiled function?

[r2tinycc](../../README.md) · [Tutorial source](../../vignettes/performance.Rmd)

Timings and choices in this run reflect one machine.

A daily report can contain three stations or several thousand. Will the
same function be faster for both? Use `accelerate()` to check answers,
time representative calls and keep one function for later.

**Only measure repeatable calculations.** The selector runs your code
many times. It cannot undo writes, changes to shared state or random
draws. If your application has side effects, time its pure calculation
separately and test the whole workflow on its own.

## Start with a result you can check

How many readings did each station send?

``` r
library(r2tinycc)

counts <- function(stations) vapply(stations, length, integer(1))
small <- list(north = c(8, 9), south = 4, west = numeric())
counts(small)
#> north south  west
#>     2     1     0

counts_c <- compile_r(counts)
identical(counts_c(small), counts(small))
#> [1] TRUE
```

`integer(1)` requests one count per station, including zero for the empty
station. Base R also has `lengths()`. If that already solves your problem,
consider it too. The selector compares only the function you give it with
its compiled version.

## Pick cases that reflect actual calls

``` r
daily <- rep(small, 1000)
cases <- list(short = list(small), typical = list(daily))

result <- accelerate(counts, cases, rounds = 3, batch_time = 0.005,
                     report = TRUE)
result$choice
#> [1] "R"
result$reason
#> [1] "At least one case missed the speed threshold."
```

Each inner list supplies arguments for one call. For a function with two
arguments it could be `list(x = readings, scale = 2)`. Include the sizes,
names, classes and missing values you actually encounter.

``` r
best <- result$fun
best(small)
#> north south  west
#>     2     1     0
```

`best` is ready to call. It does no further timing or selection.
Omit `report = TRUE` if you only need the chosen function.

## Understand the decision

``` r
result$timings[c("case", "speedup", "worst_speedup", "eligible")]
#>      case  speedup worst_speedup eligible
#> 1   short 0.978314     0.8946263    FALSE
#> 2 typical 8.627764     5.5834757     TRUE
```

| Column | How to read it |
|:--|:--|
| `speedup` | Median R time divided by median compiled time. A value of 3 means a third of the time. A value of 0.5 means twice as long. |
| `worst_speedup` | Fastest R batch divided by slowest compiled batch, using time per call. |
| `eligible` | Is `worst_speedup` strictly above `min_speedup`? The default is 1.10. |

**Every case must qualify.** A slow short call can rule out C even
when it wins on a large input. Keep the short case if you use it.
A zero or invalid time is inconclusive, so the selector keeps R.

### Where do the ratios come from?

``` r
trials <- result$trials$typical
trials[c("round", "r_seconds", "c_seconds")]
#>   round    r_seconds    c_seconds
#> 1     1 0.0006435215 7.526771e-05
#> 2     2 0.0006512702 7.548540e-05
#> 3     3 0.0006704628 1.152547e-04
```

These are seconds per call. For positive times, the conservative ratio
is `min(trials$r_seconds) / max(trials$c_seconds)`. The full table also
gives batch sizes. The two implementations alternate which runs first.

The timer includes argument binding, execution, result allocation and
any garbage collection during a batch. Input preparation, compilation,
warm-up, result checks and batch calibration happen beforehand. If you
will call the function only once, compilation may cost more than it saves.

## Why might R win?

R already implements many vector operations in native code.
Checking inputs and entering generated code also take time.

``` r
energy <- function(x) sum(x * x)
x <- seq(-1, 1, length.out = 25000)
vector_result <- accelerate(energy, list(typical = list(x)),
                            rounds = 3, batch_time = 0.005, report = TRUE)
vector_result$choice
#> [1] "R"
```

A running sum in an explicit R loop can benefit considerably from
compilation. That tells you little about `sum(x * x)`. R's `sum()` can
use a wider accumulator than a scalar loop, and the compiler may send
that work back to R to preserve precision. Always check each version
against its own original.

### What if the function warns?

``` r
bounded <- function(x) {
    if (x < 0) warning("negative value")
    abs(x)
}
decision <- accelerate(bounded, list(good = list(2), bad = list(-1)),
                       report = TRUE)
decision$reason
#> [1] "Warning during checking case bad - negative value"
```

All cases must pass repeated checks before timing starts. A warning,
message, error or mismatch keeps R. The check compares results and their
visibility using `identical(..., num.eq = FALSE)`. This includes types,
attributes and even the sign of zero. You can also check an appropriate
scientific tolerance separately.

## Before relying on the result

Check `result$reason` first. To investigate a slow case, run it with
`counts_c` and inspect `explain(counts_c)` and `execution_stats(counts_c)`.
For a decision you will rely on, use an idle machine, longer batches
and more rounds than in this short demonstration.

``` r
decision <- accelerate(counts, cases, rounds = 9, batch_time = 0.1,
                       report = TRUE)
decision$timings
sessionInfo()
```

Repeat when your inputs, hardware or R version change.
