# r2tinycc <img src="docs/mark.svg" align="right" width="104" alt="">

**Turn R functions and scripts into readable C.** r2tinycc can combine
vector calculations, extract fields across records and speed up numerical
loops. It compiles in memory with [Rtinycc](https://cran.r-project.org/package=Rtinycc).
Call the result from R, check it against the original and keep whichever
version works better for your data.

[Install](#install) · [Try it](#try-it) · [Measure speed](#measure-speed) ·
[See what ran](#what-runs-where) · [Tutorials](#tutorials)

## Try it

After [installation](#install), try scoring three sensor readings.
The target is 10. Squaring the difference gives the same score to
readings equally far above or below 10.

```r
library(r2tinycc)

squared_error <- function(x) {
    difference <- x - 10
    difference * difference
}

error_c <- compile_r(squared_error)
readings <- c(north = 8, east = 10, south = 11)
result <- error_c(readings)
result
#> north  east south
#>     4     0     1
```

You can reuse `error_c` with new readings. The two lines of arithmetic
can run in **one pass**. For the first sensor, C computes `8 - 10`,
squares the result and stores `4`. This avoids a full vector of
differences. The compiler calls this **fusion**.

```r
identical(result, squared_error(readings))
#> [1] TRUE
explain(error_c)$kind                # What did the compiler plan?
#> [1] "fusion"
execution_stats(error_c)[["fused"]]  # How many fused operations ran?
#> [1] 1
```

Fewer temporary vectors can matter even when R is faster. In a separate
[allocation test](benchmarks/README.md) with one million doubles, a
three-step calculation allocated three full-size vectors in R and one
after fusion. Taking just the maximum brought that count down to zero.
[See which temporary values can be skipped](docs/articles/memory.md).

### Extract one value per record

Suppose each site sends a report. You want one number from each report
and the name of the site it came from.

```r
reports <- list(
    north = list(meta = list(score = 8)),
    south = list(meta = list(score = 4))
)

scores <- function(reports) {
    vapply(reports, function(r) r$meta$score, numeric(1))
}

scores_c <- compile_r(scores)
scores_c(reports)
#> north south
#>     8     4
```

`numeric(1)` asks for one number per report. Here C can read the same
field in every record without calling an R function for each one.
The compiler also recognizes simple `lapply()` lookups and `vapply()`
length queries. General callbacks still run in R.
[Try records with fields in different orders](docs/articles/programs.md).

## Measure speed

Use `compile_r()` to try the compiled version. Use `accelerate()` to
choose between it and the original. **Only time functions that are safe
to repeat and give repeatable results.** The selector runs them many
times and cannot undo writes, random draws or other side effects.

```r
batch <- rep(reports, 1000)
cases <- list(typical = list(batch))
decision <- accelerate(scores, cases, report = TRUE)
decision$choice             # "R" or "C" on this machine
decision$timings
best_scores <- decision$fun
best_scores(reports)
#> north south
#>     8     4
```

Each case is a list of arguments for one typical call. Include small
inputs too if they matter. The selector checks values, types, attributes
and whether the result is visible. A mismatch, warning, error or message
keeps R. If all checks pass, it times calls after compilation and warm-up.
Future calls to the chosen function go straight to that implementation.

### How to read the measurements

Each ratio divides the median R time by the median compiled time.
A ratio of 3 means the compiled call took a third of the original time.
Below 1, R was faster. Each row compares the **same function** before and
after translation. The two sum-of-squares rows use different R code.

| Calculation | Windows 11 | Linux in WSL | Choice |
|:--|--:|--:|:--|
| Extract nested fields with `vapply()` | 5.96× | 4.11× | C |
| Read lengths with `vapply()` | 12.81× | 11.81× | C |
| Five fused vector stages | 2.99× | 2.79× | C |
| Three fused vector stages | 1.17× | 1.61× | R |
| Vectorized `sum(!is.finite(x))` | 0.73× | 0.67× | R |
| Running filter | 10.62× | 11.05× | C |
| Sum of squares in an R loop | 12.04× | 17.18× | C |
| Vectorized `sum(x * x)` | 1.01× | 0.71× | R |
| Vectorized `x + 1` | 0.65× | 0.82× | R |
| Fourier transform | 1.15× | 1.09× | R |

**Why keep R for three fused stages?** By default, even the fastest
R batch must take over 1.10 times as long per call as the slowest
compiled batch in every case. The three-stage calculation saved
allocations, but its timings varied too much.

These local runs used 250,000 elements, a byte-compiled R baseline,
R 4.6.2 and Rtinycc 0.1.16 on one host. Choices are in Windows / Linux
order. A single letter means both platforms agreed.
[See all 20 workloads, absolute times and how to reproduce them](benchmarks/README.md).

## What runs where?

![A function can use generated C for calculations and R for methods and package calls. Both paths return R objects.](docs/workflow.svg)

A **kernel** is a generated C routine for part of a calculation.
`explain()` shows the plan. `execution_stats()` counts what happened
on actual calls. A single function can use C for arithmetic and R for
a method such as `stats::median()`.

| Task | What can run in C | What to watch for |
|:--|:--|:--|
| Transform a vector or matrix | Combine private steps and keep labels on a single input. | Several labelled inputs or a custom class may need R's rules. |
| Count missing readings | `sum(is.na(x))` can count directly without a logical vector. | R's built-in operations can still win on time. |
| Edit nested lists | Copy the lists on the edited path and share untouched data. | Wide lists cost more to copy. Deletions and extensions can require R. |
| Update a running estimate | Check indices and types, then carry state between iterations. | Unexpected values can send the operation back to R. |
| Work with packages and classes | Compile the surrounding calculation. | R handles methods, lazy arguments and calls to existing libraries. |

R objects keep their types across the boundary. This includes raw bytes,
complex numbers, factors, dates and data frames. R handles class-specific
operations such as methods for sparse matrices.

### When an input changes

Here the running total depends on the previous step. An explicit loop
lets you see how the compiler handles a missing reading.

```r
energy <- function(samples) {
    total <- 0
    for (i in seq_along(samples)) total <- total + samples[i] * samples[i]
    total
}

energy_c <- compile_r(energy)
energy_c(c(3, 4))
#> [1] 25
energy_c(c(3, NA_real_))
#> [1] NA
execution_stats(energy_c)[c("kernels", "fallbacks")]
```

The first loop finishes in C. On the second call a check fails. The
generated code discards the loop's temporary writes and lets R run the
original loop. This is a **fallback**. Automatic mode allows it by default.

Use `compile_r(energy, mode = "native")` to report unsupported code or
inputs as errors. Use `mode = "runtime"` to compare with evaluation in R.
All three modes run inside R.

## Run a script

Compile once and supply an environment containing the data and settings.
Assignments stay in that environment. Functions defined by the script
remember where it ran.

```r
run <- compile_r(c("adjust <- function(x) x * gain", "adjust(readings)"))
work <- new.env(parent = baseenv())
work$readings <- c(1, 4, 9)
work$gain <- 2
run(work)
#> [1]  2  8 18
```

For a file, use `compile_r(transpile_file("analysis.R"))`. For one
expression, try `run_r("readings * gain", work)`.
[Run the same script with two settings](docs/articles/programs.md).

## Use installed packages

```r
ops <- compile_package("stats", c("fft", "median"))
signal <- c(0, 1, 0, -1)
identical(ops$fft(signal), stats::fft(signal))
#> [1] TRUE
ops$median(signal)
#> [1] 0
package_dlls("stats")[c("dll", "registered")]
```

You get callable copies. The installed functions stay in place. R finds
the package's own DLLs or shared objects and handles its registered
routines. Compiling a wrapper rarely speeds up work already done in a
native library. [See how the pieces fit together](docs/articles/packages.md).

## Read the generated C

```r
loop_text <- c_source(energy_c, kernel = 1)
cat(substr(loop_text, 1, 200))
file <- tempfile(fileext = ".c")
c_source(energy_c, file = file)
```

[Read the complete listing](docs/energy.c) or take the
[guided tour](docs/articles/reading-c.md). Comments connect the R
expressions to the C passed to TinyCC. The C needs the R runtime and a
matching table of R objects held by the compiled function. The
[low-level example](inst/examples/direct-tinycc.R) shows how to supply them.

## Install

Use **R 4.5 or later** and **Rtinycc 0.1.16 or later**. On macOS, install
Xcode or its Command Line Tools for the system headers. r2tinycc checks
`SDKROOT` first, then asks `xcrun` for the active SDK.

With the source archive in your working directory, run the following in R.

```r
install.packages("Rtinycc")
install.packages("r2tinycc_0.1.1.tar.gz", repos = NULL, type = "source")
library(r2tinycc)
```

<details>
<summary><strong>Installing from a repository checkout or an extracted ZIP</strong></summary>

In R, install the compiler backend and the packages that build the tutorials.

```r
install.packages(c("Rtinycc", "knitr", "rmarkdown"))
```

With [Pandoc](https://pandoc.org/installing.html) available, run these
commands in a terminal from the folder containing `DESCRIPTION`.

```sh
R CMD build .
R CMD INSTALL r2tinycc_0.1.1.tar.gz
```

For the package alone, run `R CMD INSTALL .` with Rtinycc installed.
The source archive built above includes the rendered tutorials.

</details>

## Tutorials

| I want to… | Start here |
|:--|:--|
| Check a result and handle missing values | [Count missing readings and smooth a signal](docs/articles/getting-started.md) |
| Extract fields, keep labels or reuse a script | [Work with records and scripts](docs/articles/programs.md) |
| Reduce temporary allocations | [Combine calculations and share unchanged data](docs/articles/memory.md) |
| Decide whether compilation pays off | [Measure a typical call](docs/articles/performance.md) |
| Use methods and native libraries | [Call installed packages](docs/articles/packages.md) |
| Trace an operation from R into C | [Read the generated C](docs/articles/reading-c.md) |

After installing the archive, run `browseVignettes("r2tinycc")` for the
tutorials or `?compile_r` for the function reference.

### Five scripts to run or adapt

The [examples folder](inst/examples) contains complete scripts with
checks. To run one from an installed package, use

```r
source(system.file("examples", "lists.R", package = "r2tinycc"),
       local = new.env(parent = globalenv()))
```

* [lists.R](inst/examples/lists.R) reads scores and edits a record without changing the original.
* [climate.R](inst/examples/climate.R) runs a script with two calibration settings.
* [energy.R](inst/examples/energy.R) checks and times a numerical loop.
* [packages.R](inst/examples/packages.R) uses a package library and an R callback.
* [direct-tinycc.R](inst/examples/direct-tinycc.R) calls TinyCC directly.

## Troubleshooting

| What you see | What to check |
|:--|:--|
| An error when compiling | Try `compile_r(function(x) x + 1)(2)`. Check `R.version.string`, `packageVersion("Rtinycc")` and the compiler diagnostics. The host needs permission to execute code in memory. |
| A native guard failed | A type, class, index or operator failed a check. Try automatic mode, compare with R and inspect `execution_stats()`. |
| A small or inconsistent speedup | Read `decision$reason` and `decision$timings` for representative cases. Compilation itself also takes time. |
| A change in behavior | Compare both calls on a small input. The [contributor guide](CONTRIBUTING.md) shows what to record. |

Run only trusted code. Calls that inspect their own stack or body, side
effects during argument evaluation and platform-specific rounding deserve
extra checks. The [test suite](tests/cases) compares values, attributes,
errors, warnings, random-number state and package behavior.
[Validation results](docs/validation.md) distinguish tests that ran the
code from checks that only compiled it.

[Contributing](CONTRIBUTING.md) · [Release checklist](RELEASE.md) ·
[Changes](NEWS.md) · GPL version 3 or later
