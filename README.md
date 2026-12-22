# r2tinycc <img src="docs/mark.svg" align="right" width="104" alt="">

**Speed up R loops without writing C.** Give r2tinycc an R function, a script
or a function from an installed package. It generates readable C, compiles
it in memory with [Rtinycc](https://cran.r-project.org/package=Rtinycc)
and gives you a function you can call from R.

[Install](#install) · [Try it](#try-it) · [Measure speed](#measure-speed) ·
[Use packages](#use-installed-packages) · [Learn more](#tutorials)

## Try it

New here? [Install the package](#install) first. Everything below runs in R.

Imagine a sensor produces a series of readings. To measure their energy,
square each reading and add the squares. Start with a function whose
answer you can check by hand.

```r
library(r2tinycc)

energy <- function(samples) {
    total <- 0
    for (i in seq_along(samples)) total <- total + samples[i] * samples[i]
    total
}

energy_c <- compile_r(energy)   # Compile once
energy_c(c(3, 4))               # 3² + 4² = 25
#> [1] 25

x <- seq(-1, 1, length.out = 250000)
stopifnot(identical(energy_c(x), energy(x)))
```

You can keep using `energy_c` with new data. The original `energy` is
unchanged. No C files, build scripts or changes to your R code are needed
to run this example.

> **Want the faster version for your own data?** Use [`accelerate()`](#measure-speed)
> on a repeatable calculation. It tests both implementations and keeps R
> when the evidence for switching is weak.

## Install

You need **R 4.5 or later** and a working **Rtinycc 0.1.16 or later**.
On macOS, r2tinycc uses the SDK headers supplied with Xcode or its
Command Line Tools. It checks `SDKROOT` first, then asks `xcrun` for the
active SDK.

With the supplied source archive in your working directory, run these
commands in R.

```r
install.packages("Rtinycc")
install.packages("r2tinycc_0.1.0.tar.gz", repos = NULL, type = "source")
library(r2tinycc)
```

<details>
<summary><strong>Installing from a repository checkout or an extracted ZIP</strong></summary>

In R, install the compiler backend and the packages used to build the
tutorials.

```r
install.packages(c("Rtinycc", "knitr", "rmarkdown"))
```

With [Pandoc](https://pandoc.org/installing.html) available, run the following
in a terminal from the folder containing `DESCRIPTION`.

```sh
R CMD build .
R CMD INSTALL r2tinycc_0.1.0.tar.gz
```

For the package alone, you can also run `R CMD INSTALL .` with Rtinycc
installed. The source archive built above includes the rendered tutorials.

</details>

## Measure speed

Compilation takes time. Even **after** compilation, a short calculation or
a call to an optimized R library can run faster in the original R function.

Use `accelerate()` to decide. Each case below is an argument list for one
typical call. Include the small inputs as well as the large ones if both
matter to you.

```r
decision <- accelerate(
    energy,
    cases = list(typical = list(x), smaller = list(x[1:20000])),
    report = TRUE
)
decision$timings
decision$choice             # "R" or "C"
best_energy <- decision$fun
best_energy(c(3, 4))
#> [1] 25
```

1. **Check the answer.** The selector compares values, types, attributes
   and result visibility on repeated calls. A difference, warning, error
   or message keeps the original function.
2. **Time warm calls.** Compilation, checks and warm-up are outside the
   timer. The `speedup` column is R time divided by compiled time.
   A value of 4 means the compiled call took a quarter of the time.
3. **Choose once.** By default, in every case the fastest R batch must
   take over 1.10 times as long per call as the slowest C batch. You get
   the chosen function directly, with no timing on subsequent calls.

Only use the selector on **deterministic functions that are safe to run
many times**. It cannot undo writes, random draws or other side effects.
Future inputs and system load can change performance.

### What the measurements look like

These are warm median time ratios for 250,000 elements. The original
functions were byte-compiled by R. Higher than 1 favors generated C.

| Calculation | Windows 11 | Linux in WSL | Choice (Windows / Linux) |
|:--|--:|--:|:--|
| Sum of squares in an R loop | 12.04× | 17.18× | C |
| Running filter | 10.62× | 11.05× | C |
| Dot product in an R loop | 11.15× | 17.62× | C |
| Nested loops over a matrix | 3.02× | 5.03× | C |
| Skip non-finite readings in a loop | 10.18× | 10.94× | C |
| Fill a logical vector in a loop | 11.13× | 14.24× | C |
| Fill an integer vector in a loop | 3.37× | 3.65× | C |
| Set flags in a nested list | 7.37× | 5.66× | C |
| Extract nested fields with `vapply()` | 5.96× | 4.11× | C |
| Read lengths with `vapply()` | 12.81× | 11.81× | C |
| Three fused vector stages | 1.17× | 1.61× | R |
| Five fused vector stages | 2.99× | 2.79× | C |
| Vectorized `sum(x * x)` | 1.01× | 0.71× | R |
| Vectorized `x + 1` | 0.65× | 0.82× | R |

These numbers describe two local runs with R 4.6.2 and Rtinycc 0.1.16.
One letter means both runs made the same choice.
[See all twenty workloads and reproduce the measurements](benchmarks/README.md).

## What runs where?

![A call can mix numerical loops in generated C with methods and package calls in R. The result is an R object.](docs/workflow.svg)

An R program can mix several kinds of work. For a numerical loop, r2tinycc
can read values directly, do the arithmetic in C and return an R object.
When a calculation needs special R behavior, it can hand that part back
to R. This is called a **fallback**. A single function can do both.

```r
explain(energy_c)                  # What was translated?
invisible(execution_stats(energy_c, reset = TRUE))
energy_c(c(1, 2, 3))
energy_c(c(1, NA_real_, 3))
execution_stats(energy_c)          # What actually ran?
```

A **kernel** is one generated routine, such as the loop above. The first
call can finish in C. The second call encounters a missing value and lets
R apply its usual rules. If a checked loop stops partway through, it
discards temporary writes before asking R to run that loop.

| If your function uses… | What to expect |
|:--|:--|
| Numerical loops, branches, vector arithmetic or matrix indices | Eligible operations have checked C implementations. |
| Consecutive calculations on private vectors | The compiler can combine the steps into one loop and skip temporary vectors. |
| Arithmetic on a named vector or labelled matrix | A calculation on one input can keep the names, dimensions and labels in C. |
| Tests for missing values or infinities | Loops can skip bad readings. Counts such as `sum(is.na(x))` can run without an intermediate vector. |
| Replacing existing entries in nested lists | C can copy the edited path once and share untouched branches across versions. |
| `lapply()` and `vapply()` on lists of records | Simple field and length lookups can run in one C loop. |
| Lists, characters, raw bytes, complex values or arrays | R types cross the boundary intact. C handles selected queries, allocations, extractions and complex operations. |
| Factors, dates, data frames, formulas, sparse matrices or custom classes | R retains attributes and runs methods where needed. |
| Quoted expressions, lazy arguments or callbacks | Dynamic operations can execute in the original R environment. |
| Existing C, C++ or Fortran code in an R package | R uses the package's own wrapper and loaded library. |

For a strict test, `compile_r(energy, mode = "native")` reports unsupported
operations or inputs. For an evaluator-based comparison, use
`mode = "runtime"`. Both run inside R.

## Save memory with fewer passes

You can keep intermediate names that explain a calculation. The compiler
can combine the steps when those names stay private to the function.
This is called **fusion**.

```r
score <- function(x) {
    adjusted <- x - 0.5
    power <- adjusted * adjusted
    shifted <- power + 1
    shifted
}

score_c <- compile_r(score)
stopifnot(identical(score_c(x), score(x)))
execution_stats(score_c)[["fused"]]
#> [1] 1
```

For one million doubles, [the allocation test](benchmarks/allocations.R)
measured three full-size vectors in R and one after fusion. Returning
`max(shifted)` instead needed none on the successful C path.

The compiler can also fill a fresh double, integer or logical vector in place.
It checks for other references first. The [memory tutorial](docs/articles/memory.md)
shows why a saved copy of the output must remain untouched.

### Change part of a list and keep the original

Imagine updating a few flags on a record with a large collection of
readings. Only the record and its list of flags need new containers.
Both versions can share the readings. This is called **structural sharing**.

```r
mark <- function(record, positions) {
    for (i in positions) record$flags[[i]] <- TRUE
    record
}

original <- list(flags = list(FALSE, FALSE, FALSE), readings = x)
mark_c <- compile_r(mark)
edited <- mark_c(original, c(1L, 3L, 1L))
stopifnot(identical(edited, mark(original, c(1L, 3L, 1L))),
          identical(edited$flags, list(TRUE, FALSE, TRUE)),
          !original$flags[[1L]])
execution_stats(mark_c)[c("list_writes", "list_copies")]
#> list_writes list_copies
#>           3           2
```

The two copies serve the whole loop. Ordinary R also shares objects, so
you may already get similar memory savings in R. The width of each list
on the edited path still matters. Classes, extensions and deletions can
require R's own replacement rules.

## Use installed packages

```r
ops <- compile_package("stats", c("fft", "median"))
signal <- c(0, 1, 0, -1)

stopifnot(identical(ops$fft(signal), stats::fft(signal)))
ops$median(signal)
package_dlls("stats")[c("dll", "registered")]
```

The package provides callable copies. It leaves the installed functions
alone and lets R find their DLLs or shared objects. You do not need to
supply system paths. Prefer the public R wrapper when a package calls
native code. [Learn how registration and library reuse work](docs/articles/packages.md).

## Run a script

```r
program <- transpile(c(
    "adjust <- function(x) x * gain",
    "adjust(readings)"
))
run <- compile_r(program)
work <- new.env(parent = baseenv())
work$gain <- 2
work$readings <- c(1, 4, 9)
run(work)
#> [1]  2  8 18
```

Use `transpile_file("analysis.R")` for a file or `run_r("x * 2", envir = e)`
for a single expression in an environment containing `x`. Functions defined
in a script can be compiled too. They remember the environment in which
the script ran.

## Read the C if you want to

```r
loop_text <- c_source(energy_c, kernel = 1)
cat(substr(loop_text, 1, 200))
file <- tempfile(fileext = ".c")
c_source(energy_c, file = file)
```

[Open the generated C for this example](docs/energy.c) or follow the
[guided tour](docs/articles/reading-c.md). The comments connect R expressions
to the generated operations. `c_source()` returns the text passed to TinyCC.
It uses R's memory manager and a table of R objects held by the compiled
function. A C file alone is insufficient to run the program outside R.

Want to see exactly how the compiler runs the C?
[This optional example](inst/examples/direct-tinycc.R) sends the generated
source to Rtinycc, calls its entry point and repeats the call with new data.
It uses the same object pool as the original translation.

## Tutorials

| Start here | What you will build or learn |
|:--|:--|
| [A running filter](docs/articles/getting-started.md) | Check a hand-calculated answer, then try missing and empty inputs. |
| [Scripts and data structures](docs/articles/programs.md) | Run one script with two data sets and separate captured settings. |
| [Installed packages](docs/articles/packages.md) | Use FFT, clustering and registered library routines. |
| [Choosing the faster implementation](docs/articles/performance.md) | Read the measurements and recognize when R wins. |
| [Avoiding allocations](docs/articles/memory.md) | Save memory with fusion, buffer reuse and structural sharing. |
| [Reading the generated C](docs/articles/reading-c.md) | Trace one loop and its safety checks from R into C. |

For rendered tutorials, install the source archive and run
`browseVignettes("r2tinycc")`. For a reference page, try `?compile_r`.

### Five scripts to run or adapt

The [examples folder](inst/examples) contains complete scripts. Each one
checks its results. From any working directory, you can run an installed
example with the following command.

```r
source(system.file("examples", "lists.R", package = "r2tinycc"),
       local = new.env(parent = globalenv()))
```

* [energy.R](inst/examples/energy.R) compares a numerical loop and its compiled version.
* [climate.R](inst/examples/climate.R) runs a script twice with different settings.
* [lists.R](inst/examples/lists.R) changes part of a record and keeps the original.
* [packages.R](inst/examples/packages.R) uses a package library and an R callback.
* [direct-tinycc.R](inst/examples/direct-tinycc.R) compiles and calls the generated C by hand.

## Troubleshooting

| What you see | What to check |
|:--|:--|
| An error when compiling | Try `compile_r(function(x) x + 1)(2)`. If that fails too, check `R.version.string`, `packageVersion("Rtinycc")` and the compiler diagnostics. The host needs permission to execute code in memory. |
| A native guard failed | A type, class, index or operator did not meet the assumptions of a C routine. Try automatic mode, compare with R and inspect `execution_stats()`. |
| A small or inconsistent speedup | Inspect `accelerate(..., report = TRUE)$timings` on typical inputs. Include a small case if you make many short calls. |
| A function changed behavior | Compare the original and compiled calls on a small example. The [contributor guide](CONTRIBUTING.md) shows what to record. |

## Scope and verification

Run only trusted code. The compiler runs inside your R session. Functions
that inspect their call stack or their own body, unusual effects during
argument evaluation, and platform-specific floating-point behavior deserve
extra checks. No compiler can promise identical behavior or faster execution
for every possible R program.

The [test suite](tests/cases) compares original and translated calls,
including errors, warnings, attributes, random-number state and behavior
of installed packages. [Validation results](docs/validation.md) distinguish
actual comparisons from compilation-only checks.

[Contributing](CONTRIBUTING.md) · [Release checklist](RELEASE.md) ·
[Changes](NEWS.md) · GPL version 3 or later
