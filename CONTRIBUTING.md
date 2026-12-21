# Contributing to r2tinycc

Start with a small R function and a call that demonstrates the behavior.
A report is useful even if you have never written C. Please remove private
data, credentials and unrelated package code from examples.

## Reporting an issue

Include the original function, the input, the expected result and the
observed result or condition. For a performance report, give the input
length, type, attributes and the measurements from a warm session. The
following makes a compact diagnostic record for a repeatable function.

```r
library(r2tinycc)
f <- function(x) x * x + 1
g <- compile_r(f)
x <- c(1, NA_real_, 3)
print(withVisible(f(x)))
print(withVisible(g(x)))
print(explain(g))
print(execution_stats(g))
print(packageVersion("Rtinycc"))
sessionInfo()
```

Inspect `c_source(g)` before sharing it. Its comments include source
expressions and some constants. An RDS containing a function can include
captured data and executable code. A text reproducer is usually easier
to review.

## Set up a checkout

Use R 4.5 or later with a working installation of Rtinycc. The examples
below assume the repository root is the current directory. For isolated
development, point `R_LIBS_USER` at an existing separate library before
starting R. Install the package and vignette dependencies from R.

```r
install.packages(c("Rtinycc", "digest", "Matrix", "knitr", "rmarkdown"))
```

Use a terminal with R on the path. On Windows, `R.exe` and `Rscript.exe`
work in PowerShell. A full package build also needs Pandoc. For PDF
manuals install a working TeX distribution and qpdf.

```sh
R CMD INSTALL .
Rscript --vanilla tests/comparison.R
Rscript --vanilla tools/dev/check-readme.R
Rscript --vanilla tools/dev/check-session.R
```

The main test suite uses base R. It runs from an installed package, so
reinstall after editing `R/` or `inst/compiler/`.

## Find the relevant code

| Concern | Files |
|:--|:--|
| Public interface and closure construction | `R/api.R`, `R/backend.R` |
| Package namespaces and registered native routines | `R/package.R` |
| Statements, R evaluation, defaults and dispatch | `R/emit.R`, `R/defaults.R` |
| Kernel state, declarations and cleanup | `R/kernel.R`, `inst/compiler/` |
| Arithmetic, loops and vector operations | `R/arithmetic.R`, `R/loop.R`, `R/vector.R`, `R/missing.R` |
| Fast double paths, buffer reuse and fusion | `R/specialize.R`, `R/fusion.R` |
| Storage operations and persistent list edits | `R/objects.R`, `R/lists.R`, `R/list-loop.R` |
| List construction, lookups and map operations | `R/list-values.R`, `R/list-map.R` |
| Comments, identifiers, layout and helper selection | `R/listing.R` |
| Correctness checks and warm selection | `R/accelerate.R` |
| User-facing examples | `man/`, `vignettes/`, `inst/examples/` |

## Add a lowering rule

1. Write a differential test in `tests/cases/`. The test runner defines
   `same()`, `compare()` and `fails()`. Test one input that takes the C path
   and one that needs R. Check counters so a silent fallback cannot pass
   for a new native implementation.
2. Specify what can be checked at translation time. For a speculative
   numerical rule, call `decline()` before emitting unsupported syntax.
   Avoid evaluating user expressions or forcing promises while translating.
3. Guard assumptions about operators, bindings, storage and dimensions.
   An R method, class, mask or name can change the meaning of an operation.
   Preserve input evaluation order. A failed guard must leave the original
   data available for R to replay the region.
4. Use the public R API. Protect allocated objects across every allocating
   call. Use `SET_VECTOR_ELT` for list writes. Never edit a borrowed list or
   infer exclusive ownership solely from a reference count.
5. Give the generated code a short explanation, recognizable names and
   source annotations. New static support functions in `inst/compiler/`
   start with `/* R2C_HELPER */`. Keep a single-line signature and a closing
   brace at column one so the listing generator can select its dependencies.
6. Describe the behavior and limits in the help, a worked example and
   `NEWS.md`. Rebuild the Markdown guides with
   `Rscript --vanilla tools/dev/render-docs.R`. Review each generated diff.

## Run deeper checks

See [validation](docs/validation.md) for what each run covers and
[benchmarks](benchmarks/README.md) for the execution-time protocol.
The optional fixture needs working C and Fortran compilers for the host R.

```sh
R CMD INSTALL --preclean --clean tools/dev/fixture
Rscript --vanilla tools/dev/check-fixture.R
Rscript --vanilla tools/dev/check-gc.R
Rscript --vanilla tools/dev/check-c.R cc
Rscript --vanilla tools/dev/check-large.R
Rscript --vanilla tools/dev/differential.R 400 920621
Rscript --vanilla tools/dev/list-differential.R 100 68814
Rscript --vanilla tools/dev/package-integration.R
Rscript --vanilla benchmarks/allocations.R
```

Make small, reviewable changes and include the input and random seed for
each regression. Keep machine-specific paths, library binaries, tokens
and local build products out of version control.
