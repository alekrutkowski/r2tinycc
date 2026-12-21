# How r2tinycc was tested

**Version 0.1.0** · Local checks on x86-64 Windows and Linux.

The tests answer three different questions. Does the C compile? Does
calling it preserve the behavior of R? Does it run faster on the chosen
inputs? Each question has a separate test. The [benchmarks](../benchmarks/README.md)
report warm execution time and memory measurements.

## Package checks

The following installations built the package, ran the examples and
tests, rebuilt the six executable tutorials and checked the help and PDF
manual with `R CMD check --as-cran`.

| Host | R | Errors | Warnings | Notes |
|:--|:--|--:|--:|:--|
| Windows 11 | 4.6.2 UCRT | 0 | 0 | New submission |
| Ubuntu 26.04.1 in WSL | 4.6.2 | 0 | 0 | New submission |
| Ubuntu 26.04.1 in WSL | 4.5.0 | 0 | 0 | New submission and unable to verify current time |
| Ubuntu 26.04.1 in WSL | R-devel r91124 | 0 | 0 | New submission |

The two operating systems used the same physical machine. The development
snapshot was dated 2026-12-20. The repository includes a
[Windows, Linux and macOS workflow](../.github/workflows/check.yaml).
A macOS run and other processor architectures have not been verified here.
Availability of Rtinycc, permission to run generated code and the host R
installation all matter.

### Compiler environment

All four installations used unmodified Rtinycc 0.1.16 binaries. Windows
used the CRAN binary. Linux used Posit Package Manager binaries built
for R 4.5.0 and R 4.6.0. R-devel used the R 4.6 binary.

A separate experiment building Rtinycc from source on this host found
that a secondary musl loader could trigger musl configuration on glibc.
Removing two file-presence checks in a temporary dependency build allowed
testing to continue. The final checks used the original binaries. No
modified dependency is distributed with r2tinycc.

## Behavioral comparisons

[The comparison runner](../tests/comparison.R) calls the original and the
compiled function with the same argument list. It records result visibility,
storage type, values, names and attributes. It also compares the order,
classes and messages of errors, warnings and messages. Seeded cases compare
the random-number state after the call. When R's interpreter and byte-code
VM use different internal subclasses for a missing argument, the test
compares their shared missing-argument class and the message.

Exact comparisons distinguish signed zero. Explicitly marked floating-point
tests permit a stated numerical tolerance and still compare missingness,
NaNs, infinities, attributes and the signs of matching zero values. Some
versions of R use different zero signs in scalar math opcodes and vector
math. The suite includes repeated calls before and after byte-compilation.
The tests also inspect execution counters and use strict native mode to
check that successful examples actually exercise their C implementations.

The fixed suite completed **9,905 comparisons in 20 groups** on each of
the four R installations. It covers
arithmetic, loops, R evaluation, package interfaces, the API, generated
source, precision, performance selection, R types, storage reuse, fusion,
compact sequences, list edits, list loops, default arguments, list
construction, field mapping, missing-value tests, typed writes and
array labels. Counts include the optional Matrix and digest tests. Run
it from a checkout after installation. A second run with the environment
variable `R_ENABLE_JIT=0` passed the same comparisons on Windows and
Linux with R 4.6.2.

```sh
Rscript --vanilla tests/comparison.R
```

### Generated programs

Two deterministic generators extend the fixed regression suite. The first
creates arithmetic expressions, loops, vector pipelines and output fills.
It uses 18 input pairs per program, including empty, non-finite, named,
recycled and random values. Its tolerance for finite numerical roundoff
is 1e-12. The second generates nested list updates and changes the shape
of the input between runs. It checks the original graph after editing
the result and includes cases that must fall back to R. For complete trees
it also checks that the number of copies equals the number of distinct
parents on all edited paths, including returns to a branch.

```sh
Rscript --vanilla tools/dev/differential.R 10000 920621
Rscript --vanilla tools/dev/differential.R 10000 190933
Rscript --vanilla tools/dev/list-differential.R 1000 68814
Rscript --vanilla tools/dev/list-differential.R 1000 68967
```

| Generator | Host | Seed | Programs | Comparisons | Mismatches |
|:--|:--|--:|--:|--:|--:|
| Arithmetic and loops | Windows | 920621 | 10,000 | 180,000 | 0 |
| Arithmetic and loops | Linux | 190933 | 10,000 | 180,000 | 0 |
| List versions | Windows | 68814 | 1,000 | 10,000 | 0 |
| List versions | Linux | 68967 | 1,000 | 10,000 | 0 |

These are the complete reruns after correcting signed integer zero
and scalar math behavior. The original failing expressions are kept in
[the precision suite](../tests/cases/07-precision.R). Together the runs
covered 22,000 generated programs and 380,000 comparisons. A numerical
generator failure prints its seed, program number, input and
diagnostics on failure. Counts for generated cases exclude the fixed
suite that runs at the beginning of each script.

## Package and shared-library tests

- The Windows export scan translated and linked **5,925 functions** from
  30 installed packages. It skips active bindings, non-functions and
  special forms. It never calls each export with guessed arguments.
- The separate integration script compiled 45 selected exports and
  made 51 additional comparisons on each release host. It checks packages
  present in that library. Examples include Matrix, data.table, dplyr,
  MASS, jsonlite, stats, stringr, vctrs and zoo. A few exports are
  compiled only. The script prints which ones were available.
- The private [fixture package](../tools/dev/fixture) builds a real DLL
  on Windows and a shared object on Linux. It disables dynamic symbol
  lookup, requires registered symbols and exercises `.Call`, `.C`,
  `.Fortran` and `.External`. Other tests use installed routines through
  their own R wrappers, including FFT, clustering and optimization with
  an R callback.

```sh
Rscript --vanilla tools/dev/package-integration.R
R CMD INSTALL --preclean --clean tools/dev/fixture
Rscript --vanilla tools/dev/check-fixture.R
```

To repeat the export scan with linking, run the following in a fresh R
session. The available packages and export counts can differ by version.

```r
Sys.setenv(R2TINYCC_LINK = "yes")
source("tools/dev/scan-packages.R")
```

## Memory, portability and generated C

- [Garbage-collection stress](../tools/dev/check-gc.R) exercises protected
  objects under `gctorture2(5)` and `gctorture(TRUE)` in a disposable process.
- The [large-vector test](../tools/dev/check-large.R) checks the length,
  last element and sum of a compact sequence of 2,147,483,657 entries
  with the R vector heap capped at 512 MiB on 64-bit builds.
- The [session test](../tools/dev/check-session.R) saves compiled functions
  and reloads them in a different process. The cross-system tests wrote
  on Windows and read on Linux and then reversed direction. They include
  nested functions, a script, list edits, defaults, arithmetic and `stats::fft`.
- The [direct Rtinycc example](../inst/examples/direct-tinycc.R) passes
  generated source to the backend itself and invokes the resulting symbol
  twice. A [separate check](../tools/dev/check-c.R) compiles 38 representative
  translation units with Rtinycc, then checks them against R's headers
  with an independent C compiler and warnings treated as errors.
- The [installation test](../tools/dev/check-installed.R) checks the
  public interface, six installed tutorials, five example scripts and
  reading a UTF-8 script from a path with spaces. It ran from unrelated
  directories on both release hosts, including a Windows binary install.

These results describe tested programs. They cannot establish equivalence
for all R code, all operating systems or future inputs. Inspect functions
that depend on stack layout, unusual promise side effects or external
resources in their actual application. Run only trusted source.
