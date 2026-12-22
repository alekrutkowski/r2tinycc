## Submission

This is the first submission of r2tinycc to CRAN. The package version is 0.1.1.

The package generates C source and compiles it in the current R process
through the public Rtinycc interface when requested. It has no installation
compiler step of its own. The examples, tests and vignettes require no
network access. Installed packages retain ownership of their native
routines, which are called through R's native interfaces.

## Local R CMD check --as-cran results

* Windows 11, x86-64, R 4.6.2
* Ubuntu 26.04.1 in WSL, x86-64, R 4.6.2
* Ubuntu 26.04.1 in WSL, x86-64, R 4.5.0
* Ubuntu 26.04.1 in WSL, x86-64, R-devel r91124

All checks completed without errors or warnings. The incoming check
identified a new submission. The R 4.5.0 check also reported that it was
unable to verify current time.

All four checks used unmodified Rtinycc 0.1.16 binaries from CRAN on
Windows and Posit Package Manager on Linux.

## Reverse dependencies

There are no prior releases of this package.
