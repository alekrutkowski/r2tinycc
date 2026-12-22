\name{r2tinycc-package}
\alias{r2tinycc-package}
\alias{r2tinycc}
\docType{package}
\title{Translate R Programs to C and Execute Them in R}
\description{
Translate R expressions, functions and scripts into readable C. Compile
in memory with \pkg{Rtinycc} and call the result in the current R session.
The original function stays available for comparison.
}
\details{
Start with \code{\link{compile_r}} to get a callable function. For example,
the compiler can combine several vector calculations into one pass, count
missing values without creating a logical vector, extract fields across
lists of records and carry an estimate through a numerical loop.
It can also share unchanged parts of a list between versions.

Saving memory and saving time are separate goals. For a repeatable
calculation, \code{\link{accelerate}} checks results and compares warm
execution times on representative arguments. R can be faster on short
inputs and operations already implemented in native code.

A kernel is a generated C routine for one part of a calculation.
The default mode combines kernels with R evaluation. Use
\code{\link{transpile}} to translate without running the program,
\code{\link{explain}} to see the plan and \code{\link{execution_stats}}
to check what ran. Read or save the C with \code{\link{c_source}}.
For reusable scripts see \code{\link{run_r}} and \code{\link{transpile_file}}.
For installed functions see \code{\link{compile_package}}.

The program runs inside R, using R's object model, garbage collector and
package loader. It requires a working in-memory compiler backend on the
current platform. Only translate and execute trusted inputs. In particular,
a saved program can contain C source, executable R expressions, and references
to environments. Compilation and execution do not provide isolation.
}
\examples{
library(r2tinycc)
readings <- c(8, NA_real_, Inf, 8, NaN)
count_bad <- function(x) sum(!is.finite(x))
count_c <- compile_r(count_bad)
count_c(readings)
stopifnot(identical(count_c(readings), count_bad(readings)))
explain(count_c)
execution_stats(count_c)[c("kernels", "fallbacks")]
}
\keyword{package}
\keyword{programming}
