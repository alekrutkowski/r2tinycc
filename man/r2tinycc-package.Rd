\name{r2tinycc-package}
\alias{r2tinycc-package}
\alias{r2tinycc}
\docType{package}
\title{Translate R Programs to C and Execute Them in R}
\description{
Translate R expressions, functions and scripts into annotated C. Compile in
memory with \pkg{Rtinycc} and call the resulting code in the current R session.
Keep dynamic operations in their R evaluation environment.
}
\details{
Start with \code{\link{transpile}} to inspect a program without running it,
or \code{\link{compile_r}} for a callable function. For a repeatable, pure
function and representative arguments, \code{\link{accelerate}} first checks
results and then compares warm execution times. To work with code from
installed packages, see \code{\link{compile_package}}.

A kernel is a C function implementing one guarded operation or loop.
The default mode combines kernels with the R evaluator. Read
\code{\link{explain}} for the static plan and \code{\link{execution_stats}}
for what actually ran. Use \code{\link{c_source}} to read or save the emitted
C text.

The program runs inside R, using R's object model, garbage collector and
package loader. It requires a working in-memory compiler backend on the
current platform. Only translate and execute trusted inputs. In particular,
a saved program can contain C source, executable R expressions, and references
to environments. Compilation and execution do not provide isolation.
}
\examples{
library(r2tinycc)
energy <- function(x) {
    total <- 0
    for (i in seq_along(x)) total <- total + x[i] * x[i]
    total
}
compiled <- compile_r(energy)
stopifnot(identical(energy(c(2, 3)), compiled(c(2, 3))))
execution_stats(compiled)
}
\keyword{package}
\keyword{programming}
