\name{compile_r}
\alias{compile_r}
\alias{run_r}
\title{Compile and Run R Programs through TinyCC}
\usage{
compile_r(x, mode = c("auto", "native", "runtime"), nested = NULL)

run_r(x, envir = parent.frame(), mode = c("auto", "native", "runtime"),
      nested = NULL)
}
\arguments{
\item{x}{Input accepted by \code{\link{transpile}}. For \code{run_r}, supply
a script, expression, script program or previously compiled script runner.}
\item{mode}{Translation policy described in \code{\link{transpile}}.
The default retains the policy of an existing program.}
\item{nested}{Whether to translate literal nested function definitions.
See \code{\link{transpile}}.}
\item{envir}{Environment for reading and writing script bindings. Defaults
to the calling frame. A separate environment can help manage user variables.
It is not a security sandbox.}
}
\description{
Compile annotated C into memory and return a callable function, or execute
a script directly and return its last value.
}
\details{
An ordinary closure keeps its formals, defaults and lexical parent. The
wrapper passes its call frame and the program's object pool to a TinyCC
entry point. A pair of result and visibility flag represents an ordinary
return. Some method-dispatch operations and explicit stack queries resume
in the R closure itself so a nested callback sees the expected caller.
For script runners the entry point receives \code{envir} instead.

Reuse the returned function to amortize translation, compilation and linking.
The function keeps its compiler state alive. After ordinary serialization
and restoration, an invalid TinyCC symbol is linked again on first use.
Keep the same package versions and dependencies available. This cannot make
arbitrary external pointers, open connections or other process-local
resources portable. A program with bindings in the global environment
still needs those bindings when restored.

A guarded loop stages writes locally, using private copies for modified
arrays. On a guard failure in automatic mode it can discard those writes
and ask R to evaluate that loop. Earlier completed statements are retained.
This is not a general transaction. Avoid arguments that inspect or mutate
in-progress loop state while being forced. Explicit stack inspection,
debugging, tracing, effects in active bindings or promises, and comparisons
of function bodies or condition calls can observe the wrapper. R interpreter,
byte-code and platform math libraries can also differ in rounding or error
details. Test the inputs and side effects that matter for your application.

Execution speed depends on the workload. Short functions, already-vectorized
expressions, foreign calls and frequent guard failures can take longer
than running the original R function. Use \code{\link{accelerate}} for
selection on representative, deterministic cases.
}
\value{
\code{compile_r} returns a function. For a script the returned runner takes
one argument, \code{envir}, which defaults to \code{parent.frame()}.
A built-in primitive produces
a function of \code{...}. \code{run_r} returns the value of the last expression
with its visibility, or \code{NULL} for an empty script. Assignments occur
in the chosen environment.
}
\seealso{\code{\link{transpile}}, \code{\link{execution_stats}},
\code{\link{compile_package}}}
\examples{
square <- compile_r(function(x) x * x)
square(c(1, 2, 3))
square(c(first = 2, second = 3))
execution_stats(square)

e <- new.env(parent = baseenv())
e$x <- 2
step <- compile_r("x <- x + 3; x")
step(e)
step(e)
run_r(quote(x^2), e)

# A function can combine generated arithmetic with normal package calls.
f <- function(x) {
    y <- x * x
    stats::median(y)
}
g <- compile_r(f)
stopifnot(identical(f(1:10), g(1:10)))
}
\keyword{programming}
