\name{c_source}
\alias{c_source}
\alias{explain}
\alias{execution_stats}
\title{Inspect Generated C, Translation Decisions and Execution Counts}
\usage{
c_source(x, file = NULL, kernel = NULL)

explain(x)

execution_stats(x, reset = FALSE)
}
\arguments{
\item{x}{A program, a compiled function or any input to
\code{\link{transpile}}. The counters in \code{execution_stats} require
a function or script runner created by \code{\link{compile_r}}.}
\item{file}{Optional path for the C text. An existing file is overwritten.}
\item{kernel}{Optional positive kernel number from the detail column of
\code{explain}. The default returns the entire translation unit.}
\item{reset}{Read the counters and then reset them to zero.}
}
\description{
View the actual source passed to TinyCC, find which expressions have
specialized implementations and see how often those implementations ran.
}
\details{
The C source is annotated with R expressions. Long expressions are
abbreviated in comments. Source names are sanitized for C identifiers.
Original R symbols, calls and values are stored in the object pool,
whose indices are listed in a comment. The entry point \code{r2c_run}
requires that pool, the R call environment and a command integer. The
function created by \code{compile_r} supplies them. A kernel extract is
a verbatim portion of the source and depends on its surrounding definitions.
Use \code{c_source(p$children[[i]])} to inspect a child program separately.

A translation plan describes possible execution paths. A single function
call can enter several kernels, use the evaluator for some expressions
and miss a guard on others. Counts are per linked program. Closures
created from the same nested template share counts. Re-linking a serialized
program starts a fresh set of counters.
}
\value{
\code{c_source} returns one character string, invisibly when writing to a file.
\code{explain} returns a data frame with \code{kind}, \code{expression}
(a preview) and \code{detail}. Kinds include \code{vector}, \code{loop},
\code{reduction}, \code{allocation}, \code{shape}, \code{query}, \code{access},
\code{component}, \code{predicate}, \code{fusion}, \code{list_create},
\code{list_read}, \code{list_map},
\code{list_update}, \code{list_loop}, \code{constant}, \code{default},
\code{binding}, \code{read}, \code{branch},
\code{closure}, \code{foreign}, \code{dispatch} and \code{runtime}.

\code{execution_stats} returns a named double vector with the following entries.
\describe{
\item{\code{calls}}{Entries into the program, including calls that later fail.}
\item{\code{kernels}}{Completed kernel executions.}
\item{\code{fallbacks}}{Guard failures, including failed binding checks.}
\item{\code{evaluations}}{Explicit evaluations in R or transfers to an R
dispatch context. This excludes implicit promise forcing and work inside
called functions.}
\item{\code{specialized}}{Completed fast paths for plain doubles. These
are also counted in \code{kernels}.}
\item{\code{reused}}{Loops that filled a fresh, unshared double, integer
or logical output buffer in place. The general typed writer and the
specialized double path can both reuse storage.}
\item{\code{fused}}{Completed kernels that combined consecutive assignments
and their terminal expression without materializing the intermediate vectors.}
\item{\code{list_writes}}{Existing list entries replaced by successful
generated kernels. Multiple edits can run in one kernel.}
\item{\code{list_copies}}{Shallow copies of list containers made by
successful update kernels. Untouched children are shared between versions.
This excludes abandoned work on a guard failure and copies made inside R.}
}
}
\seealso{\code{\link{transpile}}, \code{\link{compile_r}}}
\examples{
p <- transpile(function(x) {
    difference <- x - 10
    difference * difference
})
explain(p)
cat(substr(c_source(p, kernel = 1), 1, 200), "\n")
path <- tempfile(fileext = ".c")
c_source(p, file = path)
stopifnot(file.exists(path))
unlink(path)

g <- compile_r(p)
g(c(north = 8, east = 10, south = 11))
execution_stats(g, reset = TRUE)[c("kernels", "fused")]
execution_stats(g)[c("kernels", "fused")]
}
\keyword{programming}
