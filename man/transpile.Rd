\name{transpile}
\alias{transpile}
\alias{transpile_file}
\alias{print.r2c_program}
\title{Translate R Source into an Inspectable C Program}
\usage{
transpile(x, mode = c("auto", "native", "runtime"), nested = NULL)

transpile_file(file, mode = c("auto", "native", "runtime"),
               encoding = "UTF-8", nested = TRUE)

\method{print}{r2c_program}(x, ...)
}
\arguments{
\item{x}{An R function, a quoted call or symbol, an expression vector,
an atomic constant or \code{NULL}. You can also pass an existing program
or the result of \code{\link{compile_r}}. Character vectors are parsed as
lines of R source. Use \code{expression("text")} for a string constant.
The print method expects a program.}
\item{mode}{Translation policy, matched by \code{\link{match.arg}}.
When given an existing program, omission retains its policy.}
\item{nested}{Translate literal function definitions in statement position.
The default is true for scripts and false for existing functions. A value of
\code{NULL} preserves an existing program's setting.}
\item{file}{Path to a local R script.}
\item{encoding}{Encoding of the text file.}
\item{...}{Reserved for print method compatibility.}
}
\description{
Parse and lower R code to a C translation unit and a table of R objects.
Inspect decisions before compilation. No user expressions in the script
are executed by this step.
}
\details{
\describe{
\item{\code{"auto"}}{Generate checked C routines for supported vector
calculations, list operations, array access, type queries and numerical loops.
Keep other operations as R expressions. If a runtime check fails, evaluate
the original region in R.}
\item{\code{"native"}}{Reject unsupported syntax during translation and
raise an error for an input that fails a guard. This still uses R objects,
argument promises and the public R API. Forcing a promise may run R code.}
\item{\code{"runtime"}}{Use generated C to invoke the R evaluator for each
whole top-level expression, or return to an R dispatch context. This is
useful for comparing behavior. Nested definitions stay in R.}
}
Numeric kernels target plain logical, integer and double data. They implement
scalar expansion and equal-length vector arithmetic. Loops can include
positive integer subscripts, matrix cells, scalar assignments, branches and
nested loops. Supported loops include \code{for}, \code{while} and
\code{repeat}. Type promotion, finite values, bounds and operator lookup
are checked. Overflow, unsupported recycling, class dispatch, many attributes,
missing values and a precision mismatch can require R evaluation.
The emitted C is specialized for the syntax. Different input types may take
different paths through the same program.

For element-wise calculations over a single input and scalar constants,
the compiler can preserve names, dimensions and dimension names. Multiple
labelled inputs, additional attributes or special naming rules can require
R evaluation.

Generated tests for \code{is.na}, \code{is.nan}, \code{is.finite} and
\code{is.infinite} can handle unclassed atomic vectors, including complex
values. A surrounding \code{sum}, \code{any} or \code{all} can compute a
count or a logical result without allocating a vector of flags. A numerical
loop can use these tests on an indexed element before doing arithmetic.

For straight-line assignments with private intermediate values, the
compiler can combine calculations into a single traversal. This includes
independent expressions using the same inputs that later contribute to
one result. When
a loop fills an immediately preceding, freshly allocated double, integer
or logical vector,
it can reuse that storage after checking for sharing. A generated operation
never treats a caller's input as scratch space solely on the basis of its
reference count. Compact sequences can be read through R's element accessors
without requiring a contiguous copy.

The compiler can build named and nested lists from simple expressions
and read exact names and positive indices along a path. It can also map
an exact field path or the \code{length} function over an ordinary list
using \code{lapply} or \code{vapply} with a scalar template. For replacements
in ordinary lists, it can shallow-copy the
containers on the edited path and share their other children. Adjacent
edits can use a common private parent even after visiting a sibling.
A simple replacement loop can apply
many writes to one private path. For example, the loop in
\code{function(x, at) \{for (i in at) x$flags[[i]] <- TRUE; x\}} uses this
strategy for valid positions in an existing list. Extensions, deletions,
partial names, class methods and other unsupported cases use R in automatic
mode. As usual, shared environments and other reference objects retain
their reference semantics.

All R values can cross the call boundary as R objects. Additional kernels
handle selected list, expression, raw, character and complex operations.
A classed object can retain its original methods even when a kernel
cannot process it. Use \code{\link{explain}} to inspect each decision.

Defaults that observe private loop state or change a binding can need the
original R evaluation order. When such a default is detected and used,
automatic mode can evaluate the full body in R. Supplying the argument
explicitly lets the usual checks proceed. These checks do not attempt
to predict arbitrary side effects of R code.

Literal function definitions encountered as standalone statements or
simple assignments can be translated into separate child programs. No
rewriting is performed inside arbitrary call arguments, which may be
quoted or evaluated lazily. Built-in primitive functions are wrapped
with \code{...}. Supply a quoted call for a special form such as
\code{quote(if (ok) x else y)}.

The file reader accepts a leading UTF-8 byte order mark. Execution models
a sequence of expressions in one environment. It does not change the
working directory or reproduce source-file printing or echo options.
}
\value{
A list of class \code{r2c_program}. Components useful for inspection include
\code{source}, \code{mode}, \code{nested}, \code{plan}, and \code{children}
(a list of nested programs in translation order). Other components include
the input, lexical context and object pool required at execution time.
Treat these objects as read-only. The print method returns its argument
invisibly.
}
\seealso{\code{\link{compile_r}}, \code{\link{c_source}}, \code{\link{run_r}}}
\examples{
p <- transpile(function(x) 2 * x + 1)
print(p)
g <- compile_r(p)
g(1:4)

s <- transpile(c("scale_by <- function(x, k = 2) x * k",
                 "scale_by(1:4)"))
explain(s$children[[1L]])
run_r(s, new.env(parent = baseenv()))

path <- tempfile(fileext = ".R")
writeLines(c("answer <- 6 * 7", "answer"), path)
p <- transpile_file(path)
unlink(path)
run_r(p, new.env(parent = baseenv()))
}
\keyword{programming}
