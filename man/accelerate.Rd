\name{accelerate}
\alias{accelerate}
\title{Select a Function by Correctness and Warm Execution Time}
\usage{
accelerate(f, cases, min_speedup = 1.10, rounds = 5L,
           batch_time = 0.02, report = FALSE)
}
\arguments{
\item{f}{An original R function that produces repeatable results and is safe
to evaluate many times.}
\item{cases}{A nonempty list of argument lists. Each inner list supplies
arguments for one representative call. List names provide labels. Use
\code{list(list())} for a function with no arguments.}
\item{min_speedup}{Minimum ratio of R to compiled time. Must be at least one.
The default requires a margin of more than ten percent in the ratio.}
\item{rounds}{Number of paired timing rounds per case, at least three.}
\item{batch_time}{Target seconds of execution per timed batch. Actual
duration varies.}
\item{report}{If true, return the selection, measurements and explanation
in a list.}
}
\description{
Compare the original R function with its compiled version and return the
winner directly. The selection step is performed once. Later calls have no
benchmarking or selection wrapper.
}
\details{
This function explicitly calls both implementations repeatedly. Use it
only with deterministic functions and representative, immutable inputs.
Avoid random draws, I/O, mutable state, reference updates, and functions
that depend on caller expressions or the evaluation stack. No attempt is
made to undo user effects.

First compile with \code{\link{compile_r}}. For each case compare results
and visibility repeatedly using \code{identical} with \code{num.eq = FALSE}.
An error, message, warning or mismatch during checking or benchmarking
keeps the original function. All cases must pass before timing starts.
The finite samples provide evidence about those inputs only.

Measure elapsed wall time of batches of direct calls in byte-compiled
loops. The harness binds arguments to variables and alternates timing order.
Compilation, preliminary calls, equality checks and batch-size calibration
are outside the timed interval. Garbage collection and normal call overhead
during a timed batch are included. Each batch time is divided by its call
count. For every case, the slowest measured compiled time per call must
beat the fastest measured R time per call by the requested ratio. A zero
or invalid time is inconclusive and keeps R.

The policy is conservative, but cannot ensure future performance. New
inputs may use different kernels. System load, the R version and hardware
can change the outcome. Repeat the selection when the workload changes.
}
\value{
By default, the original function or a compiled function. With
\code{report = TRUE}, a list containing \code{fun} (the chosen function),
\code{choice} (\code{"R"} or \code{"C"}), \code{reason}, \code{timings}
and \code{trials}. The timings data frame gives the case name, median
seconds per call for each implementation, their ratio \code{speedup},
the ratio \code{worst_speedup} used for selection, and \code{eligible}.
The trials list gives seconds per call and batch sizes for each round.
If checks fail, no timings are returned.
}
\examples{
counts <- function(stations) vapply(stations, length, integer(1))
small <- list(north = c(8, 9), south = 4, west = numeric())
daily <- rep(small, 1000)
cases <- list(short = list(small), typical = list(daily))
decision <- accelerate(counts, cases,
                       rounds = 3, batch_time = 0.005, report = TRUE)
decision$choice
decision$timings
best <- decision$fun
best(small)
stopifnot(identical(best(daily), counts(daily)))
}
\seealso{\code{\link{compile_r}}, \code{\link{execution_stats}}}
\keyword{programming}
