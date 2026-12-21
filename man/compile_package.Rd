\name{compile_package}
\alias{compile_package}
\alias{package_dlls}
\alias{package_routines}
\alias{native_symbol}
\title{Compile Installed Package Functions and Inspect Native Routines}
\usage{
compile_package(package, functions, internal = FALSE,
                mode = c("auto", "native", "runtime"))

package_dlls(package)

package_routines(package)

native_symbol(package, name, interface = ".Call", dll = NULL)
}
\arguments{
\item{package}{Single name of an installed R package.}
\item{functions}{Nonempty character vector of distinct function names.}
\item{internal}{Look up bindings directly in the package namespace.
The default requests public exports. Internal names can change without notice.}
\item{mode}{Translation policy passed to \code{\link{compile_r}}.}
\item{name}{Name of a registered native routine in \code{package_routines}.}
\item{interface}{One of \code{".Call"}, \code{".C"}, \code{".Fortran"}
or \code{".External"}.}
\item{dll}{Optional library name from the \code{dll} column to resolve
an ambiguous registration.}
}
\description{
Load an installed namespace and translate selected functions in their
original lexical context. Inspect its loaded shared libraries and the
routines registered with R.
}
\details{
These functions use R's namespace loader. Loading can run a package's
normal initialization hooks. Compiled copies do not replace bindings,
attach the package or load a second copy of its libraries. Nested calls
to other namespace functions continue to resolve to those functions.

An R wrapper calling \code{.Call}, \code{.C}, \code{.Fortran},
\code{.External} or \code{.External2} uses R's normal native interface.
This preserves handling of registered symbols, forced-symbol packages,
callbacks and package-specific validation. The package owns library
lifetime. No assumption is made about file extensions or system paths.

Library discovery reports the libraries declared by the namespace, with
special handling for base R. It cannot enumerate arbitrary libraries loaded
privately through other mechanisms. A library may register no routines.
A wrapper can still work using the package's own lookup mechanism.
\code{native_symbol} deliberately resolves registrations only.

Prefer the public R wrapper. A native registration does not specify enough
information to infer argument types, required lengths or ownership rules.
Only invoke a symbol when its package documents the exact native interface
or you maintain that code. An invalid native call may crash R or corrupt
data. Resolve symbols again in a new R process. Never use a symbol after
its library has been unloaded.
}
\value{
\code{compile_package} returns a named list of callable copies.
\code{package_dlls} returns a data frame with columns \code{dll}, \code{path},
\code{dynamic_lookup} and \code{registered} (a count).
\code{package_routines} returns a data frame with \code{dll}, \code{interface},
\code{name}, \code{arity} (or \code{NA} when unspecified) and \code{path}.
Either data frame may have zero rows.
\code{native_symbol} returns the corresponding \code{NativeSymbolInfo}
object, or signals an error for an absent or ambiguous match.
}
\seealso{\code{\link{compile_r}}, \code{\link[base]{getDLLRegisteredRoutines}},
\code{\link[base]{loadNamespace}}}
\examples{
ops <- compile_package("stats", c("fft", "median"))
signal <- c(0, 1, 0, -1)
stopifnot(identical(ops$fft(signal), stats::fft(signal)))
ops$median(signal)
package_dlls("stats")[c("dll", "registered")]

routines <- package_routines("stats")
if (nrow(routines)) {
    r <- routines[1L, ]
    info <- native_symbol("stats", r$name, r$interface, r$dll)
    stopifnot(inherits(info, "NativeSymbolInfo"))
}
}
\keyword{programming}
\keyword{interface}
