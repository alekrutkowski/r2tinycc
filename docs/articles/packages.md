# Installed packages and native libraries

[r2tinycc](../../README.md) · [Tutorial source](../../vignettes/packages.Rmd)

The output below is from a local run. Timings and library names can vary.

Many R functions delegate part of their work to C, C++ or Fortran.
The installed package already knows which library to load, which native
entry point to call and how to check arguments. This tutorial follows
that route from a translated function to an existing native routine.

``` r
library(r2tinycc)
```

## Start with the public R interface

The Fourier transform takes a signal and returns complex coefficients.
The following example uses a periodic signal with four observations per
cycle.

``` r
signal <- rep(c(0, 1, 0, -1), 4L)
ops <- compile_package("stats", c("fft", "median", "kmeans"))
coefficients <- ops$fft(signal)
stopifnot(identical(coefficients, stats::fft(signal)),
          identical(formals(ops$fft), formals(stats::fft)),
          identical(environment(ops$fft), environment(stats::fft)))
round(Mod(coefficients), 4)
#>  [1] 0 0 0 0 8 0 0 0 0 0 0 0 8 0 0 0
```

Running the inverse transform provides another check. R's inverse FFT is
unnormalized, so divide by the number of observations. A tolerance is
appropriate for an inverse numerical transform.

``` r
recovered <- Re(ops$fft(coefficients, inverse = TRUE)) / length(signal)
stopifnot(isTRUE(all.equal(recovered, signal, tolerance = 1e-12)))
explain(ops$fft)
#>      kind               expression             detail
#> 1 foreign .Call(C_fft, z, inverse) R native interface
execution_stats(ops$fft)
#>       calls     kernels   fallbacks evaluations specialized      reused
#>           2           0           0           2           0           0
#>       fused list_writes list_copies
#>           0           0           0
```

The package returns new functions. The namespace still contains the original
bindings. A translated copy of a wrapper resolves imported and private names
using its original lexical environment. Other functions it calls through
that namespace retain their usual implementations.

## Find the library that R actually loaded

``` r
libraries <- package_dlls("stats")
libraries[c("dll", "dynamic_lookup", "registered")]
#>     dll dynamic_lookup registered
#> 1 stats          FALSE        224
basename(libraries$path)
#> [1] "stats.dll"
routines <- package_routines("stats")
table(routines$interface)
#>
#>        .C     .Call .External  .Fortran
#>        11       184        15        14
```

Paths come from R. On Windows the library may be a DLL. Other installations
use a shared object. The code above does not guess an extension or a
directory. A package can have multiple libraries, no libraries or a library
without a registration table.

The interface tells R how to pass control to the routine.

| Interface | What the R wrapper supplies |
|:----------|:----------------------------|
| `.Call` | Individual R objects |
| `.C` | Native pointers to prepared values |
| `.Fortran` | Arguments prepared for a Fortran routine |
| `.External` | Arguments in R's external interface representation |

`.External2` uses the external registration category with an extended
calling convention. Native registration can disable dynamic name lookup
or require symbol objects. The wrapper is responsible for respecting
these rules.

## Look up a registration without guessing a signature

``` r
calls <- routines[routines$interface == ".Call", ]
if (nrow(calls)) {
    registration <- calls[1L, ]
    registration[c("dll", "name", "interface", "arity")]
    symbol <- native_symbol("stats", registration$name,
                            interface = registration$interface,
                            dll = registration$dll)
    stopifnot(inherits(symbol, "NativeSymbolInfo"),
              identical(symbol$name, registration$name))
}
```

The symbol object contains a reference to the library. An arity of two
could mean two vectors, a model object and a flag, or many other contracts.
Rely on a documented interface or on the implementation you maintain.
Passing the wrong objects to a native routine can terminate the R process.

For a concrete example in the source repository, the small package under
`tools/dev/fixture` registers a function named `double_it`. Its implementation
requires exactly one double vector, duplicates it, multiplies the elements
by two, and returns that new vector. The fixture disables dynamic lookup
and forces symbol objects. After installing **that fixture**, the complete
call looks like this.

``` r
twice <- local({
    address <- native_symbol("r2cfixture", "double_it", ".Call")
    compile_r(function(x) .Call(address, as.double(x)))
})
stopifnot(identical(twice(1:4), c(2, 4, 6, 8)))
```

The fixture is a developer test package, separate from the installed
r2tinycc package. Its integration test runs all four interfaces. Never reuse
a cached address after unloading a library or restarting R. Resolve it in
the new session.

## Exercise both C and Fortran paths

The `stats::kmeans` wrapper supports different algorithms. Use explicit
starting centers so each implementation gets the same initialization.
Compare the whole returned object, including its class, fitted centers
and cluster assignments.

``` r
points <- matrix(c(-1, -2, -3, 5, 6, 8, 1, 0, 0, 7, 9, 6), ncol = 2)
start <- points[c(1, 5), ]
for (algorithm in c("Hartigan-Wong", "Lloyd", "MacQueen")) {
    original <- stats::kmeans(points, centers = start, algorithm = algorithm)
    translated <- ops$kmeans(points, centers = start, algorithm = algorithm)
    stopifnot(identical(original, translated))
}
translated$cluster
#> [1] 1 1 1 2 2 2
```

For a randomized initialization, reset the seed before **each** call
and compare the resulting random-number state as well. A request to
benchmark a random function can itself consume random draws. Reserve
`accelerate()` for pure, repeatable workloads.

## Combine package code with a generated loop

A wrapper that already spends most of its time in native code offers
little room for improvement. A separate R loop around the package call
can be a better target.

``` r
spectral_energy <- function(signal) {
    amplitude <- Mod(stats::fft(signal))
    total <- 0
    for (i in seq_along(amplitude)) {
        total <- total + amplitude[i] * amplitude[i]
    }
    total
}
compiled <- compile_r(spectral_energy)
stopifnot(identical(spectral_energy(signal), compiled(signal)))
explain(compiled)
#>      kind                           expression
#> 1 runtime amplitude <- Mod(stats::fft(signal))
#> 2 binding                           total <- 0
#> 3    loop    for (i in seq_along(amplitude)) {
#> 4    read                                total
#>                                detail
#> 1                        R evaluation
#> 2                    local assignment
#> 3 kernel 1 with double specialization
#> 4                            R object
execution_stats(compiled)
#>       calls     kernels   fallbacks evaluations specialized      reused
#>           1           1           0           1           1           0
#>       fused list_writes list_copies
#>           0           0           0
```

The FFT still belongs to the installed package. The accumulation can
execute as C. A call to an installed package does not imply a speedup.

## Exercise

Compile `stats::median`, then call it on a numeric vector and a Date
vector. Predict which output retains a class. Inspect the translation plan.

``` r
dates <- as.Date("2000-01-01") + 0:4
stopifnot(identical(ops$median(dates), stats::median(dates)))
class(ops$median(dates))
#> [1] "Date"
class(ops$median(0:4))
#> [1] "integer"
explain(ops$median)
#>       kind          expression                  detail
#> 1 dispatch UseMethod("median") original R call context
```

Median uses method dispatch. The generated code can return control to the
original R call context for dispatch. This lets class-specific methods
handle their own results.
