# Using installed packages and their libraries

[r2tinycc](../../README.md) · [Tutorial source](../../vignettes/packages.Rmd)

Library names and registered routines can vary by installation.

Use `compile_package()` to get callable copies of installed R functions.
Try two kinds of package code. A median needs the right R method for a
date. A Fourier transform needs a library that R has already loaded.

## Keep the method for dates

``` r
library(r2tinycc)

ops <- compile_package("stats", c("median", "fft"))
days <- as.Date("2024-01-01") + 0:2
ops$median(days)
#> [1] "2024-01-02"
ops$median(1:3)
#> [1] 2
explain(ops$median)
#>       kind          expression                  detail
#> 1 dispatch UseMethod("median") original R call context
```

The middle day is January 2. The middle number is 2. The `dispatch` row
means R chooses the method for the input class. The date keeps its class.

## Reuse a package's own library

A Fourier transform turns a signal into complex coefficients. Try a
four-point signal and compare with the installed function.

``` r
signal <- c(0, 1, 0, -1)
coefficients <- ops$fft(signal)
coefficients
#> [1] 0+0i 0-2i 0+0i 0+2i
identical(coefficients, stats::fft(signal))
#> [1] TRUE
explain(ops$fft)
#>      kind               expression             detail
#> 1 foreign .Call(C_fft, z, inverse) R native interface
```

The `foreign` row shows a call through R's native interface. The wrapper
keeps its arguments and its original environment, so R can find private
names and registered symbols. The package namespace still contains the
original functions. Other calls through that namespace continue to use them.

You can also check the answer by reversing the transform. R's inverse
transform needs division by the number of observations. Use a tolerance
for possible rounding.

``` r
recovered <- Re(ops$fft(coefficients, inverse = TRUE)) / length(signal)
all.equal(recovered, signal, tolerance = 1e-12)
#> [1] TRUE
```

## Combine a library call and a calculation

How large is the strongest component of the signal? Let
`stats::fft()` compute the transform and take the maximum of the magnitudes.

``` r
peak <- function(signal) {
    amplitude <- Mod(stats::fft(signal))
    max(amplitude)
}
peak_c <- compile_r(peak)
peak_c(signal)
#> [1] 2
explain(peak_c)[c("kind", "expression")]
#>        kind                           expression
#> 1   runtime amplitude <- Mod(stats::fft(signal))
#> 2 reduction                       max(amplitude)
execution_stats(peak_c)[c("evaluations", "kernels")]
#> evaluations     kernels
#>           1           1
```

Here `runtime` means R evaluates the first line. The `reduction` takes
many values down to one in C. The FFT itself still runs in the existing
library. If it takes most of the time, compiling the surrounding function
may have little effect on speed.

## Check a more involved result

The `stats::kmeans` wrapper offers several algorithms using C and
Fortran. Pick starting centers explicitly so both calls start from the
same points. Check the entire result, including class and fitted centers.

``` r
cluster <- compile_package("stats", "kmeans")$kmeans
points <- rbind(c(-1, 1), c(-2, 0), c(-3, 0),
                c(5, 7), c(6, 9), c(8, 6))
start <- points[c(1, 5), ]
for (method in c("Hartigan-Wong", "Lloyd", "MacQueen")) {
    original <- stats::kmeans(points, centers = start, algorithm = method)
    result <- cluster(points, centers = start, algorithm = method)
    stopifnot(identical(result, original))
}
result$cluster
#> [1] 1 1 1 2 2 2
```

The first three points belong together, as do the last three. For a
random start, reset the seed before **each** call and compare the final
random-number state too. Keep random draws out of `accelerate()`.

## For package authors

### Find a registered routine

``` r
libraries <- package_dlls("stats")
libraries[c("dll", "dynamic_lookup", "registered")]
#>     dll dynamic_lookup registered
#> 1 stats          FALSE        224
basename(libraries$path)
#> [1] "stats.so"
routines <- package_routines("stats")
table(routines$interface)
#>
#>        .C     .Call .External  .Fortran
#>        11       184        15        14
```

R supplies the paths. The library may be a Windows DLL or another
platform's shared object. A package can have several libraries, none
at all or a library without a registration table.

| Interface | What the R wrapper passes |
|:--|:--|
| `.Call` | Individual R objects |
| `.C` | Native pointers to prepared values |
| `.Fortran` | Arguments prepared for a Fortran routine |
| `.External` | Arguments in R's external interface representation |

`.External2` uses the external registration category with an extended
calling convention. A package can disable dynamic name lookup or require
symbol objects. Its public wrapper handles those rules for you.

``` r
calls <- routines[routines$interface == ".Call", ]
if (nrow(calls)) {
    entry <- calls[1, ]
    symbol <- native_symbol("stats", entry$name, ".Call", dll = entry$dll)
    print(entry[c("dll", "name", "interface", "arity")])
    stopifnot(inherits(symbol, "NativeSymbolInfo"),
              identical(symbol$name, entry$name))
}
#>      dll   name interface arity
#> 12 stats cutree     .Call     2
```

`arity` gives the number of arguments when known. It tells you nothing
about their types, lengths or ownership. **Use the public R wrapper**
unless you know the exact native contract. Calling a symbol with the
wrong arguments can terminate R.

### A known interface in the test package

The repository's `tools/dev/fixture` package registers `double_it`.
It accepts one double vector, duplicates it, doubles each element and
returns the copy. The fixture requires a symbol object. After installing
that separate test package, you can run this example.

``` r
twice <- local({
    address <- native_symbol("r2cfixture", "double_it", ".Call")
    compile_r(function(x) .Call(address, as.double(x)))
})
twice(1:4)
```

Expect `c(2, 4, 6, 8)`. The fixture tests all four interfaces. Never reuse
a cached address after unloading a library or restarting R. Resolve the
symbol again in the new session.
