# Use an installed package's native library through its own R interface.
library(r2tinycc)
ops <- compile_package("stats", c("fft", "median", "optimize"))
signal <- rep(c(0, 1, 0, -1), 4)
spectrum <- ops$fft(signal)
stopifnot(identical(spectrum, stats::fft(signal)))
print(package_dlls("stats")[c("dll", "registered")])
print(table(package_routines("stats")$interface))

# The callback is an ordinary R closure. The minimizer calls it from C.
cost <- function(x) (x - 3.5)^2
opt <- ops$optimize(cost, interval = c(0, 6))
stopifnot(identical(opt, stats::optimize(cost, interval = c(0, 6))))
print(opt)

# Apply a separate generated loop to the complex amplitudes.
energy <- function(spectrum) {
    a <- Mod(spectrum)
    total <- 0
    for (i in seq_along(a)) total <- total + a[i]^2
    total
}
translated <- compile_r(energy)
stopifnot(identical(translated(spectrum), energy(spectrum)))
print(explain(translated))
print(execution_stats(translated))
