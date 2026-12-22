# Use an installed package through its own R interface.
library(r2tinycc)

ops <- compile_package("stats", c("fft", "median", "optimize"))

# The Date method still returns a date.
days <- as.Date("2024-01-01") + 0:2
print(ops$median(days))
stopifnot(identical(ops$median(days), stats::median(days)))

# The Fourier transform still uses the library loaded by stats.
signal <- c(0, 1, 0, -1)
spectrum <- ops$fft(signal)
print(Mod(spectrum))
stopifnot(identical(spectrum, stats::fft(signal)))
print(package_dlls("stats")[c("dll", "registered")])

# The minimizer calls an ordinary R function. Its minimum is at 3.5.
cost <- function(x) (x - 3.5)^2
opt <- ops$optimize(cost, interval = c(0, 6))
print(opt$minimum)
stopifnot(identical(opt, stats::optimize(cost, interval = c(0, 6))))
