# Check a running total, then measure it on a longer input.
library(r2tinycc)

energy <- function(samples) {
    total <- 0
    for (i in seq_along(samples)) total <- total + samples[i] * samples[i]
    total
}

energy_c <- compile_r(energy)
print(energy_c(c(3, 4)))  # 9 + 16 = 25
for (x in list(numeric(), c(3, 4), 1:100, c(1, 2, NA_real_))) {
    stopifnot(identical(energy_c(x), energy(x)))
}
print(execution_stats(energy_c)[c("kernels", "fallbacks")])

# Time repeatable calls only. The chosen function can be reused directly.
samples <- seq(-1, 1, length.out = 250000)
choice <- accelerate(energy, list(typical = list(samples)), report = TRUE)
print(choice$timings)
best <- choice$fun
stopifnot(identical(best(samples), energy(samples)))

# To inspect the loop, try explain(energy_c) and c_source(energy_c, kernel = 1).
