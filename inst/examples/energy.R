# Run this file after installing r2tinycc. The independent R implementation
# is the reference for correctness and for measuring execution time.
library(r2tinycc)

energy <- function(samples) {
    total <- 0
    for (i in seq_along(samples)) total <- total + samples[i] * samples[i]
    total
}

program <- transpile(energy)
print(explain(program))
energy_c <- compile_r(program)

for (samples in list(numeric(), c(3, 4), 1:100, c(1, 2, NA_real_))) {
    stopifnot(identical(energy_c(samples), energy(samples)))
}
print(execution_stats(energy_c))

# Set file = "energy.c" in c_source() to keep a listing in your working folder.
cat(substr(c_source(energy_c, kernel = 1), 1, 350), "\n")
x <- seq(-1, 1, length.out = 250000)
choice <- accelerate(energy, list(typical = list(x)), report = TRUE)
print(choice$timings)
best <- choice$fun
stopifnot(identical(best(x), energy(x)))
