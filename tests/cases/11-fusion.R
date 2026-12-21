# Adjacent private vectors become element-wise scalar stages. Test repeated
# reads, redefinitions, final reductions and both checked/unchecked paths.
set.seed(4721)
edge <- c(-1 / Inf, 0, NA_real_, NaN, -Inf, Inf, 1, -3.2,
          .Machine$double.xmin, .Machine$double.xmax, -.Machine$double.xmax)
inputs <- lapply(c(
    lapply(0:17, function(n) rep_len(edge, n)),
    lapply(c(1:10, 63:66, 16383:16385), function(n) stats::rnorm(n)),
    list(c(a = 1, b = 2), 1:9, TRUE, c(FALSE, TRUE, NA), 1i, "str",
         c(NA_integer_, 7L), c(.Machine$integer.max, 1L), matrix(1:8, 2),
         as.Date("2000-01-01"), structure(1:3, unit = "s"))), list)

for (f in list(function(x) { y <- x * x; z <- y + 1; z },
               function(x) { y <- x * x; z <- y + 1; return(z) },
               function(x) { y <- x * 2; z <- y * y; z + x - y },
               function(x) { y <- x * 0; z <- y - x; z * y },
               function(x) { a <- -x; a <- a * a; a <- a + 1; a },
               function(x) { x <- x + 1; x <- x * x; x * x },
               function(x) { a <- x + 1L; b <- a > 0L; b & a < 15L },
               function(x) { a <- x + 1L; b <- a * a; b + 5L },
               function(x) { a <- x - 1; b <- sqrt(a); b + 3 },
               function(x) { a <- x + 1; b <- a / 2; a + b },
               function(x) { y <- x * x; z <- y + 1; sum(z) },
               function(x) { y <- x * x; z <- y + 1; max(z) },
               function(x) { y <- x * x; z <- y + 1; prod(z) },
               function(x) { y <- x * x; z <- y + 1; mean(z) })) {
    g <- compare(f, inputs)
    stopifnot(identical(explain(g)$kind, "fusion"))
}
f <- function(x) {
    squared <- x * x
    adjusted <- squared + 1
    adjusted
}
g <- compile_r(f)
for (n in 1:17) {
    x <- rep_len(edge, n)
    observed <- same(f, g, list(x))
    stopifnot(identical(1 / f(x), 1 / observed))
}
stats <- execution_stats(g)
stopifnot(stats[["fused"]] == 17, stats[["specialized"]] == 17,
          stats[["evaluations"]] == 0,
          grepl("R2C_WRITE", c_source(g, kernel = 1), fixed = TRUE))
kept <- transpile(function(x) { y <- x - 1; z <- y * y; z + 2 })
stopifnot(grepl("stage_1_y", c_source(kept, kernel = 1), fixed = TRUE))
strict <- compare(f, list(list(1:5), list(as.double(1:10))), "native", native = TRUE)
stopifnot(execution_stats(strict)[["fused"]] == 2)
fails(strict(c(2, NA_real_)), "Native kernel")
long <- function(the_input_vector_with_a_long_name) {
    square_of_input <- the_input_vector_with_a_long_name * the_input_vector_with_a_long_name
    adjusted <- (square_of_input + square_of_input) * square_of_input
    adjusted + 1
}
compare(long, list(list(seq_len(11) / 5)))

# A scalar can appear on either side of any operation. Exercise both
# possible zero strides and two equal-length inputs.
for (f in list(function(x, y) x * y + x / y,
               function(x, y) { p <- x * y; d <- p - 1; d * d },
               function(x, y) { p <- x - y; z <- p * p; z + p + x })) {
    pairs <- list(list(2, 1:8 + 0.1), list(1:8 + 0.1, 2), list(4, 3),
                  list(0, c(0, 1, 2)), list(1:3, 5:6), list(c(a = 1), 2),
                  list(as.double(1:17) + 0, as.double(17:1) + 0))
    g <- compare(f, pairs)
    stopifnot(execution_stats(g)[["specialized"]] >= 4L)
}

# There must be no fusion when a later argument may refer to a new binding,
# a method can observe the frame, or the expression doesn't consume all stages.
for (f in list(function(x, b = length(y)) { y <- x * x; z <- y + b; z },
               function(x) { y <- x * x; z <- y + 1; list(y, z) },
               function(x) { y <- x * x; z <- y + 1; y },
               function(x) { y <- x * x; z <- y + 1; get("y") + z },
               function(x) { y <- x * x; z <- y + 1; ls() },
               function(x) { y <- x * x; z <- 1 + 1; z },
               function(x) { y <- x * x; z <- y + 1; invisible(z) },
               function(x) { y <- x * x; z <- y + 1; z <- 0 })) {
    g <- compare(f, list(list(1:5), list(c(5.5, 0)), list(c(a = 1, b = 2))))
    stopifnot(!any(explain(g)$kind == "fusion"))
}
# An operator installed after compilation must still win lookup.
my_env <- new.env(parent = baseenv())
f <- function(x) { y <- x * x; z <- y + 1; z }
environment(f) <- my_env
g <- compile_r(f)
my_env[["+"]] <- function(a, b) list(first = a, second = b)
same(f, g, list(1:5))
stopifnot(execution_stats(g)[["fallbacks"]] == 1)
e <- new.env(parent = baseenv())
e$x <- c(3, 4)
runner <- compile_r("y <- x * x; z <- y + 1; z")
stopifnot(identical(runner(e), c(10, 17)), identical(e$y, c(9, 16)),
          identical(e$z, c(10, 17)), execution_stats(runner)[["fused"]] == 0)

# Independent branches computed from common inputs can meet in a later
# expression. Keep a separate use count for every assignment, even if the
# same spelling appears on both sides of another assignment.
for (f in list(function(x) { a <- x + 1; b <- x - 1; a * b },
               function(x) { left <- x + 1; right <- x * x; z <- left - right; z },
               function(x) { a <- x + 1; b <- x + 2; a <- a * a; a + b },
               function(x) { a <- x - 1; b <- x + 1; c <- x * 2; sum(a * b + c) },
               function(x) { a <- x * x; b <- x - 3; z <- a + b; max(z) },
               function(x) { a <- x + 0L; b <- x < 3L; a * b })) {
    g <- compare(f, inputs)
    stopifnot(identical(explain(g)$kind, "fusion"), execution_stats(g)[["fused"]] > 0)
}
f <- function(x, y) { a <- x + y; b <- y * y; c <- x - a; c + b }
g <- compare(f, list(list(1:3, 5), list(5, 1:3), list(1:4, 1:3),
                     list(1:3 + 0.1, 0.5), list(1:3, c(a = 2))))
stopifnot(identical(explain(g)$kind, "fusion"))
for (f in list(function(x) { a <- sqrt(x); b <- x + 1; a <- b + 1; a },
               function(x) { a <- x + 1; b <- x + 2; a },
               function(x, y = a) { a <- x + 1; b <- y + 2; a * b })) {
    g <- compare(f, list(list(c(-1, 0, 3)), list(1:4)))
    stopifnot(!any(explain(g)$kind == "fusion"))
}
