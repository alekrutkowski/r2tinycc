# Exact types, overflow, the NA/NaN distinction, mixed attributes, names,
# dispatch, scalar expansion, recycling and warning behavior.
set.seed(166)
values <- list(
    1, 0, -0, -100, 2.5, 0L, -3L, 3L, 1:15, -5:4, as.double(1:10),
    c(TRUE, FALSE, TRUE), TRUE, FALSE, NULL, numeric(), integer(), logical(),
    c(1, 2, NA_real_), NA_integer_, NA, NaN, Inf, -Inf, c(-Inf, NaN, NA, Inf),
    c(0, .Machine$double.xmin, .Machine$double.xmax),
    c(.Machine$integer.max, -.Machine$integer.max), c(46341L, 46340L),
    c(first = 2, second = 3), structure(1:3, unit = "hours"),
    matrix(1:4, 2), array(1:8, c(2, 2, 2)), data.frame(x = 1:3),
    1 + 2i, "hello", list(1, 2), factor(c("red", "blue")),
    as.Date("2000-01-01") + 0:2, stats::ts(1:6), stats::rnorm(51)
)
one <- lapply(values, list)

for (f in list(function(x) x + 1L, function(x) -x, function(x) +x,
               function(x) abs(x), function(x) x * x, function(x) x ^ 2,
               function(x) x ^ 3.5, function(x) x / 2L,
               function(x) 1 / x, function(x) 1L - x,
               function(x) 3 * (x + 2) - 0.125, function(x) x < 0,
               function(x) !(x == 2), function(x) x & TRUE,
               function(x) x | FALSE, function(x) x %% 3L,
               function(x) x %/% -2L, function(x) sqrt(x),
               function(x) length(x), function(x) sum(x), function(x) min(x),
               function(x) max(x), function(x) mean(x), function(x) prod(x),
               function(x) sum(x * x), function(x) sum(x, na.rm = TRUE))) {
    compare(f, one, tol = 2e-14)
}

binary <- list(list(1:5, 0L), list(0, 1:5), list(1:8, 1:4), list(1:3, 1:2),
               list(numeric(), 1), list(-3:3, -2L), list(1L, 1L),
               list(c(0, Inf, NA), c(2, 3, 4)), list(0.1, 0.3),
               list(c(a = 1, b = 2), 3:4), list(1:10, 10:1),
               list(matrix(1:4, 2), matrix(5:8, 2)),
               list(stats::rnorm(30), stats::rnorm(30)),
               list(.Machine$integer.max, 2L), list(NA, NA_real_))
for (op in c("+", "-", "*", "/", "^", "%%", "%/%", ">", "<", "==",
             ">=", "<=", "!=", "&", "|", "atan2")) {
    fn <- function(x, y) NULL
    body(fn) <- call(op, as.name("x"), as.name("y"))
    compare(fn, binary, tol = 2e-14)
}
for (op in c("sqrt", "log", "log1p", "log2", "log10", "abs", "exp", "expm1",
             "sin", "cos", "tan", "asin", "acos", "atan", "sinh", "cosh",
             "tanh", "floor", "ceiling", "trunc")) {
    fn <- function(x) NULL
    body(fn) <- call(op, as.name("x"))
    compare(fn, lapply(list(c(-1, 0, 1), c(0.1, 0.2, 0.5), 1:3, NA_real_,
                             c(0, 10, 1000), c(Inf, NaN)), list), tol = 2e-14)
}
compare(function(x, y) sum((x - y)^2), binary, tol = 2e-14)
compare(function(x, y) ifelse(x <= y, x, y), binary)
for (f in list(function(x) sin(x), function(x) cos(x), function(x) tan(x))) {
    compare(f, list(list(c(1e14, -1e200, 1e308))))
}
compare(function(x) 1 + 2 * x - (x^2) / 3,
        list(list(1:20), list(stats::runif(40))), mode = "native", native = TRUE)
