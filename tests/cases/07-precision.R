# R's extended-precision accumulator can be wider than TinyCC's on the
# same host. Cancellation, narrow underflow and loss over many steps must
# agree with this copy of R, even when its answers are platform dependent.
precise <- lapply(list(
    c(1e16, 1, -1e16), c(1e18, 100, -1e18), c(1e16, 1, 1, -1e16),
    c(1e308, 1e308), c(1e308, -1e308, 1e-300),
    c(1e-300, 1e-300, 1e300, 1e300), c(1e300, 1e300, 1e-300, 1e-300),
    rep(0.1, 10000), rep(1.000012, 20000), as.double(1:1000) * 1.1,
    rep(.Machine$integer.max, 100L), c(0, 1, -1), 1:100000
), list)
for (f in list(function(x) sum(x), function(x) prod(x), function(x) mean(x),
               function(x) sum(x + 0), function(x) sum(x * x),
               function(x) mean(x / 2), function(x) prod(x * 1))) {
    compare(f, precise)
}

# Construct a negative zero at runtime to avoid constant folding. Compare
# reciprocals, since the default identical() treats both zeros as equal.
negative_zero <- -1 / Inf
zeros <- c(negative_zero, 0)
for (nm in c("abs", "log1p", "sqrt", "trunc", "floor", "ceiling", "sinh",
             "tanh", "sin", "atan", "tan", "asin", "expm1", "-", "+")) {
    f <- function(x) NULL
    body(f) <- call(nm, as.name("x"))
    g <- compile_r(f)
    for (x in list(negative_zero, zeros)) {
        same(f, g, list(x))
        stopifnot(identical(1 / f(x), 1 / g(x)))
    }
}
for (nm in c("%%", "%/%", "atan2", "*", "/", "+", "-")) {
    f <- function(x, y) NULL
    body(f) <- call(nm, quote(x), quote(y))
    g <- compile_r(f)
    for (y in c(2, -2, 1, -1)) {
        same(f, g, list(zeros, y))
        stopifnot(identical(1 / f(zeros, y), 1 / g(zeros, y)))
    }
}

# An object does not need explicit attributes to have an S3 method.
mean.numeric <- function(x, ...) 123456
compare(function(x) mean(x), list(list(c(2, 4, 6))))

# Integer zero has no sign, even after it passes through a negation or
# product evaluated in a temporary double. The next operation can observe
# the sign. In particular atan2(-0, -1) and atan2(0, -1) differ by 2*pi.
inputs <- lapply(list(0L, FALSE, TRUE, c(0L, -1L, 1L), c(TRUE, FALSE),
                      0, negative_zero, zeros, rev(zeros), -3:3), list)
for (f in list(function(x) (-x) * 1, function(x) (-x) / 1,
               function(x) (x * -1L) / 1, function(x) (x * 0L) / 1,
               function(x) (x - x) * (-1L) / 1, function(x) atan2(-x, -1),
               function(x) { tmp <- -x; z <- tmp * 1; z },
               function(x) {
                   out <- numeric(length(x))
                   for (i in seq_along(x)) out[i] <- -x[i]
                   out
               }, function(x) {
                   for (i in seq_along(x)) { tmp <- -x[i]; z <- tmp * 1 }
                   z
               })) compare(f, inputs)

# The byte-code VM can preserve a negative zero inside a scalar loop even
# when the vectorized math routine normalizes it. Match a warm R loop.
for (op in c("sin", "log1p", "sinh", "tanh", "tan", "asin", "atan", "expm1")) {
    f <- function(x) NULL
    body(f) <- substitute({
        acc <- 0
        for (i in seq_along(x)) acc <- STEP / x[i]
        acc
    }, list(STEP = call(op, as.name("acc"))))
    compare(compiler::cmpfun(f), lapply(list(c(-1, 1), c(-1, -1), c(-1, 1, 1)), list))
}

# The sign of sin(-0) can actually change after R's JIT compiles the
# reference closure. Exercise repeated calls, including a non-finite
# intermediate where R itself performs the evaluation.
for (expr in list(quote(sin(x)), quote(sin(x * 1)), quote(sin(x + (-1 / Inf))),
                  quote(sin((1 == TRUE) / log(0L))), quote(sin(1 %% x * (y - 1))),
                  quote(x + sin(y)), quote(atan2(sin(x), -1)))) {
    f <- function(x, y) NULL
    body(f) <- expr
    for (ref in list(f, compiler::cmpfun(f))) {
        g <- compile_r(ref)
        for (i in seq_len(4L)) {
            same(ref, g, list(negative_zero, 1))
            same(ref, g, list(1L, -2L))
            same(ref, g, list(zeros, negative_zero))
        }
    }
}
ref_cases <- list(
    function(x, y) sin((y == 2L / 0.25) * y) * !exp(sqrt(0L)) / (sin(2L) - (2L - x)),
    function(x, y) sin((y * x - exp(TRUE)) * (x * y * !0.25)),
    function(x, y) { a <- 0; for (i in seq_along(x)) a <- sin(a) / (i * y[i]); a })
for (f in ref_cases) {
    g <- compile_r(f)
    for (i in seq_len(3L)) {
        same(f, g, list(1:8, 8:1))
        same(f, g, list(0L, TRUE))
        same(f, g, list(c(0.5, 0.8, -1.5, 1.7), -0.5))
        same(f, g, list(1:3, c(-0.2, 1.7, 0.7)))
    }
}
