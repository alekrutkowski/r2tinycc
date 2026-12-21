# A default can see the first iteration variable, even though its binding
# does not exist when the function is called. It is forced only once.
fill <- function(x, value = i) {
    for (i in seq_along(x)) x[i] <- value
    x
}
g <- compare(fill, list(list(numeric(4)), list(numeric()), list(numeric(4), 3),
                        list(c(0, 0), NA_real_)))
stopifnot("default" %in% explain(g)$kind, execution_stats(g)[["kernels"]] > 0)
g <- compile_r(fill, "native")
fails(g(numeric(3)), "frame-dependent default")
stopifnot(identical(g(numeric(3), 5), rep(5, 3)))
f <- function(x, value = i) {
    for (i in 1:3) x[i] <- value
    x
}
compare(f, list(list(numeric(3)), list(numeric(3), 1.5)))
f <- function(x, at, flag = i) {
    for (i in at) x$flags[[i]] <- flag
    x
}
record <- list(flags = list(FALSE, FALSE, FALSE))
compare(f, list(list(record, 3:1), list(record, integer()), list(record, c(1L, 3L), "yes")))
compare(function(x, b = i, val = b) {
    for (i in seq_along(x)) x[i] <- val
    x
}, list(list(numeric(2)), list(numeric(3), 17)))
compare(function(x, b = i, v = stop("unused")) {
    for (i in seq_along(x)) x[i] <- b
    x
}, list(list(numeric()), list(1:4)))
compare(function(x, initial = local) {
    current <- 0
    for (i in seq_along(x)) {
        local <- x[i] + 1
        current <- current + initial
    }
    current
}, list(list(c(2, 4)), list(c(2, 4), 2)))

# If a default overwrites an input, later occurrences of that input must
# fetch the updated binding. Caching the first value would give eight, not nine.
f <- function(x, b = { x <- x + 1; 2 }) x + b + x
g <- compare(f, list(list(3), list(3, 5), list(1:4)))
stopifnot(identical(g(3), 9))
compare(function(x, b = { assign("x", x + 1); 2 }) x + b + x,
        list(list(3), list(3, 5)))
compare(function(x = { b <- 2; list(a = 0, b = 0) }, b = 1) {
    x$a <- b
    x$b <- b
    x
}, list(list(), list(list(a = 1, b = 2))))
compare(function(x, b = { x[2] <- 42; 4 }) {
    stage <- x + b
    twice <- stage + x
    twice
}, list(list(1:3), list(1:3, 4)))
# A risky but unused default must remain unevaluated. Masking missing()
# in the lexical parent must not change the compiler's internal probe.
local({
    missing <- function(...) stop("intercepted")
    forced <- 0L
    f <- function(x, b = { x <- 7; forced <<- forced + 1L; 1 }) {
        if (x > 0) return(x * 2)
        b + x
    }
    g <- compile_r(f)
    stopifnot(identical(g(2), 4), forced == 0L, identical(g(0), 8), forced == 1L,
              identical(g(0, 3), 3), forced == 1L)
})
# When a call really does create an alias through a promise, the reference
# check must still veto reuse even if static analysis cannot see that alias.
local({
    holder <- new.env(parent = emptyenv())
    f <- function(x, scale = { holder$original <- get(paste0("o", "ut")); 2 }) {
        out <- numeric(length(x))
        for (i in seq_along(x)) out[i] <- x[i] * scale
        out
    }
    g <- compile_r(f)
    x <- c(1, 2, 3)
    stopifnot(identical(g(x), x * 2), identical(holder$original, numeric(3)),
              execution_stats(g)[["reused"]] == 0, execution_stats(g)[["specialized"]] > 0)
})
