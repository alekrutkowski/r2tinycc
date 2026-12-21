# Promises, defaults, argument matching and environments.
compare(function(x, y = x + 1, z = y + x) list(x, y, z, missing(y), missing(z)),
        list(list(3), list(y = 3, x = 1), list(2, z = 10)))
compare(function(x, ...) list(match.call(expand.dots = FALSE), substitute(x),
                              length(list(...)), ...),
        list(list(3, a = "cat", b = 4), list(x = 2L)))
compare(function(x) x, list(list(), list(NULL), list(1:10)))
compare(function(x) x + 1, list(list(), list(1), list(c(a = 2))))
compare(function(...) list(..1, ..2), list(list(1, "b"), list(1, 2:3)))
compare(function(x, flag = FALSE) if (flag) x else "ignored",
        list(list(), list(flag = TRUE), list(x = "used", flag = TRUE)))
compare(function(x) { foo <- x; list(ls(), exists("foo", inherits = FALSE)) },
        list(list(99)))
compare(function(x) { a <- x; a[1L] <- 10; list(a, x) },
        list(list(1:3), list(c(a = 1L, b = 5L))))
compare(function(x) { x <- x + 1; x <- x * x; x }, list(list(2:7)))

f <- function(x, y = stop("unused")) if (missing(x)) 42 else x + x
g <- compile_r(f)
calls <- 0L
stopifnot(g() == 42, g({calls <- calls + 1L; 3}) == 6, calls == 1L)
g <- compile_r(function(x) list(expr = substitute(x), call = sys.call()[[2L]]))
stopifnot(identical(g(stop("not forced"))$expr, quote(stop("not forced"))))
g <- compile_r(function(x) identical(parent.frame(), x))
parent_test <- function() g(environment())
stopifnot(parent_test())

# Nested callbacks can see a suspended C caller even when the same
# introspection directly in the function body would give the right answer.
frames <- function(x) {
    y <- x * x
    lapply(y, function(i) c(i, sys.nframe(), length(sys.frames()),
                            length(sys.calls()), sys.parent()))
}
observed <- compare(frames, list(list(1:4), list(3.5)))
stopifnot(all(c("vector", "dispatch") %in% explain(observed)$kind))
compare(frames, list(list(1:4)), "runtime")
compare(function(x) if (x > 0) lapply(x, function(i) sys.parents()) else 0,
        list(list(1), list(-1)))
compare(function(x) {
    calls <- lapply(1:3, function(i) sys.call(-i))
    list(calls, match.call(), sys.parent())
}, list(list("x")))

# The original lexical parent is live, including later changes and operator
# shadowing. Active bindings must never be forced just to inspect them.
scale <- 3
f <- function(x) scale * x
g <- compile_r(f)
same(f, g, list(1:5))
scale <- 12
same(f, g, list(1:5))
e <- new.env(parent = environment())
e[["+"]] <- function(a, b) paste(a, b)
f <- function(x) x + 1
environment(f) <- e
g <- compare(f, list(list(1:4)))
stopifnot(execution_stats(g)[["fallbacks"]] == 1)
rm(list = "+", envir = e)
same(f, g, list(1:4))
reads <- 0L
makeActiveBinding("v", function(value) {
    reads <<- reads + 1L
    reads
}, e)
f <- function() v + v
environment(f) <- e
g <- compile_r(f)
stopifnot(reads == 0L, identical(g(), 3L), reads == 2L)
g <- compile_r(function(x) {
    counter <- 0L
    for (i in seq_along(x)) counter <- counter + 1L
    function(step) { counter <<- counter + step; counter }
})
a <- g(1:4)
b <- g(1:8)
stopifnot(identical(a(1L), 5L), identical(a(2L), 7L), identical(b(2L), 10L))

# Control flow, short-circuit evaluation, recursive calls and visibility.
tests <- lapply(list(TRUE, FALSE, 0, 1, -3L, NA, NULL, 1:2, "yes", "TRUE"), list)
compare(function(x) if (x) return(invisible(10)) else return(20), tests)
compare(function(x) if (x) "ok", tests)
compare(function(x) { if (x) return(); x + 2 }, tests)
compare(function(x) x && stop("right side"), tests)
compare(function(x) x || stop("right side"), tests)
compare(function(x) { if (x) 1 else if (!x) 2 else 3 }, tests)
compare(function(x) { y <- 42 }, tests)
compare(function(x) { y <- x * 2 }, tests)
compare(function(x) { if (x) return(invisible(x)); invisible(NULL) }, tests)
compare(function(x) { for (i in seq_along(x)) x[i] <- x[i] + 1 }, tests)
compare(function(x) { switch(x, a = 1L, b = 2L, stop("bad choice")) },
        lapply(list("a", "b", "c", 1L, 3L), list))
compare(function(x) { if (x <= 1L) 1 else x * Recall(x - 1L) },
        lapply(list(1L, 2L, 8L), list))
compare(function() {}, list(list()))
compare(function() NULL, list(list()))
compare(function() { return(invisible(2)); stop("unreachable") }, list(list()))
compare(function() { if (TRUE) return(1L); 2L }, list(list()), "native", native = TRUE)

# Unwinding and conditions must not be retried by a guard.
compare(function(x) {
    message("begin")
    if (x < 0) stop("out of range")
    warning("rounded")
    floor(x)
}, lapply(list(-1, 2.5), list))
compare(function(x) tryCatch(log(x), warning = function(e) "warn",
                             error = function(e) "error"),
        lapply(list(-1, 1, "bad"), list))
compare(function(x) { warning("one"); x + 1; warning("two"); invisible(x) },
        list(list(c(a = 1))))
state <- new.env(parent = emptyenv())
state$n <- 0L
state$exits <- 0L
cleanup <- compile_r(function(x) {
    on.exit(state$exits <- state$exits + 1L)
    state$n <- state$n + 1L
    if (x == 0) stop("zero")
    if (x < 0) return("negative")
    x + 1
})
stopifnot(cleanup(1) == 2, cleanup(-1) == "negative")
fails(cleanup(0), "zero")
stopifnot(state$n == 3L, state$exits == 3L)

# Non-standard evaluation, data masks, formulas, missing call slots, S3.
compare(function(d) subset(d, x > 2, select = y),
        list(list(data.frame(x = 1:5, y = letters[1:5]))))
compare(function(d) with(d, sum(x * y)),
        list(list(data.frame(x = 1:5, y = 5:1))))
compare(function(x) x[, , drop = FALSE], list(list(matrix(1:6, 2))))
compare(function(x) quote(a + b * x), list(list(2L)))
compare(function(x) { z <- x; eval(quote(z + 10)) }, list(list(1:4)))
compare(function(x) { f <- y ~ x; list(all.vars(f), environment(f)$x) },
        list(list(1:3)))
compare(function(x) { helper <- function(y) y + x; lapply(1:3, helper) },
        list(list(4)))
compare(function(x) { f <- function(y) y + 3; do.call(f, list(x)) },
        list(list(2L)))
r2c_demo <- function(x, ...) UseMethod("r2c_demo")
r2c_demo.double_demo <- function(x, ...) unclass(x) * 2
r2c_demo.default <- function(x, ...) "default"
compare(r2c_demo, list(list(structure(42, class = "double_demo")), list(1L)))
compare(function(x) { if (is.character(x)) return(x); UseMethod("r2c_demo") },
        list(list(structure(9, class = "double_demo")), list("ok")))
compare(function(x) sum(x^2), list(list(1:6), list(c(a = 1, b = 3))), "runtime")
