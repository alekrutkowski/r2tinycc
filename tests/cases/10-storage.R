# A fresh constructor immediately followed by a full overwrite is eligible.
# Check the actual reuse count as well as equality and argument identity.
fill <- function(samples) {
    out <- numeric(length(samples))
    for (i in seq_along(samples)) out[i] <- samples[i] * 2 + 1
    out
}
samples <- c(5, 6, 8)
saved <- samples
g <- compile_r(fill)
same(fill, g, list(samples))
stopifnot(identical(samples, saved), execution_stats(g)[["reused"]] == 1,
          grepl("MAYBE_SHARED", c_source(g, kernel = 2L), fixed = TRUE))
for (values in list(numeric(), 1:4, c(2, 6, NA_real_), c(NaN, 1, 2), 1i,
                    c(first = 1, second = 2), c(2, .Machine$double.xmax))) {
    same(fill, g, list(values))
}
# The tagged path can also fill this buffer when samples is 1:4.
stopifnot(execution_stats(g)[["reused"]] == 2)
for (constructor in c("double", "vector")) {
    f <- fill
    body(f)[[2L]][[3L]] <- if (constructor == "double") {
        quote(double(length(samples)))
    } else quote(vector("double", length(samples)))
    g <- compare(f, list(list(samples)), mode = "native", native = TRUE)
    stopifnot(execution_stats(g)[["reused"]] == 1)
}

# A default can take a reference while the loop prepares its inputs. This
# must veto reuse even though the destination's constructor was generated.
captured <- NULL
aliases <- function(samples, scale = { captured <<- out; 3 }) {
    out <- numeric(length(samples))
    for (i in seq_along(samples)) out[i] <- samples[i] * scale
    out
}
g <- compile_r(aliases)
stopifnot(identical(g(samples), samples * 3), identical(captured, numeric(3)),
          execution_stats(g)[["reused"]] == 0)
stopifnot(identical(g(samples, 4), samples * 4),
          execution_stats(g)[["reused"]] == 1, identical(captured, numeric(3)))

# A masked constructor has no proof of ownership. Never use its return as
# scratch space, even if the native loop can still process the inputs.
storage <- rep(45, 3)
local({
    numeric <- function(n) storage
    f <- fill
    environment(f) <- environment()
    g <- compile_r(f)
    same(f, g, list(samples))
    stopifnot(identical(storage, rep(45, 3)), execution_stats(g)[["reused"]] == 0)
})

# An argument, a destination with a prior alias, and a vector read before
# its first write cannot qualify just because their reference count is low.
for (f in list(function(x) {
    for (i in seq_along(x)) x[i] <- x[i] + 7
    x
}, function(x) {
    y <- numeric(length(x))
    z <- y
    for (i in seq_along(x)) y[i] <- x[i] * 2
    list(y, z)
}, function(x) {
    y <- numeric(length(x))
    for (i in seq_along(x)) y[i] <- y[i] + x[i]
    y
})) {
    g <- compare(f, list(list(samples)))
    stopifnot(execution_stats(g)[["reused"]] == 0, identical(samples, c(5, 6, 8)))
}

# A failure after successful writes must leave the fresh buffer at its
# initial zero value. Strict mode lets us inspect it before an R retry.
e <- new.env(parent = baseenv())
e$x <- c(1, 2, 3, 4, NA_real_)
script <- c("out <- numeric(length(x))", "for (i in seq_along(x)) out[i] <- x[i] + 1")
strict <- compile_r(script, "native")
fails(strict(e), "non-finite")
stopifnot(identical(e$out, numeric(5)), execution_stats(strict)[["reused"]] == 0)
automatic <- compile_r(script)
automatic(e)
stopifnot(identical(e$out, e$x + 1), execution_stats(automatic)[["fallbacks"]] == 1)
e$x <- c(1, 2, 3)
automatic(e)
stopifnot(identical(e$out, e$x + 1), execution_stats(automatic)[["reused"]] == 1)
counts <- execution_stats(automatic, reset = TRUE)
stopifnot(counts[["reused"]] == 1, all(execution_stats(automatic) == 0))
