# Preserve the destination's storage, including a logical RHS assigned to an
# integer or double vector. A widening assignment goes to R before commit.
integer_fill <- function(x) {
    y <- integer(length(x))
    for (i in seq_along(x)) y[i] <- x[i] + 1L
    y
}
flags <- function(x) {
    ok <- logical(length(x))
    for (i in seq_along(x)) ok[[i]] <- is.finite(x[[i]])
    ok
}
positive <- function(x) {
    out <- vector("logical", length(x))
    for (j in seq_len(length(x))) out[j] <- x[j] > 0
    out
}
ordinal <- function(n) {
    out <- vector("integer", n)
    for (j in seq_len(n)) { out[[j]] <- 2L * j }
    out
}
ints <- list(1L, 4L:1L, FALSE, c(TRUE, FALSE), -50L:50L, c(0L, -.Machine$integer.max),
             rep(1234L, 65), 1:16385)
finite <- c(ints, list(-1 / Inf, c(2.5, 0, 3), rep(2.5, 7L)))
numeric_values <- c(finite, list(c(0, NA, NaN, Inf, -Inf), c(NA_integer_, 1L),
                                 c(TRUE, NA, FALSE), NA_real_, NA_integer_))
check_reuse <- function(f, arg) {
    g <- compare(f, lapply(arg, list), "native", native = TRUE)
    stopifnot(execution_stats(g)[["reused"]] == length(arg))
}
check_reuse(integer_fill, ints)
check_reuse(flags, numeric_values)
check_reuse(positive, finite)
check_reuse(ordinal, list(1L, 3, 5L, 20L, 100L))
odd_inputs <- c(numeric_values, list(numeric(), logical(), integer(), complex(),
    c(1i, 1 + 1i), factor(c("A", "B")), matrix(1:4, 2), c(3L, .Machine$integer.max),
    c(a = 1L, b = 2L), as.raw(1:3), "oops", list(1, NULL)))
for (f in list(integer_fill, flags, positive)) compare(f, lapply(odd_inputs, list))

# Checked updates to a caller's object are staged in a private copy.
# Subsequent reads must use that copy even for a materialized sequence.
negate <- function(x) {
    for (i in seq_along(x)) x[i] <- !x[i]
    x
}
increment <- function(x) {
    for (i in seq_along(x)) {
        x[i] <- x[i] + 1L
        x[i] <- x[i] + x[i]
    }
    x
}
sequence <- 1:25
old <- 1:25
g <- compare(increment, list(list(sequence), list(c(0L, -2L, 5L)),
                             list(c(1.5, -2, 4))), "native", native = TRUE)
stopifnot(identical(old, sequence), execution_stats(g)[["reused"]] == 0)
g <- compare(negate, lapply(c(finite, list(logical(), integer(), numeric())), list),
             "native", native = TRUE)
stopifnot(execution_stats(g)[["reused"]] == 0)
compare(increment, lapply(odd_inputs, list))
compare(negate, lapply(odd_inputs, list))
assign_values <- function(out, values) {
    for (i in seq_along(values)) out[[i]] <- values[[i]]
    out
}
targets <- list(logical(3), integer(3), numeric(3), 1:3,
                c(TRUE, NA, FALSE), c(1, 2, 3), 1:2, list(1, 2, 3), as.raw(1:3))
for (y in targets) {
    saved <- unserialize(serialize(y, NULL))
    compare(assign_values, lapply(odd_inputs, function(v) list(y, v)))
    stopifnot(identical(y, saved))
}

# A type change after some successful writes should happen exactly once.
# Test the type of the original as well as that of the widened result.
promote <- function(x) {
    for (i in seq_along(x)) {
        if (i < 3L) x[i] <- !x[i] else x[i] <- 1.5
    }
    x
}
compare(promote, lapply(list(c(TRUE, FALSE, TRUE), 1:4, c(3, 2, 1), 1:2), list))
compare(function(m) {
    for (j in seq_len(ncol(m))) for (i in seq_len(nrow(m))) m[i, j] <- !m[i, j]
    m
}, lapply(list(matrix(1:12, 3), matrix(c(TRUE, FALSE), 4, 4),
               matrix(integer(), 0, 2), matrix(c(0.5, 2, -1, 0), 2)), list),
"native", native = TRUE)

# If a later guard fails after in-place writes, scripts still see the
# initial zero vector. Automatic mode can then replay the source loop.
for (type in c("integer", "logical")) {
    code <- c(paste0("out <- ", type, "(length(x))"),
              if (type == "integer") "for (i in seq_along(x)) out[i] <- x[i] + 1L" else
                  "for (i in seq_along(x)) out[i] <- x[i] > 0")
    e <- new.env(parent = baseenv())
    e$x <- c(1L, 2L, 3L, NA_integer_)
    strict <- compile_r(code, "native")
    fails(strict(e), "non-finite")
    stopifnot(identical(e$out, vector(type, length(e$x))),
              execution_stats(strict)[["reused"]] == 0)
    auto <- compile_r(code)
    auto(e)
    stopifnot(identical(e$out, if (type == "integer") e$x + 1L else e$x > 0),
              execution_stats(auto)[["fallbacks"]] == 1)
}

# Prior aliases and a constructor supplied by the user must veto reuse.
share <- function(x) {
    y <- integer(length(x))
    saved <- y
    for (j in seq_along(x)) y[j] <- x[j] + 1L
    list(y, saved)
}
g <- compare(share, list(list(1:8)), "native", native = TRUE)
stopifnot(execution_stats(g)[["reused"]] == 0)
local({
    supplied <- rep(79L, 6L)
    integer <- function(n) supplied
    f <- integer_fill
    environment(f) <- environment()
    g <- compare(f, list(list(1:6)))
    stopifnot(identical(supplied, rep(79L, 6L)), execution_stats(g)[["reused"]] == 0)
})
