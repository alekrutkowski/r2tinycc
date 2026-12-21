# A loop can share its unchanged branches across all iterations. The source
# may be a list of unrelated objects or one of R's atomic vector types.
make_record <- function(n) {
    flags <- rep(list(FALSE), n)
    list(info = list(flags = flags, baseline = flags), history = list(seq_len(11)))
}
copy_values <- function(record, values) {
    for (i in seq_along(values)) {
        record$info$flags[[i]] <- values[[i]]
    }
    record
}
scatter <- function(record, positions, values) {
    for (i in seq_along(positions)) record$info$flags[[positions[i]]] <- values[[i]]
    record
}
inputs <- list(logical(), 1L, c(NA_real_, 1, NaN, -Inf, Inf, -1 / Inf),
               c(TRUE, FALSE, NA), as.raw(0:9), 1:15, as.double(3:1),
               complex(real = 1:8, imaginary = 3:10), c("", "a", NA_character_),
               c(a = 3, b = 9), list(list(a = 2), 3L, as.Date("2001-01-01")),
               expression(a, b + b), matrix(1:6, 2))
g <- compile_r(copy_values, "native")
s <- compile_r(scatter, "native")
for (v in inputs) {
    n <- length(v)
    x <- make_record(n)
    old <- make_record(n)
    same(copy_values, g, list(x, v))
    same(scatter, s, list(x, rev(seq_len(n)), v))
    same(scatter, s, list(x, rep(1, n), v))
    stopifnot(identical(x, old))
}
stopifnot(execution_stats(g)[["list_writes"]] == sum(lengths(inputs)),
          execution_stats(g)[["list_copies"]] == 3 * sum(lengths(inputs) > 0),
          execution_stats(s)[["list_writes"]] == 2 * sum(lengths(inputs)),
          all(execution_stats(g)[c("evaluations", "fallbacks")] == 0))

# A list and a double vector can be updated by the very same syntax.
both <- function(x, v) {
    for (j in seq_len(length(v))) x[[j]] <- v[[j]]
    x
}
g <- compare(both, list(list(list(0, 0), 1:2), list(1:2 + 0, c(3, 4)),
                        list(list(3, 7), list("one", "two"))), "native", native = TRUE)
stopifnot(all(c("loop", "list_loop") %in% explain(g)$kind),
          execution_stats(g)[["list_writes"]] == 4L)
boxed <- function(v) {
    out <- vector("list", length(v))
    for (j in seq_along(v)) out[[j]] <- v[[j]]
    out
}
compare(boxed, lapply(inputs, list), "native", native = TRUE)

# A loop over values preserves the last index's R type. Test empty cases,
# repeated positions, alternate spellings and the order of writes.
fill <- function(x, positions, value) {
    for (p in positions) x$info$flags[[p]] <- value
    list(x, p)
}
g <- compile_r(fill)
data <- make_record(6)
keys <- list(1L, 3, 3:1, c(3, 1, 5, 1), numeric(), integer(), c(1L, 8L),
             c(1, NA_real_), c(6, -2), 1.5, 0L, TRUE, c("one", "two"),
             c("3", "2"), c(2L, 4L, 0L), factor(1:3))
for (positions in keys) {
    for (v in list("ok", list(meta = 3), NULL)) {
        same(fill, g, list(data, positions, v))
    }
}
stopifnot(execution_stats(g)[["list_writes"]] > 0, execution_stats(g)[["fallbacks"]] > 0)
g <- compile_r(scatter)
for (positions in keys) {
    for (v in list(letters, list(TRUE, FALSE), list(42, NULL, 3),
                   as.Date("2024-01-01") + 1:4, factor(letters[1:4]))) {
        same(scatter, g, list(data, positions, v))
    }
}
g <- compile_r(function(record, v = stop("unused")) {
    for (p in integer()) record$info$flags[[p]] <- v
    record
})
stopifnot(identical(g(data), data))
empty <- function(x, at, value = stop("unused")) {
    for (i in at) x$info$flags[[i]] <- value
    x
}
compare(empty, list(list(data, integer()), list(data, numeric())), "native", native = TRUE)
compare(function(x, values) { for (i in seq_along(values)) x$info$flags[[i]] <- values[i]; x },
        list(list(data, c(a = 1, b = 2)), list(data, list(1, 2)), list(data, 4:6)))
compare(function(x, v) { for (i in seq_along(v)) x[[i]] <- x[[1L]]; x },
        list(list(list(1, 2), list(3, 4))))
compare(function(x, idx) { for (j in idx) x$info$flags[[j]] <- TRUE },
        list(list(data, c(3L, 4L)), list(data, integer())), "native", native = TRUE)

# An invalid subscript late in the loop must not publish the prefix. In
# automatic mode compare a replay with R, including the final loop variable.
e <- new.env(parent = baseenv())
e$x <- data
e$at <- c(1L, 2L, 9L)
e$i <- 44
script <- "for (i in at) x$info$flags[[i]] <- TRUE"
native <- compile_r(script, "native")
fails(native(e), "list subscript")
stopifnot(identical(e$i, 44), identical(e$x, make_record(6)),
          execution_stats(native)[["list_writes"]] == 0)
reference <- list2env(as.list(e), parent = baseenv())
eval(parse(text = script), reference)
auto <- compile_r(script)
auto(e)
stopifnot(identical(e$i, reference$i), identical(e$x, reference$x),
          execution_stats(auto)[["fallbacks"]] == 1)

# Capture the same subtree under two names. Neither repeated writes nor
# subsequent R subassignment may change the old value or the other branch.
set.seed(4682)
for (n in c(1:30, 63:66, 16383:16385)) {
    record <- make_record(n)
    at <- sample.int(n, size = n, replace = TRUE)
    values <- as.list(sample(letters, n, replace = TRUE))
    changed <- same(scatter, s, list(record, at, values))
    changed$info$flags[[1]] <- "extra"
    stopifnot(identical(changed$info$baseline, rep(list(FALSE), n)),
              identical(record, make_record(n)))
}
