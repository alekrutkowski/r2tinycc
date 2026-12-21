# Map exact field accesses and lengths. Different positions of the same
# name in subsequent records must not reuse a stale matching index.
values <- list(
    logical = list(TRUE, FALSE, NA), integer = list(12L, 0L, NA_integer_),
    numeric = list(NA_real_, -1 / Inf, NaN, 1, Inf),
    raw = as.list(as.raw(c(0, 1, 255))),
    complex = list(1 + 3i, 0i, NA_complex_),
    character = list("text", "\u03b1", NA_character_, "")
)
for (kind in names(values)) {
    v <- values[[kind]]
    records <- lapply(seq_along(v), function(i) {
        if (i %% 2L) list(key = v[[i]], other = i) else list(other = i, key = v[[i]])
    })
    names(records) <- rep_len(c("first", "second", "", NA_character_), length(v))
    nested <- lapply(records, function(x) list(child = x))
    cases <- function(x) lapply(list(x, rev(x), unname(x), x[0], list(), rep(x, 4L)), list)
    f <- function(x) NULL
    body(f) <- substitute(vapply(x, function(item) item$key, T),
                          list(T = call(kind, 1L)))
    g <- compare(f, cases(records), "native", native = TRUE)
    stopifnot(identical(explain(g)$kind, "list_map"))
    body(f) <- substitute(vapply(X = x, FUN = `[[`, FUN.VALUE = T, "key", USE.NAMES = FALSE),
                          list(T = v[[1L]]))
    compare(f, cases(records), "native", native = TRUE)
    body(f) <- substitute(vapply(x, function(y) { y$child[["key"]] }, T),
                          list(T = call(kind, 1)))
    compare(f, cases(nested), "native", native = TRUE)
    for (fn in list(function(x) lapply(x, "[[", "key"),
                    function(x) lapply(x, `[[`, 1L),
                    function(x) lapply(x, function(y) y$key))) {
        compare(fn, cases(records), "native", native = TRUE)
    }
}
x <- list(a = list(key = NULL), b = list(key = 1:3), c = list(key = list(4, "name")),
          d = list(key = quote(f(x))), e = list(key = new.env()))
compare(function(x) lapply(x, function(z) z$key), list(list(x)), "native", native = TRUE)
items <- list(a = NULL, b = 1:2000, c = raw(), d = list(list(), NULL),
              e = matrix(1:10, 2), e = expression(a + b, c))
for (f in list(function(x) lapply(x, length),
               function(x) lapply(x, function(y) length(y)),
               function(x) vapply(x, length, integer(1)),
               function(x) vapply(x, "length", 0, USE.NAMES = FALSE))) {
    compare(f, lapply(list(items, rev(items), unname(items), list(), items[0]), list),
            "native", native = TRUE)
    compare(f, lapply(list(NULL, 1:3, data.frame(x = 1:5), list(data.frame(y = 3)),
                           list(new.env()), list(pairlist(a = 1L)), list(factor("a"))), list))
}

# A late error or promotion belongs to the R operation. Preserve the index
# and field name in the condition message and any partial-match warning.
inputs <- lapply(list(list(list(key = 3), list(key = 1L)),
                      list(list(key = 1), list(key = FALSE)),
                      list(list(key = 3), list(no = 1)),
                      list(list(key = 3), list(key = NULL)),
                      list(list(key = 3), list(key = c(1, 2))),
                      list(list(key = 3), list(key = "3")),
                      list(list(key = 3), list(key = 1 + 2i)),
                      list(list(key = 3), list(key = as.Date("2001-02-03"))),
                      list(list(key = 3), list(keys = 1)),
                      list(c(key = 3), c(key = 5)),
                      list(data.frame(key = 1), data.frame(key = 2)),
                      list(list(key = 3), NULL), 1:5, array(list(1, 2), c(1, 2))), list)
for (f in list(function(x) vapply(x, function(item) item$key, numeric(1)),
               function(x) vapply(x, "[[", numeric(1), "key"),
               function(x) lapply(x, function(item) item$key))) {
    g <- compare(f, inputs)
    stopifnot(execution_stats(g)[["fallbacks"]] > 0)
}
local({
    count <- 0L
    f <- function(x) lapply(x, function(item) { count <<- count + 1L; item$key })
    g <- compile_r(f)
    stopifnot(identical(g(list(list(key = "a"), list(key = "b"))), list("a", "b")),
              count == 2L, !any(explain(g)$kind == "list_map"))
})
local({
    vapply <- function(...) "masked"
    f <- function(x) vapply(x, length, integer(1))
    g <- compare(f, list(list(items)))
    stopifnot(execution_stats(g)[["fallbacks"]] == 1)
})
local({
    `$.r2c_field` <- function(x, name) 57
    f <- function(x) vapply(x, function(y) y$key, numeric(1))
    values <- list(list(key = 1), structure(list(key = 3), class = "r2c_field"))
    g <- compare(f, list(list(values)))
    stopifnot(execution_stats(g)[["fallbacks"]] == 1)
})
# Unsupported callback bodies, dynamic keys and multidimensional templates
# retain their syntax and use the original higher-order function.
for (f in list(function(x) vapply(x, function(z) z$key + 1, numeric(1)),
               function(x, key = "key") lapply(x, `[[`, key),
               function(x) vapply(x, function(y) rep(y$key, 2L), numeric(2)))) {
    g <- compare(f, list(list(list(list(key = 1), list(key = 5)))))
    stopifnot(!any(explain(g)$kind == "list_map"))
}
