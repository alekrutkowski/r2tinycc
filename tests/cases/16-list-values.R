# A native path can create named lists, read nested entries and share a
# payload without boxing an object into the wrong storage type.
profile <- function(x, key, position) {
    title <- x$section$title
    chosen <- x[[key]][[position]]
    list(title = title, chosen = chosen, x$section$tag,
         info = list(NULL, duplicate = chosen, duplicate = x$section$title),
         empty = list())
}
values <- list(1:10, numeric(4), c(-1 / Inf, NaN, NA), raw(3),
               c(TRUE, FALSE, NA), letters, c(NA_complex_, 3+7i),
               list(NULL, TRUE, list(k = 1)), list(new.env(), 1L), expression(a, b + b),
               list(quote(a), quote(x + 1), stats::median), list(factor("a"), 1i))
items <- list()
for (v in values) {
    x <- list(section = list(title = "Name", tag = 1L), data = v)
    for (i in seq_along(v)) {
        items[[length(items) + 1L]] <- list(x, "data", i)
        items[[length(items) + 1L]] <- list(x, 2L, as.double(i))
    }
}
g <- compare(profile, items, "native", native = TRUE)
stopifnot(identical(explain(g)$kind, c("list_read", "list_read", "list_create")))
for (f in list(function() list(), function() list(a = 1, NULL, 3L, z = list()),
               function() list(NULL, NULL), function() list("a b" = TRUE, a = 1, a = 2L),
               function() list(first = list(second = list(leaf = 1i))))) {
    compare(f, list(list()), "native", native = TRUE)
}
# The names and data from one return value must never leak to the next call.
g <- compile_r(function(x) list(left = x, right = x), "native")
base <- list(inner = c(4, 5))
a <- g(base)
names(a)[1] <- "changed"
a[[1]]$inner[1] <- 100
stopifnot(identical(g(base), list(left = base, right = base)),
          identical(a$right, base), identical(base$inner, c(4, 5)))
f <- function(x) list(original = x, name = x$thing, value = x[["thing"]])
compare(f, list(list(list(thing = "v")), list(list(thing = NULL)),
                list(list(thing = TRUE, thing = FALSE)),
                list(list(things = 1)), list(list(other = 6)), list(list()),
                list(data.frame(thing = 1:4)), list(pairlist(thing = 2)),
                list(structure(list(thing = 7), custom = pi))))
compare(function(x, key) x[[key]],
        list(list(c(a = 1, b = 2), "b"), list(list("\u03c0" = TRUE), "\u03c0"),
             list(structure(list(1, 2), names = c(NA, "NA")), "NA"),
             list(list(a = 1), character()), list(list(), "none"),
             list(list(more = TRUE), "mo"), list(letters, 1:2),
             list(list(k = list(a = 3)), c("k", "a"))))
compare(function(x) x$`a name`$value,
        list(list(list("a name" = list(value = 1))), list(1:3), list(data.frame(a = 1))))
local({
    old <- options(warnPartialMatchDollar = TRUE)
    on.exit(options(old))
    compare(function(x) x$val, list(list(list(value = 7)), list(list(val = 3)),
                                    list(list(value = 7, valid = FALSE))))
})
# Avoid speculating across class dispatch, masks or lazy syntax.
`$.class_read_r2c` <- function(x, name) paste("method", name)
special <- structure(list(value = 99L), class = "class_read_r2c")
g <- compare(function(x) list(x$value, x[["value"]]), list(list(special)))
stopifnot(execution_stats(g)[["fallbacks"]] == 1)
local({
    list <- function(...) base::list(masked = TRUE, args = base::list(...))
    f <- function(x) list(x, x, label = x)
    g <- compile_r(f)
    stopifnot(identical(f(1), g(1)), execution_stats(g)[["fallbacks"]] == 1)
})
compare(function(...) list(..., "end"), list(list(), list(1, 2, tag = "x")))
compare(function(x) list(1, , x), list(list(3)))
compare(function(x) list(quote(x), substitute(x)), list(list(3)))
compare(function(x) list(x), list(list(), list(NULL), list(7)))
local({
    e <- new.env(parent = baseenv())
    reads <- 0L
    makeActiveBinding("read", function(value) {
        reads <<- reads + 1L
        list(field = reads)
    }, e)
    run <- compile_r("list(read$field, read$field)")
    stopifnot(identical(run(e), list(1L, 2L)), reads == 2L,
              execution_stats(run)[["fallbacks"]] == 1)
})
