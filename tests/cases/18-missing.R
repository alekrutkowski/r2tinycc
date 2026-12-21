# All four predicates have distinct semantics, including mixed complex
# values for which both is.na() and is.infinite() can be true.
real <- c(-1 / Inf, 0, NA_real_, NaN, -Inf, Inf, .Machine$double.xmin,
          .Machine$double.xmax, 5, -12)
pairs <- complex(real = rep(real, each = length(real)),
                 imaginary = rep(real, length(real)))
inputs <- lapply(list(
    NULL, numeric(), complex(), integer(), logical(), character(), raw(),
    real, pairs, 0, NA_real_, NA_integer_, FALSE, NA, NA_complex_,
    c(TRUE, FALSE, NA), c(0L, 1L, NA_integer_, -.Machine$integer.max),
    c("a", "NA", NA_character_, "NaN", "Inf", "", "\u03b1"), as.raw(0:255),
    1:32, as.double(1:10),
    structure(real, units = "drop", names = letters[1:10]),
    structure(letters[1:10], names = rev(letters[1:10])),
    structure(integer(), names = character()),
    matrix(real, 2, dimnames = list(c("a", "b"), letters[1:5])),
    array(pairs, c(2, 5, 10)), array(c(TRUE, NA), 2, list(c("one", "two"))),
    matrix(NA_character_, 0, 3, dimnames = list(NULL, letters[1:3]))
), list)
special <- lapply(list(
    data.frame(a = c(1, NA)), list(1, NULL, NA_character_), factor(c(NA, "a")),
    as.Date("2001-01-01") + c(NA, 2), stats::ts(c(1, NA_real_)),
    structure(c(1, 2), class = "special_missing")
), list)
is.na.special_missing <- function(x) rep(TRUE, length(x))
for (nm in c("is.na", "is.nan", "is.finite", "is.infinite")) {
    for (op in c("mask", "!", "any", "all", "sum", "count-other")) {
        f <- function(x) NULL
        call <- call(nm, as.name("x"))
        body(f) <- switch(op, mask = call, "count-other" = call("sum", call("!", call)),
                          call(op, call))
        g <- compare(f, inputs, "native", native = TRUE)
        stopifnot(identical(explain(g)$kind, "predicate"))
        compare(f, special)
    }
}
compare(function(x) anyNA(x), inputs, "native", native = TRUE)
compare(function(x) anyNA(x), special)
compare(function(x) if (anyNA(x)) "missing" else "present", inputs, "native", native = TRUE)
compare(function(x) if (is.na(x)) 0 else x, inputs)
compare(function(x) if (any(!is.finite(x))) 0 else 1, inputs, "native", native = TRUE)

# Test the raw, indexed value before finite arithmetic. Do not lose the
# bounds checks, skip legitimate NA propagation, or reuse an unchecked read.
numbers <- list(1:23, rep(NA_real_, 5), integer(), numeric(), real, c(TRUE, FALSE, NA),
                c(NA_integer_, 2L), c(1, NaN, 2, NA_real_, -3), c(-Inf, Inf, 5))
nums <- lapply(numbers, list)
for (nm in c("is.na", "is.nan", "is.finite", "is.infinite")) {
    f <- function(x) NULL
    body(f) <- substitute({
        n <- 0L
        for (i in seq_along(x)) if (PRED) n <- n + 1L
        n
    }, list(PRED = call(nm, quote(x[[i]]))))
    compare(f, nums, "native", native = TRUE)
}
finite_sum <- function(x) {
    total <- 0
    for (i in seq_along(x)) {
        if (!is.finite(x[i])) next
        total <- total + x[i]
    }
    total
}
compare(finite_sum, nums, "native", native = TRUE)
compare(function(x) {
    out <- numeric(length(x))
    for (i in seq_along(x)) {
        if (is.na(x[i])) out[i] <- 0 else out[i] <- x[i]
    }
    out
}, nums)
compare(function(x) {
    total <- 0
    for (i in seq_along(x)) if (is.na(x[i])) total <- total + x[i]
    total
}, nums)
compare(function(x) {
    for (i in seq_len(length(x) + 1L)) if (is.na(x[i])) last <- i
    last
}, nums)
compare(function(x) {
    s <- 0
    for (j in seq_len(ncol(x))) {
        for (i in seq_len(nrow(x))) if (is.finite(x[i, j])) s <- s + x[i, j]
    }
    s
}, list(list(matrix(real, 2)), list(matrix(c(1L, NA_integer_), nrow = 2))),
"native", native = TRUE)
local({
    is.na <- function(x) rep(FALSE, length(x))
    f <- function(x) sum(is.na(x))
    g <- compile_r(f)
    stopifnot(identical(g(real), f(real)), execution_stats(g)[["fallbacks"]] == 1)
})
