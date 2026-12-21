# Nontrivial imperative programs, including writes that must be rolled back
# on a late guard failure. Run both the unboxed and tagged paths.
set.seed(701)
clean <- lapply(list(numeric(), 1, 1:21, rep(0, 37), stats::rnorm(80),
                     as.double(1:10), -5:5, c(-0, 1, -2, 2.5)), list)
all_inputs <- c(clean, lapply(list(c(2, 3, 5, NA_real_), c(NaN, -Inf),
    c(a = 3, b = 4), c(1L, 3L, NA_integer_), "abc", 1i, 1:3 > 2L,
    c(2^1023, 2^1023), list(1, 3), factor(letters[1:3])), list))

energy <- function(x) {
    total <- 0
    for (i in seq_along(x)) total <- total + x[i] * x[i]
    total
}
compiled <- compare(energy, clean, mode = "native", native = TRUE)
stopifnot(execution_stats(compiled)[["specialized"]] > 0)
compiled <- compare(energy, all_inputs)
stopifnot(execution_stats(compiled)[["fallbacks"]] > 0)

compare(function(x) {
    s <- 0
    for (v in x) s <- 0.875 * s + v
    list(s = s, last = v)
}, all_inputs)

compare(function(x) {
    n <- length(x)
    out <- numeric(n)
    for (i in seq_len(n)) out[[i]] <- x[[i]]^2 + 0.5
    out
}, clean, "native", native = TRUE)

compare(function(x) {
    z <- numeric(length(x))
    for (i in seq_along(x)) {
        d <- x[i] - 1
        z[i] <- d * d
    }
    z
}, all_inputs)

compare(function(x) {
    s <- 0
    for (i in seq_len(length(x))) {
        d <- x[i] - 2
        s <- s + d * d
    }
    list(s, i, if (exists("d", inherits = FALSE)) d else NULL)
}, all_inputs)

compare(function(x) {
    out <- x
    for (i in seq_along(x)) out[i] <- out[i] + 1
    list(out = out, x = x)
}, all_inputs)

compare(function(x) {
    z <- numeric(length(x))
    for (i in seq_along(x)) {
        z[i] <- x[i] * 2
        z[i] <- z[i] + 1
    }
    z
}, clean, "native", native = TRUE)

compare(function(x) {
    if (length(x) < 2L) return(x)
    z <- numeric(length(x))
    z[1] <- x[1]
    for (i in 2:length(x)) z[i] <- z[i - 1L] * 0.5 + x[i]
    z
}, all_inputs)

compare(function(x) {
    a <- 0
    for (i in seq_along(x)) {
        if (x[i] < 0) next
        if (a > 20) break
        a <- a + x[i]
    }
    a
}, clean, "native", native = TRUE)

compare(function(n) {
    x <- 1
    i <- 0L
    while (i < n) {
        i <- i + 1L
        if (i %% 2L == 0L) next
        x <- x * i
    }
    x
}, lapply(list(-3, 0, 1, 5L, 6, 9L, 23), list), "native", native = TRUE)

compare(function(n) {
    x <- 0L
    repeat {
        x <- x + 1L
        if (x >= n) break
    }
    x
}, lapply(list(-2, 0L, 1, 9L, 70000L), list), "native", native = TRUE)

compare(function(a, b) {
    s <- 0
    for (idx in a:b) {
        s <- s + idx
        idx <- 99
    }
    list(s, idx)
}, list(list(5, 1), list(-1L, -5L), list(3, 3), list(10.2, 1.1),
        list(5, 12.5), list(NA, 2), list(1:2, 3)))

compare(function(x) {
    for (i in seq_along(x)) {
        if (x[i] < 0) return(i)
    }
    NA_integer_
}, all_inputs)

# A private write must be discarded if a later read goes out of bounds.
# Running the fallback on a partially modified x would increment twice.
compare(function(x) {
    for (i in seq_len(length(x) + 1L)) x[i] <- x[i] + 1
    x
}, clean)

compare(function(x) {
    s <- 0L
    for (i in seq_along(x)) s <- s + x[i]
    s
}, list(list(c(.Machine$integer.max, 1L)), list(c(0L, 12L, 1L)),
        list(1:70000), list(c(2L, NA_integer_))))

matrices <- lapply(list(matrix(1:20, 4), matrix(stats::rnorm(20), 5),
                        matrix(numeric(), 0, 2), matrix(5, 1, 1)), list)
compare(function(m) {
    s <- 0
    for (j in seq_len(ncol(m))) {
        for (i in seq_len(nrow(m))) s <- s + m[i, j]
    }
    s
}, matrices, "native", native = TRUE)
compare(function(m) {
    out <- m
    for (j in seq_len(ncol(m))) {
        for (i in seq_len(nrow(m))) out[i, j] <- m[i, j] + i - j
    }
    list(out = out, original = m)
}, c(matrices, list(list(matrix(1:4, 2, dimnames = list(letters[1:2], NULL))),
                    list(matrix(c(1, NA_real_, Inf, 2), 2)))))

# A data-dependent subscript must be checked before computing an address.
compare(function(x, key) {
    out <- numeric(length(key))
    for (i in seq_along(key)) out[i] <- x[key[i]]
    out
}, lapply(list(c(3L, 2L, 1L), 0L, -1L, 4, 1.2, NA_integer_, 1e100, TRUE),
          function(key) list(c(2, 4, 8), key)))

# No accidental writes to an argument shared by the caller.
x <- as.double(1:10)
saved <- x + 0
g <- compile_r(function(x) {
    for (i in seq_along(x)) x[i] <- x[i] * 3
    x
})
stopifnot(identical(g(x), saved * 3), identical(x, saved))

# A bad intermediate must still warn even if later iterations replace it.
compare(function(x) {
    a <- 0
    for (j in seq_along(x)) a <- sqrt(x[j])
    a
}, list(list(c(-2, 1, 4)), list(c(-3, -1, 9))))
compare(function(x) {
    a <- 0
    for (j in seq_along(x)) a <- log(x[j])
    a
}, list(list(c(1, -2, 4))))
