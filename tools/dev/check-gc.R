# Run in a disposable Rscript session. Compile before enabling the GC stress
# mode so this targets generated code, its constant pool and R protection.
library(r2tinycc)
f <- compile_r(function(x) {
    total <- 0
    out <- numeric(length(x))
    for (i in seq_along(x)) {
        total <- total + x[i]
        out[i] <- total
    }
    out
})
g <- compile_r(function(x) {
    squared <- x * x
    adjusted <- squared + 3
    sum(adjusted)
})
extract <- compile_r(function(x, i) x[[i]])
edit <- compile_r(function(x, value) {
    x$section$value <- value
    x$section$edited <- TRUE
    x
})
edit_at <- compile_r(function(x, i, value) { x$section[[i]] <- value; x })
revisit <- compile_r(function(x) {
    x$section$value <- 1
    x$other$value <- 2
    x[[1L]]$edited <- TRUE
    x
}, "native")
describe <- compile_r(function(x) {
    list(data = x$section$value, nested = list(x$other$edited, NULL, x[["section"]]))
})
fields <- compile_r(function(x) lapply(x, function(item) item$section$value))
flags <- compile_r(function(x) vapply(x, function(it) it$section$edited, logical(1)))
sizes <- compile_r(function(x) vapply(x, length, integer(1)))
fill_section <- compile_r(function(x, indices, values) {
    for (i in seq_along(indices)) x$section[[indices[i]]] <- values[[i]]
    x
})
section <- list(value = 0, edited = FALSE)
original <- list(section = section, other = section)
component <- compile_r(function(z) Conj(z))
missing <- compile_r(function(x) is.na(x), "native")
transform_array <- compile_r(function(x) { a <- x + 1; b <- a * a; b }, "native")
fill_int <- compile_r(function(x) {
    y <- integer(length(x))
    for (i in seq_along(x)) y[[i]] <- i + x[[i]]
    y
})
fill_bool <- compile_r(function(x) {
    y <- logical(length(x))
    for (i in seq_along(x)) y[i] <- is.na(x[i])
    y
}, "native")
bad_count <- compile_r(function(x) sum(!is.finite(x)), "native")
labelled <- array(c("ok", NA_character_, "NA", ""), c(2L, 2L),
                  dimnames = list(c("a", "b"), c("A", "B")))
labelled_values <- matrix(1:4, 2L, dimnames = dimnames(labelled))
nonfinite <- c(1i, complex(real = NA_real_, imaginary = Inf), NaN, 0)
factory <- compile_r(function(scale) function(x) x * scale, nested = TRUE)
fft <- compile_package("stats", "fft")[[1L]]
strings <- compile_r(function(n) character(n))
run <- compile_r("out <- numeric(length(x)); for(i in seq_along(x)) out[i] <- x[i] + 1; out")
x <- c(1.25, 2.5, 3.125)
z <- complex(real = x, imaginary = rev(x))
e <- new.env(parent = baseenv())
e$x <- x
items <- list(as.raw(1:3), z, expression(a + b), c(NA, FALSE), list(x = x), NULL, e)
expected_fft <- stats::fft(z)
expected <- sum(x * x + 3)
exercise <- function() {
    stopifnot(identical(f(x), cumsum(x)), identical(g(x), expected),
              identical(f(c(3, 5, NA_real_)), c(3, 8, NA_real_)),
              identical(component(z), Conj(z)), identical(fft(z), expected_fft),
              identical(missing(labelled), is.na(labelled)),
              identical(transform_array(labelled_values), (labelled_values + 1)^2),
              identical(fill_int(1:4), 2L * 1:4),
              identical(fill_int(c(1L, 3L, NA_integer_)), c(2L, 5L, NA_integer_)),
              identical(fill_bool(c(NA_real_, 1, NaN, Inf)), c(TRUE, FALSE, TRUE, FALSE)),
              identical(missing(nonfinite), is.na(nonfinite)),
              identical(bad_count(nonfinite), sum(!is.finite(nonfinite))),
              identical(factory(4)(x), x * 4), identical(strings(10), character(10)),
              identical(run(e), x + 1), identical(e$out, x + 1))
    for (i in seq_along(items)) {
        stopifnot(identical(extract(items, i), items[[i]]))
        value <- items[[i]]
        a <- edit(original, value)
        b <- edit_at(original, "value", value)
        stopifnot(identical(describe(a), list(data = value, nested = list(FALSE, NULL, a$section))))
        stopifnot(identical(a$section$value, value), a$section$edited,
                  identical(b$section$value, value), identical(b$other, section),
                  identical(original$section$value, 0), !section$edited)
    }
    stopifnot(execution_stats(edit)[["list_copies"]] > 0)
    branches <- revisit(original)
    stopifnot(identical(branches$section, list(value = 1, edited = TRUE)),
              identical(branches$other, list(value = 2, edited = FALSE)),
              identical(original$other, section), identical(original$section, section))
    batch <- list(a = original, b = edit(original, x))
    stopifnot(identical(fields(batch), list(a = 0, b = x)),
              identical(flags(batch), c(a = FALSE, b = TRUE)),
              identical(sizes(items), vapply(items, length, integer(1))))
    for (values in list(c("a", "b"), z, x, as.raw(c(1, 2)), list(e, x),
                        list("delete", NULL))) {
        filled <- fill_section(original, c(2L, 1L), values)
        stopifnot(identical(filled$section$edited, values[[1L]]),
                  identical(filled$section$value, values[[2L]]),
                  identical(original$other, section), identical(original$section, section))
    }
    stopifnot(execution_stats(g)[["fused"]] > 0)
}
exercise()
exercise()
local({
    on.exit(gctorture(FALSE))
    gctorture2(5L)
    for (i in seq_len(6)) exercise()
    gctorture(TRUE)
    exercise()
})
stopifnot(identical(x, c(1.25, 2.5, 3.125)))
cat("Generated kernels, package calls and nested templates passed GC stress.\n")
