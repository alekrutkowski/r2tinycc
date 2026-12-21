# Keep language objects as data when constructing the calls in observe().
as_arg <- function(x) as.call(list(base::quote, x))
single <- function(x) list(as_arg(x))
shared <- new.env(parent = emptyenv())
shared$key <- 19L
symbol <- package_routines("stats")
native <- native_symbol("stats", symbol$name[1], symbol$interface[1], symbol$dll[1])
raw_data <- as.raw(c(0, 1, 128, 255))
nested <- list(id = 1:3, stuff = list(key = "hello", frame = shared), empty = NULL)
d <- data.frame(id = c(1L, 3L), label = factor(c("A", "B")))
d$items <- I(list(1:5, list(5, 6)))
instants <- as.POSIXct("2024-01-02 12:00:00", tz = "UTC") + 0:2
examples <- list(
    NULL, logical(), TRUE, c(TRUE, NA, FALSE), 0L, 1:7, NA_integer_,
    numeric(), 1, c(NA_real_, NaN, Inf, -Inf, 1.5), 1:100000,
    1i, complex(), c(2-5i, -1i, NA_complex_), complex(real = c(NaN, 2), imaginary = 1),
    character(), c("\u03b1", "two words", "", NA_character_), letters, raw(), raw_data,
    list(), list(NULL), list(quote(a), NULL, 1i, 1L), nested, pairlist(a = 1L, b = 2L),
    quote(name), quote(x + 2), expression(), expression(a, b + b, 1L),
    function(x) x, base::sum, base::'if', shared, native$address,
    structure(1:3, names = letters[1:3]), structure(1:4, custom = "units"),
    matrix(raw_data, 2, 2), matrix(letters[1:4], 2, 2),
    array(list(1L, 2, "three", raw_data), dim = c(2L, 1L, 2L)),
    array(1:3, 3L), array(1:24, c(3, 2, 4), dimnames = list(letters[1:3], NULL, NULL)),
    d, factor(c("blue", "red", NA)), ordered(c("medium", "small")),
    as.Date("2001-01-01") + 1:3, instants, as.POSIXlt(instants),
    as.difftime(c(1, 3, 5), units = "hours"), stats::ts(1:4),
    table(c("x", "x", "y")), numeric_version("1.2.0"),
    structure(list(4, 1), class = "r2c_box"), stats::as.formula("y ~ x + z")
)
if (requireNamespace("Matrix", quietly = TRUE)) {
    examples <- c(examples, list(Matrix::Diagonal(3), Matrix::sparseMatrix(
        i = c(1L, 3L), j = c(1L, 3L), x = c(1, 0), dims = c(3, 3))))
}
one <- lapply(examples, single)
# Use an exact comparator even for nested values, attributes, identity of
# environment references, and the difference between a symbol and a string.
compare(function(x) x, one)
compare(function(x) { copy <- x; copy }, one, mode = "native")
compare(function(x) list(type = typeof(x), value = x, attrs = attributes(x)), one)
compare(function(x) invisible(x), one, mode = "runtime")

for (op in c("typeof", "is.null", "is.logical", "is.integer", "is.double",
             "is.numeric", "is.complex", "is.raw", "is.character", "is.list",
             "is.pairlist", "is.language", "is.call", "is.symbol", "is.name",
             "is.environment", "is.expression", "is.function", "is.primitive",
             "is.atomic", "is.matrix", "is.array", "is.object", "isS4",
             "length", "ncol", "nrow")) {
    f <- function(x) NULL
    body(f) <- call(op, as.name("x"))
    g <- compare(f, one)
    stopifnot(execution_stats(g)[["kernels"]] > 0)
}
for (op in c("complex", "numeric", "logical", "integer", "character", "raw",
             "double", "vector_list", "vector_expression", "vector_raw",
             "vector_character", "vector_integer", "vector_numeric")) {
    f <- function(n) NULL
    body(f) <- if (startsWith(op, "vector_")) {
        call("vector", substring(op, 8L), quote(n))
    } else call(op, quote(n))
    g <- compare(f, lapply(list(0, 1L, 2.5, 8, 24L, -2, NA_integer_, FALSE,
                                TRUE, "4", numeric(), c(1, 2)), list))
    stopifnot(execution_stats(g)[["kernels"]] >= 4L)
}
compare(function(x) vector("list", length(x)), one)
compare(function(x) character(length(x)), one)

payloads <- list(1:5, as.double(1:5), c(TRUE, NA), c(2i,NA_complex_),
                 raw_data, c("", NA, "test"), list(NULL, shared, 1i),
                 expression(a + b, z), list(1:4, nested), list(native$address))
for (f in list(function(x, i) x[i], function(x, i) x[[i]])) {
    good <- lapply(payloads, function(x) list(as_arg(x), 1L))
    compare(f, good, mode = "native", native = TRUE)
    all <- c(payloads, list(NULL, character(), shared, d, nested, matrix(1:6, 2),
                            c(first = 1, second = 2), factor(c("a", "b"))))
    for (i in list(0, -1, 1, 2L, NA_integer_, 1.25, 100000L, c(1L,2L), "id",
                   TRUE, FALSE, NULL)) {
        compare(f, lapply(all, function(x) list(as_arg(x), i)))
    }
}
compare(function(x) { y <- x[[1L]]; y[1] <- -1; list(x, y) },
        list(list(list(c(2, 3))), list(list(list(1L, "a")))))
compare(function(x) if (x[[1]]) "yes" else "no",
        lapply(list(list(NA), list("nonsense"), list(1:2), list(1L), list(TRUE)), list))

for (op in c("Re", "Im", "Mod", "Arg", "Conj")) {
    f <- function(x) NULL
    body(f) <- call(op, quote(x))
    complex_input <- list(complex(), 1i, 2-1i, c(0+0i, -1+0i, 1i, 3-4i),
                          complex(real = -3:5, imaginary = 2:10))
    compare(f, lapply(complex_input, list), "native", tol = 2e-14, native = TRUE)
    compare(f, lapply(c(complex_input, list(c(NA_complex_, 1i, Inf+1i),
        c(phase = 1i), matrix(1:4 + 0i, 2), 1:5, "invalid")), list), tol = 2e-14)
}
# Objects that carry a resource or reference must survive a round trip.
local({
    con <- rawConnection(raw_data)
    on.exit(close(con))
    f <- compile_r(function(x) { y <- x; y })
    stopifnot(identical(con, f(con)), identical(readBin(f(con), "raw", 4), raw_data),
              identical(f(shared), shared), identical(f(native$address), native$address))
})
