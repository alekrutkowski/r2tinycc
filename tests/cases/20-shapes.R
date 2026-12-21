# One numeric input has unambiguous labels across all element-wise stages.
# Compare singleton shapes as well as arrays, duplicated names, missing
# names, dimension names and names on the dimension names themselves.
shapes <- function(x) {
    n <- length(x)
    keys <- rep_len(c("x", NA_character_, "x", "\u03b1", ""), n)
    list(structure(x, names = keys),
         matrix(x, n, 1L), matrix(x, 1L, n, dimnames = list(row = "x", col = keys)),
         array(x, c(1L, n, 1L), list(batch = "t", id = keys, trial = NULL)),
         array(x, n))
}
make_inputs <- function(values) {
    lapply(unlist(lapply(values, shapes), recursive = FALSE), list)
}
values <- list(1:5, as.double(1:5), c(TRUE, FALSE, TRUE, FALSE, TRUE),
               -1 / Inf, 0, 1L, TRUE, c(0, -1 / Inf, 1, 4))
labelled <- make_inputs(values)
a <- matrix(1:4, nrow = 2L)
names(a) <- letters[1:4]
extra <- lapply(list(structure(1:5, units = "km"), a,
    array(c(TRUE, FALSE), 2, list(direction = c("in", "out"))),
    array(1:4, 4L, list(letters[1:4])), matrix(numeric(), 0, 2),
    array(1L, c(0L, 3L, 2L)), structure(integer(), names = character()),
    structure(c(NA_real_, 1, NaN, Inf), names = letters[1:4]),
    matrix(c(1L, NA_integer_, 3L, .Machine$integer.max), 2L),
    stats::ts(c(1, 3)), factor(c("A", "B")), as.Date("2001-01-01")), list)
for (f in list(function(x) +x, function(x) -x, function(x) x + 1,
               function(x) 1L - x, function(x) x * x, function(x) x / 2,
               function(x) x^2, function(x) 2^x, function(x) x %% 2L,
               function(x) abs(x), function(x) sqrt(x), function(x) !x,
               function(x) x == x, function(x) 1L < x, function(x) x | FALSE,
               function(x) !(x < 3L) & (x > 0),
               function(x) { y <- x - 1; z <- y * y; z + 2 },
               function(x) { a <- x + 1L; b <- x - 1L; a * b },
               function(x) { a <- x >= 1; b <- x < 5; a & b })) {
    compare(f, labelled, "native", native = TRUE)
    compare(f, extra)
}
for (op in c("sin", "log1p", "sinh", "asin", "tan", "expm1", "tanh", "atan")) {
    f <- function(x) NULL
    body(f) <- call(op, as.name("x"))
    compare(compiler::cmpfun(f), make_inputs(list(-1 / Inf, c(0, -1 / Inf))))
}
zs <- make_inputs(list(c(0i, 1i, 1+0i, 3-4i), 1-1i, complex()))
for (nm in c("Re", "Im", "Mod", "Arg", "Conj")) {
    f <- function(x) NULL
    body(f) <- call(nm, as.name("x"))
    compare(f, zs, "native", native = TRUE, tol = 2e-14)
}
# Two inputs may disagree on labels, lengths or dimensions. In particular
# multiplication of non-conformable arrays must still fail.
pairs <- list(
    list(c(a = 1, b = 2), c(X = 5, Y = 6)),
    list(matrix(1:4, 2), matrix(5:8, 1)), list(c(a = 1), 1:5),
    list(matrix(1, 1L), 1:4), list(matrix(1:4, 2), c(5, 6)),
    list(structure(1:4, class = "r2c_scale"), 2))
compare(function(x, y) x * y, pairs)
compare(function(x, y) { z <- x + y; w <- z * z; w }, pairs)
# Copying shape must not allow edits through the returned names to
# mutate the original array or the names held by another result.
m <- matrix(1:4, 2L, dimnames = list(c("u", "v"), c("X", "Y")))
fun <- compile_r(function(x) x * x + 2, "native")
first <- fun(m)
second <- fun(m)
dimnames(first)[[1L]][1L] <- "changed"
stopifnot(identical(rownames(m), c("u", "v")), identical(dimnames(m), dimnames(second)),
          identical(second, m * m + 2))
