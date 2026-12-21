# Namespaces are our library owners. Exercise real wrappers for each interface
# without depending on undocumented C signatures or dynamic symbol lookup.
exports <- c("fft", "median", "rnorm", "dnorm", "kmeans", "D", "optimize")
originals <- lapply(exports, function(n) getExportedValue("stats", n))
names(originals) <- exports
attached <- search()
compiled <- compile_package("stats", exports)
stopifnot(identical(names(compiled), exports), identical(search(), attached))
for (nm in exports) {
    stopifnot(identical(environment(compiled[[nm]]), environment(originals[[nm]])),
              identical(formals(compiled[[nm]]), formals(originals[[nm]])),
              identical(getExportedValue("stats", nm), originals[[nm]]))
}
routines <- package_routines("stats")
libs <- package_dlls("stats")
stopifnot(nrow(libs) >= 1, all(file.exists(libs$path)),
          sum(libs$registered) == nrow(routines),
          is.logical(libs$dynamic_lookup), nrow(package_dlls("r2tinycc")) == 0L)
stopifnot(is.data.frame(routines), nrow(routines) > 0L,
          all(file.exists(routines$path)), all(nzchar(routines$dll)),
          all(c(".C", ".Call", ".Fortran", ".External") %in% routines$interface))
for (kind in unique(routines$interface)) {
    row <- routines[match(kind, routines$interface), ]
    symbol <- native_symbol("stats", row$name, kind, dll = row$dll)
    stopifnot(inherits(symbol, "NativeSymbolInfo"),
              identical(symbol$name, row$name),
              identical(symbol$dll[["path"]], row$path))
}
stopifnot(is.data.frame(package_routines("base")),
          is.data.frame(package_routines("compiler")))
fails(native_symbol("stats", "r2tinycc_does_not_exist"), "No registered")
fails(native_symbol("stats", "unknown", interface = ".Wrong"), "interface")
fails(compile_package("stats", c("fft", "fft")), "distinct")
fails(compile_package("stats", "r2tinycc_does_not_exist"))
fails(compile_package("base", "pi"), "not a function")
helper <- compile_package("stats", "median.default", internal = TRUE)[[1L]]
stopifnot(identical(helper(1:10), stats::median(1:10)))

# .Call, including complex arrays, registered and forced native symbols.
for (x in list(1:8, c(1i, 1 + 1i, 2 - 1i), matrix(1:12, 4), c(3, NA_real_))) {
    for (inv in c(FALSE, TRUE)) same(stats::fft, compiled$fft, list(x, inv))
}
for (x in list(1:4, numeric(), c(NA_real_, 1), stats::rnorm(9))) {
    same(stats::median, compiled$median, list(x))
    same(stats::dnorm, compiled$dnorm, list(x, sd = 2))
}
for (size in list(0L, 1L, 10L, c(1L, 4L))) {
    same(stats::rnorm, compiled$rnorm, list(size, mean = 1.5), seed = 1207L)
}

# C and Fortran implementations are selected by kmeans' own R wrapper.
data <- matrix(c(-1, -2, -3, 5, 6, 8, 1, 0, 0, 7, 9, 6), 6, 2)
for (algorithm in c("Hartigan-Wong", "Lloyd", "MacQueen")) {
    same(stats::kmeans, compiled$kmeans,
         list(data, centers = data[c(1, 5), ], algorithm = algorithm), seed = 604L)
    same(stats::kmeans, compiled$kmeans,
         list(data, centers = 2L, nstart = 3L, algorithm = algorithm), seed = 719L)
}
# .External and .External2 (including an R callback invoked from native code).
same(stats::D, compiled$D, list(expression(x^3 + sin(x)), "x"))
same(stats::optimize, compiled$optimize, list(function(t) (t - 1.2)^2, c(-2, 4)))
compare(stats::acf2AR, list(list(c(1, 0.6, 0.4, 0.2, 0.1))))
compare(stats::loess.smooth, list(list(1:20, sin(1:20), family = "gaussian")))
compare(stats::lm.fit, list(list(cbind(1, 1:8), c(2, 3, 7, 4, 6, 9, 11, 10))))
compare(function(x) stats::sd(x) + stats::median(x), list(list(1:50)))
compare(function(d) {
    model <- stats::lm(y ~ x, data = d)
    stats::coef(model)
}, list(list(data.frame(x = 1:8, y = c(1, 4, 3, 2, 7, 9, 12, 15)))))
compare(function(n) {
    x <- stats::rnorm(n)
    v <- sum(x * x)
    c(v, stats::runif(1))
}, lapply(list(1L, 10L, 25L), list), seed = 35L, tol = 1e-14)
compare(function(x) base::sort(x, decreasing = TRUE), list(list(c(4, 5, 2))))
compare(base::mean, list(list(1:4), list(c(5, NA_real_), na.rm = TRUE)))
compare(base::lapply, list(list(1:5, sqrt), list(list(1, 1:2), length)))
compare(utils::head, list(list(1:10, 4), list(data.frame(x = 1:4), 2)))
compare(Rtinycc::tcc_include_paths, list(list()))
if (requireNamespace("digest", quietly = TRUE)) {
    stopifnot(nrow(package_dlls("digest")) >= 1L)
    compare(digest::digest2int, list(list(letters), list("portable", 123L)))
}
if (requireNamespace("Matrix", quietly = TRUE)) {
    m <- Matrix::Diagonal(4, c(1, 0, -1, 3))
    compare(Matrix::nnzero, list(list(m), list(matrix(1:4, 2))))
    compare(function(x) as.matrix(Matrix::crossprod(x)), list(list(m)))
    stopifnot(nrow(package_routines("Matrix")) > 0L)
}
