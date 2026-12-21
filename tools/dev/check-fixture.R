# Install tools/dev/fixture with R CMD INSTALL --clean before running.
library(r2tinycc)
stopifnot(requireNamespace("r2cfixture", quietly = TRUE))
dll <- package_dlls("r2cfixture")
symbols <- package_routines("r2cfixture")
print(dll)
print(symbols[, 1:4])
stopifnot(nrow(dll) == 1L, !dll$dynamic_lookup, dll$registered == 4L,
          file.exists(dll$path), length(unique(symbols$interface)) == 4L)
functions <- compile_package("r2cfixture", getNamespaceExports("r2cfixture"))
for (input in list(numeric(), 1:10, seq(-3, 5, length.out = 71))) {
    for (name in names(functions)) {
        f <- getExportedValue("r2cfixture", name)
        g <- functions[[name]]
        stopifnot(identical(f(input), g(input)))
    }
}
stopifnot(execution_stats(functions$running_twice)[["specialized"]] > 0,
          !"package:r2cfixture" %in% search())

# The signature is known because this fixture is part of this test. Never
# infer native argument types from a registration table's arity.
symbol <- native_symbol("r2cfixture", "double_it")
direct <- compile_r(function(x) .Call(symbol, as.double(x)))
stopifnot(identical(direct(1:4), c(2, 4, 6, 8)),
          identical(direct(numeric()), numeric()))
invisible(gc())
stopifnot(identical(direct(c(4, 5)), c(8, 10)))
cat("All four registered interfaces and the explicit symbol passed.\n")
