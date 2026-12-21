# Translation coverage of the available exports. This script never calls the
# translated functions. Run comparison.R and package-integration.R for results.
library(r2tinycc)
pkgs <- commandArgs(trailingOnly = TRUE)
if (!length(pkgs)) {
    pkgs <- c("base", "stats", "utils", "methods", "graphics", "grDevices",
              "tools", "compiler", "parallel", "splines", "lattice", "nlme",
              "MASS", "Matrix", "mgcv", "survival", "Rtinycc", "digest",
              "data.table", "dplyr", "vctrs", "Rcpp", "stringr", "ggplot2",
              "rlang", "jsonlite", "collapse", "zoo", "xts", "xml2")
}
link <- identical(Sys.getenv("R2TINYCC_LINK"), "yes")
total <- failed <- 0L
for (pkg in pkgs) {
    if (!requireNamespace(pkg, quietly = TRUE)) next
    ns <- asNamespace(pkg)
    names <- sort(getNamespaceExports(ns))
    n <- kernels <- dispatch <- 0L
    for (name in names) {
        if (exists(name, ns, inherits = FALSE) && bindingIsActive(name, ns)) next
        value <- tryCatch(getExportedValue(pkg, name), error = function(e) NULL)
        if (!is.function(value) || typeof(value) == "special") next
        n <- n + 1L
        tryCatch({
            p <- transpile(value)
            kernels <- kernels + any(p$plan$kind %in% c("loop", "vector", "reduction"))
            dispatch <- dispatch + any(p$plan$kind == "dispatch")
            if (link) {
                f <- compile_r(p)
                stopifnot(is.function(f))
            }
        }, error = function(e) {
            failed <<- failed + 1L
            cat("FAIL", pkg, name, conditionMessage(e), "\n")
        })
        if (link && n %% 200L == 0L) invisible(gc())
    }
    total <- total + n
    cat(sprintf("%-18s %5d functions %4d with numerical kernels %4d with dispatch\n",
                pkg, n, kernels, dispatch))
    flush.console()
}
cat(total, "functions,", failed, "failures, linking:", link, "\n")
stopifnot(failed == 0L)
