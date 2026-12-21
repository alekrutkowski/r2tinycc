# Run the same suite from R CMD check and a source checkout.
library(r2tinycc)
if (!dir.exists("cases") && dir.exists("tests/cases")) {
    case_dir <- "tests/cases"
} else case_dir <- "cases"

# Keep the call shape identical, including the function name observed by
# match.call(). Retain the ordering of conditions as well as result visibility.
observe <- function(target, args, seed = NULL) {
    if (!is.null(seed)) set.seed(seed)
    events <- list()
    record <- function(e) {
        # The byte-code VM and the interpreter attach different internal
        # subclasses to missing-argument errors. Compare their public contract.
        classes <- if (inherits(e, "missingArgError")) "missingArgError" else class(e)
        events[[length(events) + 1L]] <<- list(classes, conditionMessage(e))
    }
    out <- tryCatch(withCallingHandlers(
        withVisible(do.call("target", args)),
        warning = function(w) { record(w); invokeRestart("muffleWarning") },
        message = function(m) { record(m); invokeRestart("muffleMessage") }
    ), error = function(e) { record(e); list(failed = TRUE) })
    list(out = out, events = events, rng = if (!is.null(seed)) .Random.seed)
}

tally <- new.env(parent = emptyenv())
tally$cases <- tally$groups <- 0L

same_zero_signs <- function(x, y) {
    if (length(x) != length(y)) return(FALSE)
    if (is.object(x) || is.object(y)) return(TRUE)
    both <- which(x == 0 & y == 0)
    identical(1 / x[both], 1 / y[both])
}

same <- function(f, g, args = list(), tol = 0, seed = NULL, label = NULL) {
    a <- observe(f, args, seed)
    b <- observe(g, args, seed)
    x <- a$out$value
    y <- b$out$value
    if (tol > 0 && is.double(x) && is.double(y) &&
        identical(attributes(x), attributes(y)) &&
        identical(is.na(x), is.na(y)) && identical(is.nan(x), is.nan(y)) &&
        identical(is.infinite(x), is.infinite(y)) &&
        same_zero_signs(x, y) &&
        isTRUE(all.equal(x, y, tolerance = tol, check.attributes = TRUE))) {
        b$out$value <- x
    }
    if (!identical(a, b, num.eq = FALSE)) {
        print(list(original = a$out, transpiled = b$out, events = list(a$events, b$events)))
        print(explain(g))
        print(execution_stats(g))
        print(args)
        stop("Differential failure in ", label, " ", deparse1(body(f)), "\n",
             paste(all.equal(a, b), collapse = "\n"))
    }
    tally$cases <- tally$cases + 1L
    invisible(b$out$value)
}

compare <- function(f, inputs, mode = "auto", tol = 0, seed = NULL, native = FALSE) {
    g <- compile_r(f, mode)
    stopifnot(identical(environment(f), environment(g)),
              identical(formals(f), formals(g)))
    for (args in inputs) same(f, g, args, tol, seed)
    if (native) {
        stats <- execution_stats(g)
        stopifnot(stats[["kernels"]] > 0, stats[["evaluations"]] == 0,
                  stats[["fallbacks"]] == 0)
    }
    invisible(g)
}

fails <- function(expr, pattern = NULL) {
    e <- tryCatch({force(expr); NULL}, error = identity)
    stopifnot(inherits(e, "error"))
    if (!is.null(pattern)) stopifnot(grepl(pattern, conditionMessage(e), fixed = TRUE))
}

for (path in sort(list.files(case_dir, pattern = "\\.R$", full.names = TRUE))) {
    cat("Running", basename(path), "\n")
    sys.source(path, envir = new.env(parent = environment()))
    tally$groups <- tally$groups + 1L
}
cat(tally$cases, "differential comparisons in", tally$groups, "groups\n")
# A checkout or archive with silently omitted case files must fail too.
# Leave room for optional integrations on a minimal R installation.
stopifnot(tally$groups >= 20L, tally$cases >= 9500L)
