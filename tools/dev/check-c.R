# Independent C front end for representative translation units. No shared
# library is produced. Run on a machine with a C compiler and R headers.
# Rscript --vanilla tools/dev/check-c.R [cc|gcc|clang|path-to-compiler]
library(r2tinycc)
argv <- commandArgs(trailingOnly = TRUE)
cc <- if (length(argv)) argv[1L] else "cc"
if (length(argv) > 1L || !nzchar(Sys.which(cc))) stop("A C compiler is required.")
examples <- list(
    constant = function() NULL,
    conditional = function(flag) if (flag) 3 else 4,
    computed = function(x, y) sqrt(x * x + y * y),
    scalar = function(x) atan2(-x, -1),
    math = function(x) sin(x + 1) - cos(x),
    summary = function(x) mean(x + 1),
    fused = function(x) { center <- x - 1; sq <- center * center; sum(sq) },
    branches = function(x) { a <- x + 1; b <- x - 1; a * b },
    reused = function(x) {
        y <- numeric(length(x))
        for (i in seq_along(x)) y[i] <- x[i] + 1
        y
    },
    flags = function(x) {
        ok <- logical(length(x))
        for (i in seq_along(x)) ok[i] <- is.finite(x[i])
        ok
    },
    ordinal = function(x) {
        y <- integer(length(x))
        for (i in seq_along(x)) y[[i]] <- i
        y
    },
    indexed = function(x) {
        s <- 0
        for (i in seq_along(x)) s <- s + x[i] * x[i]
        s
    },
    until = function(n) { i <- 0; while (i < n) i <- i + 1; i },
    repeated = function(n) { i <- 0; repeat { i <- i + 1; if (i > n) break }; i },
    complex = function(z) Conj(z),
    subset = function(x, i) x[i],
    query = function(x) is.list(x),
    missing = function(x) is.na(x),
    nan_count = function(x) sum(is.nan(x)),
    bad_values = function(x) any(!is.finite(x)),
    any_missing = function(x) anyNA(x),
    skip = function(x) {
        s <- 0L
        for (i in seq_along(x)) if (is.infinite(x[[i]])) s <- s + 1L
        s
    },
    dimensions = function(x) nrow(x),
    literal_list = function(x) list(value = x, literals = list(NULL, 3)),
    list_read = function(x, i) x$meta[[i]],
    list_write = function(x, v) { x$left$value <- v; x$left$ok <- TRUE; x },
    revisit = function(x) { x$a$k <- 1; x$b$k <- 2; x[[1L]]$z <- 3; x },
    list_loop = function(x, at) { for (i in at) x$flags[[i]] <- TRUE; x },
    dual_loop = function(x, v) { for (i in seq_along(v)) x[[i]] <- v[[i]]; x },
    list_map = function(x) vapply(x, function(item) item$left$value, numeric(1)),
    length_map = function(x) lapply(x, length),
    default = function(x, value = i) { for (i in seq_along(x)) x[i] <- value; x },
    caller = function(x) stats::median(x),
    native = stats::fft,
    generic = base::mean,
    nested = "f <- function(x) x * x; f(8)",
    unicode = "`two words` <- 1; `two words` + 3",
    matrix = function(x) {
        s <- 0
        for (j in seq_len(ncol(x))) for (i in seq_len(nrow(x))) s <- s + x[i, j]
        s
    }
)
local({
    dir <- tempfile("listings-")
    dir.create(dir)
    on.exit(unlink(dir, recursive = TRUE))
    paths <- file.path(dir, paste0(names(examples), ".c"))
    for (i in seq_along(examples)) {
        p <- transpile(examples[[i]])
        c_source(p, paths[i])
        stopifnot(is.function(compile_r(p)))
    }
    include <- paste0("-I", shQuote(normalizePath(R.home("include"), winslash = "/")))
    flags <- c("-std=c11", "-Wall", "-Wextra", "-Werror", "-fsyntax-only", include)
    status <- system2(cc, c(flags, shQuote(paths)))
    stopifnot(status == 0L)
    cat(length(paths), "translation units checked by Rtinycc and", cc, "\n")
})
