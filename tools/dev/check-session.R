# Use two separate Rscript processes to rule out accidentally retained
# pointers in the original address space. The writer and reader can also
# be run manually with --write PATH and --read PATH on different systems.
library(r2tinycc)
args <- commandArgs(trailingOnly = TRUE)
write_programs <- function(path) {
    offset <- 1.25
    objects <- list(
        simple = compile_r(function(x) x + offset),
        fused = compile_r(function(x) { y <- x * x; z <- y + 1; z }),
        factory = compile_r(function(a) function(x) a * x, nested = TRUE),
        script = compile_r("f <- function(x) x * gain; f(8)"),
        fft = compile_package("stats", "fft")[[1L]],
        numbers = compile_r(function(x) sum(x)),
        update = compile_r(function(x, at) {
            for (i in at) x$flags[[i]] <- TRUE
            list(record = x, label = x$meta$label)
        }),
        delayed = compile_r(function(x, value = i) {
            for (i in seq_along(x)) x[i] <- value
            x
        }),
        program = transpile(function(x) { s <- 0; for (v in x) s <- s + v; s })
    )
    stopifnot(objects$simple(1) == 2.25)
    saveRDS(objects, path)
}
read_programs <- function(path) {
    objects <- readRDS(path)
    e <- new.env(parent = baseenv())
    e$gain <- 3
    x <- c(1, 2, 4)
    record <- list(flags = list(FALSE, FALSE), meta = list(label = "shared"))
    changed <- objects$update(record, 2L)
    stopifnot(identical(changed$record$flags, list(FALSE, TRUE)),
              identical(changed$label, "shared"), !record$flags[[2L]],
              execution_stats(objects$update)[["list_copies"]] == 2,
              identical(objects$delayed(x), c(1, 1, 1)))
    stopifnot(execution_stats(objects$simple)[["calls"]] == 0,
              identical(objects$simple(x), x + 1.25),
              identical(objects$fused(x), x * x + 1),
              identical(objects$factory(7)(x), x * 7),
              identical(objects$script(e), 24), identical(e$f(2), 6),
              identical(objects$fft(x), stats::fft(x)),
              identical(compile_r(objects$program)(x), 7),
              identical(objects$numbers(c(1e16, 1, -1e16)), sum(c(1e16, 1, -1e16))),
              execution_stats(objects$simple)[["calls"]] == 1)
    invisible(gc())
    stopifnot(identical(objects$fft(x), stats::fft(x)))
    cat("Re-linked and verified all objects on", R.version$platform, "\n")
}
if (!length(args)) {
    local({
        path <- tempfile(fileext = ".rds")
        on.exit(unlink(path))
        write_programs(path)
        status <- system2(file.path(R.home("bin"), "Rscript"),
                          c("--vanilla", "tools/dev/check-session.R", "--read", shQuote(path)))
        stopifnot(status == 0L)
    })
} else {
    stopifnot(length(args) == 2L)
    if (args[1L] == "--write") write_programs(args[2L])
    else if (args[1L] == "--read") read_programs(args[2L])
    else stop("Use --read or --write with an RDS path.")
}
