# Test an installation made from an R CMD build archive, including its
# documentation. This works from an unrelated directory, without a checkout.
library(r2tinycc)
stopifnot(length(getNamespaceExports("r2tinycc")) == 12L)
manuals <- utils::vignette(package = "r2tinycc")$results
guides <- c("getting-started", "memory", "packages", "performance", "programs", "reading-c")
stopifnot(nrow(manuals) == length(guides), setequal(manuals[, "Item"], guides))
for (g in guides) {
    html <- system.file("doc", paste0(g, ".html"), package = "r2tinycc", mustWork = TRUE)
    stopifnot(file.size(html) > 1024L)
}
scripts <- system.file("examples", package = "r2tinycc", mustWork = TRUE)
files <- list.files(scripts, pattern = "\\.R$", full.names = TRUE)
stopifnot(length(files) == 5L)
for (f in files) sys.source(f, new.env(parent = globalenv()))

# A UTF-8 byte order mark, a space in a directory name, a non-ASCII file
# name, and a quoted identifier should all survive a source-to-C round trip.
local({
    folder <- tempfile("R source with spaces ")
    dir.create(folder)
    on.exit(unlink(folder, recursive = TRUE))
    path <- file.path(folder, "m\u00e9t\u00e9o.R")
    output <- file.path(folder, "r\u00e9sultat.c")
    source <- "\ufeff\u03b4 <- x - 10\n\u03b4 * \u03b4\n"
    writeBin(charToRaw(enc2utf8(source)), path)
    prog <- transpile_file(path, mode = "native")
    c_source(prog, file = output)
    stopifnot(identical(c_source(prog), paste(readLines(output), collapse = "\n")))
    e <- new.env(parent = baseenv())
    e$x <- c(north = 8, east = 10, south = 13)
    run <- compile_r(prog)
    stopifnot(identical(run(e), (e$x - 10)^2),
              identical(e[["\u03b4"]], e$x - 10),
              execution_stats(run)[["kernels"]] == 2L)
})
cat("Verified install from", find.package("r2tinycc"), "\n")
cat(nrow(manuals), "tutorials,", length(files), "examples, and UTF-8 script input and C output.\n")
