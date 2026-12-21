# Run examples directly from the README and installed examples. Avoid the
# installation instructions and keep each independent example in its own frame.
library(r2tinycc)
lines <- readLines("README.md", encoding = "UTF-8")
headers <- grep("^## ", lines)
chunks <- grep("^```r$", lines)
scope <- new.env(parent = globalenv())
tested <- 0L
for (first in chunks) {
    heading <- lines[max(headers[headers < first])]
    if (heading == "## Install") next
    stop_at <- which(seq_along(lines) > first & lines == "```")[1L]
    stopifnot(!is.na(stop_at))
    block <- lines[seq.int(first + 1L, stop_at - 1L)]
    cat("README", heading, "\n")
    eval(parse(text = block, keep.source = FALSE), envir = scope)
    tested <- tested + 1L
}
stopifnot(tested >= 6L, scope$energy_c(c(3, 4)) == 25,
          scope$best_energy(c(3, 4)) == 25,
          identical(scope$run(scope$work), c(2, 8, 18)))
if (is.character(scope$file) && file.exists(scope$file)) unlink(scope$file)
for (path in list.files("inst/examples", pattern = "\\.R$", full.names = TRUE)) {
    cat("Example", path, "\n")
    sys.source(path, envir = new.env(parent = globalenv()))
}
cat("README snippets and all example files ran successfully.\n")
