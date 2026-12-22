# Run the README as one R session, skipping the installation instructions.
# Each complete script in inst/examples gets its own frame.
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
with(scope, {
    stopifnot(tested >= 8L,
              identical(result, c(north = 4, east = 0, south = 1)),
              identical(result, squared_error(readings)),
              "fusion" %in% explain(error_c)$kind,
              execution_stats(error_c)[["fused"]] == 1,
              identical(scores_c(reports), c(north = 8, south = 4)),
              "list_map" %in% explain(scores_c)$kind,
              execution_stats(scores_c)[["kernels"]] > 0,
              execution_stats(scores_c)[["fallbacks"]] == 0,
              identical(best_scores(batch), scores(batch)),
              energy_c(c(3, 4)) == 25, is.na(energy_c(c(3, NA_real_))),
              execution_stats(energy_c)[["fallbacks"]] > 0,
              identical(run(work), c(2, 8, 18)),
              identical(ops$fft(signal), stats::fft(signal)),
              identical(ops$median(signal), stats::median(signal)))
})
if (is.character(scope$file) && file.exists(scope$file)) unlink(scope$file)
for (path in list.files("inst/examples", pattern = "\\.R$", full.names = TRUE)) {
    cat("Example", path, "\n")
    sys.source(path, envir = new.env(parent = globalenv()))
}
cat("README snippets and all example files ran successfully.\n")
