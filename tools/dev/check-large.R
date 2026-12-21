# Run in a dedicated 64-bit Rscript process. Keep a bound on the R vector
# heap so a change that materializes the sequence fails early.
library(r2tinycc)
if (.Machine$sizeof.pointer >= 8L) local({
    old <- mem.maxVSize()
    on.exit(mem.maxVSize(old))
    invisible(mem.maxVSize(min(512, old)))
    stopifnot(mem.maxVSize() <= 512)
    size <- as.double(.Machine$integer.max) + 10
    x <- seq_len(size)
    read_length <- compile_r(function(x) length(x))
    read_one <- compile_r(function(x, i) x[[i]])
    summarize <- compile_r(function(x) sum(x))
    stopifnot(identical(read_length(x), size), identical(read_one(x, size), size),
              identical(summarize(x), sum(x)))
    cat("Verified length, last element and sum for", format(size, scientific = FALSE),
        "elements under a 512 MiB vector heap limit.\n")
})
