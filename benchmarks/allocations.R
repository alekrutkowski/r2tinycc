# Record allocations as large as one complete output. Profiling starts
# after linking, argument construction, validation and a warm-up call.
library(r2tinycc)
x <- seq(0, 1, length.out = 1000000)
threshold <- 8 * length(x)

measure <- function(f, input = x, limit = threshold) {
    invisible(f(input))
    log <- tempfile()
    on.exit(unlink(log))
    utils::Rprofmem(log, threshold = limit)
    result <- tryCatch(f(input), finally = utils::Rprofmem(NULL))
    entries <- grep("^[0-9]+ ", readLines(log), value = TRUE)
    sizes <- as.double(sub(" .*", "", entries))
    list(value = result, allocations = length(sizes), bytes = sum(sizes))
}

fill <- function(x) {
    y <- numeric(length(x))
    for (i in seq_along(x)) y[i] <- x[i] + 1
    y
}
# The extra statement deliberately removes the proof of adjacency. This
# supplies the same calculation using separate generated buffers.
separate <- function(x) {
    y <- numeric(length(x))
    NULL
    for (i in seq_along(x)) y[i] <- x[i] + 1
    y
}
stages <- function(x) {
    adjusted <- x - 0.5
    power <- adjusted * adjusted
    shifted <- power + 1
    shifted
}
summary_only <- function(x) {
    adjusted <- x - 0.5
    power <- adjusted * adjusted
    shifted <- power + 1
    max(shifted)
}
if (capabilities("profmem")) {
    candidates <- list(
        separate_buffers = compile_r(separate), reuse = compile_r(fill),
        original_stages = compiler::cmpfun(stages), fusion = compile_r(stages),
        fused_max = compile_r(summary_only)
    )
    measurements <- lapply(candidates, measure)
    stopifnot(identical(measurements$reuse$value, measurements$separate_buffers$value),
              identical(measurements$fusion$value, measurements$original_stages$value),
              identical(measurements$fused_max$value, max(measurements$fusion$value)),
              execution_stats(candidates$reuse)[["reused"]] >= 1,
              execution_stats(candidates$fusion)[["fused"]] >= 1)
    report <- data.frame(
        full_size_allocations = vapply(measurements, function(z) z$allocations, 1L),
        full_size_bytes = vapply(measurements, function(z) z$bytes, 1)
    )
    print(report)
    # Check relative counts to avoid depending on the size of an R header.
    count <- function(name) measurements[[name]]$allocations
    stopifnot(count("reuse") < count("separate_buffers"),
              count("fusion") < count("original_stages"),
              count("fused_max") < count("fusion"))

    # A logical vector uses four bytes per entry. Use a smaller threshold
    # so a full-size mask, if materialized, will appear in the report.
    observations <- x
    observations[c(2L, length(x))] <- c(NA_real_, NaN)
    missing_count <- function(x) sum(is.na(x))
    counters <- list(original = compiler::cmpfun(missing_count),
                     combined = compile_r(missing_count, "native"))
    measurements <- lapply(counters, measure, input = observations,
                           limit = 4 * length(observations))
    stopifnot(identical(measurements$combined$value, 2L),
              identical(measurements$combined$value, measurements$original$value),
              count("combined") == 0L)
    cat("Allocations at least as large as a million-element logical mask\n")
    print(vapply(measurements, function(z) z$allocations, 1L))

    flags <- function(x) {
        ok <- logical(length(x))
        for (i in seq_along(x)) ok[i] <- is.finite(x[i])
        ok
    }
    ordinal <- function(x) {
        out <- integer(length(x))
        for (i in seq_along(x)) out[i] <- i
        out
    }
    typed <- lapply(list(flags = flags, ordinal = ordinal), compile_r, mode = "native")
    measurements <- lapply(typed, measure, input = observations,
                           limit = 4 * length(observations))
    stopifnot(identical(measurements$flags$value, is.finite(observations)),
              identical(measurements$ordinal$value, seq_along(observations)),
              count("flags") == 1L, count("ordinal") == 1L,
              all(vapply(typed, function(f) execution_stats(f)[["reused"]] >= 1, TRUE)))
    cat("Full-size allocations for fresh logical and integer outputs\n")
    print(vapply(measurements, function(z) z$allocations, 1L))

    # Verify both the actual identity of an untouched branch and the lack
    # of payload-sized allocations. Ordinary R also shares this branch.
    rename <- function(record) {
        record$meta$title <- "clean"
        record$meta$status <- "ready"
        record$meta$valid <- TRUE
        record
    }
    data <- list(meta = list(title = "raw", status = "new", valid = FALSE), samples = x)
    edit <- compile_r(rename, "native")
    invisible(execution_stats(edit, reset = TRUE))
    address <- tracemem(data$samples)
    after <- measure(edit, data)
    unchanged <- identical(address, tracemem(after$value$samples))
    untracemem(data$samples)
    untracemem(after$value$samples)
    stopifnot(unchanged, identical(after$value, rename(data)), after$allocations == 0L,
              !data$meta$valid, identical(data$meta$title, "raw"))
    cat("Three metadata edits, payload-sized allocations:", after$allocations,
        "  Same payload address:", unchanged, "\n")

    # Each edited path contains one wide list. Measure the effect of using
    # one private copy across edits, compared with three separate kernels.
    wide <- list(flags = rep(list(FALSE), length(x)), samples = x)
    together <- function(record) {
        record$flags[[1L]] <- TRUE
        record$flags[[250000L]] <- TRUE
        record$flags[[900000L]] <- TRUE
        record
    }
    apart <- function(record) {
        record$flags[[1L]] <- TRUE
        NULL
        record$flags[[250000L]] <- TRUE
        NULL
        record$flags[[900000L]] <- TRUE
        record
    }
    edits <- list(original = compiler::cmpfun(together), separate = compile_r(apart),
                  combined = compile_r(together))
    measurements <- lapply(edits, measure, input = wide, limit = .Machine$sizeof.pointer * length(x))
    stopifnot(identical(measurements$combined$value, measurements$original$value),
              identical(measurements$separate$value, measurements$original$value),
              !wide$flags[[1L]], !wide$flags[[900000L]],
              count("combined") < count("separate"))
    cat("Allocations at least as large as the million-element list\n")
    print(vapply(measurements, function(z) z$allocations, 1L))

    # Interleave the writes with an edit to a different branch. The first
    # and last edit address the same wide list under two different keys.
    wide$meta <- list(active = FALSE)
    interleaved <- function(x) {
        x$flags[[1L]] <- TRUE
        x$meta$active <- TRUE
        x[[1L]][[900000L]] <- TRUE
        x
    }
    revisit <- compile_r(interleaved, "native")
    limit <- .Machine$sizeof.pointer * length(x)
    measured <- measure(revisit, wide, limit)
    stopifnot(identical(measured$value, interleaved(wide)),
              !wide$flags[[1L]], !wide$flags[[900000L]], !wide$meta$active,
              measured$allocations == 1L)
    cat("Wide list allocations during interleaved edits:", measured$allocations, "\n")
} else {
    message("R was built without memory profiling. Allocation counts unavailable.")
}
