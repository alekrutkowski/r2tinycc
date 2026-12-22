# Refresh the measured tables after running benchmarks/run.R on both hosts.
# CSVs are measurements, not fixtures that all users need to reproduce.
read_run <- function(platform) {
    path <- file.path("benchmarks", paste0(platform, ".csv"))
    result <- read.csv(path, stringsAsFactors = FALSE)
    observations <- read.csv(sub("\\.csv$", "-trials.csv", path), stringsAsFactors = FALSE)
    stopifnot(all(is.finite(result$speedup)), nrow(observations) == 7L * nrow(result))
    for (i in seq_len(nrow(result))) {
        one <- observations[observations$task == result$task[i], ]
        stopifnot(nrow(one) == 7L, all(one$r_seconds > 0), all(one$c_seconds > 0),
                  isTRUE(all.equal(median(one$r_seconds) / median(one$c_seconds), result$speedup[i])),
                  isTRUE(all.equal(min(one$r_seconds) / max(one$c_seconds), result$worst_speedup[i])),
                  (result$selected[i] == "C") == (result$worst_speedup[i] > 1.10))
    }
    result
}
win <- read_run("windows")
lin <- read_run("linux")
stopifnot(identical(win$task, lin$task), identical(win$n, lin$n))

update_table <- function(file, heading, table) {
    lines <- readLines(file, encoding = "UTF-8")
    index <- which(startsWith(lines, heading))
    stopifnot(length(index) == 1L)
    end <- min(which(!nzchar(lines) & seq_along(lines) > index))
    stopifnot(is.finite(end))
    contents <- c(lines[seq_len(index + 1L)], table, lines[end:length(lines)])
    writeLines(enc2utf8(contents), file, useBytes = TRUE)
}
labels <- c(energy_loop = "Sum of squares in an R loop", running_filter = "Running filter",
            dot_loop = "Dot product in an R loop", matrix_loop = "Nested loops over a matrix",
            finite_loop = "Skip non-finite readings in a loop",
            flags_loop = "Fill a logical vector in a loop",
            integer_loop = "Fill an integer vector in a loop",
            list_updates = "Set flags in a nested list", list_values = "Copy mixed list entries",
            list_fields = "Extract nested fields with `vapply()`",
            list_lengths = "Read lengths with `vapply()`",
            fused_stages = "Three fused vector stages", fused_distance = "Five fused vector stages",
            matrix_score = "Squared deviations on a labelled matrix",
            count_bad = "Vectorized `sum(!is.finite(x))`",
            polynomial = "Vector polynomial", vector_sum = "Vectorized `sum(x * x)`",
            vector_add = "Vectorized `x + 1`", fft = "Fourier transform", short_call = "Short length query")
stopifnot(identical(names(labels), win$task))
selection <- ifelse(win$selected == lin$selected, win$selected,
                    paste(win$selected, lin$selected, sep = " / "))
brief <- sprintf("| %s | %.2f\u00d7 | %.2f\u00d7 | %s |", labels, win$speedup, lin$speedup,
                 selection)
# The introduction pairs examples of successful compilation with cases where
# the selector kept R. The full tables below keep the order of the raw data.
highlights <- c("list_fields", "list_lengths", "fused_distance", "fused_stages",
                "count_bad", "running_filter", "energy_loop", "vector_sum", "vector_add", "fft")
stopifnot(all(highlights %in% names(labels)))
update_table("README.md", "| Calculation | Windows 11", brief[match(highlights, names(labels))])
detail <- function(data) {
    fmt <- function(x) ifelse(x < 0.01, sprintf("%.6f", x), sprintf("%.3f", x))
    sprintf("| %s | %s | %s | %.2f\u00d7 | %.2f\u00d7 | %s |", labels, fmt(data$R_ms),
            fmt(data$C_ms), data$speedup, data$worst_speedup, data$selected)
}
update_table("benchmarks/README.md", "| Windows workload", detail(win))
update_table("benchmarks/README.md", "| Linux workload", detail(lin))
