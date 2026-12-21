# Reproduce the README measurements from the root of the source tree.
# Rscript --vanilla benchmarks/run.R [optional-output.csv]
library(r2tinycc)
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) <= 1L)

# Inputs have binary-exact steps. Construct them before timing and retain
# the same values for all paired runs. Each workload has its own R reference.
n <- 250000L
x <- (seq_len(n) %% 128L - 64L) / 64
y <- 0.25 + rev(x) / 2
positions <- rev(seq_len(n))
record <- list(flags = rep(list(FALSE), n), samples = x)
records <- rep(list(list(meta = list(score = 3)), list(meta = list(score = 7))),
               n / 2L)
observations <- x
observations[seq.int(5L, n, by = 100L)] <- rep(c(NA_real_, Inf, -Inf, NaN), n / 400L)
labels <- list(station = paste0("S", 1:500), day = paste0("D", 1:500))
grid <- matrix(x, 500L, 500L, dimnames = labels)
bins <- seq_len(n) %% 128L
tasks <- list(
    energy_loop = list(function(x) {
        total <- 0
        for (i in seq_along(x)) total <- total + x[i] * x[i]
        total
    }, list(x)),
    running_filter = list(function(samples, weight = 0.25) {
        last <- 0
        out <- numeric(length(samples))
        for (i in seq_along(samples)) {
            last <- last + weight * (samples[i] - last)
            out[i] <- last
        }
        out
    }, list(x)),
    dot_loop = list(function(x, y) {
        total <- 0
        for (i in seq_along(x)) total <- total + x[i] * y[i]
        total
    }, list(x, y)),
    matrix_loop = list(function(a) {
        total <- 0
        for (j in seq_len(ncol(a))) {
            for (i in seq_len(nrow(a))) total <- total + a[i, j]
        }
        total
    }, list(matrix(x, 500L, 500L))),
    finite_loop = list(function(x) {
        total <- 0
        for (i in seq_along(x)) {
            if (!is.finite(x[i])) next
            total <- total + x[i]
        }
        total
    }, list(observations)),
    flags_loop = list(function(x) {
        ok <- logical(length(x))
        for (i in seq_along(x)) ok[i] <- is.finite(x[i])
        ok
    }, list(observations)),
    integer_loop = list(function(x) {
        out <- integer(length(x))
        for (i in seq_along(x)) out[i] <- x[i] + 1L
        out
    }, list(bins)),
    list_updates = list(function(positions, record) {
        for (i in positions) record$flags[[i]] <- TRUE
        record
    }, list(positions, record)),
    list_values = list(function(values, record) {
        for (i in seq_along(values)) record$flags[[i]] <- values[[i]]
        record
    }, list(rep(list("ready", TRUE, 12L, list(state = "kept")), n / 4L), record)),
    list_fields = list(function(records) {
        vapply(records, function(item) item$meta$score, numeric(1))
    }, list(records)),
    list_lengths = list(function(records) {
        vapply(records, length, integer(1))
    }, list(records)),
    fused_stages = list(function(x) {
        adjusted <- x - 0.5
        power <- adjusted * adjusted
        shifted <- power + 1
        shifted
    }, list(x)),
    fused_distance = list(function(x) {
        centered <- x - 0.5
        normalized <- centered * 1.125
        deviation <- normalized * normalized
        scaled <- deviation * 3
        shifted <- scaled + 2
        shifted
    }, list(x)),
    matrix_score = list(function(x) {
        delta <- x - 0.5
        squared <- delta * delta
        squared
    }, list(grid)),
    count_bad = list(function(x) sum(!is.finite(x)), list(observations)),
    polynomial = list(function(x) {
        (((x * 0.125 - 2) * x + 3) * x + 4) * x - 5
    }, list(x)),
    vector_sum = list(function(x) sum(x * x), list(x)),
    vector_add = list(function(x) x + 1, list(x)),
    fft = list(function(x) stats::fft(x), list(x)),
    short_call = list(function(x) length(x), list(x[1:12]))
)

cat(R.version.string, "\n", R.version$platform, "\n")
cat("Rtinycc", as.character(packageVersion("Rtinycc")), "r2tinycc",
    as.character(packageVersion("r2tinycc")), "\n")
cat("All measurements exclude compilation, calibration and warm-up.\n")
measure <- function(name) {
    item <- tasks[[name]]
    # Use an explicitly byte-compiled baseline regardless of the JIT setting.
    f <- compiler::cmpfun(item[[1L]])
    inputs <- item[[2L]]
    decision <- accelerate(f, list(workload = inputs), rounds = 7L,
                           batch_time = 0.05, report = TRUE)
    if (!nrow(decision$timings)) stop(name, " - ", decision$reason)
    # Verify both the generated code and the selected implementation.
    compiled <- compile_r(f)
    reference <- do.call(f, inputs)
    stopifnot(identical(reference, do.call(compiled, inputs), num.eq = FALSE),
              identical(reference, do.call(decision$fun, inputs), num.eq = FALSE))
    metrics <- execution_stats(compiled)
    t <- decision$timings
    out <- data.frame(
        task = name, n = length(inputs[[1L]]),
        R_ms = 1000 * t$r_seconds, C_ms = 1000 * t$c_seconds,
        speedup = t$speedup, worst_speedup = t$worst_speedup,
        selected = decision$choice,
        kernels = metrics[["kernels"]], fallbacks = metrics[["fallbacks"]],
        evaluations = metrics[["evaluations"]], reused = metrics[["reused"]],
        fused = metrics[["fused"]], list_writes = metrics[["list_writes"]],
        list_copies = metrics[["list_copies"]]
    )
    print(out, row.names = FALSE, digits = 4)
    list(summary = out, trials = data.frame(task = name, decision$trials[[1L]]))
}
all_runs <- lapply(names(tasks), measure)
results <- do.call(rbind, lapply(all_runs, function(x) x$summary))
if (length(args)) {
    trials <- do.call(rbind, lapply(all_runs, function(x) x$trials))
    utils::write.csv(results, args[1L], row.names = FALSE)
    path <- paste0(tools::file_path_sans_ext(args[1L]), "-trials.csv")
    utils::write.csv(trials, path, row.names = FALSE)
}
print(sessionInfo())
