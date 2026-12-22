# Get one score per site, then publish a revised report.
library(r2tinycc)

reports <- list(
    north = list(meta = list(score = 8, ready = FALSE), data = c(2, 5)),
    south = list(meta = list(score = 4, ready = FALSE), data = c(1, 3))
)
scores <- function(reports) {
    vapply(reports, function(r) r$meta$score, numeric(1))
}
scores_c <- compile_r(scores)
print(scores_c(reports))  # north 8, south 4
stopifnot(identical(scores_c(reports), scores(reports)))

# Two edits share the same private copies of the report and its metadata.
publish <- function(report, score) {
    report$meta$score <- score
    report$meta$ready <- TRUE
    report
}
publish_c <- compile_r(publish, mode = "native")
original <- reports$north
revised <- publish_c(original, 9)
print(revised$meta)
counts <- execution_stats(publish_c)
stopifnot(identical(revised, publish(original, 9)),
          identical(original$meta, list(score = 8, ready = FALSE)),
          counts[["list_writes"]] == 2, counts[["list_copies"]] == 2)

# A later change to the shared data also leaves the original intact.
revised$data[1] <- 100
stopifnot(identical(original$data, c(2, 5)))
