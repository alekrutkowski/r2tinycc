# A scripted calculation returning dates, text and a running average.
library(r2tinycc)
lines <- c(
    "smooth <- function(x, k = weight) {",
    "  result <- numeric(length(x))",
    "  last <- 0",
    "  for (i in seq_along(x)) {",
    "    last <- last + k * (x[i] - last)",
    "    result[i] <- last",
    "  }",
    "  result",
    "}",
    "filtered <- smooth(weather$degrees)",
    "data.frame(day = weather$day, station = weather$station, degrees = filtered)"
)

make_input <- function(weight) {
    e <- new.env(parent = baseenv())
    e$weight <- weight
    e$weather <- data.frame(
        day = as.Date("2024-06-01") + 0:4,
        station = "A",
        degrees = c(15, 16, 15, 19, 17)
    )
    e
}
program <- transpile(lines)
run <- compile_r(program)
for (weight in c(0.25, 0.75)) {
    expected <- eval(parse(text = lines), make_input(weight))
    workspace <- make_input(weight)
    result <- run(workspace)
    stopifnot(identical(expected, result), identical(result$degrees, workspace$filtered))
    print(result)
    print(execution_stats(workspace$smooth))
}
