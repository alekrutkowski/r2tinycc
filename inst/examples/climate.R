# Calibrate the same weather readings with two different gains.
library(r2tinycc)

lines <- c(
    "calibrate <- function(x) x * gain",
    "degrees <- calibrate(weather$raw)",
    "data.frame(day = weather$day, station = weather$station, degrees)"
)
run <- compile_r(lines)

station <- function(gain) {
    work <- new.env(parent = baseenv())
    work$gain <- gain
    work$weather <- data.frame(day = as.Date("2024-06-01") + 0:2,
                               station = "A", raw = c(30, 32, 34))
    work
}

# One compiled script, two workspaces. Each function remembers its gain.
first <- station(0.5)
second <- station(1)
first_result <- run(first)
second_result <- run(second)
print(first_result)
print(second_result)

# Check the whole data frame, including the dates and the station name.
original <- parse(text = lines)
stopifnot(identical(first_result, eval(original, station(0.5))),
          identical(second_result, eval(original, station(1))),
          identical(first$degrees, c(15, 16, 17)),
          first$calibrate(30) == 15, second$calibrate(30) == 30)
