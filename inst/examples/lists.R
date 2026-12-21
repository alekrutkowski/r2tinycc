# Keep a source record while making a revised version. The two list
# containers on the edited path are copied. The data are shared.
library(r2tinycc)
publish <- function(record, title) {
    record$metadata$title <- title
    record$metadata$valid <- TRUE
    record$revision <- 2L
    list(revised = record, name = record$metadata$title)
}
current <- list(metadata = list(title = "raw", valid = FALSE), revision = 1L,
                data = data.frame(sensor = c("A", "B"), value = c(2, 5)))
update_record <- compile_r(publish, mode = "native")
after <- update_record(current, "Daily readings")
stopifnot(identical(after, publish(current, "Daily readings")),
          identical(current$revision, 1L), !current$metadata$valid,
          execution_stats(update_record)[["list_writes"]] == 3,
          execution_stats(update_record)[["list_copies"]] == 2)

# A later edit to an ordinary shared R value still uses copy-on-modify.
after$revised$data$value[1] <- 100
stopifnot(identical(current$data$value, c(2, 5)))

# Apply many edits using one private copy of both enclosing lists.
replace_at <- function(record, at, values) {
    for (i in seq_along(at)) record$items[[at[i]]] <- values[[i]]
    record
}
change <- compile_r(replace_at)
record <- list(items = list(1, 2, 3), data = current$data)
at <- c(1L, 3L, 1L)
values <- list(4, FALSE, "last")
stopifnot(identical(change(record, at, values), replace_at(record, at, values)),
          identical(record$items, list(1, 2, 3)))
print(explain(change))
print(execution_stats(change))
