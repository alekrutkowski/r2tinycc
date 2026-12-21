# Correctness and repeatability checks happen before the first timed batch.
# Use deterministic traces to test the decision independently of machine load.
table_for <- get("selection_table", envir = environment(accelerate))
traces <- list(
    clear = data.frame(r_seconds = c(1, 1.1, 1.05), c_seconds = c(.1, .2, .15)),
    noisy = data.frame(r_seconds = c(1, 1.1, 1.05), c_seconds = c(.1, 2, .15)),
    close = data.frame(r_seconds = c(1, 1, 1), c_seconds = c(.95, .95, .95)),
    unknown = data.frame(r_seconds = c(1, 1, 1), c_seconds = c(.8, 0, .8))
)
table <- table_for(traces, 1.1)
stopifnot(identical(table$eligible, c(TRUE, FALSE, FALSE, FALSE)),
          identical(table$case, names(traces)),
          table$worst_speedup[1] == 5,
          is.na(table$worst_speedup[4]))

f <- function(x, scale = 2) {
    total <- 0
    for (i in seq_along(x)) total <- total + x[i] * scale
    total
}
cases <- list(short = list(x = 1:5), medium = list(as.double(1:1000), scale = 3))
# No assertion on raw elapsed time or which version wins.
a <- accelerate(f, cases, rounds = 3, batch_time = 0.002, report = TRUE)
stopifnot(a$choice %in% c("R", "C"), is.function(a$fun), nrow(a$timings) == 2L,
          identical(names(a$trials), names(cases)),
          identical(a$choice == "C", all(a$timings$eligible)))
if (a$choice == "R") stopifnot(identical(a$fun, f))
for (args in cases) same(f, a$fun, args)

# On a rejection return the original closure itself, with no dispatcher.
slow <- accelerate(f, cases, min_speedup = 1e100, rounds = 3, batch_time = 0.001)
stopifnot(identical(slow, f))
pass <- function(x) x
calls <- list(list(quote(stop("must remain a language object"))), list(NULL))
r <- accelerate(pass, calls, rounds = 3, batch_time = 0.001, report = TRUE)
stopifnot(nrow(r$timings) == 2L)
for (fun in list(function() warning("avoid timing warnings"),
                 function() stop("cannot time this"),
                 function() message("cannot time this"))) {
    decision <- accelerate(fun, list(list()), report = TRUE)
    stopifnot(identical(decision$fun, fun), decision$choice == "R",
              nrow(decision$timings) == 0L)
}
changes <- local({
    n <- 0L
    function() { n <<- n + 1L; n }
})
decision <- accelerate(changes, list(list()), report = TRUE)
stopifnot(identical(decision$fun, changes), decision$choice == "R",
          grepl("differed", decision$reason))
fails(accelerate(1, cases), "original")
fails(accelerate(compile_r(f), cases), "original")
fails(accelerate(f, list()), "cases")
fails(accelerate(f, list(1:10)), "cases")
fails(accelerate(f, cases, min_speedup = 0.9), "min_speedup")
fails(accelerate(f, cases, rounds = 2), "rounds")
fails(accelerate(f, cases, batch_time = -1), "batch_time")
fails(accelerate(f, cases, report = NA), "report")
