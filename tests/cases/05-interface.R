# Representation, scripts, lexical capture, input validation and lifetime.
f <- function(x, scale = 2) sum((x * scale)^2)
p <- transpile(f)
q <- compile_r(p)
stopifnot(inherits(p, "r2c_program"), identical(transpile(p), p),
          identical(c_source(f), c_source(p)), identical(c_source(p), c_source(q)),
          identical(explain(p), explain(q)), is.data.frame(explain(p)),
          any(explain(p)$kind == "reduction"),
          grepl("for (R_xlen_t", c_source(q), fixed = TRUE),
          is.character(capture.output(print(p))))
same(f, q, list(1:10))
same(f, q, list(c(2, NA_real_)))
totals <- execution_stats(q, reset = TRUE)
stopifnot(totals[["calls"]] == 2, totals[["kernels"]] == 1,
          totals[["fallbacks"]] == 1, totals[["evaluations"]] == 1,
          all(execution_stats(q) == 0))
stopifnot(identical(transpile(transpile(f, "native"))$mode, "native"))

source_file <- tempfile(fileext = ".R")
c_file <- tempfile(fileext = ".c")
writeLines(c("v <- c(1.5, 3, 5)", "s <- 0", "for (i in seq_along(v)) s <- s + v[i]^2",
             "s"), source_file)
script <- transpile_file(source_file)
c_source(script, c_file)
stopifnot(identical(paste(readLines(c_file), collapse = "\n"), c_source(script)))
runner <- compile_r(script)
a <- new.env(parent = baseenv())
b <- new.env(parent = baseenv())
expected <- eval(parse(file = source_file), a)
actual <- runner(b)
stopifnot(identical(actual, expected), identical(a$v, b$v),
          identical(a$s, b$s), identical(a$i, b$i),
          execution_stats(runner)[["kernels"]] > 0)
unlink(c(source_file, c_file))

e <- new.env(parent = baseenv())
e$x <- 5
stopifnot(identical(run_r("x <- x + 1; x^2", e), 36), e$x == 6,
          identical(run_r(quote(x * 2), e), 12),
          identical(run_r(expression(y <- x + 2, y - x), e), 2),
          identical(run_r(as.name("x"), e), 6),
          identical(run_r(runner, e), expected),
          identical(run_r("", e), NULL), identical(run_r(expression(), e), NULL),
          identical(run_r("f <- function(a) a + x; f(9)", e), 15),
          identical(e$f(2), 8), identical(environment(e$f), e))
stopifnot(!withVisible(run_r("x <- 42", e))$visible,
          identical(run_r("invisible(x)", e), 42),
          !withVisible(run_r("invisible(x)", e))$visible)
local({
    local_x <- 5
    run_r("local_x <- local_x + 2")
    stopifnot(local_x == 7)
    script <- compile_r("local_x <- local_x + 3")
    script()
    stopifnot(local_x == 10)
})
# Non-syntactic/unicode identifiers and strings never become C code.
strange <- function() NULL
sym <- as.name("x */\n#error unexpected")
body(strange) <- as.call(list(as.name("+"), sym, 2))
e <- new.env(parent = baseenv())
assign(as.character(sym), 4, envir = e)
environment(strange) <- e
stopifnot(!grepl("#error unexpected", c_source(strange), fixed = TRUE))
same(strange, compile_r(strange))
stopifnot(run_r("'\u03bb'") == "\u03bb")
local({
    e <- new.env(parent = baseenv())
    e[[".Call"]] <- function(...) stop("intercepted")
    e[["environment"]] <- e[[".Call"]]
    e[["state"]] <- 100
    f <- function(x) x + state
    environment(f) <- e
    stopifnot(compile_r(f)(4) == 104)
})

# Session-local code addresses must be rebuilt from source after serialization.
obj <- local({
    offset <- 12
    compile_r(function(x) x + offset)
})
stopifnot(obj(1) == 13)
restored <- unserialize(serialize(obj, NULL))
invisible(gc())
stopifnot(identical(restored(2), 14), execution_stats(restored)[["calls"]] == 1,
          identical(restored(3), 15), execution_stats(restored)[["calls"]] == 2)
p <- unserialize(serialize(transpile(function(x) x^2), NULL))
stopifnot(identical(compile_r(p)(1:4), (1:4)^2))
stopifnot(identical(compile_r(base::sum)(1, 2L, 3), 6))
fails(compile_r(base::'if'), "quoted call")
fails(run_r(function() NULL), "compile_r")
fails(run_r("1", 42), "environment")
fails(compile_r("x")(1), "environment")
fails(transpile(list(1:5)), "Expected")
fails(transpile(c("a <- 1", NA_character_)), "NA")
fails(transpile("foo(}"))
fails(execution_stats(function() NULL), "compile_r")
fails(transpile(function(x) paste(x), "native"), "No native translation")
fails(compile_r(function(x) x + 1, "native")(NA_real_), "Native kernel")
fails(compile_r(function(x) x + 1, "native")(structure(1, units = "m")), "Native kernel")
fails(transpile(function(x) x, "invalid"))
