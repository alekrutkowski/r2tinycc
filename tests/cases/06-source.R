# Names in generated C stay recognizable, unique and safe. A kernel extract
# must be a verbatim part of the compiled source, including its R annotation.
f <- function(samples) {
    total <- 0
    for (i in seq_along(samples)) total <- total + samples[i] * samples[i]
    total
}
p <- transpile(f)
code <- c_source(p)
part <- c_source(p, kernel = 1)
stopifnot(grepl(part, code, fixed = TRUE), grepl("value_total", part, fixed = TRUE),
          grepl("data_samples", part, fixed = TRUE), grepl("/* R | for", part, fixed = TRUE),
          grepl("Publish writes", part, fixed = TRUE), !grepl("SEXP r2c_run", part),
          identical(c_source(p), c_source(compile_r(p))))
fails(c_source(p, kernel = -1), "Unknown kernel")
fails(c_source(p, kernel = 0.1), "Unknown kernel")
fails(c_source(p, kernel = 2L), "Unknown kernel")
fails(c_source(function() NULL, kernel = 1), "Unknown kernel")

# A build log must retain the compiler's reason even if stdout is captured.
broken <- transpile("1")
broken$source <- "#error r2tinycc_diagnostic"
fails(compile_r(broken), "r2tinycc_diagnostic")

hostile <- c("a+b", "a.b", "a_b", "a b", "a/b", "a\\b", "/*/", "*/",
             "*/ \n#error test", "int", "data_x", "R2C_NIL", "term_1",
             "x??/\\", "\u03b1", "\u03b2", "a\nb")
env <- new.env(parent = baseenv())
for (i in seq_along(hostile)) assign(hostile[i], as.double(i), envir = env)
g <- function() NULL
environment(g) <- env
body(g) <- Reduce(function(a, b) call("+", a, b), lapply(hostile, as.name))
same(g, compile_r(g))
stopifnot(!grepl("#error", c_source(g), fixed = TRUE))

# Definitions in a source file are compiled once, then closed over the
# environment selected by the caller when that statement is executed.
script <- transpile(c(
    "offset <- 2",
    "shift <- function(x, delta = offset) x + delta",
    "power_sum <- function(x) {",
    "  s <- 0",
    "  for (i in seq_along(x)) s <- s + x[i]^2",
    "  s",
    "}",
    "power_sum(shift(1:5))"
))
stopifnot(length(script$children) == 2L, any(explain(script)$kind == "closure"),
          any(explain(script$children[[2L]])$kind == "loop"))
e <- new.env(parent = baseenv())
runner <- compile_r(script)
stopifnot(identical(runner(e), sum((1:5 + 2)^2)),
          identical(environment(e$shift), e),
          execution_stats(e$shift)[["calls"]] == 1,
          execution_stats(e$power_sum)[["specialized"]] == 1)
e$offset <- 10
stopifnot(e$shift(1) == 11, compile_r(e$shift)(2) == 12)
factory <- compile_r(function(a) function(x = 1) a * x, nested = TRUE)
left <- factory(3)
right <- factory(10)
stopifnot(left() == 3, right(5) == 50, left(4) == 12,
          execution_stats(left)[["calls"]] == 3,
          unserialize(serialize(left, NULL))(10) == 30)
stopifnot(identical(run_r("f <- function(...) list(...); f(1, a = 2)"),
                    list(1, a = 2)),
          identical(run_r("f <- function() NULL; f()"), NULL),
          identical(run_r("fact <- function(n) if (n <= 1) 1 else n * fact(n-1); fact(6)"),
                    720))
normal <- run_r("function(x) x + 1", nested = FALSE)
stopifnot(is.null(attr(normal, "r2c_state")), normal(4) == 5)
# Match run_r()'s text parser even when sys.source() keeps test-file srcrefs.
literal <- str2lang("function(x) x + 1")
stopifnot(identical(run_r("quote(function(x) x + 1)"), literal))
fails(transpile("1", nested = NA), "nested")
