# Reproducible grammar-based differential tests. No network or files.
# Rscript --vanilla tools/dev/differential.R 1000 20261221
args <- commandArgs(trailingOnly = TRUE)
count <- if (length(args) >= 1L) as.integer(args[1L]) else 200L
seed <- if (length(args) >= 2L) as.integer(args[2L]) else 20261221L
source("tests/comparison.R")
stopifnot(count >= 1L, !is.na(seed))
set.seed(seed)

pick <- function(x) x[[sample.int(length(x), 1L)]]
tree <- function(depth, leaves) {
    if (!depth || stats::runif(1) < 0.18) return(pick(leaves))
    op <- pick(c("+", "-", "*", "*", "/", "^", "^", "abs", "sqrt", "sin", "log",
                 "exp", "-", "%%", "%/%", ">", "==", "<=", "&", "!"))
    left <- tree(depth - 1L, leaves)
    if (op %in% c("abs", "sqrt", "sin", "log", "exp", "!")) return(call(op, left))
    if (op == "^") return(call(op, left, pick(list(2, 3, 0, 0.5, -1))))
    call(op, left, tree(depth - 1L, leaves))
}

pairs <- list(
    list(1:8, 8:1), list(as.double(1:10), as.double(10:1)),
    list(c(0, -0, 1, -3), c(5, 1, 0, 3)), list(0L, TRUE),
    list(c(NA_real_, 1, NaN), c(NaN, 0, NA_real_)),
    list(c(TRUE, FALSE, NA), rep(TRUE, 3)), list(logical(), numeric()),
    list(1:7, 1:3), list(c(a = 3, b = 2), 1), list(1L, 3:6),
    list(c(1e-300, -1e-180, 1e240), c(-1, Inf, NaN)),
    list(c(1e200, -1e-200, -1e200), c(0, 2, 1)),
    list(.Machine$integer.max, 2L), list(1L, -2L),
    list(1e308, 1e308), list(numeric(), numeric()),
    list(stats::rnorm(13), stats::rnorm(13)), list(stats::rnorm(17), -0.5)
)
failures <- 0L
n <- 0L
hits <- misses <- 0L
fused <- reused <- 0L
for (i in seq_len(count)) {
    f <- function(x, y) NULL
    if (i %% 5L == 0L) {
        # Generate linked statements. Redefine a previous temporary on
        # some iterations and consume it twice on others.
        current <- quote(x)
        statements <- list(as.name("{"))
        for (stage in seq_len(sample(2:7, 1))) {
            operator <- pick(c("+", "-", "*", "*", "/", "^", "abs", "-"))
            rhs <- if (operator == "abs") call("abs", current) else {
                other <- if (operator == "^") 2 else if (stage == 1L && i %% 4L == 0L) {
                    quote(y)
                } else pick(list(1, 0, 1L, 0.125, -2, current, quote(x)))
                call(operator, current, other)
            }
            current <- as.name(pick(c("tmp", "a", "result", "next.value")))
            statements[[stage + 1L]] <- call("<-", current, rhs)
        }
        terminal <- if (i %% 2L) current else {
            call(pick(c("min", "max", "sum", "prod", "mean")), current)
        }
        body(f) <- as.call(c(statements, list(terminal)))
    } else if (i %% 7L == 0L) {
        expr <- tree(sample(2:4, 1L), list(quote(x[j]), quote(y[j]), 1, 0, 0.5))
        body(f) <- substitute({
            out <- numeric(length(x))
            for (j in seq_along(x)) out[j] <- VALUE
            out
        }, list(VALUE = expr))
    } else if (i %% 3L != 0L) {
        leaves <- list(quote(x), quote(y), quote(x), 1, 2L, 0L, 0.25, TRUE)
        expr <- tree(sample(2:5, 1L), leaves)
        if (!is.call(expr)) expr <- call("+", expr, quote(x))
        if (i %% 4L == 0L) expr <- call(pick(c("sum", "min", "max", "mean", "prod")), expr)
        body(f) <- expr
    } else {
        leaves <- list(quote(x[j]), quote(y[j]), quote(acc), quote(j), 1, 2L, 0.25)
        expr <- tree(sample(2:4, 1L), leaves)
        body(f) <- substitute({
            acc <- 0
            for (j in seq_along(x)) acc <- VALUE
            acc
        }, list(VALUE = expr))
    }
    g <- compile_r(f)
    for (input in pairs) {
        n <- n + 1L
        failed <- tryCatch({
            same(f, g, input, tol = 1e-12, label = paste("seed", seed, "tree", i))
            FALSE
        }, error = function(e) {
            cat("FAIL", conditionMessage(e), "\n")
            TRUE
        })
        if (failed) {
            failures <- failures + 1L
            break
        }
    }
    metrics <- execution_stats(g)
    hits <- hits + metrics[["kernels"]]
    misses <- misses + metrics[["fallbacks"]]
    fused <- fused + metrics[["fused"]]
    reused <- reused + metrics[["reused"]]
    if (i %% 100L == 0L) {
        cat("Finished", i, "trees with", failures, "failures\n")
        invisible(gc())
    }
    if (failures >= 25L) break
}
cat("Seed", seed, "comparisons", n, "kernels", hits, "guard misses", misses,
    "fused", fused, "reused", reused,
    "failing trees", failures, "\n")
stopifnot(failures == 0L)
