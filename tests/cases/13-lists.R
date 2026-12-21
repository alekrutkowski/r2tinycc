# Path copying leaves the previous version intact, including a sibling that
# points to the exact same subtree as the one we are modifying.
branch <- list(label = "old", active = FALSE, values = c(3, 5, 8))
tree <- structure(list(left = branch, right = branch, n = 0L), note = "keep me")
snapshot <- unserialize(serialize(tree, NULL))
revise <- function(x, label) {
    x$left$label <- label
    x[["left"]]$active <- TRUE
    x$n <- 1L
    x
}
g <- compare(revise, list(list(tree, "new")), "native", native = TRUE)
stats <- execution_stats(g, reset = TRUE)
stopifnot(stats[["list_writes"]] == 3, stats[["list_copies"]] == 2,
          stats[["kernels"]] == 1, all(execution_stats(g) == 0),
          identical(explain(g)$kind, c("list_update", "read")),
          grepl("Rf_shallow_duplicate", c_source(g, kernel = 1), fixed = TRUE))
changed <- g(tree, "changed")
stopifnot(identical(tree, snapshot), identical(changed$right, branch))
changed$left$values[1] <- 100
changed$right$label <- "new on the right"
stopifnot(identical(tree, snapshot), identical(changed$right$values, c(3, 5, 8)))
tree$right$values[2] <- 111
stopifnot(identical(changed$right$values, c(3, 5, 8)),
          identical(changed$left$values, c(100, 5, 8)), identical(tree$left, branch))

# RHS types do not determine the representation of a list. A newly inserted
# leaf must itself be copied before a subsequent edit descends into it.
values <- list(TRUE, NA, NA_integer_, 0L, -1 / Inf, NaN, 1 + 3i, complex(),
               c("a", NA_character_), as.raw(7:9), expression(a + b), 1:15,
               pairlist(first = 1), list(k = 1), factor(c(2, 2, 1)),
               as.Date("2001-01-02"), matrix(1:6, 2), data.frame(a = 1:3),
               array(1:8, c(2, 2, 2)), new.env(), function() 1, base::sin)
for (value in values) same(revise, g, list(snapshot, value))
f <- function(x, y) {
    x$left <- y
    x$left$label <- "after"
    x$left$active <- TRUE
    x$right$label <- "updated"
    x$left$label <- "again"
    x
}
g <- compare(f, list(list(snapshot, branch)), "native", native = TRUE)
stopifnot(identical(branch$label, "old"), !branch$active,
          execution_stats(g)[["list_copies"]] == 3)

# An intervening sibling edit no longer requires another parent copy.
# Use a name, an integer and a double to reach the same child. Two root
# entries initially point to the same input but need independent copies.
alternate <- function(x) {
    x$left$label <- "one"
    x$right$label <- "two"
    x[[1L]]$active <- TRUE
    x[[2]]$values[[2L]] <- 7
    x$left$values[[1L]] <- 11
    x$right$values[[3L]] <- 99
    x
}
child <- list(label = "old", active = FALSE, values = list(1, 2, 3))
original <- list(left = child, right = child)
g <- compare(alternate, list(list(original)), "native", native = TRUE)
stopifnot(execution_stats(g)[["list_copies"]] == 5,
          execution_stats(g)[["list_writes"]] == 6,
          identical(original, list(left = child, right = child)),
          identical(child$values, list(1, 2, 3)), identical(child$label, "old"))

# Replacing an ancestor detaches its private copy. A fresh descent must
# copy the newly supplied branch, even when the path spelling is unchanged.
replace_parent <- function(x, replacement) {
    x$left <- replacement
    x$left$label <- "detached"
    x[[1L]] <- replacement
    x$left$active <- TRUE
    x
}
g <- compare(replace_parent, list(list(original, child)), "native", native = TRUE)
stopifnot(execution_stats(g)[["list_copies"]] == 3, !child$active,
          identical(child$label, "old"), identical(original$left, child))

f <- function(x, v) { x$a <- v; x$b <- v; x }
compare(f, list(list(list(a = 1, b = 2), branch)), "native", native = TRUE)
compare(function(x) { x$left <- x; x }, list(list(snapshot)), "native", native = TRUE)
compare(function(x) { x$a <- 1; x$b <- x; x },
        list(list(list(a = 0, b = FALSE))), "native", native = TRUE)

# Test visibility as well as value for bare, grouped and conditional edits.
compare(function(x, value) x$left$label <- value,
        list(list(snapshot, 2), list(snapshot, NULL)))
compare(function(x, v) { x$left$label <- v; x$left$active <- TRUE },
        list(list(snapshot, "tag"), list(snapshot, NULL)))
compare(function(x, flag) if (flag) x$left$label <- FALSE else x$n <- 2L,
        list(list(snapshot, TRUE), list(snapshot, FALSE)), "native", native = TRUE)
compare(function(x) { x$left$label = "done"; x }, list(list(snapshot)),
        "native", native = TRUE)
compare(function(x) { x$left$label <- NULL; x }, list(list(snapshot)))

# Numeric and named indices, duplicated names, and an indexed child.
fn <- function(x, i, v) { x[[i]] <- v; x }
bad_keys <- list(NA, NA_integer_, NA_real_, NA_character_, 0L, -1L, -3L,
                 1.5, 5, TRUE, FALSE, NULL, 1i, "z", "", c(1L, 1L),
                 factor("a"), structure(1, names = "which"))
good_keys <- list(1, 2L, "a", "b")
objects <- list(list(a = list(1L), b = 3), list(a = 1, a = 2, b = TRUE),
                list(a = "text", b = FALSE), list(3, 4), list(), NULL,
                array(list(a = 3, b = 4), dim = c(1, 2)),
                data.frame(a = 1:3, b = 4:6), pairlist(a = 1, b = 2))
g <- compile_r(fn)
for (obj in objects) {
    for (key in c(good_keys, bad_keys)) {
        for (replacement in list(NULL, 4L, list(5, 6))) {
            same(fn, g, list(obj, key, replacement))
        }
    }
}
stopifnot(execution_stats(g)[["fallbacks"]] > 0,
          execution_stats(g)[["list_writes"]] > 0)
valid <- list(first = list(list(a = 0), list(a = 1)))
compare(function(x, i) { x$first[[i]]$a <- 4; x },
        list(list(valid, 1), list(valid, 2L)), "native", native = TRUE)
compare(function(x) { x$`a name`[["\u03c0"]] <- 4; x },
        list(list(list("a name" = list("\u03c0" = 8)))))
compare(function(x, i) { x[[i]] <- 4; x },
        list(list(list("\u03c0" = 1), "\u03c0"), list(list("abcd" = 3), "ab"),
             list(structure(list(1, 2), names = c(NA, "NA")), "NA")))

# Later defaults see earlier assignments. A computed RHS or key stays in R.
f <- function(x, title, old = x$left$label) {
    x$left$label <- title
    x$right$label <- old
    x
}
g <- compare(f, list(list(snapshot, "now")), "native", native = TRUE)
stopifnot(execution_stats(g)[["kernels"]] == 2, identical(g(snapshot, "y")$right$label, "y"))
compare(function(x) { x[[length(x)]] <- 17; x$left$label <- paste(x$n); x },
        list(list(snapshot)))
compare(function(x, value = stop("force me first")) { x$a <- value; x },
        list(list(), list(list(a = NULL))))
compare(function(x, y) { x$a <- y; x }, list(list(list(a = NULL))))
local({
    count <- 0L
    g <- compile_r(function(x, i) { x$first[[i]]$a <- 42; x })
    out <- g(valid, { count <- count + 1L; 1L })
    stopifnot(count == 1L, identical(out$first[[1L]]$a, 42))
})

# Dispatch, masked replacement, active and locked bindings all use R.
`$<-.record_r2c` <- function(x, name, value) {
    structure(list(original = unclass(x), key = name, edited = value), class = "record_r2c")
}
special <- structure(list(label = "unmodified"), class = "record_r2c")
g <- compare(function(x) { x$label <- 3; x }, list(list(special)))
stopifnot(execution_stats(g)[["list_writes"]] == 0)
g <- compare(function(x) { x$left$label <- "ok"; x }, list(list(list(left = special))))
stopifnot(execution_stats(g)[["fallbacks"]] == 1)
local({
    `$<-` <- function(x, name, value) list(name, value, x)
    g <- compare(function(x) { x$label <- 3; x }, list(list(branch)))
    stopifnot(execution_stats(g)[["list_writes"]] == 0)
})
local({
    e <- new.env(parent = baseenv())
    saved <- branch
    reads <- writes <- 0L
    makeActiveBinding("item", function(value) {
        if (missing(value)) { reads <<- reads + 1L; return(saved) }
        writes <<- writes + 1L
        saved <<- value
    }, e)
    expr <- quote(item$label <- "now")
    eval(expr, e)
    expected <- list(reads, writes, saved)
    saved <- branch
    reads <- writes <- 0L
    run <- compile_r(expr)
    run(e)
    stopifnot(identical(list(reads, writes, saved), expected), identical(saved$label, "now"),
              execution_stats(run)[["fallbacks"]] == 1)
    lockBinding("item", e)
    fails(run(e))
})
# Shared edits are committed once. On a late miss native mode leaves the
# script's root alone, and automatic mode replays each statement in order.
e <- new.env(parent = baseenv())
e$x <- snapshot
script <- c("x$left$label <- 'new'", "x$left$extra <- TRUE")
strict <- compile_r(script, "native")
fails(strict(e), "list subscript")
stopifnot(identical(e$x, snapshot), execution_stats(strict)[["list_writes"]] == 0)
auto <- compile_r(script)
out <- withVisible(auto(e))
stopifnot(!out$visible, isTRUE(out$value), identical(e$x$left$label, "new"),
          e$x$left$extra, execution_stats(auto)[["fallbacks"]] == 1)
e$x <- snapshot
run <- compile_r(c("x$left$label <- 'updated'", "x$n <- 3L", "x"), "native")
stopifnot(identical(run(e), e$x), identical(e$x$n, 3L),
          identical(snapshot$n, 0L), execution_stats(run)[["list_copies"]] == 2)
