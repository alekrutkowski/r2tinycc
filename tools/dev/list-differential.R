# Differential tests for nested list paths. Every generated program has
# a run where all keys exist and can be updated by native code. Later runs
# change both the key layout and the payload types to exercise fallbacks.
# Rscript --vanilla tools/dev/list-differential.R 1000 68814
args <- commandArgs(trailingOnly = TRUE)
count <- if (length(args)) as.integer(args[1L]) else 200L
seed <- if (length(args) > 1L) as.integer(args[2L]) else 68814L
stopifnot(count >= 1L, !is.na(seed))
source("tests/comparison.R")
start <- tally$cases
set.seed(seed)
pick <- function(x) x[[sample.int(length(x), 1L)]]
labels <- c("a", "path", "name with spaces", "column", "record")
variants <- list(3, -1 / Inf, TRUE, 12L, 3i, NA_integer_, NA_character_, "done",
                 list(child = c(2, 1)), factor(c("B", "A")), as.raw(1:4), 1:13,
                 new.env(parent = emptyenv()), matrix(1:6, 2), data.frame(flag = FALSE))
key_path <- function(root, where) {
    for (i in where) {
        key <- pick(list(i, as.double(i), labels[i], as.name(labels[i])))
        if (is.name(key)) root <- call("$", root, key) else root <- call("[[", root, key)
    }
    root
}
# The same object occurs under several names at each level.
make_tree <- function(depth, width) {
    node <- list(1, NULL, "value", c(1, 2), NA)[seq_len(width)]
    names(node) <- labels[seq_len(width)]
    for (j in seq_len(depth - 1L)) {
        node <- rep(list(node), width)
        names(node) <- labels[seq_len(width)]
    }
    attr(node, "origin") <- "test"
    node
}
writes <- copies <- fallbacks <- 0
for (i in seq_len(count)) {
    width <- sample(2:5, 1)
    depth <- sample(1:4, 1)
    edits <- sample(1:14, 1)
    current <- sample.int(width, depth, replace = TRUE)
    parents <- "root"
    statements <- vector("list", edits)
    for (j in seq_len(edits)) {
        # The next path often shares one or more ancestors with the previous.
        k <- if (j %% 3L) depth else sample.int(depth, 1L)
        current[k:depth] <- sample.int(width, depth - k + 1L, replace = TRUE)
        # All writes have the same depth. Each distinct prefix therefore
        # identifies exactly one container that should get a private copy.
        for (level in seq_len(depth - 1L)) {
            parents <- union(parents, paste(current[seq_len(level)], collapse = "/"))
        }
        lhs <- key_path(as.name("tree"), current)
        rhs <- if (j == 1L || j %% 4L == 0L) quote(value) else pick(variants[1:8])
        statements[[j]] <- call("<-", lhs, rhs)
    }
    f <- function(tree, value) NULL
    body(f) <- as.call(c(list(as.name("{")), statements, list(quote(tree))))
    g <- compile_r(f)
    label <- paste("list seed", seed, "program", i)
    original <- make_tree(depth, width)
    saved <- unserialize(serialize(original, NULL))
    for (value in list(5, pick(variants), list(ok = TRUE), c(NA_real_, Inf))) {
        result <- same(f, g, list(original, value), label = label)
        # Replacing a returned element must not affect the input.
        result[[1L]] <- "changed after return"
        stopifnot(identical(original, saved))
    }
    stats <- execution_stats(g)
    stopifnot(stats[["list_writes"]] == 4 * edits, stats[["fallbacks"]] == 0,
              stats[["list_copies"]] == 4 * length(parents))
    copies <- copies + stats[["list_copies"]]
    writes <- writes + stats[["list_writes"]]
    for (tree in list(unname(original), rev(original), original[-1L],
                      list(), structure(original, class = "data_holder"))) {
        same(f, g, list(tree, 2L), label = label)
    }
    same(f, g, list(original, NULL), label = label)
    stopifnot(identical(original, saved))
    fallbacks <- fallbacks + execution_stats(g)[["fallbacks"]]
    if (i %% 100L == 0L) {
        cat("Finished", i, "programs\n")
        invisible(gc())
    }
}
cat("Seed", seed, "programs", count, "comparisons", tally$cases - start,
    "writes in complete trees", writes, "shallow copies", copies,
    "guard misses", fallbacks, "\n")
