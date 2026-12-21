# Path copying for ordinary R lists. Every private node is initially a
# shallow copy. Only a pointer in a private node can be overwritten. R's
# write barrier retains references to all the other children, including
# duplicate references to a branch that is itself being edited elsewhere.
list_change <- function(x) {
    if (!head_name(x) %in% c("<-", "=") || length(x) != 3L ||
        !is.call(x[[2L]]) || !plain_args(x)) return(NULL)
    value <- x[[3L]]
    if (!(variable(value) || (is.atomic(value) && !is.null(value)))) return(NULL)
    path <- list_path(x[[2L]])
    if (is.null(path) || identical(path$root, as.name("*tmp*"))) return(NULL)
    ops <- unique(c(head_name(x), path$ops, paste0(path$ops, "<-")))
    list(expr = x, root = path$root, keys = path$keys, value = value, ops = ops,
         dynamic = path$dynamic)
}

# Keep keys as R values. A dollar name is literal, even if a variable
# with the same spelling exists. A symbol inside double brackets is read.
list_path <- function(node) {
    keys <- list()
    ops <- character()
    dynamic <- FALSE
    while (is.call(node)) {
        op <- head_name(node)
        if (!op %in% c("$", "[[") || length(node) != 3L || !plain_args(node) ||
            length(keys) == 32L) return(NULL)
        key <- node[[3L]]
        if (op == "$" && is.name(key)) key <- as.character(key)
        if (op == "[[" && variable(key)) {
            dynamic <- TRUE
        } else if (!typeof(key) %in% c("character", "integer", "double") ||
                   length(key) != 1L || !is.null(attributes(key))) {
            return(NULL)
        }
        keys <- c(list(key), keys)
        ops <- c(op, ops)
        node <- node[[2L]]
    }
    if (!length(keys) || !variable(node)) return(NULL)
    list(root = node, keys = keys, ops = ops, dynamic = dynamic)
}

# Batch only edits whose later steps do not need a new promise. A default
# argument or dynamic index can observe earlier writes. Close the batch
# before that happens. The cap bounds both source size and GC roots.
list_changes <- function(xs, start) {
    first <- list_change(xs[[start]])
    if (is.null(first)) return(NULL)
    changes <- list(first)
    if (first$dynamic) return(changes)
    i <- start + 1L
    while (i <= length(xs) && length(changes) < 32L) {
        edit <- list_change(xs[[i]])
        if (is.null(edit) || edit$dynamic || !identical(edit$root, first$root)) break
        if (is.name(edit$value) && (identical(edit$value, first$root) ||
                                    !identical(edit$value, first$value))) break
        changes[[length(changes) + 1L]] <- edit
        i <- i + 1L
    }
    changes
}

# The previous path's parent copies are still reachable from the new root.
# Reuse only the common part of the two parent paths. In particular a leaf
# installed in the previous step is never assumed to be a private object.
common_parents <- function(previous, keys) {
    i <- 0L
    while (i + 1L < min(length(previous), length(keys)) &&
           identical(previous[[i + 1L]], keys[[i + 1L]])) i <- i + 1L
    i
}

# A batch that returns to a branch can find a private parent by identity,
# even if it used a name on the first visit and a number on the second.
# Consecutive edits on a single path already share their parent variables.
track_parents <- function(changes) {
    paths <- lapply(changes, function(x) x$keys[-length(x$keys)])
    if (sum(lengths(paths) > 0L) < 2L) return(FALSE)
    !all(vapply(paths, identical, TRUE, paths[[1L]]))
}

change_operand <- function(b, k, x) {
    if (!is.name(x)) return(slot_ref(b, x))
    id <- var_id(k, x, "object")
    if (!id %in% k$reads) load_var(k, id)
    paste0("obj", id)
}

edit_path <- function(b, k, edit, rhs, root, missing) {
    keys <- edit$keys
    shared <- common_parents(k$previous, keys)
    parents <- k$parents[seq_len(min(length(k$parents), shared + 1L))]
    if (length(parents)) {
        line(k, "/* Keep %d private parent(s) from the preceding edit. */", length(parents))
    }
    for (depth in seq.int(shared + 1L, length(keys))) {
        copy <- depth > length(parents)
        if (!copy) {
            source <- parents[depth]
        } else if (depth == 1L) {
            source <- root
        } else {
            source <- fresh(k, "branch")
            line(k, "SEXP %s = VECTOR_ELT(%s, %s);", source, parents[depth - 1L], pos)
        }
        if (copy) {
            line(k, 'if (!r2c_plain_list(%s)) DEOPT("expected a plain list");', source)
        }
        previous_pos <- if (depth > shared + 1L) pos
        # A loop supplies the terminal subscript at each iteration, after
        # the parent path has been copied once.
        if (!is.null(keys[[depth]])) {
            key <- change_operand(b, k, keys[[depth]])
            pos <- fresh(k, "index")
            line(k, "R_xlen_t %s = r2c_list_index(%s, %s, %s);", pos, source, key, missing)
            line(k, 'if (%s < 0) DEOPT("list subscript or name");', pos)
        }
        if (copy) {
            node <- fresh(k, "copy")
            track <- depth > 1L && isTRUE(k$track)
            if (track) {
                line(k, "SEXP %s = %s;", node, source)
                line(k, "if (!r2c_owns(%s, private_nodes, n_private)) {", source)
                k$depth <- k$depth + 1L
                line(k, "%s = KEEP(Rf_shallow_duplicate(%s));", node, source)
                line(k, "private_nodes[n_private++] = %s;", node)
            } else {
                line(k, "SEXP %s = KEEP(Rf_shallow_duplicate(%s));", node, source)
            }
            if (depth > 1L) {
                line(k, "SET_VECTOR_ELT(%s, %s, %s);", parents[depth - 1L], previous_pos, node)
            }
            if (track) {
                k$depth <- k$depth - 1L
                line(k, "}")
            }
            parents[depth] <- node
            k$copies <- k$copies + 1L
        }
    }
    if (!is.null(rhs)) line(k, "SET_VECTOR_ELT(%s, %s, %s);", parents[length(keys)], pos, rhs)
    k$parents <- parents
    k$previous <- keys
}

emit_changes <- function(b, changes, last) {
    xs <- lapply(changes, "[[", "expr")
    expr <- if (length(xs) == 1L) xs[[1L]] else as.call(c(list(as.name("{")), xs))
    k <- new_kernel(expr)
    k$kind <- "list_update"
    k$edits <- length(changes)
    k$copies <- 0L
    k$changes <- xs
    k$track <- track_parents(changes)
    k$parents <- character()
    k$previous <- list()
    k$operators <- unique(unlist(lapply(changes, "[[", "ops"), use.names = FALSE))
    symbol <- changes[[1L]]$root
    id <- var_id(k, symbol, "object")
    k$target <- paste0("key", id)
    missing <- slot_ref(b, NA_character_)
    line(k, "/* Complex assignment evaluates the right-hand side first. */")
    line(k, 'if (R_EnvironmentIsLocked(rho)) DEOPT("locked frame");')
    line(k, 'if (!r2c_writable(rho, %s)) DEOPT("reserved temporary");',
         slot_ref(b, as.name("*tmp*")))
    for (i in seq_along(changes)) {
        edit <- changes[[i]]
        if (length(xs) > 1L) line(k, r_comment(edit$expr))
        rhs <- change_operand(b, k, edit$value)
        if (is.name(edit$value)) line(k, 'if (Rf_isNull(%s)) DEOPT("list deletion");', rhs)
        root <- change_operand(b, k, symbol)
        edit_path(b, k, edit, rhs, root, missing)
    }
    line(k, "")
    line(k, "/* Publish just once. Until now every edit is private. */")
    line(k, 'if (!r2c_writable(rho, key%d) || !%s) DEOPT("binding changed");',
         id, base_test(b, k$operators))
    line(k, "r2c_assign(rho, key%d, %s);", id, k$parents[1L])
    line(k, "r2c_list_writes += %d;", k$edits)
    if (k$track) {
        # All copies remain protected until the end of the kernel, even
        # when a later edit replaces an entire branch. The root is separate.
        k$lines <- c("/* Remember only protected copies made by this batch.",
                     " * Revisit a private branch without copying it a second time. */",
                     sprintf("SEXP private_nodes[%d];", k$copies - 1L),
                     "int n_private = 0;", "", k$lines)
        line(k, "r2c_list_copies += 1 + n_private; /* Include the root. */")
    } else {
        line(k, "r2c_list_copies += %d;", k$copies)
    }
    line(k, "result = %s; /* Assignment returns the last value invisibly. */", rhs)
    emit_kernel(b, k, expr, last)
}
