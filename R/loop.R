# Imperative scalar loops. Input vectors are read-only. The first indexed
# write takes a private copy and subsequent reads see that copy.
checked_index <- function(k, x, bound) {
    z <- compile_value(k, x)
    if (z$type == "R2C_BOOL") decline()
    index <- fresh(k, "index_")
    line(k, 'if (%s == R2C_BOOL || %s < 1 || %s > %s) DEOPT("subscript");',
         z$type, z$value, z$value, bound)
    line(k, "R_xlen_t %s = (R_xlen_t)%s;", index, z$value)
    line(k, 'if ((double)%s != %s) DEOPT("fractional subscript");', index, z$value)
    paste0("(", index, " - 1)")
}

element <- function(k, x) {
    if (!plain_args(x) || !length(x) %in% 3:4) decline()
    matrix <- length(x) == 4L
    i <- var_id(k, x[[2L]], if (matrix) "matrix" else "vector")
    load_var(k, i)
    if (matrix) {
        row <- checked_index(k, x[[3L]], paste0("a", i, ".rows"))
        col <- checked_index(k, x[[4L]], paste0("a", i, ".cols"))
        offset <- sprintf("(%s + %s * a%d.rows)", row, col, i)
    } else {
        offset <- checked_index(k, x[[3L]], paste0("a", i, ".n"))
    }
    list(id = i, offset = offset)
}

read_element <- function(k, x) {
    # Identical element reads inside one pure RHS can share a bounds check.
    for (prev in k$elements) {
        if (identical(prev$expr, x)) return(prev$value)
    }
    el <- element(k, x)
    value <- temporary(k, sprintf("READ_AT(a%d, %s)", el$id, el$offset),
                       paste0("a", el$id, ".type"))
    k$elements[[length(k$elements) + 1L]] <- list(expr = x, value = value)
    value
}

write_element <- function(k, lhs, value) {
    operator(k, paste0(head_name(lhs), "<-"))
    el <- element(k, lhs)
    i <- el$id
    k$writes <- union(k$writes, i)
    line(k, "/* Logical, integer and double tags are ordered by widening. */")
    line(k, 'if (%s > a%d.type) DEOPT("replacement needs promotion");', value$type, i)
    line(k, "if (!dirty%d) {", i)
    if (isTRUE(k$plain_fill)) {
        # A single assignment has forced every operand by the first write.
        # No later iteration can force a new argument that exposes the buffer.
        k$reuse <- TRUE
        line(k, "    /* The complete right-hand side has run before this alias check. */")
        line(k, "    if (obj%d == fresh && a%d.n == %s && !MAYBE_SHARED(fresh)) {",
             i, i, k$fill_length)
        line(k, "        reused_length = a%d.n;", i)
        line(k, "    } else {")
        line(k, "        obj%d = KEEP(Rf_duplicate(obj%d));", i, i)
        line(k, "    }")
    } else {
        line(k, "    obj%d = KEEP(Rf_duplicate(obj%d));", i, i)
    }
    line(k, "    if (a%d.type == R2C_REAL) {", i)
    line(k, "        write%d = REAL(obj%d);", i, i)
    line(k, "        a%d.d = write%d;", i, i)
    line(k, "    } else {")
    line(k, "        cells%d = a%d.type == R2C_INT ? INTEGER(obj%d) : LOGICAL(obj%d);",
         i, i, i, i)
    line(k, "        a%d.p = cells%d;", i, i)
    line(k, "    }")
    line(k, "    dirty%d = 1;", i)
    line(k, "}")
    line(k, "if (write%d) write%d[%s] = %s;", i, i, el$offset, value$value)
    line(k, "else cells%d[%s] = (int)%s;", i, el$offset, value$value)
}

# The general typed writer can also reuse an adjacent zero allocation.
# Require one unconditional assignment, a complete linear traversal and
# no reads from the target on its right-hand side. Index expressions and
# operands still go through the checked numerical expression compiler.
plain_fill <- function(x, target) {
    if (is.null(target) || head_name(x) != "for" || length(x) != 4L) return(FALSE)
    seq <- x[[3L]]
    if (!head_name(seq) %in% c("seq_along", "seq_len") ||
        length(seq) != 2L) return(FALSE)
    body <- x[[4L]]
    if (head_name(body) == "{" && length(body) == 2L) body <- body[[2L]]
    if (!head_name(body) %in% c("<-", "=") || length(body) != 3L) return(FALSE)
    lhs <- body[[2L]]
    head_name(lhs) %in% c("[", "[[") && length(lhs) == 3L &&
        identical(lhs[[2L]], as.name(target)) && identical(lhs[[3L]], x[[2L]]) &&
        !target %in% all.names(body[[3L]])
}

write_scalar <- function(k, i, value) {
    k$known <- union(k$known, i)
    k$writes <- union(k$writes, i)
    line(k, "s%d = %s;", i, value$value)
    line(k, "t%d = %s;", i, value$type)
    line(k, "loaded%d = dirty%d = 1;", i, i)
}

loop_statement <- function(k, x) {
    if (!is.call(x) || !plain_args(x)) decline()
    op <- head_name(x)
    operator(k, op)
    k$elements <- list()
    if (k$depth && op != "{") line(k, r_comment(x))
    known <- k$known
    if (op == "{") {
        for (i in seq_along(x)[-1L]) loop_statement(k, x[[i]])
    } else if (op == "for" && length(x) == 4L) {
        emit_for(k, x)
    } else if ((op == "while" && length(x) == 3L) ||
               (op == "repeat" && length(x) == 2L)) {
        line(k, "for (;;) {")
        k$depth <- k$depth + 1L
        line(k, "POLL(++ticks);")
        if (op == "while") {
            condition <- compile_value(k, x[[2L]])
            line(k, "if (!(%s)) break;", condition$value)
        }
        loop_statement(k, x[[length(x)]])
        k$depth <- k$depth - 1L
        line(k, "}")
    } else if (op %in% c("break", "next") && length(x) == 1L) {
        line(k, if (op == "break") "break;" else "continue;")
    } else if (op == "if" && length(x) %in% 3:4) {
        condition <- compile_value(k, x[[2L]])
        line(k, "if (%s) {", condition$value)
        k$depth <- k$depth + 1L
        loop_statement(k, x[[3L]])
        k$depth <- k$depth - 1L
        if (length(x) == 4L) {
            line(k, "} else {")
            k$known <- known
            k$depth <- k$depth + 1L
            loop_statement(k, x[[4L]])
            k$depth <- k$depth - 1L
        }
        line(k, "}")
    } else if (op %in% c("<-", "=") && length(x) == 3L) {
        value <- compile_value(k, x[[3L]])
        lhs <- x[[2L]]
        if (variable(lhs)) {
            write_scalar(k, var_id(k, lhs, "scalar"), value)
        } else if (head_name(lhs) %in% c("[", "[[")) {
            write_element(k, lhs, value)
        } else decline()
    } else decline()
    if (op %in% c("for", "while", "repeat", "if")) k$known <- known
    invisible(NULL)
}

# Save the range once. Assigning to the loop index or changing the variables
# used in the bounds must not affect the R sequence currently being traversed.
emit_for <- function(k, x) {
    index <- var_id(k, x[[2L]], "scalar")
    k$indices <- union(k$indices, index)
    seq <- x[[3L]]
    op <- head_name(seq)
    if (is.call(seq) && !plain_args(seq)) decline()
    if (nzchar(op)) operator(k, op)
    j <- fresh(k, "j")
    n <- fresh(k, "n")
    from_vector <- variable(seq)
    if (from_vector || (op == "seq_along" && length(seq) == 2L)) {
        i <- var_id(k, if (from_vector) seq else seq[[2L]], "vector")
        load_var(k, i)
        line(k, "R_xlen_t %s = a%d.n;", n, i)
        line(k, 'if (%s > INT_MAX) DEOPT("long sequence");', n)
        if (from_vector) line(k, "r2c_view source%s = a%d;", j, i)
        value <- operand(sprintf("((double)%s + 1.0)", j), "R2C_INT")
    } else if (op == "seq_len" && length(seq) == 2L) {
        length_arg <- compile_value(k, seq[[2L]])$value
        line(k, 'if (%s < 0 || %s > INT_MAX || (int)%s != %s) DEOPT("sequence length");',
             length_arg, length_arg, length_arg, length_arg)
        line(k, "R_xlen_t %s = (R_xlen_t)%s;", n, length_arg)
        value <- operand(sprintf("((double)%s + 1.0)", j), "R2C_INT")
    } else if (op == ":" && length(seq) == 3L) {
        a <- compile_value(k, seq[[2L]])$value
        b <- compile_value(k, seq[[3L]])$value
        for (z in c(a, b)) {
            line(k, 'if (!FITS_INT(%s) || (int)%s != %s) DEOPT("sequence bound");',
                 z, z, z)
        }
        line(k, "double start%s = %s, step%s = %s > %s ? -1.0 : 1.0;", j, a, j, a, b)
        line(k, "R_xlen_t %s = (R_xlen_t)fabs(%s - %s) + 1;", n, b, a)
        value <- operand(sprintf("(start%s + step%s * (double)%s)", j, j, j), "R2C_INT")
    } else decline()

    line(k, "/* An empty sequence leaves the R loop variable bound to NULL. */")
    if (isTRUE(k$plain_fill)) k$fill_length <- n
    line(k, "loaded%d = 1;", index)
    line(k, "dirty%d = 2;", index)
    line(k, "for (R_xlen_t %s = 0; %s < %s; ++%s) {", j, j, n, j)
    k$depth <- k$depth + 1L
    line(k, "POLL(++ticks);")
    if (from_vector) {
        value <- temporary(k, sprintf("READ_AT(source%s, %s)", j, j),
                           paste0("source", j, ".type"))
    }
    write_scalar(k, index, value)
    loop_statement(k, x[[4L]])
    k$depth <- k$depth - 1L
    line(k, "}")
    # Rewriting a vector used by a value iteration would require an extra
    # snapshot for a nested iteration over an already-modified private copy.
    if (from_vector && i %in% k$writes) decline()
}
