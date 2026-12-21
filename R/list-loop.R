# Recognize simple replacement loops without assuming a storage type for the
# destination. The numerical compiler gets first choice where both apply.
# A complete loop with a single write has no need to allocate a list per edit.
list_loop_spec <- function(x) {
    if (length(x) != 4L || !plain_args(x) || !variable(x[[2L]])) return(NULL)
    index <- x[[2L]]
    seq <- x[[3L]]
    body <- x[[4L]]
    ops <- "for"
    if (head_name(body) == "{" && length(body) == 2L && plain_args(body)) {
        body <- body[[2L]]
        ops <- c(ops, "{")
    }
    if (!head_name(body) %in% c("<-", "=") || length(body) != 3L ||
        head_name(body[[2L]]) != "[[" || length(body[[2L]]) != 3L ||
        !plain_args(body) || !plain_args(body[[2L]])) return(NULL)
    bound <- seq
    direct <- variable(seq)
    if (!direct) {
        if (length(seq) != 2L || !plain_args(seq)) return(NULL)
        if (head_name(seq) == "seq_along") {
            bound <- seq[[2L]]
            ops <- c(ops, "seq_along")
        } else if (head_name(seq) == "seq_len" && head_name(seq[[2L]]) == "length" &&
                   length(seq[[2L]]) == 2L && plain_args(seq[[2L]])) {
            bound <- seq[[2L]][[2L]]
            ops <- c(ops, "seq_len", "length")
        } else return(NULL)
    }
    if (!variable(bound) || identical(bound, index)) return(NULL)

    # Recognize positions[i] and values[[i]]. The loop variable cannot be
    # overwritten, and neither source can be the evolving destination.
    indexed <- function(z) {
        !direct && head_name(z) %in% c("[", "[[") && length(z) == 3L &&
            plain_args(z) && variable(z[[2L]]) && identical(z[[3L]], index)
    }
    lhs_key <- body[[2L]][[3L]]
    rhs <- body[[3L]]
    positions <- if (direct) seq
    if (!identical(lhs_key, index)) {
        if (!indexed(lhs_key)) return(NULL)
        positions <- lhs_key[[2L]]
        ops <- c(ops, head_name(lhs_key))
    }
    source <- NULL
    if (indexed(rhs)) {
        source <- rhs[[2L]]
        ops <- c(ops, head_name(rhs))
    } else if (!variable(rhs) && (!is.atomic(rhs) || is.null(rhs))) return(NULL)
    template <- body
    template[[2L]][[3L]] <- index
    template[[3L]] <- 1L
    edit <- list_change(template)
    if (is.null(edit) || identical(edit$root, index)) return(NULL)
    for (z in list(positions, source, rhs)) {
        if (identical(z, index) || identical(z, edit$root)) return(NULL)
    }
    n <- length(edit$keys)
    edit$keys[n] <- list(NULL)
    if (any(vapply(edit$keys, is.name, logical(1)))) return(NULL)
    list(expr = x, index = index, bound = bound, positions = positions,
         source = source, rhs = rhs, direct = direct, edit = edit,
         ops = unique(c(ops, edit$ops)))
}

list_loop_kernel <- function(b, info) {
    k <- new_kernel(info$expr)
    # A numerical loop tracks lazy scalar loads and dirty bindings. Here the
    # list and final iteration variable are published explicitly, once.
    k$loop <- FALSE
    k$kind <- "list_loop"
    k$operators <- info$ops
    k$parents <- character()
    k$previous <- list()
    k$copies <- 0L
    target <- var_id(k, info$edit$root, "object")
    index <- var_id(k, info$index, "object")
    k$target <- paste0("key", c(target, index))
    line(k, 'if (R_EnvironmentIsLocked(rho)) DEOPT("locked frame");')
    line(k, 'if (!r2c_writable(rho, %s)) DEOPT("reserved temporary");',
         slot_ref(b, as.name("*tmp*")))
    bound <- change_operand(b, k, info$bound)
    line(k, 'if (!Rf_isVector(%s) || Rf_isObject(%s) || Rf_isS4(%s))', bound, bound, bound)
    line(k, '    DEOPT("iteration sequence");')
    line(k, "R_xlen_t n = XLENGTH(%s);", bound)
    line(k, 'if (n > INT_MAX) DEOPT("long sequence");')
    if (info$direct) list_positions(b, k, info)
    line(k, "/* An empty sequence binds only the loop variable. */")
    line(k, "if (!n) {")
    line(k, "    r2c_assign(rho, key%d, R2C_NIL);", index)
    line(k, "} else {")
    k$depth <- 1L
    if (!is.null(info$source)) {
        values <- change_operand(b, k, info$source)
        line(k, "SEXP values = %s;", values)
        line(k, 'if (!Rf_isVector(values) || Rf_isObject(values) || Rf_isS4(values) ||')
        line(k, '    XLENGTH(values) < n) DEOPT("value source");')
        if (head_name(info$rhs) == "[") {
            line(k, "if (ANY_ATTRIB(values) || TYPEOF(values) == VECSXP ||")
            line(k, '    TYPEOF(values) == EXPRSXP) DEOPT("single bracket subset");')
        }
        line(k, "if (ALTREP(values) && (TYPEOF(values) == VECSXP ||")
        line(k, '    TYPEOF(values) == EXPRSXP)) DEOPT("alternative list source");')
    } else {
        rhs <- change_operand(b, k, info$rhs)
        line(k, "SEXP item = %s;", rhs)
        line(k, 'if (Rf_isNull(item)) DEOPT("list deletion");')
    }
    root <- change_operand(b, k, info$edit$root)
    line(k, "/* Prepare one private path for all the iterations. */")
    edit_path(b, k, info$edit, NULL, root, slot_ref(b, NA_character_))
    leaf <- k$parents[length(k$parents)]
    line(k, "SEXP dest = %s;", leaf)
    if (!is.null(info$positions) && !info$direct) list_positions(b, k, info)
    if (is.null(info$positions)) {
        line(k, 'if (XLENGTH(dest) < n) DEOPT("list extension");')
    }
    line(k, "for (R_xlen_t j = 0; j < n; ++j) {")
    k$depth <- 2L
    line(k, "POLL(j);")
    if (is.null(info$positions)) {
        line(k, "R_xlen_t offset = j;")
    } else {
        line(k, "double pos = READ_AT(positions, j);")
        line(k, "if (!(pos >= 1 && pos <= XLENGTH(dest)) || (R_xlen_t)pos != pos)")
        line(k, '    DEOPT("list subscript or extension");')
        line(k, "R_xlen_t offset = (R_xlen_t)pos - 1;")
    }
    if (!is.null(info$source)) {
        line(k, "SEXP item = r2c_list_element(values, j);")
        line(k, 'if (!item || Rf_isNull(item)) DEOPT("element or list deletion");')
        line(k, "PROTECT(item);")
    }
    line(k, "SET_VECTOR_ELT(dest, offset, item);")
    if (!is.null(info$source)) line(k, "UNPROTECT(1);")
    k$depth <- 1L
    line(k, "}")
    line(k, "/* The caller sees the final loop index and the updated version. */")
    line(k, "if (!r2c_writable(rho, key%d) || !r2c_writable(rho, key%d) ||", index, target)
    line(k, '    !%s) DEOPT("binding changed");', base_test(b, info$ops))
    if (info$direct) {
        line(k, "SEXP last = KEEP(r2c_box(READ_AT(positions, n - 1), positions.type));")
    } else {
        line(k, "SEXP last = KEEP(Rf_ScalarInteger((int)n));")
    }
    line(k, "r2c_assign(rho, key%d, last);", index)
    line(k, "r2c_assign(rho, key%d, %s);", target, k$parents[1L])
    line(k, "r2c_list_writes += (double)n;")
    line(k, "r2c_list_copies += %d;", k$copies)
    k$depth <- 0L
    line(k, "}")
    k
}

list_positions <- function(b, k, info) {
    positions <- change_operand(b, k, info$positions)
    line(k, "r2c_view positions;")
    line(k, "if (!r2c_view_of(&positions, %s, R2C_PLAIN) ||", positions)
    line(k, '    positions.type == R2C_BOOL || positions.n < n) DEOPT("positions");')
}
