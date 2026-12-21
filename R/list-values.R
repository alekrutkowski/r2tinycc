# Lower only eager, structurally simple list expressions. The dry run
# checks the whole tree first so a rejected constructor cannot leave
# unreachable constants in the compiled program.
list_value_supported <- function(x, level = 0L) {
    if (level > 12L) return(FALSE)
    if (!is.call(x)) return(variable(x) || is.atomic(x) || is.null(x))
    if (head_name(x) != "list") return(!is.null(list_path(x)))
    if (length(x) > 129L) return(FALSE)
    for (i in seq_along(x)[-1L]) {
        if (identical(x[[i]], quote(expr = )) ||
            !list_value_supported(x[[i]], level + 1L)) return(FALSE)
    }
    TRUE
}

list_value_kernel <- function(b, x) {
    if (length(all.names(x)) > 256L || !list_value_supported(x)) return(NULL)
    k <- new_kernel(x)
    k$kind <- if (head_name(x) == "list") "list_create" else "list_read"
    k$list_value <- TRUE
    k$missing <- slot_ref(b, NA_character_)
    value <- list_value(b, k, x)
    line(k, "result = %s;", value)
    k
}

list_value <- function(b, k, x) {
    if (is.null(x)) return("R2C_NIL")
    if (!is.call(x)) return(change_operand(b, k, x))
    if (head_name(x) != "list") return(read_path(b, k, list_path(x)))
    operator(k, "list")
    result <- fresh(k, "items")
    line(k, "/* Keep the original argument order, including unnamed and NULL entries. */")
    line(k, "SEXP %s = KEEP(Rf_allocVector(VECSXP, %d));", result, length(x) - 1L)
    for (i in seq_along(x)[-1L]) {
        value <- list_value(b, k, x[[i]])
        line(k, "SET_VECTOR_ELT(%s, %d, %s);", result, i - 2L, value)
    }
    labels <- names(x)[-1L]
    if (length(labels) && any(nzchar(labels))) {
        line(k, 'Rf_setAttrib(%s, Rf_install("names"), %s);', result, slot_ref(b, labels))
    }
    result
}

read_path <- function(b, k, path) {
    operator(k, path$ops)
    source <- change_operand(b, k, path$root)
    for (i in seq_along(path$keys)) {
        # Only the last double bracket can extract a scalar from an atomic
        # vector. Earlier levels and dollar lookups must be ordinary lists.
        scalar <- i == length(path$keys) && path$ops[i] == "[["
        if (scalar) {
            line(k, "if (!Rf_isVector(%s) || Rf_isObject(%s) || Rf_isS4(%s))",
                 source, source, source)
            line(k, '    DEOPT("class or non-vector");')
        } else {
            line(k, 'if (!r2c_plain_list(%s)) DEOPT("expected a plain list");', source)
        }
        key <- change_operand(b, k, path$keys[[i]])
        if (scalar) {
            line(k, 'if (TYPEOF(%s) == STRSXP && Rf_isArray(%s)) DEOPT("array names");',
                 key, source)
        }
        index <- fresh(k, "index")
        line(k, "R_xlen_t %s = r2c_list_index(%s, %s, %s);", index, source, key, k$missing)
        line(k, 'if (%s < 0) DEOPT("subscript or name");', index)
        part <- fresh(k, "part")
        if (scalar) {
            line(k, "SEXP %s = r2c_list_element(%s, %s);", part, source, index)
            line(k, 'if (!%s) DEOPT("unsupported element type");', part)
            line(k, "(void)KEEP(%s);", part)
        } else {
            line(k, "SEXP %s = VECTOR_ELT(%s, %s);", part, source, index)
        }
        source <- part
    }
    source
}
