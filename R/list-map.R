# Map a literal field path over records or read the length of each item.
# Only these exact operations can replace the per-element R callback. A
# user-supplied function, a computed key or dispatch stays with base R.
map_prototype <- function(x) {
    types <- c(logical = "LGL", integer = "INT", double = "REAL", numeric = "REAL",
               character = "STR", complex = "CPLX", raw = "RAW")
    if (is.call(x)) {
        op <- head_name(x)
        if (!op %in% names(types) || !plain_args(x) || length(x) != 2L ||
            !(identical(x[[2L]], 1L) || identical(x[[2L]], 1))) return(NULL)
        return(types[[op]])
    }
    if (!typeof(x) %in% names(types) || length(x) != 1L ||
        !is.null(attributes(x))) return(NULL)
    types[[typeof(x)]]
}

list_map_spec <- function(x) {
    op <- head_name(x)
    typed <- op == "vapply"
    expected <- if (typed) 4L else 3L
    if (length(x) < expected || length(x) > expected + 2L) return(NULL)
    for (i in seq_along(x)[-1L]) if (identical(x[[i]], quote(expr = ))) return(NULL)
    if (!variable(x[[2L]])) return(NULL)
    tags <- names(x)
    if (is.null(tags)) tags <- rep("", length(x))
    if (anyNA(tags)) return(NULL)
    keep_names <- TRUE
    n <- length(x)
    if (typed && tags[n] == "USE.NAMES") {
        if (!identical(x[[n]], TRUE) && !identical(x[[n]], FALSE)) return(NULL)
        keep_names <- x[[n]]
        n <- n - 1L
    }
    if (n < expected) return(NULL)
    wanted <- c("", "X", "FUN", "FUN.VALUE")[seq_len(expected)]
    if (any(nzchar(tags[seq_len(expected)]) & tags[seq_len(expected)] != wanted)) return(NULL)
    type <- if (typed) map_prototype(x[[4L]]) else "VEC"
    if (is.null(type)) return(NULL)
    ops <- c(op, if (typed && is.call(x[[4L]])) head_name(x[[4L]]))
    fun <- x[[3L]]
    path <- NULL
    sizes <- FALSE
    if (is.name(fun) || (is.character(fun) && length(fun) == 1L && !is.na(fun))) {
        name <- as.character(fun)
        ops <- c(ops, name)
        if (name == "[[" && n == expected + 1L && !nzchar(tags[n])) {
            path <- list_path(call("[[", as.name("item"), x[[n]]))
        } else if (name == "length" && n == expected) {
            sizes <- TRUE
        } else return(NULL)
    } else if (head_name(fun) == "function" && length(fun) %in% 3:4 &&
               n == expected && is.pairlist(fun[[2L]]) && length(fun[[2L]]) == 1L) {
        formal <- names(fun[[2L]])
        if (length(formal) != 1L || !nzchar(formal) || formal == "...") return(NULL)
        value <- fun[[3L]]
        ops <- c(ops, "function")
        if (head_name(value) == "{" && length(value) == 2L && plain_args(value)) {
            value <- value[[2L]]
            ops <- c(ops, "{")
        }
        if (head_name(value) == "length" && length(value) == 2L &&
            plain_args(value) && identical(value[[2L]], as.name(formal))) {
            sizes <- TRUE
            ops <- c(ops, "length")
        } else {
            path <- list_path(value)
            if (is.null(path) || !identical(path$root, as.name(formal))) return(NULL)
            ops <- c(ops, path$ops)
        }
    } else return(NULL)

    if (sizes) {
        if (!type %in% c("INT", "REAL", "VEC")) return(NULL)
    } else if (is.null(path) || path$dynamic) return(NULL)
    list(input = x[[2L]], type = type, ops = unique(ops), sizes = sizes,
         keys = path$keys, names = keep_names)
}

list_map_kernel <- function(b, x) {
    spec <- list_map_spec(x)
    if (is.null(spec)) return(NULL)
    k <- new_kernel(x)
    k$kind <- "list_map"
    k$list_value <- TRUE
    k$operators <- spec$ops
    source <- change_operand(b, k, spec$input)
    line(k, 'if (!r2c_plain_list(%s)) DEOPT("list method or attributes");', source)
    line(k, "R_xlen_t n = XLENGTH(%s);", source)
    line(k, 'if (n > INT_MAX) DEOPT("long input");')
    if (spec$names) {
        line(k, 'SEXP labels = KEEP(Rf_getAttrib(%s, Rf_install("names")));', source)
    }
    line(k, "/* Allocate just the output. Each iteration reads a borrowed child. */")
    line(k, "result = KEEP(Rf_allocVector(%sSXP, n));", spec$type)
    if (length(spec$keys)) {
        missing <- slot_ref(b, NA_character_)
        named <- vapply(spec$keys, is.character, logical(1))
        if (any(named)) {
            line(k, "/* The field names are constants across the whole traversal. */")
            line(k, 'SEXP names_attr = Rf_install("names");')
            line(k, "SEXP na_string = STRING_ELT(%s, 0);", missing)
        }
        for (i in seq_along(spec$keys)) {
            ref <- slot_ref(b, spec$keys[[i]])
            if (named[i]) line(k, "SEXP field%d = STRING_ELT(%s, 0);", i, ref)
            else line(k, "SEXP key_at_%d = %s;", i, ref)
        }
    }
    line(k, "for (R_xlen_t j = 0; j < n; ++j) {")
    k$depth <- 1L
    line(k, "POLL(j);")
    line(k, "SEXP item = VECTOR_ELT(%s, j);", source)
    if (spec$sizes) {
        line(k, "if (Rf_isObject(item) || Rf_isS4(item) ||")
        line(k, '    !(Rf_isVector(item) || Rf_isNull(item))) DEOPT("length method");')
        line(k, "R_xlen_t size = Rf_isNull(item) ? 0 : XLENGTH(item);")
        line(k, 'if (size > INT_MAX) DEOPT("long item");')
        line(k, switch(spec$type,
            VEC = "SET_VECTOR_ELT(result, j, Rf_ScalarInteger((int)size));",
            INT = "INTEGER(result)[j] = (int)size;",
            REAL = "REAL(result)[j] = (double)size;"))
    } else {
        for (i in seq_along(spec$keys)) {
            line(k, 'if (!r2c_plain_list(item)) DEOPT("record or method");')
            if (named[i]) {
                line(k, "R_xlen_t index%d = r2c_name_index(Rf_getAttrib(item, names_attr),", i)
                line(k, "    XLENGTH(item), field%d, na_string);", i)
            } else {
                line(k, "R_xlen_t index%d = r2c_list_index(item, key_at_%d, %s);", i, i, missing)
            }
            line(k, 'if (index%d < 0) DEOPT("missing field or subscript");', i)
            line(k, "item = VECTOR_ELT(item, index%d);", i)
        }
        if (spec$type == "VEC") {
            line(k, "SET_VECTOR_ELT(result, j, item);")
        } else {
            line(k, "/* Let vapply handle any promotion or shape mismatch. */")
            line(k, "if (TYPEOF(item) != %sSXP || XLENGTH(item) != 1 ||", spec$type)
            line(k, '    Rf_isObject(item) || Rf_isS4(item)) DEOPT("typed result");')
            line(k, switch(spec$type,
                INT = "INTEGER(result)[j] = INTEGER_ELT(item, 0);",
                LGL = "LOGICAL(result)[j] = LOGICAL_ELT(item, 0);",
                REAL = "REAL(result)[j] = REAL_ELT(item, 0);",
                STR = "SET_STRING_ELT(result, j, STRING_ELT(item, 0));",
                RAW = "RAW(result)[j] = RAW_ELT(item, 0);",
                CPLX = "COMPLEX(result)[j] = COMPLEX_RO(item)[0];"))
        }
    }
    k$depth <- 0L
    line(k, "}")
    if (spec$names) {
        line(k, 'if (!Rf_isNull(labels)) Rf_setAttrib(result, Rf_install("names"), labels);')
    }
    k
}
