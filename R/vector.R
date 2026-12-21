accumulation_step <- function(op, acc, value) {
    # With a narrower accumulator accept only exact intermediate integers.
    # 2^52 leaves room on both sides of the test after rounding.
    c(sprintf("%s %s= %s;", acc, if (op == "prod") "*" else "+", value),
      sprintf("if (!same_precision && (fabs((double)%s) > 4503599627370496.0 ||", acc),
      sprintf('    floor(%s) != %s)) DEOPT("R accumulation precision");', value, value))
}

vector_expression <- function(k, x) {
    op <- head_name(x)
    if (op %in% c("[", "[[")) return(object_access(k, x, op))
    if (op %in% c(names(object_tests), "typeof")) return(object_query(k, x, op))
    if (op %in% c("Re", "Im", "Conj", "Mod", "Arg")) {
        return(complex_component(k, x, op))
    }
    if (op %in% c("numeric", "double", "integer", "logical", "character",
                  "complex", "raw", "vector", "length",
                  "nrow", "ncol")) {
        return(vector_shape(k, x, op))
    }
    reduce <- op %in% c("sum", "prod", "min", "max", "mean")
    if (reduce) {
        if (length(x) != 2L) decline()
        k$kind <- "reduction"
        operator(k, op)
        if (op == "mean") {
            # UseMethod can dispatch on an implicit class without attributes.
            for (method in c("mean.numeric", "mean.integer", "mean.logical",
                             "mean.double", "mean.default")) operator(k, method)
        }
        x <- x[[2L]]
    }
    value <- compile_value(k, x)
    # All non-scalar values are derived from that same labelled input.
    # With two inputs, R's choice of names can depend on length and order.
    # atan2 can use labels from its first argument even on a length tie.
    k$copy_shape <- length(k$vars) == 1L && !reduce && !"atan2" %in% k$operators
    body <- k$lines
    k$lines <- character()
    if (reduce && op %in% c("sum", "mean", "prod")) {
        line(k, "/* Some TinyCC targets store long double in only 64 bits. */")
        line(k, "int digits = sizeof(long double) == sizeof(double) ? DBL_MANT_DIG : LDBL_MANT_DIG;")
        line(k, "int same_precision = digits == Rf_asInteger(SLOT(4));")
        if (op == "mean") {
            line(k, 'if (!same_precision) DEOPT("R accumulation precision");')
        }
    }
    line(k, "R_xlen_t n = 1;")
    for (i in seq_along(k$vars)) {
        load_var(k, i)
        if (reduce && is.null(k$pipeline) && variable(x) && !k$strict &&
            op %in% c("min", "max", "sum")) {
            line(k, "/* R can summarize some compact vectors in constant time. */")
            line(k, 'if (!a%d.d && !a%d.p) DEOPT("deferred vector summary");', i, i)
        }
        line(k, 'if (a%d.n == 0) DEOPT("empty input");', i)
        line(k, 'if (n != 1 && a%d.n != 1 && a%d.n != n) DEOPT("recycling");', i, i)
        line(k, "if (a%d.n > n) n = a%d.n;", i, i)
    }
    if (any(k$operators %in% signed_math)) {
        line(k, "/* Vector math need not have the same zero sign as a scalar opcode. */")
        if (k$copy_shape) {
            line(k, "if (n != 1 || ANY_ATTRIB(obj1)) math_zero = REAL_ELT(SLOT(5), 0);")
        } else {
            line(k, "if (n != 1) math_zero = REAL_ELT(SLOT(5), 0);")
        }
        if (length(k$vars) > 1L) {
            # With broadcasting, one subexpression of a vector expression
            # can still be scalar. Preserve its own math implementation.
            scalar <- paste(sprintf("a%d.n == 1", seq_along(k$vars)), collapse = " || ")
            line(k, 'if (n > 1 && (%s)) DEOPT("mixed scalar and vector math");', scalar)
        }
    }
    fast <- double_vector(k, x, reduce, op)
    k$lines <- c(k$lines, fast)
    line(k, "/* Keep R's type promotion and integer overflow rules. */")
    k$lines <- c(k$lines, k$types)
    line(k, "int type = %s;", value$type)
    if (!reduce) {
        line(k, "result = KEEP(Rf_allocVector(type == R2C_REAL ? REALSXP :")
        line(k, "              type == R2C_BOOL ? LGLSXP : INTSXP, n));")
        line(k, "double *d = type == R2C_REAL ? REAL(result) : NULL;")
        line(k, "int *p = type == R2C_BOOL ? LOGICAL(result) :")
        line(k, "         type == R2C_INT ? INTEGER(result) : NULL;")
        step <- sprintf("if (d) d[j] = %s; else p[j] = (int)%s;", value$value, value$value)
    } else {
        line(k, "long double acc = %s;", if (op == "prod") "1.0" else "0.0")
        step <- switch(op,
            sum = , prod = accumulation_step(op, "acc", value$value),
            mean = sprintf("acc += %s;", value$value),
            min = sprintf("if (!j || %s < acc) acc = %s;", value$value, value$value),
            max = sprintf("if (!j || %s > acc) acc = %s;", value$value, value$value)
        )
    }
    loop <- function(step) {
        line(k, "for (R_xlen_t j = 0; j < n; ++j) {")
        line(k, "    POLL(j);")
        k$lines <- c(k$lines, indent(body), indent(step))
        line(k, "}")
    }
    loop(step)
    if (!reduce) return(invisible(NULL))

    if (op == "mean") {
        line(k, "acc /= n;")
        line(k, "if (type == R2C_REAL) {")
        line(k, "    long double correction = 0.0;")
        start <- length(k$lines)
        loop(sprintf("correction += %s - acc;", value$value))
        correction <- seq.int(start + 1L, length(k$lines))
        k$lines[correction] <- indent(k$lines[correction])
        line(k, "    acc += correction / n;")
        line(k, "}")
    }
    line(k, 'if (!FINITE_NUM((double)acc)) DEOPT("non-finite reduction");')
    if (op %in% c("mean", "prod")) {
        line(k, "type = R2C_REAL;")
    } else {
        line(k, "type = type == R2C_REAL || !FITS_INT(acc) ? R2C_REAL : R2C_INT;")
    }
    line(k, "result = r2c_box((double)acc, type);")
}

# Allocation and shape queries support the setup of common preallocated loops.
vector_shape <- function(k, x, op) {
    operator(k, op)
    allocate <- !op %in% c("length", "nrow", "ncol")
    if (op == "vector") {
        if (length(x) != 3L || !is.character(x[[2L]]) || length(x[[2L]]) != 1L ||
            !x[[2L]] %in% c("numeric", "double", "integer", "logical", "character",
                            "complex", "raw", "list", "expression")) decline()
        op <- x[[2L]]
        x <- x[[3L]]
    } else {
        if (length(x) != 2L) decline()
        if (allocate) x <- x[[2L]]
    }
    if (is.call(x) && head_name(x) %in% c("length", "nrow", "ncol") &&
        length(x) == 2L && plain_args(x)) {
        object_size(k, x)
        if (allocate) line(k, 'if (n > INT_MAX) DEOPT("long allocation");')
    } else if (allocate) {
        if (variable(x)) {
            i <- var_id(k, x, "scalar")
            load_var(k, i)
            line(k, 'if (t%d == R2C_BOOL) DEOPT("logical length");', i)
            value <- paste0("s", i)
        } else {
            if (is.logical(x)) decline()
            value <- constant(x)$value
        }
        line(k, 'if (%s < 0 || %s > INT_MAX || (int)%s != %s) DEOPT("length");',
             value, value, value, value)
        line(k, "R_xlen_t n = (R_xlen_t)%s;", value)
    } else decline()

    if (!allocate) {
        k$kind <- "shape"
        line(k, "result = n > INT_MAX ? Rf_ScalarReal((double)n) : Rf_ScalarInteger((int)n);")
        return(invisible(NULL))
    }
    k$kind <- "allocation"
    type <- switch(op, numeric = , double = "REAL", integer = "INT", logical = "LGL",
                   character = "STR", complex = "CPLX", raw = "RAW", list = "VEC",
                   expression = "EXPR")
    line(k, "result = KEEP(Rf_allocVector(%sSXP, n));", type)
    k$zero_numeric <- type %in% c("REAL", "INT", "LGL")
    if (type == "REAL") {
        line(k, "r2c_clear(REAL(result), n);")
        return(invisible(NULL))
    }
    if (type %in% c("VEC", "EXPR", "STR")) {
        line(k, "/* R initializes every element to NULL or the empty string. */")
        return(invisible(NULL))
    }
    accessor <- switch(type, INT = "INTEGER", LGL = "LOGICAL", CPLX = "COMPLEX", type)
    c_type <- switch(type, REAL = "double", CPLX = "Rcomplex", RAW = "Rbyte", "int")
    line(k, "%s *p = %s(result);", c_type, accessor)
    line(k, "for (R_xlen_t j = 0; j < n; ++j) {")
    line(k, "    POLL(j);")
    line(k, if (type == "CPLX") "    p[j].r = p[j].i = 0.0;" else "    p[j] = 0;")
    line(k, "}")
}
