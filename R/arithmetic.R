# An operand is a C expression for a double plus its R type tag. Each
# nontrivial operation is evaluated exactly once in a named temporary.
operand <- function(value, type) list(value = value, type = type)

constant <- function(x) {
    if (!is.null(attributes(x)) || length(x) != 1L ||
        !typeof(x) %in% c("integer", "double", "logical") || !is.finite(x)) {
        decline()
    }
    text <- sprintf("%.17g", as.double(x))
    text <- chartr(",", ".", text)
    if (!grepl("^-?[0-9]+(\\.[0-9]+)?([eE][+-]?[0-9]+)?$", text)) decline()
    if (!grepl("[.eE]", text)) text <- paste0(text, ".0")
    type <- switch(typeof(x), double = "R2C_REAL", integer = "R2C_INT",
                   logical = "R2C_BOOL")
    operand(paste0("(", text, ")"), type)
}

promote <- function(a, b = "R2C_INT") {
    if ("R2C_REAL" %in% c(a, b)) return("R2C_REAL")
    if (all(c(a, b) %in% c("R2C_BOOL", "R2C_INT"))) return("R2C_INT")
    sprintf("PROMOTE(%s, %s)", a, b)
}

temporary <- function(k, expression, type, guard = TRUE, integer_zero = FALSE) {
    # Force the arguments before appending, since lowering a child emits lines.
    force(expression)
    force(type)
    name <- fresh(k, "term_")
    if (startsWith(type, "PROMOTE(")) {
        tag <- paste0(name, "_type")
        definition <- sprintf("int %s = %s;", tag, type)
        if (k$loop) line(k, definition) else k$types <- c(k$types, definition)
        type <- tag
    }
    line(k, "double %s = %s;", name, expression)
    if (integer_zero && type != "R2C_REAL") {
        # A tagged integer has no negative zero. A later double operation
        # such as atan2() can observe the sign even when the value is zero.
        line(k, "/* Keep integer zero unsigned across later promotion to double. */")
        line(k, "if (%s != R2C_REAL && %s == 0.0) %s = 0.0;", type, name, name)
    }
    if (guard) {
        line(k, 'if (!VALID_NUM(%s, %s)) DEOPT("non-finite value or integer overflow");',
             name, type)
    }
    operand(name, type)
}

read_operand <- function(k, x) {
    if (length(k$locals)) {
        local <- k$locals[[as.character(x)]]
        if (!is.null(local)) {
            i <- k$producer[[as.character(x)]]
            k$uses[i] <- k$uses[i] + 1L
            return(local)
        }
    }
    if (k$loop) {
        i <- var_id(k, x, "scalar")
        load_var(k, i)
        if (i %in% k$indices) {
            line(k, 'if (dirty%d == 2) DEOPT("empty loop index");', i)
        }
        return(operand(paste0("s", i), paste0("t", i)))
    }
    i <- var_id(k, x, "vector")
    key <- paste0("a", i)
    if (!is.null(k$cache[[key]])) return(k$cache[[key]])
    value <- temporary(k, sprintf("READ_AT(a%d, a%d.n == 1 ? 0 : j)", i, i),
                       paste0(key, ".type"))
    k$cache[[key]] <- value
    value
}

unary_math <- c(abs = "fabs", sqrt = "sqrt", exp = "exp", expm1 = "expm1",
                log = "log", log1p = "log1p", log10 = "log10", log2 = "log2",
                sin = "sin", cos = "cos", tan = "tan", asin = "asin",
                acos = "acos", atan = "atan", sinh = "sinh", cosh = "cosh",
                tanh = "tanh", floor = "floor", ceiling = "ceil", trunc = "trunc")

signed_math <- c("log1p", "sinh", "tanh", "sin", "tan", "asin", "atan", "expm1")

math_expr <- function(op, arg) {
    call <- sprintf("%s(%s)", unary_math[[op]], arg)
    # A number of R's math functions canonicalize -0 to +0. The sign
    # matters for later operations such as atan2() and 1 / result.
    if (op == "abs") return(sprintf("(0.0 + %s)", call))
    if (op %in% signed_math) return(sprintf("(math_zero + %s)", call))
    call
}

compile_value <- function(k, x) {
    if (variable(x)) return(read_operand(k, x))
    if (!is.call(x)) return(constant(x))
    op <- head_name(x)
    if (!nzchar(op) || !plain_args(x)) decline()
    operator(k, op)
    if (k$loop && op %in% missing_predicates && length(x) == 2L) {
        return(element_predicate(k, x[[2L]], op))
    }
    if (k$loop && op %in% c("[", "[[")) return(read_element(k, x))
    if (k$loop && op %in% c("length", "nrow", "ncol") && length(x) == 2L) {
        i <- var_id(k, x[[2L]], if (op == "length") "vector" else "matrix")
        load_var(k, i)
        field <- switch(op, length = "n", nrow = "rows", ncol = "cols")
        value <- sprintf("a%d.%s", i, field)
        line(k, 'if (%s > INT_MAX) DEOPT("long length");', value)
        return(operand(sprintf("((double)%s)", value), "R2C_INT"))
    }
    if (length(x) == 2L) {
        a <- compile_value(k, x[[2L]])
        if (op == "(") return(a)
        if (op == "!") return(temporary(k, paste0("!", a$value), "R2C_BOOL", FALSE))
        if (op %in% c("+", "-")) {
            return(temporary(k, paste0(op, a$value), promote(a$type), FALSE,
                             integer_zero = op == "-"))
        }
        if (op %in% names(unary_math)) {
            # Range reduction differs across R and system math libraries.
            # Large angles can produce entirely different answers on Windows.
            if (op %in% c("sin", "cos", "tan")) {
                line(k, 'if (fabs(%s) > 1024.0) DEOPT("large angle");', a$value)
            }
            type <- if (op == "abs") promote(a$type) else "R2C_REAL"
            return(temporary(k, math_expr(op, a$value), type))
        }
        decline()
    }
    if (length(x) != 3L) decline()
    a <- compile_value(k, x[[2L]])
    b <- compile_value(k, x[[3L]])
    cmp <- c("==", "!=", "<", ">", "<=", ">=")
    if (op %in% c("+", "-", "*", "/", cmp)) {
        type <- if (op %in% cmp) "R2C_BOOL" else if (op == "/") "R2C_REAL" else {
            promote(a$type, b$type)
        }
        expr <- sprintf("%s %s %s", a$value, op, b$value)
        return(temporary(k, expr, type, !op %in% cmp, integer_zero = op == "*"))
    }
    if (op %in% c("&", "|")) {
        expr <- sprintf("(%s != 0.0) %s (%s != 0.0)", a$value, op, b$value)
        return(temporary(k, expr, "R2C_BOOL", FALSE))
    }
    if (op == "^") {
        square <- identical(x[[3L]], 2) || identical(x[[3L]], 2L)
        expr <- if (square) sprintf("%s * %s", a$value, a$value) else {
            sprintf("R_pow(%s, %s)", a$value, b$value)
        }
        return(temporary(k, expr, "R2C_REAL"))
    }
    if (op == "atan2") {
        return(temporary(k, sprintf("atan2(%s, %s)", a$value, b$value), "R2C_REAL"))
    }
    if (op %in% c("%%", "%/%")) {
        # Only optimize integral values in a range where the integer quotient
        # and remainder are exact. R's floating modulus has extra corrections.
        for (z in c(a$value, b$value)) {
            line(k, 'if (!FITS_INT(%s) || (int)%s != %s) DEOPT("non-integer modulus");',
                 z, z, z)
        }
        line(k, 'if (%s == 0) DEOPT("zero divisor");', b$value)
        q <- sprintf("(0.0 + floor(%s / %s))", a$value, b$value)
        expr <- if (op == "%%") {
            sprintf("(0.0 + (%s - %s * %s))", a$value, b$value, q)
        } else q
        return(temporary(k, expr, promote(a$type, b$type)))
    }
    decline()
}
