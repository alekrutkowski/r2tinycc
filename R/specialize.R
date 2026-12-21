# TinyCC does little optimizing itself. For straight-line arithmetic on
# plain double vectors, move type checks and bounds checks out of the loop.
# The tagged kernel remains available for integers and other shapes.
double_expr <- function(x, read) {
    if (variable(x)) return(read(x))
    if (!is.call(x)) {
        if (typeof(x) != "double") decline()
        return(constant(x)$value)
    }
    op <- head_name(x)
    if (op %in% c("[", "[[")) return(read(x))
    if (length(x) == 2L) {
        arg <- double_expr(x[[2L]], read)
        if (op == "(") return(arg)
        if (op %in% c("-", "+")) return(sprintf("(%s%s)", op, arg))
        if (op %in% c("sin", "cos", "tan")) decline()
        if (op %in% names(unary_math)) {
            return(math_expr(op, arg))
        }
        decline()
    }
    if (length(x) != 3L) decline()
    left <- double_expr(x[[2L]], read)
    if (op == "^" && (identical(x[[3L]], 2) || identical(x[[3L]], 2L))) {
        if (nchar(left) > 80L) decline()
        return(sprintf("(%s * %s)", left, left))
    }
    if (!op %in% c("+", "-", "*", "/")) decline()
    right <- double_expr(x[[3L]], read)
    sprintf("(%s %s %s)", left, op, right)
}

# One double input and finite constants under +, - and * have no domain
# warnings and no competing NA/NaN sources. Plain IEEE arithmetic can store
# even non-finite results directly. Powers here are literal squares lowered
# to multiplication. Conditions and strict mode retain the finite checks.
direct_store <- function(k) {
    !k$strict && length(k$vars) == 1L &&
        all(k$operators %in% c("+", "-", "*", "^", "(", "{", "<-", "=", "return"))
}

# Four independent writes share the loop counter and interrupt check. The
# local macro keeps the actual computation in one place in the C listing.
# It never takes an expression with side effects as its argument.
four_at_a_time <- function(result) {
    active <- result$lines[!grepl("^/\\*", result$lines)]
    statements <- c(active, sprintf("out[j] = %s;", result$value))
    statements <- gsub("[j]", "[pos]", statements, fixed = TRUE)
    c("/* One input and ordinary double arithmetic preserve R's IEEE values.",
      " * Process four elements per bounds check, then finish the short tail. */",
      "#define R2C_WRITE(pos) do { \\",
      paste0("    ", statements, " \\"), "} while (0)",
      "R_xlen_t j = 0;",
      "for (; n - j >= 4; j += 4) {", "    POLL(j);",
      "    R2C_WRITE(0);", "    R2C_WRITE(1);",
      "    R2C_WRITE(2);", "    R2C_WRITE(3);",
      "    p1 += 4;", "    out += 4;", "}",
      "for (; j < n; ++j) {", "    R2C_WRITE(0);",
      "    ++p1;", "    ++out;", "}", "#undef R2C_WRITE")
}

double_vector <- function(k, x, reduce, op) {
    if (!length(k$vars) || (reduce && !op %in% c("sum", "prod", "min", "max"))) {
        return(NULL)
    }
    result <- tryCatch(double_pipeline(k, x), r2c_decline = function(e) NULL)
    if (is.null(result)) return(NULL)
    value <- result$value
    indices <- seq_along(k$vars)
    test <- paste(sprintf("a%d.d != NULL", indices), collapse = " && ")
    declarations <- sprintf("const double *p%d = a%d.d;", indices, indices)
    if (length(indices) > 1L) {
        declarations <- c(declarations, "/* A scalar has stride zero and is broadcast. */",
                          sprintf("R_xlen_t stride%d = a%d.n == 1 ? 0 : 1;", indices, indices))
    }
    if (reduce && op %in% c("min", "max")) {
        begin <- "double best = 0.0;"
        step <- c(sprintf("double value = %s;", value),
                  'if (!FINITE_NUM(value)) DEOPT("non-finite reduction input");',
                  sprintf("if (!j || value %s best) best = value;", if (op == "min") "<" else ">"))
        end <- "result = Rf_ScalarReal(best);"
    } else if (reduce) {
        begin <- sprintf("long double total = %s;", if (op == "prod") "1.0" else "0.0")
        test <- paste("same_precision &&", test)
        step <- c(sprintf("double value = %s;", value),
                  sprintf("total %s= value;", if (op == "prod") "*" else "+"))
        end <- c('if (!FINITE_NUM((double)total)) DEOPT("non-finite reduction");',
                 "result = Rf_ScalarReal((double)total);")
    } else {
        begin <- c("result = KEEP(Rf_allocVector(REALSXP, n));",
                   "double *out = REAL(result);")
        step <- c(sprintf("double value = %s;", value),
                  'if (!FINITE_NUM(value)) DEOPT("non-finite value");', "out[j] = value;")
        end <- character()
    }
    traversal <- if (!reduce && direct_store(k)) {
        four_at_a_time(result)
    } else {
        c("for (R_xlen_t j = 0; j < n; ++j) {", "    POLL(j);",
          indent(result$lines), indent(step), "}")
    }
    k$specialized <- TRUE
    c("/* Double storage permits a single unboxed pass. */",
      if (reduce && op %in% c("sum", "prod") && !is.null(k$pipeline) && !k$strict) {
          precision_bridge(k, result, declarations, op)
      },
      sprintf("if (%s) {", test),
      indent(c(declarations, begin, traversal, end,
               "++r2c_specialized;", "goto commit;")),
      "}")
}

# Some compilers cannot represent the extended precision used by R. Retain
# fusion and pass just the last vector to R's summary primitive in this case.
precision_bridge <- function(k, result, declarations, op) {
    test <- paste(sprintf("a%d.d != NULL", seq_along(k$vars)), collapse = " && ")
    store <- if (direct_store(k)) {
        four_at_a_time(result)
    } else {
        c("for (R_xlen_t j = 0; j < n; ++j) {", "    POLL(j);",
          indent(result$lines), sprintf("    out[j] = %s;", result$value),
          '    if (!FINITE_NUM(out[j])) DEOPT("non-finite summary input");', "}")
    }
    c("/* A narrower accumulator would change rounding. Fuse the arithmetic",
      " * into a single temporary and use R's own summary on that vector. */",
      sprintf("if (!same_precision && %s) {", test),
      indent(c(declarations, "SEXP terms = KEEP(Rf_allocVector(REALSXP, n));",
               "double *out = REAL(terms);", store,
               sprintf('SEXP summary = KEEP(Rf_lang2(Rf_install("%s"), terms));', op),
               "result = r2c_eval(rho, summary);", "++r2c_specialized;", "goto commit;")),
      "}")
}

# Only unconditional, full traversals qualify. A read before the first write
# identifies an input. An index used as data, indirect subscript, conditional,
# type-changing operation or other unsupported shape keeps the tagged loop.
double_loop <- function(k, x) {
    if (head_name(x) != "for") return(NULL)
    # Even an overwritten intermediate can raise an R domain warning. Route
    # these operations through the tagged path, which checks every result.
    domains <- c("sqrt", "log", "log1p", "log2", "log10", "asin", "acos")
    if (any(k$operators %in% domains)) decline()
    seq <- x[[3L]]
    by_value <- variable(seq)
    bound <- if (by_value) {
        seq
    } else if (head_name(seq) == "seq_along") {
        seq[[2L]]
    } else if (head_name(seq) == "seq_len" && head_name(seq[[2L]]) == "length") {
        seq[[2L]][[2L]]
    } else decline()

    id <- function(y) {
        if (!variable(y)) decline()
        i <- match(as.character(y), k$vars)
        if (is.na(i)) decline()
        i
    }
    source <- id(bound)
    index <- id(x[[2L]])
    inputs <- source
    written <- integer()
    reads <- integer()
    # Restrict subscripts to the current index. The shape guards below now
    # prove that all pointer accesses are in bounds.
    subscript <- function(y) {
        if (by_value || !head_name(y) %in% c("[", "[[") || length(y) != 3L ||
            !identical(y[[3L]], x[[2L]])) decline()
        id(y[[2L]])
    }
    read <- function(y) {
        if (is.call(y)) {
            i <- subscript(y)
            if (i %in% written) return(sprintf("out%d[j]", i))
            reads <<- union(reads, i)
            inputs <<- union(inputs, i)
            return(sprintf("p%d[j]", i))
        }
        i <- id(y)
        if (i == index) {
            if (!by_value) decline()
            return(sprintf("p%d[j]", source))
        }
        if (!i %in% written) inputs <<- union(inputs, i)
        sprintf("s%d", i)
    }
    body <- x[[4L]]
    statements <- if (head_name(body) == "{") as.list(body)[-1L] else list(body)
    if (!length(statements)) decline()
    inner <- character()
    for (stmt in statements) {
        if (!head_name(stmt) %in% c("<-", "=")) decline()
        value <- double_expr(stmt[[3L]], read)
        lhs <- stmt[[2L]]
        if (is.call(lhs)) {
            i <- subscript(lhs)
            inputs <- union(inputs, i)
            dest <- sprintf("out%d[j]", i)
        } else {
            i <- id(lhs)
            if (i == index) decline()
            dest <- sprintf("s%d", i)
        }
        written <- union(written, i)
        if (length(statements) > 1L) inner <- c(inner, r_comment(stmt))
        inner <- c(inner, sprintf("%s = %s;", dest, value))
        if (is.call(lhs)) {
            inner <- c(inner, sprintf('if (!FINITE_NUM(%s)) DEOPT("non-finite output");',
                                      dest))
        }
    }

    # Generate the prologue in an isolated buffer. Load in first-use order,
    # after checking that the sequence is nonempty.
    pre <- new.env(parent = emptyenv())
    pre$loop <- TRUE
    pre$initial <- TRUE
    pre$reads <- integer()
    pre$known <- integer()
    pre$roles <- k$roles
    pre$depth <- 0L
    pre$lines <- character()
    for (i in inputs) {
        load_var(pre, i)
        if (i == source) {
            line(pre, "R_xlen_t n = a%d.n;", i)
            line(pre, "if (!n || n > INT_MAX) goto general;")
        }
        if (k$roles[i] == "vector") {
            if (i != source) line(pre, "if (a%d.n != n) goto general;", i)
            line(pre, "if (a%d.d == NULL) goto general;", i)
            if (i %in% reads || (by_value && i == source)) {
                line(pre, "const double *p%d = a%d.d;", i, i)
            }
        } else {
            line(pre, "if (t%d != R2C_REAL) goto general;", i)
        }
    }
    if (by_value) {
        last <- c(sprintf("s%d = p%d[n - 1];", index, source),
                  sprintf("t%d = R2C_REAL;", index))
    } else {
        last <- c(sprintf("s%d = (double)n;", index), sprintf("t%d = R2C_INT;", index))
    }
    finish <- c(last, sprintf("dirty%d = 1;", index))
    for (i in written) {
        if (k$roles[i] == "vector") {
            if (identical(k$vars[i], k$reuse_name) && !i %in% reads) {
                # All inputs have been forced in their original order. Check
                # again for aliases created while evaluating those promises.
                k$reuse <- TRUE
                line(pre, "/* Reuse only the immediately preceding private zero vector. */")
                line(pre, "if (obj%d == fresh && !MAYBE_SHARED(fresh)) {", i)
                line(pre, "    reused_length = n;")
                line(pre, "} else {")
                line(pre, "    obj%d = KEEP(Rf_allocVector(REALSXP, n));", i)
                line(pre, "}")
            } else {
                line(pre, "obj%d = KEEP(Rf_allocVector(REALSXP, n));", i)
            }
            line(pre, "double *out%d = REAL(obj%d);", i, i)
        } else {
            finish <- c(finish,
                        sprintf('if (!FINITE_NUM(s%d)) DEOPT("non-finite state");', i),
                        sprintf("t%d = R2C_REAL;", i))
        }
        finish <- c(finish, sprintf("dirty%d = 1;", i))
    }
    k$specialized <- TRUE
    c("/* Full double traversal with invariant guards outside the loop. */",
      "{", indent(pre$lines), "    for (R_xlen_t j = 0; j < n; ++j) {",
      "        POLL(j);", indent(indent(inner)), "    }", indent(finish),
      if (k$reuse) "    if (reused_length) ++r2c_reused;",
      "    ++r2c_specialized;", "    goto commit;", "}", "", "general:",
      "/* Handle other numeric types and lengths with checked, tagged arithmetic. */")
}
