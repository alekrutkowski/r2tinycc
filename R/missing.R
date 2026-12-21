# Test storage before ordinary arithmetic has a chance to reject a missing
# value. R's is.na includes NaN. Its is.nan deliberately excludes NA_real_.
missing_predicates <- c("is.na", "is.nan", "is.finite", "is.infinite")

real_predicate <- function(op, v) {
    switch(op,
        is.na = sprintf("(%s != %s)", v, v),
        is.nan = sprintf("R_IsNaN(%s)", v),
        is.finite = sprintf("FINITE_NUM(%s)", v),
        is.infinite = sprintf("(%s > DBL_MAX || %s < -DBL_MAX)", v, v))
}

integer_predicate <- function(op, v) {
    # NA_INTEGER and NA_LOGICAL are outside the range of ordinary R integers.
    switch(op,
        is.na = sprintf("!FITS_INT(%s)", v),
        is.finite = sprintf("FITS_INT(%s)", v),
        "0")
}

# Read only the single subscript being tested. Do not put an unchecked
# operand into the cache used by subsequent arithmetic.
element_predicate <- function(k, arg, op) {
    access <- head_name(arg)
    if (!access %in% c("[", "[[")) decline()
    operator(k, access)
    el <- element(k, arg)
    raw <- fresh(k, "sample_")
    line(k, "/* Inspect the raw value before the normal finite-value guard. */")
    line(k, "double %s = READ_AT(a%d, %s);", raw, el$id, el$offset)
    test <- sprintf("a%d.type == R2C_REAL ? %s : %s", el$id,
                    real_predicate(op, raw), integer_predicate(op, raw))
    temporary(k, test, "R2C_BOOL", FALSE)
}

# Recognize a single predicate, its complement, or a scalar summary of it.
# A count or any/all answer requires no full-length intermediate mask.
predicate_spec <- function(x) {
    if (!is.call(x) || !plain_args(x) || length(x) != 2L) return(NULL)
    op <- head_name(x)
    summary <- ""
    ops <- op
    if (op %in% c("any", "all", "sum")) {
        summary <- op
        x <- x[[2L]]
        if (!is.call(x) || !plain_args(x) || length(x) != 2L) return(NULL)
        op <- head_name(x)
        ops <- c(ops, op)
    }
    negate <- op == "!"
    if (negate) {
        x <- x[[2L]]
        if (!is.call(x) || !plain_args(x) || length(x) != 2L) return(NULL)
        op <- head_name(x)
        ops <- c(ops, op)
    }
    if (!variable(x[[2L]])) return(NULL)
    if (op == "anyNA" && !nzchar(summary) && !negate) {
        op <- "is.na"
        summary <- "any"
    } else if (!op %in% missing_predicates) return(NULL)
    list(input = x[[2L]], op = op, ops = ops, summary = summary, negate = negate)
}

predicate_kernel <- function(b, x) {
    spec <- predicate_spec(x)
    if (is.null(spec)) return(NULL)
    op <- spec$op
    k <- new_kernel(x)
    k$kind <- "predicate"
    k$operators <- spec$ops
    object_input(k, spec$input)
    line(k, "int storage = TYPEOF(obj1);")
    line(k, 'if (!Rf_isNull(obj1) && !Rf_isVectorAtomic(obj1)) DEOPT("non-atomic input");')
    if ("anyNA" %in% spec$ops && b$mode == "auto") {
        line(k, 'if (ALTREP(obj1)) DEOPT("R can inspect a compact sequence directly");')
    }
    line(k, 'if (storage == CPLXSXP && ALTREP(obj1)) DEOPT("compact complex storage");')
    line(k, "R_xlen_t n = Rf_isNull(obj1) ? 0 : XLENGTH(obj1);")
    line(k, "const double *reals = storage == REALSXP ? REAL_OR_NULL(obj1) : NULL;")
    line(k, "const Rcomplex *pairs = storage == CPLXSXP ? COMPLEX_RO(obj1) : NULL;")
    if (op == "is.na") {
        line(k, "SEXP na_text = STRING_ELT(%s, 0);", slot_ref(b, NA_character_))
    }
    combine <- spec$summary
    if (combine == "") {
        line(k, "result = KEEP(Rf_allocVector(LGLSXP, n));")
        line(k, "int *out = LOGICAL(result);")
    } else {
        line(k, "/* Answer the summary directly without allocating a logical vector. */")
        line(k, if (combine == "sum") "R_xlen_t count = 0;" else {
            if (combine == "any") "int found = 0;" else "int found = 1;"
        })
    }
    line(k, "for (R_xlen_t j = 0; j < n; ++j) {")
    k$depth <- 1L
    line(k, "POLL(j);")
    line(k, "int match = 0;")
    line(k, "if (storage == REALSXP) {")
    line(k, "    double value = reals ? reals[j] : REAL_ELT(obj1, j);")
    line(k, "    match = %s;", real_predicate(op, "value"))
    line(k, "} else if (storage == CPLXSXP) {")
    line(k, "    match = %s %s %s;", real_predicate(op, "pairs[j].r"),
         if (op == "is.finite") "&&" else "||", real_predicate(op, "pairs[j].i"))
    if (op %in% c("is.na", "is.finite")) {
        line(k, "} else if (storage == INTSXP || storage == LGLSXP) {")
        line(k, "    int value = storage == INTSXP ? INTEGER_ELT(obj1, j) : LOGICAL_ELT(obj1, j);")
        line(k, "    match = %s;", integer_predicate(op, "value"))
    }
    if (op == "is.na") {
        line(k, "} else if (storage == STRSXP) {")
        line(k, "    match = STRING_ELT(obj1, j) == na_text;")
    }
    line(k, "}")
    if (spec$negate) line(k, "match = !match;")
    line(k, switch(combine,
        sum = "if (match) ++count;",
        any = "if (match) { found = 1; break; }",
        all = "if (!match) { found = 0; break; }",
        "out[j] = match;"))
    k$depth <- 0L
    line(k, "}")
    if (combine == "sum") {
        line(k, "result = count > INT_MAX ? Rf_ScalarReal((double)count) :")
        line(k, "         Rf_ScalarInteger((int)count);")
    } else if (combine != "") {
        line(k, "result = Rf_ScalarLogical(found);")
    } else {
        line(k, "/* R retains names or array dimensions, but drops other attributes. */")
        line(k, "if (!Rf_isNull(obj1)) r2c_copy_shape(obj1, result);")
    }
    k
}
