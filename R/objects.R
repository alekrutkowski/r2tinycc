# Storage operations on R objects. Read actual SEXPs through the public API.
# No conversion to a double matrix or a character serialization is involved.
object_tests <- c(
    is.null = "t == NILSXP", is.logical = "t == LGLSXP",
    is.integer = "t == INTSXP", is.double = "t == REALSXP",
    is.numeric = "t == REALSXP || t == INTSXP",
    is.complex = "t == CPLXSXP", is.raw = "t == RAWSXP",
    is.character = "t == STRSXP", is.expression = "t == EXPRSXP",
    is.list = "t == VECSXP || t == LISTSXP",
    is.pairlist = "t == LISTSXP || t == NILSXP",
    is.language = "t == LANGSXP || t == SYMSXP || t == EXPRSXP",
    is.call = "t == LANGSXP", is.symbol = "t == SYMSXP", is.name = "t == SYMSXP",
    is.environment = "t == ENVSXP",
    is.function = "t == CLOSXP || t == BUILTINSXP || t == SPECIALSXP",
    is.primitive = "t == BUILTINSXP || t == SPECIALSXP",
    is.atomic = paste("t == LGLSXP || t == INTSXP || t == REALSXP ||",
                      "t == CPLXSXP || t == RAWSXP || t == STRSXP"),
    is.matrix = "Rf_isMatrix(obj1)", is.array = "Rf_isArray(obj1)",
    is.object = "Rf_isObject(obj1)", isS4 = "Rf_isS4(obj1)"
)

object_input <- function(k, x, plain = TRUE) {
    i <- var_id(k, x, "object")
    load_var(k, i)
    if (plain) {
        line(k, 'if (Rf_isObject(obj%d) || Rf_isS4(obj%d)) DEOPT("class dispatch");', i, i)
    }
    i
}

object_query <- function(k, x, op) {
    if (length(x) != 2L) decline()
    operator(k, op)
    k$kind <- "query"
    object_input(k, x[[2L]], !op %in% c("typeof", "is.object", "isS4"))
    if (op == "typeof") {
        line(k, "result = Rf_mkString(Rf_type2char(TYPEOF(obj1)));")
    } else {
        test <- object_tests[[op]]
        if (startsWith(test, "t ")) line(k, "int t = TYPEOF(obj1);")
        line(k, "result = Rf_ScalarLogical(%s);", test)
    }
}

object_size <- function(k, x) {
    if (length(x) != 2L || !plain_args(x)) decline()
    what <- head_name(x)
    operator(k, what)
    i <- object_input(k, x[[2L]])
    if (what == "length") {
        line(k, 'if (!Rf_isVector(obj%d) && !Rf_isNull(obj%d)) DEOPT("non-vector");', i, i)
        line(k, "R_xlen_t n = Rf_isNull(obj%d) ? 0 : XLENGTH(obj%d);", i, i)
    } else {
        line(k, 'SEXP dims = Rf_getAttrib(obj%d, Rf_install("dim"));', i)
        axis <- if (what == "nrow") 0L else 1L
        line(k, 'if (TYPEOF(dims) != INTSXP || XLENGTH(dims) <= %d) DEOPT("dimensions");',
             axis)
        line(k, "R_xlen_t n = INTEGER_ELT(dims, %d);", axis)
    }
}

# A scalar, positive subscript permits a direct read. The single-bracket
# form preserves list/expression containers. Double brackets extract the
# contained object. Let R handle names, classes, ranges and missing indices.
object_access <- function(k, x, op) {
    if (length(x) != 3L) decline()
    operator(k, op)
    k$kind <- "access"
    object_input(k, x[[2L]])
    line(k, 'if (!Rf_isVector(obj1)) DEOPT("non-vector");')
    if (op == "[") line(k, 'if (ANY_ATTRIB(obj1)) DEOPT("subset attributes");')
    arg <- x[[3L]]
    if (variable(arg)) {
        i <- var_id(k, arg, "scalar")
        load_var(k, i)
        line(k, 'if (t%d == R2C_BOOL) DEOPT("logical subscript");', i)
        value <- paste0("s", i)
    } else {
        index <- constant(arg)
        if (index$type == "R2C_BOOL") decline()
        value <- index$value
    }
    line(k, 'if (%s < 1 || %s > XLENGTH(obj1)) DEOPT("subscript");', value, value)
    line(k, "R_xlen_t index = (R_xlen_t)%s;", value)
    line(k, 'if ((double)index != %s) DEOPT("fractional subscript");', value)
    line(k, "R_xlen_t j = index - 1;")
    line(k, "/* Keep the vector's storage type, including NA values. */")
    line(k, "switch (TYPEOF(obj1)) {")
    for (type in c("LGL", "INT", "REAL", "STR", "RAW")) {
        accessor <- switch(type, LGL = "LOGICAL", INT = "INTEGER", STR = "STRING", type)
        box <- switch(type, LGL = "Logical", INT = "Integer", REAL = "Real",
                      STR = "String", RAW = "Raw")
        line(k, "case %sSXP:", type)
        line(k, "    result = Rf_Scalar%s(%s_ELT(obj1, j));", box, accessor)
        line(k, "    break;")
    }
    line(k, "case CPLXSXP:")
    line(k, "    result = KEEP(Rf_allocVector(CPLXSXP, 1));")
    line(k, "    COMPLEX(result)[0] = COMPLEX_RO(obj1)[j];")
    line(k, "    break;")
    line(k, "case VECSXP:")
    line(k, "case EXPRSXP:")
    if (op == "[[") {
        line(k, "    result = VECTOR_ELT(obj1, j);")
    } else {
        line(k, "    result = KEEP(Rf_allocVector(TYPEOF(obj1), 1));")
        line(k, "    SET_VECTOR_ELT(result, 0, VECTOR_ELT(obj1, j));")
    }
    line(k, "    break;")
    line(k, "default:")
    line(k, '    DEOPT("unsupported storage");')
    line(k, "}")
}

# Use explicit fields instead of a compiler's C99 complex ABI.
complex_component <- function(k, x, op) {
    if (length(x) != 2L) decline()
    k$kind <- "component"
    k$copy_shape <- TRUE
    operator(k, op)
    object_input(k, x[[2L]])
    line(k, 'if (TYPEOF(obj1) != CPLXSXP || !r2c_simple_shape(obj1)) DEOPT("complex vector");')
    line(k, "R_xlen_t n = XLENGTH(obj1);")
    line(k, "const Rcomplex *input = COMPLEX_RO(obj1);")
    if (op == "Conj") {
        line(k, "result = KEEP(Rf_allocVector(CPLXSXP, n));")
        line(k, "Rcomplex *out = COMPLEX(result);")
    } else {
        line(k, "result = KEEP(Rf_allocVector(REALSXP, n));")
        line(k, "double *out = REAL(result);")
    }
    line(k, "for (R_xlen_t j = 0; j < n; ++j) {")
    line(k, "    POLL(j);")
    line(k, "    double re = input[j].r, im = input[j].i;")
    line(k, '    if (!FINITE_NUM(re) || !FINITE_NUM(im)) DEOPT("non-finite component");')
    if (op == "Conj") {
        line(k, "    out[j].r = re;")
        line(k, "    out[j].i = -im;")
    } else {
        line(k, "    out[j] = %s;", switch(op, Re = "re", Im = "im",
                                            Mod = "hypot(re, im)", Arg = "atan2(im, re)"))
    }
    line(k, "}")
}
