/* R2C_HELPER */
/* Only ordinary list vectors can be copied this way. In particular, data
 * frames, arrays, user-defined accessors and alternative representations
 * can have their own extraction, replacement and duplication semantics. */
static int r2c_plain_list(SEXP x) {
    return TYPEOF(x) == VECSXP && !Rf_isObject(x) && !Rf_isS4(x) &&
           !ALTREP(x) && !Rf_isArray(x);
}

/* R2C_HELPER */
/* Only copies belong to this batch. Never record the borrowed originals.
 * Two entries pointing to the same input must remain independently editable. */
static int r2c_owns(SEXP child, const SEXP *nodes, int count) {
    for (int i = count - 1; i >= 0; --i) {
        if (nodes[i] == child) return 1;
    }
    return 0;
}

/* R2C_HELPER */
/* A negative answer asks the caller to let R handle the original operation.
 * Resolve only existing cells. Never extend a vector or guess a partial name.
 * A string identity check is exact for interned names. An earlier name in a
 * different encoding might also match, so let R decide in that case. */
static R_xlen_t r2c_list_index(SEXP parent, SEXP key, SEXP missing) {
    int t = TYPEOF(key);
    if (t != INTSXP && t != REALSXP && t != STRSXP) return -1;
    if (ANY_ATTRIB(key) || ALTREP(key) || XLENGTH(key) != 1) return -1;

    R_xlen_t n = XLENGTH(parent);
    if (t != STRSXP) {
        double i = Rf_asReal(key);
        if (!(i >= 1 && i <= n) || (R_xlen_t)i != i) return -1;
        return (R_xlen_t)i - 1;
    }

    SEXP names = Rf_getAttrib(parent, Rf_install("names"));
    return r2c_name_index(names, n, STRING_ELT(key, 0), STRING_ELT(missing, 0));
}

/* R2C_HELPER */
/* Use the first exact match, just as R does for duplicated names. */
static R_xlen_t r2c_name_index(SEXP names, R_xlen_t n, SEXP want, SEXP na) {
    if (want == na || !LENGTH(want) || Rf_getCharCE(want) == CE_BYTES) return -1;
    if (TYPEOF(names) != STRSXP || ALTREP(names) || XLENGTH(names) != n) return -1;
    for (R_xlen_t i = 0; i < n; ++i) {
        if (i && (i & 16383) == 0) R_CheckUserInterrupt();
        SEXP name = STRING_ELT(names, i);
        if (name == want) return i;
        if (name == na || Rf_getCharCE(name) != Rf_getCharCE(want)) return -1;
    }
    return -1;
}

/* R2C_HELPER */
/* Double brackets extract an existing child of a list or expression.
 * Atomic vectors need a new length-one object in the same storage type. */
static SEXP r2c_list_element(SEXP src, R_xlen_t j) {
    switch (TYPEOF(src)) {
    case VECSXP:
    case EXPRSXP:
        return VECTOR_ELT(src, j);
    case LGLSXP:
        return Rf_ScalarLogical(LOGICAL_ELT(src, j));
    case INTSXP:
        return Rf_ScalarInteger(INTEGER_ELT(src, j));
    case REALSXP:
        return Rf_ScalarReal(REAL_ELT(src, j));
    case STRSXP:
        return Rf_ScalarString(STRING_ELT(src, j));
    case RAWSXP:
        return Rf_ScalarRaw(RAW_ELT(src, j));
    case CPLXSXP: {
        SEXP out = PROTECT(Rf_allocVector(CPLXSXP, 1));
        COMPLEX(out)[0] = COMPLEX_RO(src)[j];
        UNPROTECT(1);
        return out;
    }
    default:
        return NULL;
    }
}
