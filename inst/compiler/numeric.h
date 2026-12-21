/* A kernel may exit before any observable writes. PROTECT all inputs until
 * exit, including those obtained by forcing arguments. KEEP records a GC root.
 * DEOPT exits to the kernel's cleanup label. The caller has the original
 * R expression for a retry. POLL keeps long computations interruptible. */
#define KEEP(expr) (protected_count++, PROTECT(expr))
#define DEOPT(msg) do { *reason = (msg); goto slow; } while (0)
#define POLL(i) do { if (((i) & 16383) == 0) R_CheckUserInterrupt(); } while (0)
#define FITS_INT(z) ((z) >= -2147483647.0 && (z) <= 2147483647.0)
#define FINITE_NUM(z) ((z) >= -DBL_MAX && (z) <= DBL_MAX)

/* A tag records the R result type. Calculate in double even for integer
 * operations. Check the range before conversion to avoid signed overflow. */
enum { R2C_BOOL, R2C_INT, R2C_REAL };
enum { R2C_PLAIN, R2C_MATRIX, R2C_SHAPED };
#define PROMOTE(a,b) (((a) == R2C_REAL || (b) == R2C_REAL) ? R2C_REAL : R2C_INT)
#define VALID_NUM(z, t) ((t) == R2C_REAL ? FINITE_NUM(z) : FITS_INT(z))
#define READ_AT(v, i) ((v).type == R2C_REAL ? \
    ((v).d ? (v).d[(i)] : REAL_ELT((v).source, (i))) : \
    (double)((v).p ? (v).p[(i)] : ((v).type == R2C_INT ? \
        INTEGER_ELT((v).source, (i)) : LOGICAL_ELT((v).source, (i)))))

/* Read-only storage. d holds doubles, p holds integers or logicals.
 * A null data pointer means we use R's element accessor on a compact
 * vector instead of materializing it just to obtain a contiguous array.
 * For matrices, offset = row + column * rows in zero-based coordinates. */
typedef struct {
    SEXP source;
    R_xlen_t n;
    int type;
    const double *d;
    const int *p;
    R_xlen_t rows, cols;
} r2c_view;

/* R2C_HELPER */
/* All-zero bytes denote positive zero on R's IEEE 754 platforms. */
static void r2c_clear(double *data, R_xlen_t n) {
    if (n) memset(data, 0, (size_t)n * sizeof(double));
}

/* R2C_HELPER */
/* Called only for a buffer obtained from a guarded zero constructor.
 * The type did not widen. A rejected fill must leave no earlier edits. */
static void r2c_restore(SEXP x, R_xlen_t n) {
    if (TYPEOF(x) == REALSXP) {
        r2c_clear(REAL(x), n);
    } else {
        int *data = TYPEOF(x) == INTSXP ? INTEGER(x) : LOGICAL(x);
        memset(data, 0, (size_t)n * sizeof(int));
    }
}
/* R2C_HELPER */
/* For a single vector input, all operands of a non-scalar operation have
 * the same labels. Exclude custom attributes and arrays with separate
 * vector names, whose propagation can depend on the particular operator. */
static int r2c_simple_shape(SEXP x) {
    if (!ANY_ATTRIB(x)) return 1;
    /* A labelled one-dimensional array can also acquire an explicit
     * names attribute under unary coercion. Let R choose in that case. */
    if (Rf_isArray(x) && !Rf_isNull(Rf_getAttrib(x, Rf_install("names")))) return 0;
#if R_VERSION >= R_Version(4, 6, 0)
    if (Rf_isArray(x)) {
        int labels = !Rf_isNull(Rf_getAttrib(x, Rf_install("dimnames")));
        return R_getAttribCount(x) == 1 + labels;
    }
    return R_getAttribCount(x) == 1 && !Rf_isNull(Rf_getAttrib(x, Rf_install("names")));
#else
    /* R 4.5 has no attribute count. copyMostAttrib omits precisely names,
     * dim and dimnames. Only a zero-length probe is needed. */
    SEXP extra = PROTECT(Rf_allocVector(LGLSXP, 0));
    Rf_copyMostAttrib(x, extra);
    int simple = !ANY_ATTRIB(extra);
    UNPROTECT(1);
    return simple;
#endif
}

/* R2C_HELPER */
static int r2c_view_of(r2c_view *v, SEXP x, int shape) {
    int t = TYPEOF(x);
    if ((t != REALSXP && t != INTSXP && t != LGLSXP) || Rf_isObject(x) ||
        Rf_isS4(x)) return 0;
    if (shape == R2C_MATRIX) {
        if (!Rf_isMatrix(x)) return 0;
#if R_VERSION >= R_Version(4, 6, 0)
        if (R_getAttribCount(x) != 1) return 0;
#else
        /* R 4.5 lacks R_getAttribCount. Names can change the result of
         * scalar extraction. Class dispatch was excluded above. */
        if (!Rf_isNull(Rf_getAttrib(x, Rf_install("dimnames"))) ||
            !Rf_isNull(Rf_getAttrib(x, Rf_install("names")))) return 0;
#endif
        v->rows = Rf_nrows(x);
        v->cols = Rf_ncols(x);
        if (v->rows < 0 || v->cols < 0 ||
            (double)v->rows * (double)v->cols != (double)XLENGTH(x)) return 0;
    } else if (ANY_ATTRIB(x) &&
               (shape != R2C_SHAPED || !r2c_simple_shape(x))) return 0;
    v->n = XLENGTH(x);
    v->type = t == REALSXP ? R2C_REAL : (t == INTSXP ? R2C_INT : R2C_BOOL);
    v->source = x;
    v->d = t == REALSXP ? REAL_OR_NULL(x) : NULL;
    v->p = t == INTSXP ? INTEGER_OR_NULL(x) : (t == LGLSXP ? LOGICAL_OR_NULL(x) : NULL);
    return 1;
}

/* R2C_HELPER */
static SEXP r2c_box(double x, int type) {
    if (type == R2C_REAL) return Rf_ScalarReal(x);
    if (type == R2C_INT) return Rf_ScalarInteger((int)x);
    return Rf_ScalarLogical((int)x);
}

/* R2C_HELPER */
/* Keep the index labels of an element-wise result, including empty arrays. */
static void r2c_copy_shape(SEXP input, SEXP output) {
    if (!ANY_ATTRIB(input)) return;
    SEXP dim_key = Rf_install("dim");
    SEXP dims = PROTECT(Rf_getAttrib(input, dim_key));
    if (!Rf_isNull(dims)) Rf_setAttrib(output, dim_key, dims);
    SEXP name_key = Rf_install(Rf_isNull(dims) ? "names" : "dimnames");
    SEXP names = PROTECT(Rf_getAttrib(input, name_key));
    if (!Rf_isNull(names)) Rf_setAttrib(output, name_key, names);
    UNPROTECT(2);
}
