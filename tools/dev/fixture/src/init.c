#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>
#include <R_ext/Visibility.h>
#include <R_ext/RS.h>

static SEXP double_it(SEXP x) {
    if (TYPEOF(x) != REALSXP) Rf_error("Expected a double vector.");
    SEXP result = PROTECT(Rf_duplicate(x));
    double *out = REAL(result);
    for (R_xlen_t i = 0; i < XLENGTH(x); ++i) out[i] *= 2.0;
    UNPROTECT(1);
    return result;
}

static void increment(double *x, int *n) {
    for (int i = 0; i < *n; ++i) x[i] += 1.0;
}

static SEXP echo(SEXP args) {
    return CADR(args);
}

extern void F77_NAME(triple_it)(double *, int *);

static const R_CallMethodDef calls[] = {
    {"double_it", (DL_FUNC) &double_it, 1},
    {NULL, NULL, 0}
};
static const R_CMethodDef c_methods[] = {
    {"increment", (DL_FUNC) &increment, 2, NULL},
    {NULL, NULL, 0, NULL}
};
static const R_FortranMethodDef fortran_methods[] = {
    {"triple_it", (DL_FUNC) &F77_NAME(triple_it), 2, NULL},
    {NULL, NULL, 0, NULL}
};
static const R_ExternalMethodDef external_methods[] = {
    {"echo", (DL_FUNC) &echo, 1},
    {NULL, NULL, 0}
};

void attribute_visible R_init_r2cfixture(DllInfo *dll) {
    R_registerRoutines(dll, c_methods, calls, fortran_methods, external_methods);
    R_useDynamicSymbols(dll, FALSE);
    R_forceSymbols(dll, TRUE);
}
