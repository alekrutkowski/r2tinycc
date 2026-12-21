/* R2C_HELPER */
/* A template contains the formals, compiled R wrapper and live TinyCC state.
 * Capture rho at definition time so default arguments, free names and
 * recursion still use the enclosing environment of this particular closure. */
static SEXP r2c_closure(SEXP rho, SEXP template_data) {
    if (TYPEOF(template_data) != VECSXP || XLENGTH(template_data) != 3)
        Rf_error("Missing nested function template. Link with compile_r().");
    SEXP formals = VECTOR_ELT(template_data, 0);
    SEXP body = VECTOR_ELT(template_data, 1);
    SEXP state = VECTOR_ELT(template_data, 2);
    SEXP fun = PROTECT(R_mkClosure(formals, body, rho));
    Rf_setAttrib(fun, Rf_install("r2c_state"), state);
    UNPROTECT(1);
    return fun;
}
