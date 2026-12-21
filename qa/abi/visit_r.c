#define R_NO_REMAP
#include <Rinternals.h>
#include "visit.h"

/* The R call runs synchronously on the R thread. Do not let a callback
   error unwind through the FastHs frame. No global callback slot. */
static int64_t call_r(int64_t v, void *context) {
    SEXP arg = PROTECT(Rf_ScalarReal((double)v));
    SEXP call = PROTECT(Rf_lang2((SEXP)context, arg));
    int failed = 0;
    SEXP result = R_tryEvalSilent(call, R_GlobalEnv, &failed);
    int64_t status = 42;
    if (!failed && TYPEOF(result) == INTSXP && XLENGTH(result) == 1 &&
        INTEGER(result)[0] != NA_INTEGER)
        status = INTEGER(result)[0];
    UNPROTECT(2);
    return status;
}

SEXP visit_r(SEXP xs, SEXP fun) {
    if (TYPEOF(xs) != INTSXP || !Rf_isFunction(fun))
        Rf_error("expected integer input and a function");
    R_xlen_t n = XLENGTH(xs);
    int64_t *copy = (int64_t *)R_alloc(n, sizeof(int64_t));
    for (R_xlen_t i = 0; i < n; ++i) {
        int x = INTEGER(xs)[i];
        if (x == NA_INTEGER) Rf_error("missing input");
        copy[i] = x;
    }
    return Rf_ScalarInteger((int)fhs_visit64(copy, n, call_r, (void *)fun));
}
