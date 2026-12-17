#include <R_ext/Rdynload.h>
#include <R_ext/Visibility.h>
#include <R_ext/RS.h>
#include <Rinternals.h>
#include "components.h"
#include "geodist.h"

extern SEXP score_normalizers(SEXP, SEXP, SEXP);
extern void F77_NAME(sampler)(void *, void *, void *, void *, void *, void *,
                              void *, void *, void *, void *);
extern void F77_NAME(unpack)(void *, void *, void *, void *, void *);

static const R_CMethodDef cMethods[] = {
    {"component_dist_R", (DL_FUNC) &component_dist_R, 3, NULL},
    {"geodist_R", (DL_FUNC) &geodist_R, 4, NULL},
    {NULL, NULL, 0, NULL}
};
static const R_CallMethodDef callMethods[] = {
    {"score_normalizers", (DL_FUNC) &score_normalizers, 3},
    {NULL, NULL, 0}
};
static const R_FortranMethodDef fMethods[] = {
    {"sampler", (DL_FUNC) &F77_NAME(sampler), 10, NULL},
    {"unpack", (DL_FUNC) &F77_NAME(unpack), 5, NULL},
    {NULL, NULL, 0, NULL}
};

void attribute_visible R_init_eRm(DllInfo *dll)
{
    R_registerRoutines(dll, cMethods, callMethods, fMethods, NULL);
    R_useDynamicSymbols(dll, FALSE);
}
