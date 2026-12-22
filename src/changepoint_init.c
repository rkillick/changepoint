#include <stdlib.h> // for NULL
#include <R_ext/Rdynload.h>

/* FIXME:
   Check these declarations against the C/Fortran source code.
*/

/* .C calls */
extern void binseg(char** cost_func, double* sumstat, int* n, double* pen, int* Q, int* cptsout, int* minseglen, double* likeout, int* op_cps, double* shape);
extern void FreePELT(int* error);
extern void PELTC(char** cost_func, double* sumstat, int* n, double* pen, int* cptsout, int* error, double* shape, int* minseglen, double* lastchangelike, int* lastchangecpts, int* numchangecpts);
extern void CptReg_Normal_PELT(double *data, int *n, int *m, double *pen, int *cptsout, int *error, double *shape, int *minseglen, double *tol, double *lastchangelike, int *lastchangecpts, int *numchangecpts, int *MBIC);
extern void Free_CptReg_Normal_PELT(int *error);
extern void CptReg_Normal_AMOC(double *data, int *n, int *m, double *pen, int *error, double *shape, int *minseglen, double *tol, int *tau, double *nulllike, double *taulike, double *tmplike, int *MBIC);
extern void Free_CptReg_Normal_AMOC(int *error);

static const R_CMethodDef CEntries[] = {
    {"binseg",   (DL_FUNC) &binseg,   10},
    {"FreePELT", (DL_FUNC) &FreePELT,  1},
    {"PELTC",     (DL_FUNC) &PELTC,     11},
    {"CptReg_Normal_PELT", (DL_FUNC) &CptReg_Normal_PELT, 13},
    {"Free_CptReg_Normal_PELT", (DL_FUNC) &Free_CptReg_Normal_PELT, 1},
    {"CptReg_Normal_AMOC", (DL_FUNC) &CptReg_Normal_AMOC, 13},
    {"Free_CptReg_Normal_AMOC", (DL_FUNC) &Free_CptReg_Normal_AMOC,1},
    {NULL, NULL, 0}
};

void R_init_changepoint(DllInfo *dll)
{
    R_registerRoutines(dll, CEntries, NULL, NULL, NULL);
    R_useDynamicSymbols(dll, FALSE);
}

