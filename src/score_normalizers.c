#include <R.h>
#include <Rinternals.h>
#include <math.h>

/* For one group and set of administered items, return the frequency-weighted
   log normalizer and its derivatives with respect to the category log weights.
   Category zero always has log weight zero. */
SEXP score_normalizers(SEXP sizes, SEXP weights, SEXP counts)
{
    if (TYPEOF(sizes) != INTSXP || TYPEOF(weights) != REALSXP ||
        TYPEOF(counts) != REALSXP || XLENGTH(counts) != XLENGTH(weights) + 1)
        error("Invalid score normalizer arguments");
    const int n = LENGTH(sizes), total = LENGTH(weights);
    const int *m = INTEGER(sizes);
    const double *beta = REAL(weights), *freq = REAL(counts);
    double **z = (double **) R_alloc((size_t)n + 1, sizeof(double *));
    z[0] = (double *) R_alloc(1, sizeof(double));
    z[0][0] = 0;
    int offset = 0;
    for (int i = 0; i < n; ++i) {
        R_CheckUserInterrupt();
        if (m[i] <= 0 || m[i] > total - offset)
            error("Invalid category counts");
        int end = offset + m[i];
        double *next = z[i+1] = (double *) R_alloc((size_t)end + 1, sizeof(double));
        /* Log-sum-exp convolution over feasible categories for each score. */
        for (int s = 0; s <= end; ++s) {
            int lo = s > offset ? s - offset : 0;
            int hi = s < m[i] ? s : m[i];
            double v = z[i][s-lo] + (lo ? beta[offset+lo-1] : 0);
            for (int h = lo+1; h <= hi; ++h) {
                double w = z[i][s-h] + beta[offset+h-1];
                v = fmax(v, w) + log1p(exp(-fabs(v-w)));
            }
            if (!R_FINITE(v)) error("Non-finite log score normalizer");
            next[s] = v;
        }
        offset = end;
    }
    if (offset != total) error("Inconsistent category counts");

    SEXP answer = PROTECT(allocVector(REALSXP, (R_xlen_t)total + 1));
    double *out = REAL(answer);
    double *mass = (double *) R_alloc((size_t)total + 1, sizeof(double));
    double *prev = (double *) R_alloc((size_t)total + 1, sizeof(double));
    out[0] = 0;
    for (int s = 0; s <= total; ++s) {
        mass[s] = freq[s];
        out[0] += freq[s] * z[n][s];
    }
    /* Reverse the convolution. Split each score frequency across the
       preceding scores using the conditional category probabilities. */
    for (int i = n-1; i >= 0; --i) {
        offset -= m[i];
        for (int s = 0; s <= offset; ++s) prev[s] = 0;
        for (int h = 0; h <= m[i]; ++h) {
            double b = h ? beta[offset+h-1] : 0;
            double expected = 0;
            for (int s = 0; s <= offset; ++s) {
                double amount = mass[s+h] * exp(z[i][s] + b - z[i+1][s+h]);
                prev[s] += amount;
                expected += amount;
            }
            if (h) out[offset+h] = expected;
        }
        double *tmp = prev;
        prev = mass;
        mass = tmp;
    }
    UNPROTECT(1);
    return answer;
}
