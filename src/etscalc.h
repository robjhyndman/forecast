#ifndef ETSCALC_H
#define ETSCALC_H

#ifdef __cplusplus
extern "C" {
#endif

void etscalc_internal(const double *y, int n, const double *x_init, double *states, int m,
  int error, int trend, int season, double alpha, double beta, double gamma, double phi,
  double *e, double *fits, double *lik, double *amse, int nmse);

#ifdef __cplusplus
}
#endif

#endif
