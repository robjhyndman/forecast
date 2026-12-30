#include <string>
#include <vector>

// For R's Nelder-Mead solver
#include <R_ext/Applic.h>
#include <Rcpp.h>

#include "etsTargetFunction.h"

// This function initializes all the parameters, constructs an
// object of type EtsTargetFunction and adds an external pointer
// to this object with name "ets.xptr"
// to the environment submitted as rho
//
// [[Rcpp::export(rng = false)]]
Rcpp::Environment etsTargetFunctionInit(const Rcpp::NumericVector &y,
                                        int nstate,
                                        int errortype,
                                        int trendtype,
                                        int seasontype,
                                        const Rcpp::NumericVector &lower,
                                        const Rcpp::NumericVector &upper,
                                        const std::string &opt_crit,
                                        int nmse,
                                        const std::string &bounds,
                                        int m,
                                        bool optAlpha,
                                        bool optBeta,
                                        bool optGamma,
                                        bool optPhi,
                                        bool givenBeta,
                                        bool givenGamma,
                                        double alpha,
                                        double beta,
                                        double gamma,
                                        double phi,
                                        Rcpp::Environment &rho) {
  const Rcpp::XPtr<EtsTargetFunction> sp(
      new EtsTargetFunction(Rcpp::as<std::vector<double>>(y), nstate, errortype, trendtype, seasontype,
                            Rcpp::as<std::vector<double>>(lower), Rcpp::as<std::vector<double>>(upper), opt_crit, nmse,
                            bounds, m, optAlpha, optBeta, optGamma, optPhi, givenBeta, givenGamma, alpha, beta, gamma,
                            phi),
      true);

  rho["ets.xptr"] = sp;
  return rho;
}

// [[Rcpp::export(rng = false)]]
bool admissible(double alpha,
                const Rcpp::Nullable<double> &beta,
                const Rcpp::Nullable<double> &gamma,
                const Rcpp::Nullable<double> &phi,
                int m) {
  return is_admissible(alpha,
                       beta.isNotNull() ? Rcpp::as<double>(beta) : 0,
                       gamma.isNotNull() ? Rcpp::as<double>(gamma) : 0,
                       phi.isNotNull() ? Rcpp::as<double>(phi) : 1,
                       m, beta.isNotNull(), gamma.isNotNull());
}

static double targetFunctionEtsNelderMead(int n, double *par, void *ex) {
  EtsTargetFunction* sp = static_cast<EtsTargetFunction*>(ex);
  sp->eval(par, n);
  return sp->getObjVal();
}

// [[Rcpp::export(rng = false)]]
Rcpp::List etsNelderMead(Rcpp::NumericVector par,
                         const Rcpp::Environment &env,
                         double abstol,
                         double intol,
                         double alpha,
                         double beta,
                         double gamma,
                         int trace,
                         int maxit) {
  int fncount = 0, fail = 0;
  double Fmin = 0.0;
  Rcpp::NumericVector opar(par.size());

  Rcpp::XPtr<EtsTargetFunction> sp(env.get("ets.xptr"));

  nmmin(par.size(), par.begin(), opar.begin(), &Fmin,
        targetFunctionEtsNelderMead, &fail, abstol, intol, sp, alpha, beta,
        gamma, trace, &fncount, maxit);

  return Rcpp::List::create(
    Rcpp::Named("value") = Fmin,
    Rcpp::Named("par") = opar,
    Rcpp::Named("fail") = fail,
    Rcpp::Named("fncount") = fncount
  );
}
