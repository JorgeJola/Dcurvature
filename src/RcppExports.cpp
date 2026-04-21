#include <Rcpp.h>

using namespace Rcpp;

NumericVector curvature(const NumericMatrix& data);

SEXP _Dcurvature_curvature(SEXP dataSEXP) {
BEGIN_RCPP
  Rcpp::RObject rcpp_result_gen;
  Rcpp::RNGScope rcpp_rngScope_gen;
  Rcpp::traits::input_parameter< const NumericMatrix& >::type data(dataSEXP);
  rcpp_result_gen = Rcpp::wrap(curvature(data));
  return rcpp_result_gen;
END_RCPP
}

static const R_CallMethodDef CallEntries[] = {
    {"_Dcurvature_curvature", (DL_FUNC) &_Dcurvature_curvature, 1},
    {NULL, NULL, 0}
};

RcppExport void R_init_Dcurvature(DllInfo* dll) {
  R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
}
