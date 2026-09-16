#include <Rcpp.h>
using namespace Rcpp;

// [[Rcpp::export]]
NumericVector mosq_birth_larvae(NumericVector Temp) {
  int len = Temp.size();
  NumericVector result(len);
  for (int i=0; i<len;i++){
    double temp=Temp[i];
    result[i] = 1/(1 + 14*exp(-0.07*temp));
  }
  return result;
}