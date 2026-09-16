#include <Rcpp.h>
using namespace Rcpp;

// [[Rcpp::export]]
NumericVector mosq_birth_egg(NumericVector Temp, NumericVector precip_prev) {
  int len = Temp.size();
  NumericVector result(len);
  for (int i=0; i<len;i++){
    double temp=Temp[i];
    double precip=precip_prev[i];
    result[i]=(0.45 + 0.1*precip)/(1 + 30*exp(-0.26*temp));
  }
  return result;
}