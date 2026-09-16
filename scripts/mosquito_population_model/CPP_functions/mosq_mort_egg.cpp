#include <Rcpp.h>
using namespace Rcpp;

// [[Rcpp::export]]
NumericVector mosq_mort_egg(NumericVector Temp) {
  int len = Temp.size();
  NumericVector result(len);
  for (int i=0; i<len;i++){
    double temp=Temp[i];
    result[i] = std::min(1.0, 2 - 0.2*temp + 0.005*pow(temp,2));
  }
  return result;
}

