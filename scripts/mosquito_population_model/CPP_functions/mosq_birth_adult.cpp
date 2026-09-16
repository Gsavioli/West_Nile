#include <Rcpp.h>
using namespace Rcpp;

// [[Rcpp::export]]
NumericVector mosq_birth_adult(NumericVector Temp) {
  int len = Temp.size();
  NumericVector result(len);
  for (int i=0; i<len;i++){
    double temp=Temp[i];
    result[i]=1/(1 + 100*exp(-0.073*temp));
  }
  return result;
}