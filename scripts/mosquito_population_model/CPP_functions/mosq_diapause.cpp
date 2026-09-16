#include <Rcpp.h>
using namespace Rcpp;

// [[Rcpp::export]]
NumericVector mosq_diapause(NumericVector Temp,NumericVector day_length) {
  int len = Temp.size();
  NumericVector result(len);
  for (int i=0; i<len;i++){
    double temp=Temp[i];
    double dlen=day_length[i];
    result[i]=1/(1 + 0.000000088*exp(0.23*temp + 0.87*dlen));
  }
  return result;
}