#include <Rcpp.h>
#include <algorithm>
using namespace Rcpp;

// [[Rcpp::export]]
NumericVector mosq_mort_adult(NumericVector Temp) {
  int len = Temp.size();
  NumericVector result(len);
  for (int i=0; i<len;i++){
    double temp=Temp[i];
    result[i] = std::min(1.0, 0.064 - 0.0051*temp + 0.00026*pow(temp,2));
  }
  return result;
}