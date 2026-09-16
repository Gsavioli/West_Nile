// #include <Rcpp.h>
// using namespace Rcpp;
// 
// // [[Rcpp::export]]
// NumericVector mosq_mort_larvae(NumericVector Temp) {
//   int len = Temp.size();
//   NumericVector result(len);
//   for (int i=0; i<len;i++){
//     double temp=Temp[i];
//     if((temp>8.7)&(temp<36.4)){
//       double mort=(31 - 3.7*temp)/((temp - 8.7)*(temp - 36.4));
//       result[i]=std::min(mort,1.0);
//     }
//     else{
//       result[i]=1.0;
//     }
//   }
//   return result;
// }


// TRIAL !!!!!!!
#include <Rcpp.h>
using namespace Rcpp;

// [[Rcpp::export]]
NumericVector mosq_mort_larvae(NumericVector Temp) {
  int len = Temp.size();
  NumericVector result(len);
  for (int i = 0; i < len; i++) {
    double temp = Temp[i];
    double mort = 1.692850 - 0.132339 * temp + 0.003312 * temp * temp;
    result[i] = std::min(mort, 0.999);  // Ensure max of 1.0
  }
  return result;
}
