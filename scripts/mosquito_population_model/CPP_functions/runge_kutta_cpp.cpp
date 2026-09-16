#include <Rcpp.h>
using namespace Rcpp;

// Assuming header files for each of these functions are in the same directory.
#include "mosq_mort_egg.h"
#include "mosq_mort_larvae.h"
#include "mosq_mort_adult.h"
#include "mosq_birth_egg.h"
#include "mosq_birth_larvae.h"
#include "mosq_birth_adult.h"
#include "mosq_diapause.h"

NumericVector apply_threshold(NumericVector x,double threshold=0.01) {
  int n = x.size();
  // int bool_NA=0;
  for(int i = 0; i < n; ++i) {
    // if (R_isnancpp(x[i])) bool_NA=1;
    if (x[i] <= 0) x[i]=threshold;
  }
  // if(bool_NA) Rcout << "here";
  return x;
}

bool is_na(NumericVector x){
  int n = x.size();
  bool result=false;
  for (int i = 0; i < n; ++i) {
    if (R_isnancpp(x[i])) {
      result=true;
    }
  }
  return result;
}

int index_is_na(NumericVector x){
  int n = x.size();
  int index=1;
  for (int i = 0; i < n; ++i) {
    if (R_isnancpp(x[i])) {
      index=i;
    }
  }
  return index;
}

NumericVector pow_vect(NumericVector x, NumericVector y, NumericVector z, bool problem=true) {
  int len=x.size();
  NumericVector result(len);
  for(int i=0; i<len;i++){
    double power_index = y[i]/z[i];
    if (R_isnancpp(power_index)&!problem){Rcout << y[i] << " " << z[i] << "    ";}
    // if (R_isnancpp(y[i])){Rcout << "ok that's the thing";}
    result[i] = pow(x[i],power_index);
    if (R_isnancpp(result[i])&!problem){Rcout << "it is in pow " << x[i] << " " << y[i] << " " << z[i] << "    ";}
  }
  return result;
}

// [[Rcpp::export]]
// might have to change the dev_e from double to vector for flexibility
List runge_kutta_simulation(NumericVector egg, NumericVector adult_diap, NumericVector larvae, NumericVector adult, 
                            NumericMatrix temp_array, NumericVector precip_prev, NumericVector day_length, NumericVector carrying_capacity, double mort_diap, double nb_daily_step) {
  
  NumericVector egg_out = apply_threshold(clone(egg));
  NumericVector adult_diap_out = apply_threshold(clone(adult_diap));
  NumericVector larvae_out = apply_threshold(clone(larvae));
  NumericVector adult_out = apply_threshold(clone(adult));
  
  double h = 1/nb_daily_step;
  
  bool problem=false;
    
  for (int daily_step = 0; daily_step < nb_daily_step-1; daily_step+=2) {
    // Rcout << "The min value of intermediate adult : " << min(adult_out) << "\n";
    
    NumericVector temp = temp_array(_, daily_step);
    NumericVector temp_1 = temp_array(_, daily_step+1);
    NumericVector temp_2 = temp_array(_, daily_step+2);
    
    // Get parameters from vect_cpp functions
    
    NumericVector mort_e = mosq_mort_egg(temp);
    NumericVector mort_j = mosq_mort_larvae(temp);
    NumericVector mort_a = mosq_mort_adult(temp);
    NumericVector birth_e = mosq_birth_egg(temp,precip_prev);
    NumericVector birth_j = mosq_birth_larvae(temp);
    NumericVector birth_a = mosq_birth_adult(temp);
    NumericVector diapause = mosq_diapause(temp, day_length);
    
    NumericVector mort_e_1 = mosq_mort_egg(temp_1);
    NumericVector mort_j_1 = mosq_mort_larvae(temp_1);
    NumericVector mort_a_1 = mosq_mort_adult(temp_1);
    NumericVector birth_e_1 = mosq_birth_egg(temp_1,precip_prev);
    NumericVector birth_j_1 = mosq_birth_larvae(temp_1);
    NumericVector birth_a_1 = mosq_birth_adult(temp_1);
    NumericVector diapause_1 = mosq_diapause(temp_1, day_length);
    
    NumericVector mort_e_2 = mosq_mort_egg(temp_2);
    NumericVector mort_j_2 = mosq_mort_larvae(temp_2);
    NumericVector mort_a_2 = mosq_mort_adult(temp_2);
    NumericVector birth_e_2 = mosq_birth_egg(temp_2,precip_prev);
    NumericVector birth_j_2 = mosq_birth_larvae(temp_2);
    NumericVector birth_a_2 = mosq_birth_adult(temp_2);
    NumericVector diapause_2 = mosq_diapause(temp_2, day_length);
    
    // Computation intermediate increment k0 (k1 in classical litterature)
    NumericVector K_mort = pow_vect(mort_j,carrying_capacity, larvae_out);
    NumericVector egg_k0 = adult_out * birth_e - (mort_e + birth_j * (1 - mort_e)) * egg_out;
    NumericVector adult_diap_k0 = (1 - mort_a)*diapause*adult_out-(mort_diap+(1-mort_diap)*(1-diapause))*adult_diap;
    NumericVector larvae_k0 = birth_j * (1 - mort_e) * egg_out - (K_mort + birth_a * (1 - K_mort)) * larvae_out;
    NumericVector adult_k0 = birth_a * (1 - K_mort) * larvae_out - (1 - mort_a)*diapause*adult_out + (1 - mort_diap)*(1 - diapause)*adult_diap_out;
    
    // Computation intermediate predictions (euler, y+k1*h/2 in litterature)
    NumericVector egg_0 = apply_threshold(egg_out + egg_k0 * h);
    NumericVector adult_diap_0 = apply_threshold(adult_diap_out + adult_diap_k0 * h);
    NumericVector larvae_0 = apply_threshold(larvae_out + larvae_k0 * h);
    NumericVector adult_0 = apply_threshold(adult_out + adult_k0 * h);
    
    if(is_na(larvae_0)&!problem){
      problem=true;
      Rcout << "so it was the larvae0";
    }
    
    // Computation intermediate increment k1 (k2 in classical litterature)
    NumericVector K_mort_1 = pow_vect(mort_j_1, carrying_capacity , larvae_0, problem=problem);
    if(is_na(K_mort_1)&!problem){
      problem=true;
      Rcout << "wtf"<<std::endl;
      Rcout << is_na(mort_j_1) <<std::endl;
      Rcout << is_na(carrying_capacity) <<std::endl;
      Rcout << is_na(larvae_0) <<std::endl;
    }
    NumericVector egg_k1 = adult_0 * birth_e_1 - (mort_e_1 + birth_j_1 * (1 - mort_e_1)) * egg_0;
    NumericVector adult_diap_k1 = (1 - mort_a_1) * diapause_1 * adult_0 - (mort_diap + (1 - mort_diap) * (1 - diapause_1)) * adult_diap_0;
    NumericVector larvae_k1 = birth_j_1 * (1 - mort_e_1) * egg_0 - (K_mort_1 + birth_a_1 * (1 - K_mort_1)) * larvae_0;
    NumericVector adult_k1 = birth_a_1 * (1 - K_mort_1) * larvae_0 - (1 - mort_a_1) * diapause_1 * adult_0 + (1 - mort_diap) * (1 - diapause_1) * adult_diap_0;
    
    // Computation intermediate predictions (y+k2*h/2 in litterature)
    NumericVector egg_1 = apply_threshold(egg_out + egg_k1 * h);
    NumericVector adult_diap_1 = apply_threshold(adult_diap_out + adult_diap_k1 * h);
    NumericVector larvae_1 = apply_threshold(larvae_out + larvae_k1 * h);
    NumericVector adult_1 = apply_threshold(adult_out + adult_k1 * h);
    
    // Computation intermediate increment k2 (k3 in classical litterature)
    NumericVector K_mort_2 = pow_vect(mort_j_1, carrying_capacity , larvae_1, problem=problem);
    NumericVector egg_k2 = adult_1 * birth_e_1 - (mort_e_1 + birth_j_1 * (1 - mort_e_1)) * egg_1;
    NumericVector adult_diap_k2 = (1 - mort_a_1) * diapause_1 * adult_1 - (mort_diap + (1 - mort_diap) * (1 - diapause_1)) * adult_diap_1;
    NumericVector larvae_k2 = birth_j_1 * (1 - mort_e_1) * egg_1 - (K_mort_2 + birth_a_1 * (1 - K_mort_2)) * larvae_1;
    NumericVector adult_k2 = birth_a_1 * (1 - K_mort_2) * larvae_1 - (1 - mort_a_1) * diapause_1 * adult_1 + (1 - mort_diap) * (1 - diapause_1) * adult_diap_1;
    
    if(is_na(K_mort_2)&!problem){
      problem=true;
      Rcout << "wtf2"<<std::endl;
      Rcout << is_na(mort_j_1) <<std::endl;
      Rcout << is_na(carrying_capacity) <<std::endl;
      Rcout << is_na(larvae_0) <<std::endl;
    }
    // Computation intermediate predictions (y+k3*h in litterature)
    NumericVector egg_2 = apply_threshold(egg_out + egg_k2 * h * 2);
    NumericVector adult_diap_2 = apply_threshold(adult_diap_out + adult_diap_k2 * h * 2);
    NumericVector larvae_2 = apply_threshold(larvae_out + larvae_k2 * h * 2);
    NumericVector adult_2 = apply_threshold(adult_out + adult_k2 * h * 2);
    
    // Computation intermediate increment k3 (k4 in classical litterature)
    NumericVector K_mort_3 = pow_vect(mort_j_2, carrying_capacity , larvae_2, problem=problem);
    NumericVector egg_k3 = adult_2 * birth_e_2 - (mort_e_2 + birth_j_2 * (1 - mort_e_2)) * egg_2;
    NumericVector adult_diap_k3 = (1 - mort_a_2) * diapause_2 * adult_2 - (mort_diap + (1 - mort_diap) * (1 - diapause_2)) * adult_diap_2;
    NumericVector larvae_k3 = birth_j_2 * (1 - mort_e_2) * egg_2 - (K_mort_3 + birth_a_2 * (1 - K_mort_3)) * larvae_2;
    NumericVector adult_k3 = birth_a_2 * (1 - K_mort_3) * larvae_2 - (1 - mort_a_2) * diapause_2 * adult_2 + (1 - mort_diap) * (1 - diapause_2) * adult_diap_2;
    
    NumericVector truc=birth_j_1 * (1 - mort_e_1) * egg_1;
    NumericVector truc2=(K_mort_2 + birth_a_1 * (1.0 - K_mort_2)) * larvae_1;
    if(is_na(K_mort_3)&!problem){
      problem=true;
      Rcout << "wtf3"<<std::endl;
      Rcout << is_na(mort_j_1) <<std::endl;
      Rcout << is_na(carrying_capacity) <<std::endl;
      Rcout << is_na(larvae_k2) <<std::endl;
      Rcout << is_na(birth_j_1)<<std::endl;
      Rcout << is_na(mort_e_1) <<std::endl;
      Rcout << is_na(birth_a_1) <<std::endl;
      Rcout << is_na(egg_1) <<std::endl;
      Rcout << is_na(larvae_1)<<std::endl;
      Rcout << is_na(truc) <<std::endl;
      Rcout << is_na(truc2)<<std::endl;
      Rcout << K_mort_2[index_is_na(truc2)] << " "<< birth_a_1[index_is_na(truc2)]<<" "<<larvae_1[index_is_na(truc2)]<<std::endl;
      Rcout<<mort_j_1[index_is_na(truc2)]<< carrying_capacity[index_is_na(truc2)] << larvae_1[index_is_na(truc2)];
    }
    
    // Final estimation
    egg_out = apply_threshold(egg_out + (h/3) * (egg_k0 + 2*egg_k1 + 2*egg_k2 + egg_k3));
    adult_diap_out = apply_threshold(adult_diap_out + (h/3) * (adult_diap_k0 + 2*adult_diap_k1 + 2*adult_diap_k2 + adult_diap_k3));
    larvae_out = apply_threshold(larvae_out + (h/3) * (larvae_k0 + 2*larvae_k1 + 2*larvae_k2 + larvae_k3));
    adult_out = apply_threshold(adult_out + (h/3) * (adult_k0 + 2*adult_k1 + 2*adult_k2 + adult_k3));
    
    if(is_na(adult_diap_out)&!problem){
      problem=true;
      Rcout << "adult_diap";
      Rcout << is_na(adult_diap_k0);
      Rcout << is_na(adult_diap_k1);
      Rcout << is_na(adult_diap_k2);
      Rcout << is_na(adult_diap_k3);
    }
    
    if(is_na(adult_out)&!problem){
      problem=true;
      Rcout << "adult";
      Rcout << is_na(adult_k0);
      Rcout << is_na(adult_k1);
      Rcout << is_na(adult_k2);
      Rcout << is_na(adult_k3);
      Rcout << is_na(adult_0);
      Rcout << is_na(adult_1);
      Rcout << is_na(adult_2);
      Rcout << is_na(K_mort);
      Rcout << is_na(K_mort_1);
      Rcout << is_na(K_mort_2);
      Rcout << is_na(K_mort_3);
    }
    
    if(is_na(egg_out)&!problem){
      problem=true;
      Rcout << "egg";
      Rcout << is_na(egg_k0);
      Rcout << is_na(egg_k1);
      Rcout << is_na(egg_k2);
      Rcout << is_na(egg_k3);
    }
    
    if(is_na(larvae_out)&!problem){
      problem=true;
      Rcout << "larvae";
      Rcout << is_na(larvae_k0);
      Rcout << is_na(larvae_k1);
      Rcout << is_na(larvae_k2);
      Rcout << is_na(larvae_k3);
      }
  }
  
  
  // NumericVector truc=egg_out-egg;
  // Rcout << "The value of final max egg : " << max(egg_out) << "\n";
  // Rcout << "The value of final max egg_out : " << max(egg_out) << "\n";
  // Rcout << "The value of max final diff : " << max(truc) << "\n";
  return List::create(Named("egg") = egg_out, Named("adult_diap") = adult_diap_out, Named("larvae") = larvae_out, Named("adult") = adult_out);
}
