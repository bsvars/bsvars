
#include <RcppArmadillo.h>
#include "sample.h"

using namespace Rcpp;
using namespace arma;


// [[Rcpp::interfaces(cpp)]]
// [[Rcpp::export]]
arma::vec mvnrnd_cond (
    arma::vec x,        // Nx1 with NAs or without
    arma::vec mu,       // Nx1 mean vector
    arma::mat Sigma     // NxN covariance matrix
) {
  int   N         = x.n_elem;
  uvec  ind       = find_finite(x);
  uvec  ind_nan   = find_nan(x);
  mat   aj        = eye(N, N);
  
  vec   x2        = x(ind); 
  
  vec   mu1       = mu(ind_nan);
  vec   mu2       = mu(ind);
  mat   Sigma11   = Sigma(ind_nan, ind_nan);
  mat   Sigma12   = Sigma(ind_nan, ind);
  mat   Sigma22   = Sigma(ind, ind);
  mat   Sigma22_inv = inv_sympd(Sigma22);
  
  vec   mu_cond     = mu1 + Sigma12 * Sigma22_inv * (x2 - mu2);
  mat   Sigma_cond  = Sigma11 - Sigma12 * Sigma22_inv * Sigma12.t();
  
  vec   draw(N);
  try {
    draw = mvnrnd( mu_cond, Sigma_cond);
  } 
  catch (std::logic_error &e) {
    throw std::runtime_error("Error: sampling the draw was unsuccesful.");
  }
  catch (std::runtime_error &e) {
    throw std::runtime_error("Error: sampling the draw was unsuccesful.");
  }
  
  vec   out = aj.cols(ind_nan) * draw + aj.cols(ind) * x2;
  return out;
} // END mvnrnd_cond




// [[Rcpp::interfaces(cpp, r)]]
// [[Rcpp::export]]
arma::cube forecast_sigma2_msh (
    arma::cube&   posterior_sigma2,   // (N, M, S)
    arma::cube&   posterior_PR_TR,    // (M, M, S)
    arma::mat&    S_T,                // (1,S)
    const int&    horizon
) {
  
  const int       N = posterior_sigma2.n_rows;
  const int       M = posterior_PR_TR.n_rows;
  const int       S = posterior_PR_TR.n_slices;
  
  cube            forecasts_sigma2(N, horizon, S);
  
  for (int s=0; s<S; s++) {
    
    int St;
    vec PR_ST(M, fill::zeros);
    PR_ST(S_T(0,s)) = 1;
    NumericVector zeroM   = wrap(seq_len(M) - 1);
    
    for (int h=0; h<horizon; h++) {
      
      PR_ST       = trans(posterior_PR_TR.slice(s)) * PR_ST;
      St          = csample_num1(zeroM, wrap(PR_ST));
      forecasts_sigma2.slice(s).col(h) = posterior_sigma2.slice(s).col(St);
      
    } // END h loop
  } // END s loop
  
  return forecasts_sigma2;
} // END forecast_sigma2_msh





// [[Rcpp::interfaces(cpp, r)]]
// [[Rcpp::export]]
arma::cube forecast_sigma2_hmsh (
    arma::cube&               posterior_sigma2,   // (N, M, S)
    arma::field<arma::cube>&  posterior_PR_TR,    // (S)(M, M, N)
    arma::cube&               S_T,                // (1,N,S)
    const int&                horizon
) {
  
  const int       N = posterior_sigma2.n_rows;
  const int       M = posterior_sigma2.n_cols;
  const int       S = posterior_sigma2.n_slices;
  
  cube            forecasts_sigma2(N, horizon, S);
  
  for (int s=0; s<S; s++) {
    
    for (int n=0; n<N; n++) {
      int St;
      vec PR_ST(M, fill::zeros);
      PR_ST(S_T(0,n,s))     = 1;
      NumericVector zeroM   = wrap(seq_len(M) - 1);
      
      for (int h=0; h<horizon; h++) {
        PR_ST       = trans(posterior_PR_TR(s).slice(n)) * PR_ST;
        St          = csample_num1(zeroM, wrap(PR_ST));
        forecasts_sigma2(n, h, s) = posterior_sigma2(n, St, s);
      } // END h loop
      
    } // END n loop
  } // END s loop
  
  return forecasts_sigma2;
} // END forecast_sigma2_hmsh




// [[Rcpp::interfaces(cpp)]]
// [[Rcpp::export]]
arma::cube forecast_sigma2_sv (
    arma::mat&    posterior_h_T,      // NxS
    arma::mat&    posterior_rho,      // NxS
    arma::mat&    posterior_omega,    // NxS
    const int&    horizon,
    const bool&   centred_sv = FALSE
) {
  
  const int       N = posterior_rho.n_rows;
  const int       S = posterior_rho.n_cols;
  
  cube            forecasts_sigma2(N, horizon, S);
  vec             one(1, fill::value(1));
  
  for (int s=0; s<S; s++) {
    
    vec     ht    = posterior_h_T.col(s);
    double  xx    = 0;
    
    for (int h=0; h<horizon; h++) {
      for (int n=0; n<N; n++) {
        xx        = randn();
        if ( centred_sv ) {
          ht(n)     = posterior_rho(n, s) * ht(n) + posterior_omega(n, s) * xx;
          forecasts_sigma2(n, h, s) = exp(ht(n));
        } else {
          ht(n)     = posterior_rho(n, s) * ht(n) + xx;
          forecasts_sigma2(n, h, s) = exp(posterior_omega(n, s) * ht(n));
        }
      } // END n loop
    } // END h loop
  } // END s loop
  
  return forecasts_sigma2;
} // END forecast_sigma2_sv





// [[Rcpp::interfaces(cpp)]]
// [[Rcpp::export]]
arma::cube forecast_lambda_t (
    arma::mat&    posterior_df,      // NxS
    const int&    horizon
) {
  
  const int       N = posterior_df.n_rows;
  const int       S = posterior_df.n_cols;
  cube            forecasts_lambda(N, horizon, S, fill::ones);
  
  for (int s=0; s<S; s++) {
    vec df_s = posterior_df.col(s);
    for (int n=0; n<N; n++) {
      forecasts_lambda.slice(s).row(n) = (df_s(n) - 2.0) / trans(chi2rnd(df_s(n), horizon));
    } // END n loop
  } // END s loop
  
  return forecasts_lambda;
} // END forecast_lambda_t





// [[Rcpp::interfaces(cpp)]]
// [[Rcpp::export]]
Rcpp::List forecast_bsvars (
    arma::cube&   posterior_B,        // (N, N, S)
    arma::cube&   posterior_A,        // (N, K, S)
    arma::cube&   forecast_sigma2,    // (N, horizon, S)
    arma::vec&    X_T,                // (K)
    arma::mat&    exogenous_forecast, // (horizon, d)
    arma::mat&    cond_forecast,     // (horizon, N)
    const int&    horizon
) {
  
  const int   N = posterior_B.n_rows;
  const int   S = posterior_B.n_slices;
  const int   K = posterior_A.n_cols;
  const int   d = exogenous_forecast.n_cols;
  
  bool        do_exog = exogenous_forecast.is_finite();
  vec         x_t;
  if ( do_exog ) {
    x_t       = X_T.rows(0, K - 1 - d);
  } else {
    x_t       = X_T.rows(0, K - 1);
  } // END if do_exog
  
  vec         Xt(K);
  
  cube        out_forecast(N, horizon, S);
  cube        out_forecast_mean(N, horizon, S);
  field<cube> out_forecast_cov(S);
  cube        SigmaT(N, N, horizon);
  vec         draw(N);
  
  for (int s=0; s<S; s++) {
    
    if ( do_exog ) {
      Xt          = join_cols(x_t, trans(exogenous_forecast.row(0)));
    } else {
      Xt          = x_t;
    } // END if do_exog
    
    for (int h=0; h<horizon; h++) {
      
      mat   B_inv             = inv(posterior_B.slice(s));
      mat   s2_diag           = diagmat(forecast_sigma2.slice(s).col(h));
      mat   Sigma             = B_inv * s2_diag * B_inv.t();
      Sigma                   = 0.5 * (Sigma + Sigma.t());
      SigmaT.slice(h) = Sigma;
      vec   cond_forecast_h   = trans(cond_forecast.row(h));
      uvec  nonf_el           = find_nonfinite( cond_forecast_h );
      int   nonf_no           = nonf_el.n_elem;
      out_forecast_mean.slice(s).col(h) = posterior_A.slice(s) * Xt;
      
      if ( nonf_no == N ) {
        try {
          draw        = mvnrnd( out_forecast_mean.slice(s).col(h), Sigma );
        } 
        catch (std::logic_error &e) {break;}
        catch (std::runtime_error &e) {break;}
      } else {
        try {
          draw        = mvnrnd_cond( cond_forecast_h, out_forecast_mean.slice(s).col(h), Sigma );   // does not work if cond_fc_h is all nan
        } 
        catch (std::logic_error &e) {break;}
        catch (std::runtime_error &e) {break;}
      } // END if nonf_no
      out_forecast.slice(s).col(h) = draw;
      
      
      if ( h != horizon - 1 ) {
        const int lag_len = do_exog ? (K - 1 - d) : (K - 1);
        vec Xt_next(K);
        Xt_next.subvec(0, N - 1) = out_forecast.slice(s).col(h);
        if ( lag_len > N ) {
          Xt_next.subvec(N, lag_len - 1) = Xt.subvec(0, lag_len - N - 1);
        }
        Xt_next(lag_len) = Xt(lag_len);
        if ( do_exog ) {
          Xt_next.subvec(lag_len + 1, K - 1) = trans(exogenous_forecast.row(h + 1));
        }
        Xt = Xt_next;
      } // END if h
      
    } // END h loop
    
    out_forecast_cov(s) = SigmaT;
    
  } // END s loop
  
  return List::create(
    _["forecasts"]       = out_forecast,
    _["forecast_mean"]  = out_forecast_mean,
    _["forecast_cov"]   = out_forecast_cov
  );
} // END forecast_bsvar
