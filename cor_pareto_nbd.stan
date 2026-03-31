// Correlated Pareto/NBD model in Stan
// https://brucehardie.com/notes/009/ 
// https://brucehardie.com/notes/012/
// https://brucehardie.com/notes/034/


data{


  int<lower=1> N; //  number of customers
  vector<lower=0>[N] x; // number of purchases per customer
  vector<lower=0>[N] t_x; // recency per customer 
  vector<lower=0>[N] T; // observation period per customer
  int T_star; // forecast period


}


parameters{

  // Individual-level correlated coefficients
  matrix[2, N] eta; // normal errors
  cholesky_factor_corr[2] L_Omega; // cholesky corr.

  row_vector[2] chi; // mean
  vector<lower=0,upper=pi()/2>[2] tau_unif; // scaled variance

}


transformed parameters{
  
  vector[N] lambda; // purchase rate (correlated)
  vector[N] mu; // death rate (correlated)
  vector<lower=0>[2] tau; // variance of individual-level rates
  matrix[N,2] zeta; // individual-level rates, before exp 
 
  for (r in 1:2)
    tau[r] = 2.5 * tan(tau_unif[r]);
  zeta = rep_matrix(chi,N) + (diag_pre_multiply(tau,L_Omega) * eta)';  
  lambda=exp(zeta[,1]);
  mu=exp(zeta[,2]);
}


model{
  
  vector[N] lam_mu=lambda+mu;     

  //hyper priors
  to_vector(eta) ~ std_normal();
  L_Omega ~ lkj_corr_cholesky(2);
  to_vector(chi) ~ normal(0,3);

  //likelihood
  target += x .* log(lambda) - log(lam_mu) - lam_mu .* t_x + 
        log(mu + lambda .* exp( -(T-t_x) .* (lam_mu) )) ; 

}


generated quantities {
  
  matrix[2,2] Omega; //correlation between rates
  matrix[2,2] Sigma; //coovariance between rates
  vector[N] p_alive;
  vector[N] cond_exp_T2;
  vector[8] P_x;
  
  for (j in 0:7) {
    matrix[N, 8] PMF;
    vector[N] tsum;
    vector[N] lam_mu_t = (lambda+mu) .* T;
    for (i in 0:j) tsum = pow(lam_mu_t,i) ./ tgamma(i+1);
    PMF[,j+1] = pow(lambda .* T,j) .* exp(-lam_mu_t) ./ tgamma(j+1) + 
                pow(lambda,j) .* mu ./ pow(lambda + mu, j+1) .* (1 - exp(- (lambda + mu) .* T) .* tsum);
    P_x[j+1] = rep_row_vector(1,N)*PMF[,j+1];            
  }
  
  //covariance and correlation between rates
  Omega = multiply_lower_tri_self_transpose(L_Omega);
  Sigma = quad_form_diag(Omega, tau);
  
  //model forecasting outputs
  p_alive = inv( 1 + mu ./ (lambda + mu) .* (exp( (lambda+mu) .* (T-t_x) ) - 1) ) ;
  cond_exp_T2 = lambda ./ mu .* ( 1 - exp(-mu .* (T_star+T-T)) ) .* p_alive; 


}


