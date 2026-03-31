// Gamma-Gamma model as hierarchical model
// Reference: https://brucehardie.com/notes/025/


data{
  
  int N; // total number of observations
  int I; // total number of people (I < N)
  real y[N]; // spend for each observation
  int ID[N]; // ID associated with each observation: 1,1,1,2,2,..

}

parameters{
  
  real<lower=0> p;
  real<lower=0> q;
  real<lower=0> gam;
  vector<lower=0>[I] nu_raw;

}
  
transformed parameters{
  
  vector<lower=0>[I] nu = inv(gam)*nu_raw; 
  
}  
  
model{
  
  nu_raw ~ gamma(q,1);
  p ~ gamma(3,1);
  q ~ gamma(3,1);
  gam ~ gamma(3,1);
  
  y ~ gamma(p, nu[I]);
//  target += gamma_lpdf( y | p,1)+log(nu[I]);

}


