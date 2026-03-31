// Gamma-Normal model as hierarchical model
// Reference: https://brucehardie.com/notes/025/


data{
  
  int N; // total number of observations
  int I; // total number of people (I < N)
  real y[N]; // spend for each observation
  int ID[N]; // ID associated with each observation: 1,1,1,2,2,..

}

parameters{
  
  real<lower=0> p;
  real nu_bar;
  real<lower=0> nu_sig;
  vector<lower=-nu_bar / nu_sig>[I] nu_raw;

}
  
transformed parameters{
  
  vector[I] nu = nu_bar + nu_raw*nu_sig;
  
}  
  
model{
  
  nu_raw ~ std_normal();
  p ~ gamma(3,1);
  nu_bar ~ normal(3,3);
  nu_sig ~ std_normal();
  
  y ~ gamma(p, nu[I]);
 

}


