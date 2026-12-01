
data {
  int<lower=0> N;
  vector[N] CMAP;
  vector[N] S;
  int<lower=0> U;
}


parameters {
  //Unit-specific parameters
  ordered[U] t_mu;
  vector[U] t_sigma_log;
  vector[U] amp_log;
  
  //Population parameters
  real amp_mu_log;
  real amp_sigma_log;
  
  real t_mu_mu;
  real t_mu_sigma_log;
  
  real t_sigma_mu_log;
  real t_sigma_sigma_log;
  
  //measurement error 
  real sigma_error_log;
}

transformed parameters{
  matrix[N,U] pp;
  matrix[N,U] E_CMAP;
  matrix[N,U] var_CMAP;
  
  vector[U] t_sigma;
  vector[U] amp;
  
  real t_mu_sigma;
  real t_sigma_sigma;
  real sigma_error; 
  real amp_sigma;
  
  amp = exp(amp_log);
  t_sigma = exp(t_sigma_log);
  
  amp_sigma = exp(amp_sigma_log);
  sigma_error = exp(sigma_error_log);
  t_mu_sigma = exp(t_mu_sigma_log);
  t_sigma_sigma = exp(t_sigma_sigma_log);
  
  for (u in 1:U){
  for(i in 1:N){
      real raw_prob = Phi((S[i] - t_mu[u]) / t_sigma[u]);
      pp[i,u] = fmax(1e-12, fmin(1.0 - 1e-12, raw_prob));
      E_CMAP[i,u] = pp[i,u]* amp[u];
      var_CMAP[i,u] = pp[i,u] * (1 - pp[i,u]) * square(amp[u]);
    }}
}
model {
  
  t_mu_mu ~ normal(12,0.5);
  t_mu_sigma_log ~ normal(0,0.2);
  
  t_sigma_mu_log ~ normal(-0.7,0.5);
  t_sigma_sigma_log ~ normal(-0.5,0.3);
  
  amp_mu_log ~ normal(-1,0.2);
  amp_sigma_log ~ normal(-0.5,0.2);
  
  sigma_error_log ~ normal(-5, 0.1);
  
  for (u in 1:U){
    t_mu[u] ~ normal(t_mu_mu, t_mu_sigma);
    t_sigma_log[u] ~ normal(t_sigma_mu_log,t_sigma_sigma);
    amp_log[u] ~ normal(amp_mu_log, amp_sigma); 
  }
  
  for (i in 1:N){
  real sds = sum(var_CMAP[i, ]) + square(sigma_error);
  CMAP[i]~normal(sum(to_vector(E_CMAP[i, ])), sqrt(sds));}
}
