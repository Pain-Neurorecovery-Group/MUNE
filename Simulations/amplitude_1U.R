pacman::p_load(tidyverse, ggplot2, cmdstanr, here, patchwork)

U = 80
N = 500
Stim = seq(5,20, length.out = N)

t_mu_mu = rnorm(1, 12,0.5)
t_mu_sigma = exp(rnorm(1, 0,0.2))

t_sigma_mu_log = rnorm(1,-0.7,0.5)
t_sigma_sigma = exp(rnorm(1, -1, 0.3))

t_sigma = exp(rnorm(U, t_sigma_mu_log, t_sigma_sigma))

t_mu = sort(rnorm(U, t_mu_mu, t_mu_sigma))

amp_mu_log = rnorm(1,-1,0.2)
amp_sigma = exp(rnorm(1,-0.5,0.2))

sigma_error_log = exp(rnorm(1, -5, 0.1))

amp = exp(rnorm(U, amp_mu_log, amp_sigma))

Units = expand.grid(unit = seq_len(U),Stim = Stim) %>% mutate(t_mu = t_mu[unit], amp = amp[unit], t_sigma = t_sigma[unit]) %>% 
  group_by(Stim, unit) %>% mutate(pp = pnorm((Stim-t_mu)/t_sigma)) %>% mutate(fire = rbinom(n(),1, pp)) %>% mutate(con = fire * amp, E_amp = pp*amp) 

out = Units %>% group_by(Stim) %>% summarise(CMAP = rnorm(1,sum(con), sigma_error), E_CMAP = sum(E_amp))

o = ggplot(out)+geom_point(aes(x=Stim, y = CMAP))+geom_line(aes(x=Stim, y = E_CMAP))
u = ggplot(Units)+geom_line(aes(x=Stim, y = pp, group = as.factor(unit)))
o/u


#Fit model

mod  = cmdstan_model(here("models", "amp_shared_no_poi.stan"))

data_stan = list(U=U, N=N, CMAP = out$CMAP, S = Stim)

fit = mod$sample(data = data_stan, chains = 4, parallel_chains = 4, iter_warmup = 1000, iter_sampling = 1000,
                 adapt_delta = 0.99)