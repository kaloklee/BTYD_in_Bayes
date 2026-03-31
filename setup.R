library(cmdstanr)
library(bayesplot)
library(posterior)
library(tidyverse)
library(tidybayes)
library(BTYD)

#create input data_list for Stan using CDNOW from BTYD 
elog <- dc.ReadLines(system.file("data/cdnowElog.csv", package="BTYD"),2,3,5)
elog[,"date"] <- as.Date(elog[,"date"], "%Y%m%d")
data <- dc.ElogToCbsCbt(elog, per="week", T.cal=as.Date("1997-09-30"))
cal.cbs <- data$cal$cbs
data_list <- list(
  N=length(cal.cbs[,"x"]),
  x=cal.cbs[,"x"],
  t_x=cal.cbs[,"t.x"],
  T=cal.cbs[,"T.cal"],
  T_star=39
)

file <- file.path("~/R/Pareto_NBD/cor_pareto_nbd.stan")
## let's check we get what we wanted (watch for the tune and arch settings)
mod <- cmdstan_model(file, stanc_options = list("O1"), quiet=TRUE)

fit <- mod$sample(
  data = data_list,
  seed = 12345,
  chains = 4,
  parallel_chains = 4,
  refresh = 500
  #,adapt_delta = .95 
)

fit$summary(variables = c("chi","Omega","Sigma"))

posterior<-fit$draws(format='df')
mcmc_trace(posterior, pars = c("chi[1]","chi[2]"))
mcmc_trace(posterior, pars = c("chi[1]","chi[2]"))
mcmc_hist(posterior, pars="chi[1]")
mcmc_dens(posterior, pars="chi[1]")
