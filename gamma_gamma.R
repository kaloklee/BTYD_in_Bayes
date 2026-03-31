library(tidyverse)
library(cmdstanr)
library(bayesplot)
library(posterior)


setwd("~/R/CDNOW")

#CDNOW data

cdnow<-read.table("CDNOW_sample.txt",  # Read TXT file
           header = FALSE, col.names=c("ID0", "ID", "Date", "Quantity", "Spend"))

cdnow$Date2<-as.Date(as.character(cdnow$Date), "%Y%m%d")

min(cdnow$Spend)

cdnow %>% filter(Spend == 0)

cdnow1 <- cdnow %>% 
  filter(Spend > 0)

cdnow1$ID2 <- as.numeric(as.factor(cdnow1$ID))

data_list <- list(
  N = dim(cdnow1)[1], 
  I = length(unique(cdnow1$ID2)),
  y = cdnow1$Spend,
  ID = cdnow1$ID2
)

file <- file.path("Gamma_normal_hier.stan")
mod_GN<- cmdstan_model(file,stanc_options = list("O1"), quiet=TRUE)

fit_GN <- mod_GN$sample(
  data = data_list,
  seed = 131,
  chains = 4,
  parallel_chains = 4,
  refresh = 500,
  iter_warmup = 1000  ,
  iter_sampling = 1000  
  #  ,adapt_delta = 0.95,
  #  max_treedepth = 20
)


file <- file.path("Gamma_gamma_hier.stan")
mod_GG<- cmdstan_model(file,stanc_options = list("O1"), quiet=TRUE)

fit_GGh <- mod_GG$sample(
  data = data_list,
  seed = 131,
  chains = 4,
  parallel_chains = 4,
  refresh = 500,
  iter_warmup = 1000  ,
  iter_sampling = 1000  
  #  ,adapt_delta = 0.95,
  #  max_treedepth = 20
)
