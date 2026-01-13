rm(list = ls()) # remove variables
gc(verbose = TRUE) # Garbage Collection
# load packages -----------------------------------------------------------

library(tidytable)
library(stringr)
library(lubridate)
library(sf)
library(gstat)
library(ggplot2)

# load data ---------------------------------------------------------------

dt <- fread("NTM/05-NTM-County-Year/DATA/DATA_COUNTY_YEAR.csv")

dt <- dt %>% 
  mutate(IF_NTM = ifelse(N_NTM>0, "Yes", "No"))

boxplot(IDR ~ IF_NTM, data = dt, xlab = "Detection of NTM", ylab = "IDR",
        col = c("blue", "red"))

t.test(IDR ~ IF_NTM, data = dt)
wilcox.test(IDR ~ IF_NTM, data = dt)

aggregate(IDR ~ IF_NTM, data = dt, FUN = mean)
aggregate(IDR ~ IF_NTM, data = dt, FUN = sd)
aggregate(IDR ~ IF_NTM, data = dt, FUN = mean)
aggregate(IDR ~ IF_NTM, data = dt, FUN = quantile, prob = c(0.025, 0.975))
