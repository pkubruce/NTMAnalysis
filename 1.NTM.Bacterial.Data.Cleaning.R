rm(list = ls()) # remove variables

# load packages ================================================================
library(gtsummary)
library(flextable)
library(officer)
library(ggplot2)
library(GGally)
library(stringr)
library(sf)
library(ggstatsplot)
library(cowplot)
library(data.table)
library(lubridate)
library(tidytable)
library(lme4)

# define my function ===========================================================
source("mytable.R")

# load data ====================================================================
dat <- fread("NTM/05-NTM-County-Year/DATA/Bacterial_Identification_12.csv")

nrow(dat)

dat <- dat |> filter(!is.na(province))

# clean data ===================================================================
dat.clean <- dat |> 
  select(-isoniazide_res, -rifampin_res, -combine, -ethic_group) |> 
  rename(ethic_num = ethic) |> 
  mutate(PS = case_when(patient_source == 1 ~ "Direct Consultation",
                        patient_source == 2 ~ "Referral",
                        patient_source == 3 ~ "Transfer",
                        patient_source == 4 ~ "Active Screening",
                        patient_source == 5 ~ "Physical Examination",
                        patient_source == 6 ~ "Follow Up",
                        TRUE ~ "Unknown"),
         RFPR = case_when(rifampin == 1 ~ "Y",
                          rifampin == 2 ~ "N",
                          TRUE ~ "Unknown"),
         INZR = case_when(isoniazide == 1 ~ "Y",
                          isoniazide == 2 ~ "N",
                          TRUE ~ "Unknown"),
         PATTH = case_when(previous_resistence_tb_history == 0 ~ "N",
                           previous_resistence_tb_history == 1 ~ "Y",
                           TRUE ~ "Unknown"),
         HS = if_else(discharged_date == "\\N" & hospitalized_date == "\\N",
                      "Not Hospitalized", "Hospitalized"),
         HS = as.character(HS),
         LOHS = if_else(discharged_date != "\\N" & hospitalized_date != "\\N",
                        time_length(difftime(ymd(discharged_date),ymd(hospitalized_date)),"days"),
                        NA),
         ICFL = case_when(location_level == 1 ~ "Province Level",
                          location_level == 2 ~ "City Level",
                          location_level == 3 ~ "County Level",
                          location_level == 4 ~ "Township Level",
                          TRUE ~ "Unknown"),
         RMLD = case_when(location_permanent == 1 ~ "Local",
                          location_permanent == 2 ~ "Intra-city Migration",
                          location_permanent == 3 ~ "Inter-city Migration (Within Province)",
                          location_permanent == 4 ~ "Inter-province Migration",
                          location_permanent == 5 ~ "Hong Kong, Macao, and Taiwan",
                          location_permanent == 6 ~ "Foreign-imported",
                          TRUE ~ "Unknown"),
         CRMLD = case_when(location_settle == 1 ~ "Local",
                           location_settle == 2 ~ "Intra-city Migration",
                           location_settle == 3 ~ "Inter-city Migration (Within Province)",
                           location_settle == 4 ~ "Inter-province Migration",
                           location_settle == 5 ~ "Hong Kong, Macao, and Taiwan",
                           location_settle == 6 ~ "Foreign-imported",
                           TRUE ~ "Unknown"),
         CM = case_when(combine_disease == "" ~ "Unknown",
                        combine_disease == "1" ~ "Y",
                        TRUE ~ "N"),
         ETHIC = case_when(ethic_num == 97 ~ "Unknown",
                           ethic_num == 1 ~ "Han Chinese",
                           TRUE ~ "Non-Han Chinese")) |> 
  rename(TIBSOD = days_con_sym, 
         TIBSOFC = days_ini_sym, 
         AGE = age,
         PROVINCE = province, 
         CITY =city, 
         COUNTY = county,
         GENDER = sex_group,
         YEAR = period, 
         MONTH = month)

fwrite(dat.clean, file = "NTM/05-NTM-County-Year/Bacterial_Identification_12_clean.csv")














