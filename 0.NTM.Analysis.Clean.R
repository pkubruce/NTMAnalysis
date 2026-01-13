rm(list = ls()) # remove variables

# load packages ================================================================
library(tidytable)
library(stringr)
library(lubridate)

# define my function ===========================================================
# source("mytable.R")

# load data ====================================================================
dat <- data.table::fread("TB.csv")

# dat.rate <- dat |> 
#   mutate(YEAR = str_sub(confirm_date,1,4) |> as.integer(), # confirm year
#          location = initial_diagnosis_region,
#          PROVINCE = str_sub(as.character(location),1,2)   # extract province 
#          ) |>  
#   group_by(PROVINCE,YEAR) |> 
#   summarise(TOT = n())

# fwrite(dat.rate, "NTM/Identification_Rate_PROVINCE_PERIOD.csv")

# view data ====================================================================
# str(dat)
# unique(dat$diagnosis_classification)
# [1]  3  1  5  6 NA  4  7
# unique(dat$bacterial_identification)
# [1] NA  0  1  2  3  4
# sort(unique(str_sub(dat$confirm_date,1,4)))

# Data Cleaning ================================================================
ntm <- dat |> 
  filter(!is.na(diagnosis_classification) | !is.na(bacterial_identification)) |>  # filter not na
  mutate(NTM_cases = if_else(diagnosis_classification == 7 | bacterial_identification == 2,
                             "NTM", "TB"),
         NTM_cases = if_else(is.na(NTM_cases), "TB", NTM_cases)) # define NTM cases

nrow(ntm |>  mutate(period = str_sub(confirm_date,1,4) |> as.integer()) |> filter(period %in% seq(2011,2020,1)))


nrow(test <- ntm |>  mutate(period = str_sub(confirm_date,1,4) |> as.integer()) |> filter(period %in% seq(2011,2020,1)) %>% filter(bacterial_identification %in% c(1,2)))

table(is.na(test$period))
table(test$bacterial_identification)
# table(is.na(ntm$confirm_date))
# table(is.na(dat$previous_resistence_tb_history))
# table(is.na(ntm$therapy_mode))
# FALSE    TRUE 
# 35004 1395512
# table(is.na(ntm$combine_disease))
# All FALSE
# table(str_detect(ntm$combine_disease,"1"))
# FALSE   TRUE 
# 650636 779880 

ntm.clean <- ntm |> 
  mutate(period = str_sub(confirm_date,1,4) |> as.integer(), # confirm year
         month = str_sub(confirm_date,6,7)|> as.numeric(), # confirm month
         cohort = str_sub(birth_date,1,4)|> as.numeric(), # birth cohort
         age = time_length(difftime(as.Date(confirm_date),as.Date(birth_date)),"year"), # confirm age
         days_ini_sym = time_length(difftime(as.Date(initial_diagnosis_date),as.Date(symptom_occur_date)),"day"),
         days_con_sym = time_length(difftime(as.Date(confirm_date),as.Date(symptom_occur_date)),"day"),
         location = initial_diagnosis_region, 
         location_level = initial_diagnosis_department_level,
         location_permanent = permanent_settle_belong,
         location_settle = current_settle_belong, 
         province = str_sub(as.character(location),1,2), # extract province 
         city = str_sub(as.character(location),1,4), # extract city
         county = as.character(location),1,6, # extract county
         sex_group = if_else(sex == 1, "Male", "Female"), # sex_name
         combine = if_else(str_detect(combine_disease,"1"),"N","Y"), # combine disease
         ethic_group = if_else(ethic == 1,"han","non-han"), # ehtic into two group
         drug_res = if_else(case_type == 1, "N", "Y"), # 1 means normal cases
         isoniazide_res = if_else(isoniazide == 1, "Y", "N"), # 1 means drug_resistant
         rifampin_res = if_else(rifampin == 1, "Y", "N") # 1 means drug_resistant
         ) # make virables


# fwrite(ntm.clean, file = "TB_clean.csv")

dt.period <- ntm.clean |> 
  filter(!is.na(period)) |> 
  filter(period %in% seq(2007,2021,1)) 

ntm_bacterial <- dt.period |>
  filter(bacterial_identification %in% c(1,2))

fwrite(ntm_bacterial, "NTM/05-NTM-County-Year/DATA/Bacterial_Identification_12.csv")








