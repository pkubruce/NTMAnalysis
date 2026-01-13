rm(list = ls()) # remove variables

# load packages -----------------------------------------------------------

library(tidytable)
library(stringr)
library(lubridate)
library(sf)
library(gstat)
library(foreach)
library(doParallel)

# load data ---------------------------------------------------------------
dt.correct.code <- fread("NTM/05-NTM-County-Year/DATA/COUNTY_CODE_Correct.csv")
dat <- fread("NTM/05-NTM-County-Year/DATA/Bacterial_Identification_12_clean.csv")

county.dt <- openxlsx::read.xlsx("NTM/05-NTM-County-Year/DATA/County_Information.xlsx")
county.dt <- county.dt[,c(1,10,17)]
names(county.dt) <- c("code","name","level")
county.dt <- county.dt |> filter(level == "县级")

dat$location %in% county.dt$code

# load county map ---------------------------------------------------------
county.map <- read_sf("NTM/05-NTM-County-Year/DATA/county.shp")
# openxlsx::write.xlsx(st_drop_geometry(county.map),
#                      file = "NTM/05-NTM-County-Year/DATA/COUNTY.MAP.xlsx")
names(county.map)[1:2] <- c("code","map.name")
cmap.sub <- data.frame(code = county.map$code, map.name = county.map$map.name)

county.map.centroi <- cbind(COUNTY = county.map$code,
                            st_coordinates(st_centroid(county.map$geometry)))

county.map.centroi <- as.data.frame(county.map.centroi)[,c("COUNTY","X","Y")]

names(county.map.centroi)[2:3] <- c("long","lat")

county.dt$code <- as.numeric(str_sub(county.dt$code,1,6))

# bind map and judge ------------------------------------------------------

judgename <- left_join(county.dt, cmap.sub, by = "code") |> 
  mutate(str_judge = str_detect(string = name, pattern = map.name))

nacode <- (judgename |> filter(is.na(str_judge)))$code

sum(as.numeric(str_sub(dat$location,1,6)) %in% nacode)

dat |> filter(as.numeric(str_sub(location,1,6)) == 220241)

dat$COUNTY

# load raw data -----------------------------------------------------------

TB <- data.table::fread("TB.csv")

dat.rate <- TB |> 
  mutate(YEAR = str_sub(confirm_date,1,4) |> as.integer(), # confirm year
         location = initial_diagnosis_region,
         COUNTY = str_sub(as.character(location),1,6)   # extract province 
  ) |>  
  mutate(COUNTY = str_sub(COUNTY,1,6),
         COUNTY = as.numeric(COUNTY)) |> 
  left_join(dt.correct.code, by = "COUNTY") |> 
  mutate(COUNTY = if_else(NEWCODE!=0 & !is.na(NEWCODE), NEWCODE, COUNTY)) |> 
  group_by(COUNTY,YEAR) |> 
  summarise(TOT = n())

fwrite(dat.rate, "NTM/05-NTM-County-Year/DATA/ID_Rate_County_Year.csv")

rm(TB) # remove big data
gc()

dt.id.rate <- dat.rate |> tidytable::select(COUNTY, YEAR, TOT)
dt.id.rate$COUNTY <- as.numeric(dt.id.rate$COUNTY)
# load risk data ----------------------------------------------------------

## load natural factor data
dt.prec <- fread("NTM/05-NTM-County-Year/DATA/COUNTY_MONTH_PRECIPITATION.csv")
dt.temp <- fread("NTM/05-NTM-County-Year/DATA/COUNTY_YEAR_TEMPERATURE_Krige.csv")
dt.rh <- fread("NTM/05-NTM-County-Year/DATA/COUNTY_YEAR_RELATIVEHUMIDITY_Krige.csv")
dt.hfp <- fread("NTM/05-NTM-County-Year/DATA/COUNTY_YEAR_HFP.csv")
dt.pm25 <- openxlsx::read.xlsx("NTM/05-NTM-County-Year/DATA/COUNTYPM2.5.xlsx")
dt.coverdata <- fread("NTM/05-NTM-County-Year/DATA/CoverData.csv")

## load natural factor data
dt.pop <- fread("NTM/05-NTM-County-Year/DATA/COUNTY_YEAR_POP.csv")
dt.gdp <- fread("NTM/05-NTM-County-Year/DATA/COUNTY_YEAR_GDP.csv")

# calculate data for year -------------------------------------------------

## PRCP by YEAR DATA 
dt.prec.year <- dt.prec |> 
  filter(!is.na(PRCP),
         COUNTY != 320508, COUNTY!=710024) |> 
  mutate(nowdate = as.Date(paste0(YEAR,"-",MONTH,"-1")),
         nexdate = ifelse(MONTH<12, paste0(YEAR,"-",MONTH+1,"-1"), paste0(YEAR+1,"-",1,"-1")),
         nexdate = as.Date(nexdate),
         DAYS = as.numeric(difftime(nexdate, nowdate, units = "days"))) |> 
  mutate(PRCP = if_else(PRCP<0,0,PRCP)) |> 
  group_by(YEAR, COUNTY) |> 
  mutate(PRCP_90 = quantile(PRCP, 0.9, na.rm = TRUE),
         PRCP_10 = quantile(PRCP, 0.1, na.rm = TRUE)) |> 
  ungroup() |> group_by(YEAR, COUNTY) |> 
  summarise(MEANPRCP = sum(DAYS*PRCP)/sum(DAYS)) 

## TEMP by YEAR DATA
dt.temp.year <- dt.temp |> 
  filter(!is.na(TEMP),
         COUNTY != 320508, COUNTY!=710024) |> 
  group_by(YEAR, COUNTY) |> 
  mutate(TEMP_90 = quantile(TEMP, 0.9, na.rm = TRUE),
         TEMP_10 = quantile(TEMP, 0.1, na.rm = TRUE)) |> 
  ungroup() |> group_by(YEAR, COUNTY) |> 
  summarise(EXTTEMP_90 = sum(TEMP>=TEMP_90),
            EXTTEMP_10 = sum(TEMP<=TEMP_10),
            MINTEMP = min(TEMP, na.rm = TRUE), 
            MAXTEMP = max(TEMP, na.rm = TRUE),
            MEANTEMP = mean(TEMP)) |> 
  mutate(TEMPRANGE = MAXTEMP - MINTEMP)
max(dt.temp.year$EXTTEMP_90)
max(dt.temp.year$EXTTEMP_10)

## TEMP by YEAR DATA
dt.rh.year <- dt.rh |> 
  filter(!is.na(RH),
         COUNTY != 320508, COUNTY!=710024) |> 
  group_by(YEAR, COUNTY) |> 
  summarise(MINRH = min(RH, na.rm = TRUE), 
            MAXRH = max(RH, na.rm = TRUE),
            MEANRH = mean(RH, na.rm = TRUE)) |> 
  mutate(RHRANGE = MAXRH - MINRH)

## PM2.5 Data
names(dt.pm25) <- c("COUNTY","NAME","YEAR","PM25")
dt.pm25.year <- dt.pm25 |> 
  filter(!is.na(PM25),
         COUNTY != 320508, COUNTY!=710024) |> 
  mutate(COUNTY = floor(COUNTY), YEAR = as.numeric(YEAR))

# correct coding --------------------------------------------------------

dat.correct <- dat |>
  mutate(COUNTY = str_sub(COUNTY,1,6),
         COUNTY = as.numeric(COUNTY)) |> 
  left_join(dt.correct.code, by = "COUNTY") |> 
  mutate(COUNTY = if_else(NEWCODE!=0 & !is.na(NEWCODE), NEWCODE, COUNTY)) |> 
  filter(NEWCODE!=0 | is.na(NEWCODE)) |>
  tidytable::select(-NEWCODE)

dt.id.rate.correct <- dt.id.rate  |> 
  left_join(dt.correct.code, by = "COUNTY") |> 
  mutate(COUNTY = if_else(NEWCODE!=0 & !is.na(NEWCODE), NEWCODE, COUNTY)) |> 
  filter(NEWCODE!=0 | is.na(NEWCODE)) |>
  tidytable::select(-NEWCODE)

# make long and lat -------------------------------------------------------

dat.longlat <- cbind(COUNTY = county.map$code,st_coordinates(st_centroid(county.map$geometry)))

dat.longlat <- as.data.frame(dat.longlat)

names(dat.longlat)[2:3] <- c("long", "lat")

# CASES by YEAR DATA (JOIN) -----------------------------------------------

dat.county.year <- dat.correct |> 
  tidytable::select(NTM_cases, YEAR, COUNTY) |> 
  group_by(YEAR, COUNTY) |> 
  summarise(N_NTM = sum(NTM_cases == "NTM"), N_TOT = n()) |> 
  ungroup() |> 
  left_join(dt.hfp, by = c("COUNTY", "YEAR")) |> 
  left_join(dt.prec.year, by = c("COUNTY", "YEAR")) |> 
  left_join(dt.temp.year, by = c("COUNTY", "YEAR")) |> 
  left_join(dt.rh.year, by = c("COUNTY", "YEAR")) |>
  left_join(dt.id.rate.correct, by = c("COUNTY", "YEAR")) |> 
  left_join(dt.pop, by = c("COUNTY", "YEAR")) |>
  left_join(dt.gdp, by = c("COUNTY", "YEAR")) |>
  left_join(dt.coverdata, by = c("COUNTY", "YEAR")) |>
  mutate(IDR = N_TOT/TOT,TB_RATE = TOT/POP) |> 
  filter(N_TOT>0) |> 
  filter(YEAR %between% c(2009,2020))

for (i in 1:ncol(dat.county.year)) {
  print(table(is.na(as.data.frame(dat.county.year)[,i])))
}
names(dat.county.year)[5]

# min(dat.county.year$YEAR)
# max(dat.county.year$YEAR)
# for(i in 2007:2021){
#   dt.f <- dat.county.year |> filter(YEAR == i)
#   print(sum(! dt.f$COUNTY %in% county.map$code))
# }
# sum(!dat.county.year$COUNTY %in% county.map$code)/nrow(dat.county.year)
# sum(dat.county.year$N_NTM[!dat.county.year$COUNTY %in% county.map$code])/sum(dat.county.year$N_NTM)
# missing.county <- data.frame(COUNTY = unique(dat.county.year$COUNTY[!dat.county.year$COUNTY %in% county.map$code]))
# fwrite(missing.county, file = "NTM/05-NTM-County-Year/DATA/COUNTY_CODE_Correct.csv")

# test <- dat.county.year |> filter(COUNTY == 320192)

dat.county.year$POP <- log(dat.county.year$POP,base = 10^4)
dat.county.year$GDP <- log(dat.county.year$GDP,base = 10^8)

fwrite(dat.county.year, file = "NTM/05-NTM-County-Year/DATA/DATA_COUNTY_YEAR.csv")






