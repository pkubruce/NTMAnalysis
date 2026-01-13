rm(list = ls()) # remove variables

# load packages -----------------------------------------------------------

library(ncdf4)
library(raster)
library(sf)
library(data.table)
library(tidytable)
library(stringr)
library(foreach)
library(doParallel)

# deal with map data -------------------------------------------------------
provmap <- read_sf("map_detail/province.shp")|> 
  mutate(省代码 = if_else(省 == "中朝共有", 990000, 省代码)) |> 
  st_as_sf()

provmap <- st_transform(provmap, 4326)

names(provmap)[1:3] <- c("province_code","province_name","type")

p.map <-  provmap |> 
  as.data.table() |>  
  mutate(PROVINCE = str_sub(as.character(province_code),1,2)) |> 
  mutate(PROVINCE = recode(PROVINCE,"5e" = "50"),
         PROVINCE = as.integer(PROVINCE))

PROVINCE = p.map$PROVINCE

# read precipitation file -------------------------------------------------
fn <- dir("Temperature");fn

# [1] "tmp_2006_2008.nc" "tmp_2009_2011.nc" "tmp_2012_2014.nc" "tmp_2015_2017.nc" "tmp_2018.nc"     
# [6] "tmp_2019.nc"      "tmp_2020.nc"      "tmp_2021.nc"  

fn <- paste0("Temperature/", fn) # file path

# Start Cluster -----------------------------------------------------------

mycl <- makeCluster(detectCores()-1)
registerDoParallel(mycl) # register data


# make function `remember provmap` ------------------------------------------

temf <- function(j, i, mymap = provmap){
  ncras <- raster(fn[i],var_name = "pre", band = j) # open nc file
  temperature <- foreach(k = 1:length(mymap$geometry),.packages = c("terra", "sf", "raster"), .combine = 'c') %dopar% {
    terra::extract(ncras, st_as_sf(mymap$geometry[k]), fun = mean, na.rm = TRUE) # not weighted
  }
  year <- 3*i+2003+floor(j/12)-((j%%12)==0)
  month <- j - floor(j/12)*12 + ((j%%12)==0)*12
  tidytable(PROVINCE = PROVINCE, TEMP = temperature, YEAR = year, MONTH = month)
}

# 2006_2008 i = 1 ---------------------------------------------------------

nc_06_08 <- nc_open(fn[1])
time_06_08 <- ncvar_get(nc_06_08, "time");time_06_08
nc_close(nc_06_08)
temp_06_08 <- map_dfr(time_06_08, temf, i = 1)

cat(1)

# 2009_2011 i = 2 ---------------------------------------------------------

nc_09_11 <- nc_open(fn[2])
time_09_11 <- ncvar_get(nc_09_11, "time");time_09_11
nc_close(nc_09_11)
temp_09_11 <- map_dfr(time_09_11, temf, i = 2)

cat(2)

# 2012_2014 i = 3 ---------------------------------------------------------

nc_12_14 <- nc_open(fn[3])
time_12_14 <- ncvar_get(nc_12_14, "time");time_12_14
nc_close(nc_12_14)
temp_12_14 <- map_dfr(time_12_14, temf, i = 3)

cat(3)

# 2015_2017 i = 4 ---------------------------------------------------------

nc_15_17 <- nc_open(fn[4])
time_15_17 <- ncvar_get(nc_15_17, "time");time_15_17
nc_close(nc_15_17)
temp_15_17 <- map_dfr(time_15_17, temf, i = 4)

cat(4)

# 2018 i = 5 --------------------------------------------------------------

nc_18 <- nc_open(fn[5])
time_18 <- ncvar_get(nc_18, "time");time_18
nc_close(nc_18)
temp_18 <- map_dfr(time_18, temf, i = 5)

cat(5)

# 2019 i = 6 --------------------------------------------------------------

nc_19 <- nc_open(fn[6])
time_19 <- ncvar_get(nc_19, "time");time_19
nc_close(nc_19)
temp_19 <- map_dfr(time_19, temf, i = 6)

cat(6)

# 2020 i = 7 --------------------------------------------------------------

nc_20 <- nc_open(fn[7])
time_20 <- ncvar_get(nc_20, "time");time_20
nc_close(nc_20)
temp_20 <- map_dfr(time_20, temf, i = 7)

cat(7)

# 2021 i = 8 --------------------------------------------------------------

nc_21 <- nc_open(fn[8])
time_21 <- ncvar_get(nc_21, "time");time_21
nc_close(nc_21)
temp_21 <- map_dfr(time_21, temf, i = 8)

cat(8)

# Stop Cluster ------------------------------------------------------------

stopCluster(mycl)

tempbind <- bind_rows(temp_06_08, temp_09_11, temp_12_14, temp_15_17,
                      temp_18, temp_19, temp_20, temp_21)

tempbind$YEAR <- if_else(tempbind$YEAR>=2021, tempbind$YEAR-(tempbind$YEAR-2018)/3*2, tempbind$YEAR)

fwrite(row.names = FALSE, x = tempbind, file = "ENVIRONMENT/PROVINCE_MONTH_TEMPERATURE_06_21.csv")






















