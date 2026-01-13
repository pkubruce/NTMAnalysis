rm(list = ls()) # remove variables
gc()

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
fn <- dir("Evapotranspiration");fn

# [1] "pet_2007.nc" "pet_2008.nc" "pet_2009.nc" "pet_2010.nc" "pet_2011.nc" "pet_2012.nc" "pet_2013.nc"
# [8] "pet_2014.nc" "pet_2015.nc" "pet_2016.nc" "pet_2017.nc" "pet_2018.nc" "pet_2019.nc" "pet_2020.nc"
# [15] "pet_2021.nc"  

fn <- paste0("Evapotranspiration/", fn) # file path

# Start Cluster -----------------------------------------------------------

mycl <- makeCluster(detectCores()-1)
registerDoParallel(mycl) # register data

# define my function  -----------------------------------------------------

evaf <- function(j, i, mymap = provmap){
  ncras <- raster(fn[i],var_name = "pre", band = j) # open nc file
  evapotranspiration <- foreach(k = 1:length(mymap$geometry),.packages = c("terra", "sf", "raster"), .combine = 'c') %dopar% {
    terra::extract(ncras, st_as_sf(mymap$geometry[k]), fun = mean, na.rm = TRUE) # not weighted
  }
  year <- 3*i+2003+floor(j/12)-((j%%12)==0)
  month <- j - floor(j/12)*12 + ((j%%12)==0)*12
  tidytable(PROVINCE = PROVINCE, EVAP = evapotranspiration, YEAR = year, MONTH = month)
}

get_evapf <- function(x){
  ncf <- nc_open(fn[x])
  timef <- ncvar_get(ncf, "time")
  nc_close(ncf)
  drbind <- map_dfr(timef, evaf, i = x)
  cat(paste0(x," "))
  drbind
}

# use map_dfr run loop ----------------------------------------------------

seqf <- 1:length(fn)

evapbind <- map_dfr(seqf, get_evapf)

# Stop Cluster ------------------------------------------------------------

stopCluster(mycl)

evapbind$YEAR <- (evapbind$YEAR-2003)/3+2006

fwrite(row.names = FALSE, x = evapbind, file = "ENVIRONMENT/PROVINCE_MONTH_EVAPOTRANSPIRATION_07_21.csv")



