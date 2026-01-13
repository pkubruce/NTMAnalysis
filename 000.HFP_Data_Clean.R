rm(list = ls())

# load packages -----------------------------------------------------------
library(terra)
library(sf)
library(tidytable)
library(stringr)
library(foreach)
library(doParallel)

# laod data ---------------------------------------------------------------
provmap <- read_sf("map_detail/province.shp")|> 
  mutate(省代码 = if_else(省 == "中朝共有", 990000, 省代码)) |> 
  st_as_sf()

tif.crs <- crs(raster::raster(paste0("HFP/hfp",2007,".tif")))
# deal with provmap -------------------------------------------------------
provmap <- st_transform(provmap, crs = crs(tif.crs))

names(provmap)[1:3] <- c("province_code","province_name","type")

p.map <-  provmap |> 
  as.data.table() |> 
  mutate(PROVINCE = str_sub(as.character(province_code),1,2)) |> 
  mutate(PROVINCE = recode(PROVINCE,"5e" = "50"),
         PROVINCE = as.integer(PROVINCE))

PROVINCE <- p.map$PROVINCE

# Start Cluster -----------------------------------------------------------

mycl <- makeCluster(detectCores()-1)
registerDoParallel(mycl) # register data

# hpff function
hfpf <- function(i, mymap = provmap){
  tif <- raster::raster(paste0("HFP/hfp",i,".tif")) # get tif open
  hfp <- foreach(k = 1:length(mymap$geometry),.packages = c("terra", "sf", "raster"), .combine = 'c') %dopar% {
    terra::extract(tif, st_as_sf(mymap$geometry[k]), fun = mean, na.rm = TRUE) # not weighted
  }
  year <- i
  cat(paste0(i," "))
  tidytable(PROVINCE = PROVINCE, HFP = hfp, YEAR = year)
}

# get the table

hfpbind <- map_dfr(2007:2020, hfpf)

# Stop Cluster ------------------------------------------------------------

stopCluster(mycl)

fwrite(row.names = FALSE, x = hfpbind, file = "ENVIRONMENT/PROVINCE_YEAR_HFP_07_20.csv")

gc()
