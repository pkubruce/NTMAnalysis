rm(list = ls()) # remove variables
gc()

# load packages -----------------------------------------------------------

# packages for data cleaning
library(tidytable)
library(data.table)
library(lubridate)
library(stringr)
library(sf)

# package for draw plot
library(ggplot2)
library(ggstatsplot)
library(GGally)
library(cowplot)
library(patchwork)

# pacakge for output
library(gtsummary)
library(flextable)
library(officer)

# package for analysis
library(randomForestSRC)
library(caTools)
library(tidyr)

library(foreach)
library(doParallel)

# load data ---------------------------------------------------------------

dt <- fread("NTM/05-NTM-County-Year/DATA/DATA_COUNTY_YEAR.csv")
dt$R_NTM <- dt$N_NTM/dt$N_TOT
dt <- rename(dt, LOGGDP = GDP, LOGPOP = POP, 
             WATER = Water, IMPERVIOUS = Impervious, BARREN = Barren, SNOW_ICE = Sonw_Ice, SHRUB = Shrub,
             CROPLAND = Cropland, FOREST = Forest, WATERLAND = Wetland, GRASSLAND = Grassland)
dt <- mutate(dt, IF_NTM = ifelse(N_NTM>0,1,0))
dt$IF_NTM <- factor(dt$IF_NTM,c(1,0))
dt <- filter(dt, LOGPOP>=log(9000,base = 10^4))
dt <- as.data.frame(dt)
names(dt)
par(mfrow = c(3,3))
for(i in 20:28){dt[,i] <- log(dt[,i]+1); hist(dt[,i], main = names(dt)[i], xlab = "")}
par(mfrow = c(1,1))


# full model performance --------------------------------------------------

dt.full <- dt |> 
  select(-YEAR, -COUNTY, -R_NTM, -N_TOT, -N_NTM, -TOT, -SNOW_ICE,
         -MAXTEMP, -MINTEMP, -MAXRH, -MINRH, -TEMPRANGE, -RHRANGE,
         -EXTTEMP_10, -EXTTEMP_90) |> 
  na.omit()

dt.full <- as.data.frame(dt.full)

total.performance <- data.frame()

for(i in 1:50){
  
  set.seed(i*99)
  
  sample <- sample.split(dt.full$IF_NTM, SplitRatio = .8)  # make sample  # 2:8
  
  dt.train.full <- subset(dt.full, sample == TRUE)
  
  dt.test.full <- subset(dt.full, sample == FALSE)
  
  # tune the model of train dataset
  o.total <- randomForestSRC::tune(IF_NTM ~ ., 
                                   data = dt.train.full, 
                                   rfq = TRUE, ntreeTry = 500)  
  
  # out-of-sample test
  model.total <- rfsrc(formula = IF_NTM ~ .,
                       data = dt.train.full,
                       ntree = 500,
                       mtry = as.numeric(o.total$optimal[2]),     
                       nodesize = as.numeric(o.total$optimal[1]),
                       do.trace = FALSE,
                       importance = "permute",
                       statistics = T)
  
  # predict the test data.frame
  pred.test <- predict(model.total, newdata=dt.test.full)
  
  # get the performance of the test dataset
  pred.performance <- get.imbalanced.performance(pred.test)
  
  # combine the result
  dout <- data.frame(AUC = as.numeric(pred.performance["auc"]),
                     Sensitivity = as.numeric(pred.performance["sens"]),
                     Specificity = as.numeric(pred.performance["spec"]),
                     MisClass = as.numeric(pred.performance["misclass"]))
  
  total.performance <- rbind(total.performance, dout)
}

rm(dout, i)

# filter data -------------------------------------------------------------
dt.rf <- filter(dt, IDR>=0.25, N_TOT>=20) |> 
  select(-YEAR, -COUNTY, -R_NTM, -N_TOT, -N_NTM, -TOT, -MAXTEMP, 
         -MINTEMP, -MAXRH, -MINRH, -TEMPRANGE, -RHRANGE, -EXTTEMP_10, -EXTTEMP_90) |> 
  na.omit()

nrow(dt.rf)/nrow(dt.full)

nrow(dt.rf)

o.filter <- randomForestSRC::tune(formula = IF_NTM ~ .,
                                  data = dt.rf, 
                                  rfq = TRUE, ntreeTry = 500)
#out-of-sample test
model.filter <- rfsrc(formula = IF_NTM ~ .,
                      data = dt.rf,
                      ntree = 500,
                      mtry = as.numeric(o.filter$optimal[2]),
                      nodesize = as.numeric(o.filter$optimal[1]),
                      do.trace = FALSE,
                      importance = "permute",
                      statistics = T)

oo.filter <- subsample(model.filter, verbose = TRUE, B = 100, importance = "permute")

dt.rf <- as.data.frame(dt.rf)

filter.performance <- data.frame()

for(i in 1:50){
  
  set.seed(i*99)
  
  sample <- sample.split(dt.rf$IF_NTM, SplitRatio = .8)  # make sample  # 2:8
  
  dt.train.rf <- subset(dt.rf, sample == TRUE)
  
  dt.test.rf <- subset(dt.rf, sample == FALSE)
  
  # tune the model of train dataset
  o.filter <- randomForestSRC::tune(IF_NTM ~ ., 
                                    data = dt.train.rf, 
                                    rfq = TRUE, ntreeTry = 500)  
  
  # out-of-sample test
  model.filter <- rfsrc(formula = IF_NTM ~ .,
                        data = dt.train.rf,
                        ntree = 500,
                        mtry = as.numeric(o.filter$optimal[2]),     
                        nodesize = as.numeric(o.filter$optimal[1]),
                        do.trace = FALSE,
                        importance = "permute",
                        statistics = T)
  
  # predict the test data.frame
  pred.test <- predict(model.filter, newdata=dt.test.rf)
  
  # get the performance of the test dataset
  pred.performance <- get.imbalanced.performance(pred.test)
  
  # combine the result
  dout <- data.frame(cycle = i,
                     AUC = as.numeric(pred.performance["auc"]),
                     Sensitivity = as.numeric(pred.performance["sens"]),
                     Specificity = as.numeric(pred.performance["spec"]),
                     MisClass = as.numeric(pred.performance["misclass"]))
  
  filter.performance <- rbind(filter.performance, dout)
}  
  
rm(dout, i)

filter.performance <- select(filter.performance, -cycle)

# move forward ------------------------------------------------------------
vimpCI.filter <- extract.subsample(oo.filter)$var.jk.sel.Z

var_name <- rownames(vimpCI.filter)[vimpCI.filter[,"signif"]]
var_name <- var_name[var_name!="IDR"]

select.formula <- paste0("IF_NTM ~ ", paste0(var_name, collapse = " + "))

o.select <- randomForestSRC::tune(formula = as.formula(select.formula),
                                  data = dt.rf, 
                                  rfq = TRUE, ntreeTry = 500)

model.select <- rfsrc(formula = as.formula(select.formula),
                      data = dt.rf,
                      ntree = 500,
                      mtry = as.numeric(o.select$optimal[2]),
                      nodesize = as.numeric(o.select$optimal[1]),
                      do.trace = FALSE,
                      importance = "permute",
                      statistics = T)

select.performance <- data.frame()

for(i in 1:50){
  
  set.seed(i*99)
  
  sample <- sample.split(dt.rf$IF_NTM, SplitRatio = .8)  # make sample  # 2:8
  
  dt.train.rf <- subset(dt.rf, sample == TRUE)
  
  dt.test.rf <- subset(dt.rf, sample == FALSE)
  
  # tune the model of train dataset
  o.select <- randomForestSRC::tune(formula = as.formula(select.formula),
                                    data = dt.train.rf, 
                                    rfq = TRUE, ntreeTry = 500)
  # out-of-sample test
  model.select <- rfsrc(formula = as.formula(select.formula),
                        data = dt.train.rf,
                        ntree = 500,
                        mtry = as.numeric(o.select$optimal[2]),     
                        nodesize = as.numeric(o.select$optimal[1]),
                        do.trace = FALSE,
                        importance = "permute",
                        statistics = T)
  
  # predict the test data.frame
  pred.test <- predict(model.select, newdata=dt.test.rf)
  
  # get the performance of the test dataset
  pred.performance <- get.imbalanced.performance(pred.test)
  
  # combine the result
  dout <- data.frame(AUC = as.numeric(pred.performance["auc"]),
                     Sensitivity = as.numeric(pred.performance["sens"]),
                     Specificity = as.numeric(pred.performance["spec"]),
                     MisClass = as.numeric(pred.performance["misclass"]))
  
  select.performance <- rbind(select.performance, dout)
}

rm(dout, i)


fwrite(row.names = FALSE, x = total.performance, file = "NTM/05-NTM-County-Year/RESULT/1-1.Full.Model.Performance.csv")

fwrite(row.names = FALSE, x = filter.performance, file = "NTM/05-NTM-County-Year/RESULT/1-2.Filter.Model.Performance.csv")

fwrite(row.names = FALSE, x = select.performance, file = "NTM/05-NTM-County-Year/RESULT/1-3.Select.Model.Performance.csv")















