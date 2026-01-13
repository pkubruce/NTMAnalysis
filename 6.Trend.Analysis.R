rm(list = ls()) # remove variables
gc(verbose = TRUE) # Garbage Collection
# load packages -----------------------------------------------------------

library(tidytable)
library(stringr)
library(lubridate)
library(sf)
library(gstat)
library(ggplot2)
library(lme4)
library(lmerTest)
library(patchwork)

# load data ---------------------------------------------------------------

dt <- fread("NTM/05-NTM-County-Year/DATA/DATA_COUNTY_YEAR.csv")
nine.map <- read_sf("NTM/05-NTM-County-Year/DATA/nine.shp")
province.map <- read_sf("NTM/05-NTM-County-Year/DATA/province.shp")
name_en <- openxlsx::read.xlsx("NTM/05-NTM-County-Year/DATA/name_provmap_change.xlsx")
name_en <- name_en %>% mutate(PROV = as.character(PROV),PROV = str_sub(PROV, 1, 2))
# provmap <- data.frame(PROV = province.map$省代码, NAME = province.map$省)
# openxlsx::write.xlsx(provmap, file = "NTM/05-NTM-County-Year/DATA/name_provmap.xlsx")

# PROVINCE ----------------------------------------------------------------

dt_PROV <- dt %>% 
  filter(YEAR>=2011) %>% 
  mutate(PROV = str_sub(COUNTY, 1, 2)) %>% 
  group_by(PROV, YEAR) %>% 
  summarise(cases = sum(N_NTM), n = sum(N_TOT), notifi_cases = sum(TOT)) %>% 
  ungroup() %>% 
  mutate(ntm_percent = cases/n, tb_percent = 1- ntm_percent) %>% 
  mutate(PROV = as.character(PROV)) %>% 
  left_join(name_en, by = "PROV") %>% 
  mutate(PROV = name_en_abbreviate,
         PROV = as.factor(PROV),
         PROV = relevel(PROV, "TJ"),
         se_ntm_percent = sqrt(ntm_percent*(1-ntm_percent)/n))
dt_PROV

dt_tot <- dt %>% 
  filter(YEAR>=2011) %>% 
  group_by(YEAR) %>% 
  summarise(cases = sum(N_NTM), n = sum(N_TOT)) %>% 
  ungroup() %>% 
  mutate(ntm_percent = cases/n, tb_percent = 1- ntm_percent) %>% 
  mutate(ntm_proportion = ntm_percent) %>% 
  mutate(ntm_proportion = ntm_proportion * 100) %>% 
  mutate(se_ntm_percent = sqrt(ntm_percent*(1-ntm_percent)/n)) %>% 
  mutate(PROV = "China")
dt_tot

dt_out <- rbind(dt_tot %>% select(YEAR, PROV, ntm_percent, se_ntm_percent),
                dt_PROV %>% select(YEAR, PROV, ntm_percent, se_ntm_percent))

fwrite(dt_out %>% arrange(PROV, YEAR), file = "NTM/05-NTM-County-Year/DATA/WHOLE_COUNTRY.csv", row.names = FALSE)


# meta-regression model ---------------------------------------------------



# HLM model ---------------------------------------------------------------
lmefit.null <- lmer(log(ntm_percent + 0.01, base = 10)~1+(1|PROV), data = dt_PROV )

lmefit.inpt <- lmer(log(ntm_percent + 0.01, base = 10)~YEAR+(1|PROV), data = dt_PROV)

lmefit.coef <- lmer(log(ntm_percent + 0.01, base = 10)~YEAR+(YEAR|PROV), data = dt_PROV)

# Model Compare -----------------------------------------------------------
anova_res <- anova(lmefit.null, lmefit.coef, lmefit.inpt, refit = FALSE);anova_res
rownames(anova_res) <- c("Null model", "Random intercept model", "Random coefficients model")
fwrite(anova_res, file = "NTM/05-NTM-County-Year/RESULT/Model_Compare_HLM.csv", row.names = TRUE)


# Intraclass Correlation --------------------------------------------------
var.null <- as.data.frame(VarCorr(lmefit.null))

level2var <- var.null$vcov[1]
level1var <- var.null$vcov[2]

icc <- level2var/(level1var + level2var); icc

# explanation of variance by a level 1 predictor --------------------------

var.inpt <- as.data.frame(VarCorr(lmefit.inpt))

level2var.prov <- var.inpt$vcov[1]
level1var.prov <- var.inpt$vcov[2]

# level 1 variance is explained by YEAR
r2level1 <- (level1var-level1var.prov)/level1var;r2level1

# proportion of total variance is explained by YEAR
r2total <- ((level1var + level2var) - (level2var.prov + level1var.prov))/(level1var + level2var); r2total

# ICC of PROV
performance::icc(lmefit.inpt, lmefit.null)

# proportion of total variance
explain_var <- MuMIn::r.squaredGLMM(lmefit.inpt)

df_var <- data.frame(Effect = c("Fixed", "Random"),
                     Variable = c("Year", "Provinces"),
                     Prop = c(as.numeric(explain_var[1,1]),as.numeric(explain_var[1,2])-as.numeric(explain_var[1,1])))

fwrite(df_var, file = "NTM/05-NTM-County-Year/RESULT/RIM_VAR.csv", row.names = TRUE)

?MuMIn::r.squaredGLMM

# fixed effect of RIM -----------------------------------------------------

fixed_effect <- broom.mixed::tidy(lmefit.inpt, effects = "fixed", 
                                  conf.int = TRUE, exponentiate =  FALSE)

fwrite(fixed_effect, 
       file = "NTM/05-NTM-County-Year/RESULT/RIM_FIXEDEFFECT.csv", row.names = TRUE)

# random intercept model plot ---------------------------------------------
effect_plot <- effects::effect("YEAR", lmefit.inpt)

dt_fit <- data.frame(YEAR = effect_plot$x$YEAR, 
                     logval = effect_plot$fit[,1],
                     lower = effect_plot$lower[,1],
                     upper = effect_plot$upper[,1])

p_prov <- dt_PROV %>% 
  mutate(logval = log(ntm_percent + 0.01)) %>% 
  ggplot(aes(x = YEAR, y = logval, color = PROV))+
  geom_jitter(aes(x = YEAR, y = logval, group = PROV, color = PROV), alpha = 0.2)+
  geom_smooth(method = "lm", fullrange = TRUE, size = 0.3, se = FALSE)+
  guides(color = guide_legend(ncol = 2))+
  scale_x_continuous(breaks = seq(2010,2020,2))+
  xlab("Year")+
  ylab("log (proportion + 0.01)")+
  ggtitle("Random intercept model")+
  labs(color = "")+
  theme_bw()+
  theme(text = element_text(family = "serif"),
        legend.position = "left",
        axis.text = element_text(size = 15),
        axis.title = element_text(size = 16),
        plot.title = element_text(hjust = 0.5, size = 20))

p_year <- dt_fit %>% 
  ggplot(aes(x = YEAR, y = logval))+
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "#daeaf5", alpha = 0.5)+
  geom_line(color = "#538093")+
  scale_x_continuous(breaks = seq(2010,2020,2))+
  scale_y_continuous(breaks = seq(-1.8, -1.4, 0.1))+
  xlab("Year")+
  ylab("log (proportion + 0.01)")+
  ggtitle("Effect of year")+
  theme_bw()+
  theme(text = element_text(family = "serif"),
        axis.text = element_text(size = 15),
        axis.title = element_text(size = 16),
        plot.title = element_text(hjust = 0.5, size = 20))

p_prov+p_year

ggsave(filename = "NTM/05-NTM-County-Year/RESULT/RIM_Province.tiff", plot = p_prov)

ggsave(filename = "NTM/05-NTM-County-Year/RESULT/RIM_YEAR.tiff", plot = p_year)

ggsave(filename = "NTM/05-NTM-County-Year/RESULT/RIM_TOTAL.tiff", plot = p_prov+p_year, width = 10, height = 5)


# load joinpoint result ---------------------------------------------------

aapc_data <- read.table(file = "NTM/05-NTM-County-Year/DATA/whole_country.Export.AAPC.txt", header = TRUE)
apc_data <- read.table(file = "NTM/05-NTM-County-Year/DATA/whole_country.Export.APC.txt", header = TRUE)
aapc_data$PROV <- rownames(aapc_data)
location <- unique(aapc_data$PROV)
aapc_data <- as.data.table(aapc_data)
apc_data <- as.data.table(apc_data)


df_res <- data.frame()
for(i in 1:length(location)){
  dt_aapc_sub <- aapc_data %>% filter(PROV == location[i])
  dt_apc_sub <- apc_data %>% filter(PROV == location[i])
  trend1 <- paste0(dt_apc_sub$Segment.Start[1],"-",dt_apc_sub$Segment.End[1])
  trend1.apc <- paste0(dt_apc_sub[1,6], " (", dt_apc_sub[1,7], " to ", dt_apc_sub[1,8], ")")
  if(nrow(dt_apc_sub) == 2){
    trend2 <- paste0(dt_apc_sub$Segment.Start[2],"-",dt_apc_sub$Segment.End[2])
    trend2.apc <- paste0(dt_apc_sub[2,6], " (", dt_apc_sub[2,7], " to ", dt_apc_sub[2,8], ")")
  }
  else{
    trend2 <- ""
    trend2.apc <- ""
  }
  aapc <- paste0(dt_aapc_sub[1,6], " (", dt_aapc_sub[1,7], " to ", dt_aapc_sub[1,8], ")")
  dti <- data.frame(Location = location[i],
                    trend1, trend1.apc,
                    trend2, trend2.apc,
                    aapc = aapc)
  df_res <- rbind(df_res, dti)
}

names(df_res) <- c("Location", "Trend 1", "APC (95%CI)", "Trend 2", "APC (95%CI)", "AAPC (95%CI)")
openxlsx::write.xlsx(df_res, file = "NTM/05-NTM-County-Year/RESULT/JPRESULT.xlsx")




























