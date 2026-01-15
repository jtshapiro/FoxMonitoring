####################################################################################################################
# Analysis of implant data from foxes for:
# Shapiro et al.
# Potential for real-time health and welfare monitoring in experimental rabies infection in red fox (Vulpes vulpes) 
# using implants
# 
# Script 5: Full analyses for anomaly detection for fox 0fae 
#          
#
# Uses the following data frames created in Script 01_Load_data.R :
#      df_0fae2, df_0fae_act2 
# 
# Script tested for R version 4.1.2
####################################################################################################################


####################################################################################################################
# Load packages ####
####################################################################################################################
# Load packages (install if necessary)

library(tidyverse)
library(qcc)
####################################################################################################################


####################################################################################################################
#### ----- Temperature ---- ####
####################################################################################################################

# Begin with data set created in script 01_Load_data
df_0fae2
####################################################################################################################

####################################################################################################################
# Daily (24h) ####
####################################################################################################################

####################################################################################################################
# Data preparation ####
####################################################################################################################

# Aggregate data -- average every 15min, then grouped by day
df.0fae.temp.24h <- df_0fae2 %>%  
  mutate(timePeriod = floor_date(date_time_min, "15minutes")) %>%
  group_by(timePeriod) %>%
  summarise(Temp = mean(Temp)) %>%
  mutate(timePeriod = floor_date(timePeriod, "24hours")) %>%
  group_by(timePeriod) %>%
  mutate(period_id = 1:n()) %>%
  pivot_wider(names_from = period_id, 
              values_from = Temp, id_cols = c(timePeriod),
              names_sort = T)

# Split data into calibration and monitoring periods :
avant_0fae.temp.24h <- df.0fae.temp.24h %>%
  filter(timePeriod >= "2022-07-9") %>%
  filter(timePeriod <= "2022-07-19") %>%
  column_to_rownames(., var='timePeriod')

apres_0fae.temp.24h <- df.0fae.temp.24h %>%
  filter(timePeriod > "2022-07-19") %>%
  # Note : data collected by implant for some days after death, need to filter out
  # Note : probably due to timezone issue in R or tidyverse must specifiy 19:00 to keep data points up to 17h on 18-08
  filter(timePeriod <= "2022-08-18 19:00:00") %>%
  column_to_rownames(., var='timePeriod')
####################################################################################################################


####################################################################################################################
# Shewhart algorithm (temperature) ####
####################################################################################################################

# Alpha 0.95
shew95.0fae.temp.24h <- qcc(avant_0fae.temp.24h, type = "xbar", 
                   newdata = apres_0fae.temp.24h,confidence.level = 0.95)

# Alpha 0.997
shew997.0fae.temp.24h <- qcc(avant_0fae.temp.24h, type = "xbar", add.stats = FALSE, 
                            newdata = apres_0fae.temp.24h,confidence.level = 0.997)

# Alpha 0.9999
shew9999.0fae.temp.24h <- qcc(avant_0fae.temp.24h, type = "xbar", add.stats = FALSE, 
                             newdata = apres_0fae.temp.24h,confidence.level = 0.9999)


# Group all results in a list
shew.0fae.temp.24.list <- list(shew95.0fae.temp.24h, shew997.0fae.temp.24h, shew9999.0fae.temp.24h)

# Extract the alarms
shew.0fae.temp.24.alertes <- lapply(shew.0fae.temp.24.list, function(x) x$violations[["beyond.limits"]])

# Extract the CIs
shew.0fae.temp.24.CIs <- lapply(shew.0fae.temp.24.list, function(x) x$confidence.level)

# Combine all alarms and CIs a single dataframe:
shew.0fae.temp.24.df <- map2_dfr(shew.0fae.temp.24.alertes, shew.0fae.temp.24.CIs,
                                 ~tibble(alerts=.x, CI_sigma = .y))


# Classification and stats of alarms for downstream analyses
shew.0fae.temp.24h.pos <- shew.0fae.temp.24.df %>%
  mutate(Fox_ID = '0fae',
         Measure='Temperature',
         Time_period = '24h',
         Algorithm = 'Shewhart') %>%
  arrange(., CI_sigma, alerts) %>%
  mutate(Calibration = if_else(alerts <= 10,'Calibration','Test')) %>%
  group_by(consec.group = cumsum(alerts != lag(alerts) + 1 | is.na(alerts != lag(alerts) + 1))) %>%
  mutate(consec.group = ifelse(alerts <= 10,NA,consec.group)) %>%
  group_by(consec.group) %>%
  mutate(n.alerts.group = n()) %>%
  mutate(n.alerts.group = ifelse(alerts <= 10,NA,n.alerts.group)) %>%
  ungroup() %>%
  mutate(single.alert = ifelse(n.alerts.group==1,'Y','N')) %>%
  mutate(single.alert = ifelse(alerts <= 10,NA,single.alert))
####################################################################################################################


####################################################################################################################
# EWMA (temperature) ####
####################################################################################################################

# 2 sigmas
# Note : In order to extract the data for the big tables, need to take out the
# graphical parameters
ewma2s.0fae.temp.24h = ewma(avant_0fae.temp.24h, lambda = 0.3, nsigmas = 2, 
                            newdata = apres_0fae.temp.24h, 
                           #add.stats = FALSE,
                           title='',ylab='Temperature',xlab='')

# EWMA 3s
ewma3s.0fae.temp.24h = ewma(avant_0fae.temp.24h, lambda = 0.3, nsigmas = 3, newdata = apres_0fae.temp.24h, 
                           add.stats = FALSE,
                           title='',ylab='Temperature',xlab='') 

# EWMA 4s
ewma4s.0fae.temp.24h = ewma(avant_0fae.temp.24h, lambda = 0.3, nsigmas = 4, newdata = apres_0fae.temp.24h, 
                           add.stats = FALSE,
                           title='',ylab='Temperature',xlab='')


# Group all results in a list
ewma.0fae.temp.24.list <- list(ewma2s.0fae.temp.24h,ewma3s.0fae.temp.24h,ewma4s.0fae.temp.24h)

# Extract the alarms
ewma.0fae.temp.24.alertes <- lapply(ewma.0fae.temp.24.list, function(x) x$violations)

# Extract the sigmas
ewma.0fae.temp.24.CIs <- lapply(ewma.0fae.temp.24.list, function(x) x$nsigmas)

# Combine alarms and CIs into a single dataframe:
ewma.0fae.temp.24.df <- map2_dfr(ewma.0fae.temp.24.alertes, ewma.0fae.temp.24.CIs,
                                 ~tibble(alerts=.x, CI_sigma = .y))

# Classification and stats of alarms for downstream analyses
ewma.0fae.temp.24h.pos <- ewma.0fae.temp.24.df %>%
  mutate(Fox_ID = '0fae',
         Measure='Temperature',
         Time_period = '24h',
         Algorithm = 'EWMA') %>%
  arrange(., CI_sigma, alerts) %>%
  mutate(Calibration = if_else(alerts <= 10,'Calibration','Test')) %>%
  group_by(consec.group = cumsum(alerts != lag(alerts) + 1 | is.na(alerts != lag(alerts) + 1))) %>%
  mutate(consec.group = ifelse(alerts <= 10,NA,consec.group)) %>%
  group_by(consec.group) %>%
  mutate(n.alerts.group = n()) %>%
  mutate(n.alerts.group = ifelse(alerts <= 10,NA,n.alerts.group)) %>%
  ungroup() %>%
  mutate(single.alert = ifelse(n.alerts.group==1,'Y','N')) %>%
  mutate(single.alert = ifelse(alerts <= 10,NA,single.alert))
####################################################################################################################


####################################################################################################################
# Day-time and Night (temperature) ####
####################################################################################################################

####################################################################################################################
# Data preparation ####
####################################################################################################################

# Aggregate data -- average every 15min, then grouped by day
# Filter to include data only from 6-21h
morning.0fae.temp.df <- df_0fae2 %>%
  filter(hour >= 6 & hour < 21) %>%
  mutate(timePeriod = floor_date(date_time_min, "15minutes")) %>%
  group_by(timePeriod) %>%
  summarise(Temp = mean(Temp)) %>%
  mutate(timePeriod = floor_date(timePeriod, "24hours")) %>%
  group_by(timePeriod) %>%
  mutate(period_id = 1:n()) %>%
  pivot_wider(names_from = period_id, 
              values_from = Temp, id_cols = c(timePeriod),
              names_sort = T)

# Aggregate data -- average every 15min, then grouped by day
# Filter to include data only 21-5h59
night.0fae.temp.df <- df_0fae2 %>%
  filter(hour <= 5  | hour >= 21) %>%
  mutate(timePeriod = floor_date(date_time_min, "15minutes")) %>%
  group_by(timePeriod) %>%
  summarise(Temp = mean(Temp)) %>%
  # This allows grouping one night's data with the next morning until 5:59
  mutate(hour=hour(timePeriod),
         timePeriod2= case_when(hour>=21 ~ as.Date(timePeriod),
                                hour < 6 ~ as.Date(timePeriod) - days(1),TRUE ~NA_Date_)) %>%
  group_by(timePeriod2) %>%
  mutate(period_id = 1:n()) %>%
  pivot_wider(names_from = period_id, 
              values_from = Temp, id_cols = c(timePeriod2),
              names_sort = T)

# Day-time: Split data into calibration and monitoring periods :
morning.avant.0fae.temp <- morning.0fae.temp.df %>%
  filter(timePeriod >= "2022-07-9") %>%
  filter(timePeriod <= "2022-07-19") %>%
  column_to_rownames(., var='timePeriod')

morning.apres.0fae.temp <- morning.0fae.temp.df %>%
  filter(timePeriod > "2022-07-19") %>%
  filter(timePeriod <= "2022-08-18") %>%
  column_to_rownames(., var='timePeriod')

# Repeat for night : Split data into calibration and monitoring periods :
night.avant.0fae.temp <- night.0fae.temp.df %>%
  filter(timePeriod2 >= "2022-07-9") %>%
  filter(timePeriod2 <= "2022-07-18") %>%
  column_to_rownames(., var='timePeriod2')

night.apres.0fae.temp <- night.0fae.temp.df %>%
  filter(timePeriod2 >= "2022-07-19") %>%
  filter(timePeriod2 <= "2022-08-18") %>%
  column_to_rownames(., var='timePeriod2')
####################################################################################################################


####################################################################################################################
# Shewhart algorithm ####
####################################################################################################################

# Alpha 0.95 
# Day-time
shew95.0fae.temp.morning <- qcc(morning.avant.0fae.temp, type = "xbar", 
                            newdata = morning.apres.0fae.temp,confidence.level = 0.95)


# Night
shew95.0fae.temp.night <- qcc(night.avant.0fae.temp, type = "xbar", 
                                newdata = night.apres.0fae.temp,confidence.level = 0.95)


# Alpha 0.997
# Day-time
shew997.0fae.temp.morning <- qcc(morning.avant.0fae.temp, type = "xbar", 
                                newdata = morning.apres.0fae.temp,confidence.level = 0.997)

# Night
shew997.0fae.temp.night <- qcc(night.avant.0fae.temp, type = "xbar", 
                             newdata = night.apres.0fae.temp,confidence.level = 0.997)

# Alpha 0.9999 
# Day-time
shew9999.0fae.temp.morning <- qcc(morning.avant.0fae.temp, type = "xbar", 
                                 newdata = morning.apres.0fae.temp,confidence.level = 0.9999)

# Night
shew9999.0fae.temp.night <- qcc(night.avant.0fae.temp, type = "xbar", 
                              newdata = night.apres.0fae.temp,confidence.level = 0.9999)


# Group all results in a list
# Day-time
shew.0fae.temp.morning.list <- list(shew95.0fae.temp.morning, shew997.0fae.temp.morning, 
                                    shew9999.0fae.temp.morning)

# Extract the alarms
shew.0fae.temp.morning.alertes <- lapply(shew.0fae.temp.morning.list, function(x) x$violations[["beyond.limits"]])

# Extract the CIs
shew.0fae.temp.morning.CIs <- lapply(shew.0fae.temp.morning.list, function(x) x$confidence.level)

# Combine them into a single dataframe:
shew.0fae.temp.morning.df <- map2_dfr(shew.0fae.temp.morning.alertes, shew.0fae.temp.morning.CIs,
                                 ~tibble(alerts=.x, CI_sigma = .y))


# Classification and stats of alarms for downstream analyses
# Day-time
shew.0fae.temp.morning.pos <- shew.0fae.temp.morning.df %>%
  mutate(Fox_ID = '0fae',
         Measure='Temperature',
         Time_period = 'Morning',
         Algorithm = 'Shewhart') %>%
  arrange(., CI_sigma, alerts) %>%
  mutate(Calibration = if_else(alerts <= 10,'Calibration','Test')) %>%
  group_by(consec.group = cumsum(alerts != lag(alerts) + 1 | is.na(alerts != lag(alerts) + 1))) %>%
  mutate(consec.group = ifelse(alerts <= 10,NA,consec.group)) %>%
  group_by(consec.group) %>%
  mutate(n.alerts.group = n()) %>%
  mutate(n.alerts.group = ifelse(alerts <= 10,NA,n.alerts.group)) %>%
  ungroup() %>%
  mutate(single.alert = ifelse(n.alerts.group==1,'Y','N')) %>%
  mutate(single.alert = ifelse(alerts <= 10,NA,single.alert))

# Repeat for Night :
# Put all results in a list
shew.0fae.temp.night.list <- list(shew95.0fae.temp.night, shew997.0fae.temp.night, 
                                  shew9999.0fae.temp.night)

# Extract the alarms
shew.0fae.temp.night.alertes <- lapply(shew.0fae.temp.night.list, function(x) x$violations[["beyond.limits"]])

# Extract the CIs
shew.0fae.temp.night.CIs <- lapply(shew.0fae.temp.night.list, function(x) x$confidence.level)

# Combine them into a single dataframe:
shew.0fae.temp.night.df <- map2_dfr(shew.0fae.temp.night.alertes, shew.0fae.temp.night.CIs,
                                 ~tibble(alerts=.x, CI_sigma = .y))

# Classification and stats of alarms for downstream analyses
shew.0fae.temp.night.pos <- shew.0fae.temp.night.df %>%
  mutate(Fox_ID = '0fae',
         Measure='Temperature',
         Time_period = 'Night',
         Algorithm = 'Shewhart') %>%
  arrange(., CI_sigma, alerts) %>%
  mutate(Calibration = if_else(alerts <= 10,'Calibration','Test')) %>%
  group_by(consec.group = cumsum(alerts != lag(alerts) + 1 | is.na(alerts != lag(alerts) + 1))) %>%
  mutate(consec.group = ifelse(alerts <= 10,NA,consec.group)) %>%
  group_by(consec.group) %>%
  mutate(n.alerts.group = n()) %>%
  mutate(n.alerts.group = ifelse(alerts <= 10,NA,n.alerts.group)) %>%
  ungroup() %>%
  mutate(single.alert = ifelse(n.alerts.group==1,'Y','N')) %>%
  mutate(single.alert = ifelse(alerts <= 10,NA,single.alert))
####################################################################################################################


####################################################################################################################
# EWMA algorithm ####
####################################################################################################################

# 2s 
# Day-time
ewma2s.0fae.temp.morning = ewma(morning.avant.0fae.temp, lambda = 0.3, nsigmas = 2, 
                                newdata = morning.apres.0fae.temp, 
                           add.stats = FALSE,
                           title='',ylab='Temperature',xlab='')

# Night
ewma2s.0fae.temp.night = ewma(night.avant.0fae.temp, lambda = 0.3, nsigmas = 2, 
                                newdata = night.apres.0fae.temp, 
                                add.stats = FALSE,
                                title='',ylab='Temperature',xlab='')

# 3s 
# Day-time
ewma3s.0fae.temp.morning = ewma(morning.avant.0fae.temp, lambda = 0.3, nsigmas = 3, 
                                newdata = morning.apres.0fae.temp, 
                                add.stats = FALSE,
                                title='',ylab='Temperature',xlab='') 

# Night
ewma3s.0fae.temp.night = ewma(night.avant.0fae.temp, lambda = 0.3, nsigmas = 3, 
                              newdata = night.apres.0fae.temp, 
                              add.stats = FALSE,
                              title='',ylab='Temperature',xlab='')

# 4s 
# Day-time
ewma4s.0fae.temp.morning = ewma(morning.avant.0fae.temp, lambda = 0.3, nsigmas = 4, 
                                newdata = morning.apres.0fae.temp, 
                                add.stats = FALSE,
                                title='',ylab='Temperature',xlab='')

# Night
ewma4s.0fae.temp.night = ewma(night.avant.0fae.temp, lambda = 0.3, nsigmas = 4, 
                              newdata = night.apres.0fae.temp, 
                              add.stats = FALSE,
                              title='',ylab='Temperature',xlab='')

# Day-time
# Put all results in a list
ewma.0fae.temp.morning.list <- list(ewma2s.0fae.temp.morning, ewma3s.0fae.temp.morning, ewma4s.0fae.temp.morning)

# Extract the alarms
ewma.0fae.temp.morning.alertes <- lapply(ewma.0fae.temp.morning.list, function(x) x$violations)

# Extract the CIs
ewma.0fae.temp.morning.CIs <- lapply(ewma.0fae.temp.morning.list, function(x) x$nsigmas)

# Combine them into a single dataframe:
ewma.0fae.temp.morning.df <- map2_dfr(ewma.0fae.temp.morning.alertes, ewma.0fae.temp.morning.CIs,
                                      ~tibble(alerts=.x, CI_sigma = .y))

# Classification and stats of alarms for downstream analyses
ewma.0fae.temp.morning.pos <- ewma.0fae.temp.morning.df %>%
  mutate(Fox_ID = '0fae',
         Measure='Temperature',
         Time_period = 'Morning',
         Algorithm = 'EWMA') %>%
  arrange(., CI_sigma, alerts) %>%
  mutate(Calibration = if_else(alerts <= 10,'Calibration','Test')) %>%
  group_by(consec.group = cumsum(alerts != lag(alerts) + 1 | is.na(alerts != lag(alerts) + 1))) %>%
  mutate(consec.group = ifelse(alerts <= 10,NA,consec.group)) %>%
  group_by(consec.group) %>%
  mutate(n.alerts.group = n()) %>%
  mutate(n.alerts.group = ifelse(alerts <= 10,NA,n.alerts.group)) %>%
  ungroup() %>%
  mutate(single.alert = ifelse(n.alerts.group==1,'Y','N')) %>%
  mutate(single.alert = ifelse(alerts <= 10,NA,single.alert))

# Repeat for night
# Put all results in a list
ewma.0fae.temp.night.list <- list(ewma2s.0fae.temp.night, ewma3s.0fae.temp.night, ewma4s.0fae.temp.night)

# Extract the alarms
ewma.0fae.temp.night.alertes <- lapply(ewma.0fae.temp.night.list, function(x) x$violations)

# Extract the CIs
ewma.0fae.temp.night.CIs <- lapply(ewma.0fae.temp.night.list, function(x) x$nsigmas)

# Combine them into a single dataframe:
ewma.0fae.temp.night.df <- map2_dfr(ewma.0fae.temp.night.alertes, ewma.0fae.temp.night.CIs,
                                    ~tibble(alerts=.x, CI_sigma = .y))

# Classification and stats of alarms for downstream analyses
ewma.0fae.temp.night.pos <- ewma.0fae.temp.night.df %>%
  mutate(Fox_ID = '0fae',
         Measure='Temperature',
         Time_period = 'Night',
         Algorithm = 'EWMA') %>%
  arrange(., CI_sigma, alerts) %>%
  mutate(Calibration = if_else(alerts <= 10,'Calibration','Test')) %>%
  group_by(consec.group = cumsum(alerts != lag(alerts) + 1 | is.na(alerts != lag(alerts) + 1))) %>%
  mutate(consec.group = ifelse(alerts <= 10,NA,consec.group)) %>%
  group_by(consec.group) %>%
  mutate(n.alerts.group = n()) %>%
  mutate(n.alerts.group = ifelse(alerts <= 10,NA,n.alerts.group)) %>%
  ungroup() %>%
  mutate(single.alert = ifelse(n.alerts.group==1,'Y','N')) %>%
  mutate(single.alert = ifelse(alerts <= 10,NA,single.alert))
####################################################################################################################


####################################################################################################################
####################################################################################################################
####################################################################################################################

####################################################################################################################
#### ----- Activity ---- ####
####################################################################################################################


####################################################################################################################
# Daily (24h) ####
####################################################################################################################

####################################################################################################################
# Data preparation ####
####################################################################################################################

# Start with dataframe df_0fae_act2 created in script 01_Load_data
df_0fae_act2

# Aggregate data -- average every 15min, then grouped by day
df.0fae.act.24h <- df_0fae_act2 %>%  
  mutate(timePeriod = floor_date(date_time_min, "15minutes")) %>%
  group_by(timePeriod) %>%
  summarise(Activity = sum(Activity)) %>% # Use total activity 
  mutate(timePeriod = floor_date(timePeriod, "24hours")) %>%
  group_by(timePeriod) %>%
  mutate(period_id = 1:n()) %>%
  pivot_wider(names_from = period_id, 
              values_from = Activity, id_cols = c(timePeriod),
              names_sort = T)

# Split data into calibration and monitoring periods :
avant_0fae.act.24h <- df.0fae.act.24h %>%
  filter(timePeriod >= "2022-07-9") %>%
  filter(timePeriod <= "2022-07-19") %>%
  column_to_rownames(., var='timePeriod')

apres_0fae.act.24h <- df.0fae.act.24h %>%
  filter(timePeriod > "2022-07-19") %>%
  # Note : data collected by implant for some days after death, need to filter out
  # Note : probably due to timezone issue in R or tidyverse must specifiy 19:00 to keep data points up to 17h on 18-08
  filter(timePeriod <= "2022-08-18 19:00:00") %>%
  column_to_rownames(., var='timePeriod')
####################################################################################################################


####################################################################################################################
# Shewhart algorithm (activity) ####
####################################################################################################################

# Alpha 0.95
shew95.0fae.act.24h <- qcc(avant_0fae.act.24h, type = "xbar", 
                           newdata = apres_0fae.act.24h,confidence.level = 0.95)

# Alpha 0.997
shew997.0fae.act.24h <- qcc(avant_0fae.act.24h, type = "xbar", add.stats = FALSE, 
                            newdata = apres_0fae.act.24h,confidence.level = 0.997)

# Alpha 0.9999
shew9999.0fae.act.24h <- qcc(avant_0fae.act.24h, type = "xbar", add.stats = FALSE, 
                             newdata = apres_0fae.act.24h,confidence.level = 0.9999)


# Put all in a list
shew.0fae.act.24.list <- list(shew95.0fae.act.24h, shew997.0fae.act.24h, shew9999.0fae.act.24h)

# Extract the alarms
shew.0fae.act.24.alertes <- lapply(shew.0fae.act.24.list, function(x) x$violations[["beyond.limits"]])

# Extract the CIs
shew.0fae.act.24.CIs <- lapply(shew.0fae.act.24.list, function(x) x$confidence.level)

# Combine them into a single dataframe:
shew.0fae.act.24.df <- map2_dfr(shew.0fae.act.24.alertes, shew.0fae.act.24.CIs,
                                ~tibble(alerts=.x, CI_sigma = .y))

# Classification and stats of alarms for downstream analyses
shew.0fae.act.24h.pos <- shew.0fae.act.24.df %>%
  mutate(Fox_ID = '0fae',
         Measure='Activity',
         Time_period = '24h',
         Algorithm = 'Shewhart') %>%
  arrange(., CI_sigma, alerts) %>%
  mutate(Calibration = if_else(alerts <= 10,'Calibration','Test')) %>%
  group_by(consec.group = cumsum(alerts != lag(alerts) + 1 | is.na(alerts != lag(alerts) + 1))) %>%
  mutate(consec.group = ifelse(alerts <= 10,NA,consec.group)) %>%
  group_by(consec.group) %>%
  mutate(n.alerts.group = n()) %>%
  mutate(n.alerts.group = ifelse(alerts <= 10,NA,n.alerts.group)) %>%
  ungroup() %>%
  mutate(single.alert = ifelse(n.alerts.group==1,'Y','N')) %>%
  mutate(single.alert = ifelse(alerts <= 10,NA,single.alert))
####################################################################################################################


####################################################################################################################
# EWMA algorithm ####
####################################################################################################################

# 2 sigmas
ewma2s.0fae.act.24h = ewma(avant_0fae.act.24h, lambda = 0.3, nsigmas = 2, 
                           newdata = apres_0fae.act.24h, 
                           #add.stats = FALSE,
                           title='',ylab='Activity',xlab='')

# 3s
ewma3s.0fae.act.24h = ewma(avant_0fae.act.24h, lambda = 0.3, nsigmas = 3, newdata = apres_0fae.act.24h, 
                           add.stats = FALSE,
                           title='',ylab='Activity',xlab='') 

# 4s
ewma4s.0fae.act.24h = ewma(avant_0fae.act.24h, lambda = 0.3, nsigmas = 4, newdata = apres_0fae.act.24h, 
                           add.stats = FALSE,
                           title='',ylab='Activity',xlab='')


# Put all results in a list
ewma.0fae.act.24.list <- list(ewma2s.0fae.act.24h,ewma3s.0fae.act.24h,ewma4s.0fae.act.24h)

# Extract the alerts
ewma.0fae.act.24.alertes <- lapply(ewma.0fae.act.24.list, function(x) x$violations)

# Extract the sigmas
ewma.0fae.act.24.CIs <- lapply(ewma.0fae.act.24.list, function(x) x$nsigmas)

# Combine them into a single dataframe:
ewma.0fae.act.24.df <- map2_dfr(ewma.0fae.act.24.alertes, ewma.0fae.act.24.CIs,
                                ~tibble(alerts=.x, CI_sigma = .y))

# Classification and stats of alarms for downstream analyses
ewma.0fae.act.24h.pos <- ewma.0fae.act.24.df %>%
  mutate(Fox_ID = '0fae',
         Measure='Activity',
         Time_period = '24h',
         Algorithm = 'EWMA') %>%
  arrange(., CI_sigma, alerts) %>%
  mutate(Calibration = if_else(alerts <= 10,'Calibration','Test')) %>%
  group_by(consec.group = cumsum(alerts != lag(alerts) + 1 | is.na(alerts != lag(alerts) + 1))) %>%
  mutate(consec.group = ifelse(alerts <= 10,NA,consec.group)) %>%
  group_by(consec.group) %>%
  mutate(n.alerts.group = n()) %>%
  mutate(n.alerts.group = ifelse(alerts <= 10,NA,n.alerts.group)) %>%
  ungroup() %>%
  mutate(single.alert = ifelse(n.alerts.group==1,'Y','N')) %>%
  mutate(single.alert = ifelse(alerts <= 10,NA,single.alert))
####################################################################################################################


####################################################################################################################
# Day-time vs. Night ####
####################################################################################################################

###################################################################################################################
# Data preparation ####
####################################################################################################################

# Aggregate data -- average every 15min, then grouped by day
# Filter to include data only from 6-21h
morning.0fae.act.df <- df_0fae_act2 %>%
  filter(hour >= 6 & hour < 21) %>%
  mutate(timePeriod = floor_date(date_time_min, "15minutes")) %>%
  group_by(timePeriod) %>%
  summarise(Activity = sum(Activity)) %>%
  mutate(timePeriod = floor_date(timePeriod, "24hours")) %>%
  group_by(timePeriod) %>%
  mutate(period_id = 1:n()) %>%
  pivot_wider(names_from = period_id, 
              values_from = Activity, id_cols = c(timePeriod),
              names_sort = T)

# Aggregate data -- average every 15min, then grouped by day
# Filter to include data only from 21h-5h59
night.0fae.act.df <- df_0fae_act2 %>%
  filter(hour <= 5  | hour >= 21) %>%
  mutate(timePeriod = floor_date(date_time_min, "15minutes")) %>%
  group_by(timePeriod) %>%
  summarise(Activity = sum(Activity)) %>%
  # This allows grouping one night's data with the next morning until 5:59
  mutate(hour=hour(timePeriod),
         timePeriod2= case_when(hour>=21 ~ as.Date(timePeriod),
                                hour < 6 ~ as.Date(timePeriod) - days(1),TRUE ~NA_Date_)) %>%
  group_by(timePeriod2) %>%
  mutate(period_id = 1:n()) %>%
  pivot_wider(names_from = period_id, 
              values_from = Activity, id_cols = c(timePeriod2),
              names_sort = T)

# Split data into calibration and monitoring periods :
# Day-time
morning.avant.0fae.act <- morning.0fae.act.df %>%
  filter(timePeriod >= "2022-07-9") %>%
  filter(timePeriod <= "2022-07-19") %>%
  column_to_rownames(., var='timePeriod')

morning.apres.0fae.act <- morning.0fae.act.df %>%
  filter(timePeriod > "2022-07-19") %>%
  filter(timePeriod <= "2022-08-18") %>%
  column_to_rownames(., var='timePeriod')

# Repeat for Night
night.avant.0fae.act <- night.0fae.act.df %>%
  filter(timePeriod2 >= "2022-07-9") %>%
  filter(timePeriod2 <= "2022-07-18") %>%
  column_to_rownames(., var='timePeriod2')

night.apres.0fae.act <- night.0fae.act.df %>%
  filter(timePeriod2 >= "2022-07-19") %>%
  filter(timePeriod2 <= "2022-08-18") %>%
  column_to_rownames(., var='timePeriod2')
###################################################################################################################


###################################################################################################################
# Shewhart algorithm ####
####################################################################################################################

# Alpha 0.95 
# Day-time
shew95.0fae.act.morning <- qcc(morning.avant.0fae.act, type = "xbar", 
                               newdata = morning.apres.0fae.act,confidence.level = 0.95)

# Night
shew95.0fae.act.night <- qcc(night.avant.0fae.act, type = "xbar", 
                             newdata = night.apres.0fae.act,confidence.level = 0.95)


# Alpha 0.997 
# Day-time
shew997.0fae.act.morning <- qcc(morning.avant.0fae.act, type = "xbar", 
                                newdata = morning.apres.0fae.act,confidence.level = 0.997)

# Night
shew997.0fae.act.night <- qcc(night.avant.0fae.act, type = "xbar", 
                              newdata = night.apres.0fae.act,confidence.level = 0.997)

# Alpha 0.9999 
# Day-time
shew9999.0fae.act.morning <- qcc(morning.avant.0fae.act, type = "xbar", 
                                 newdata = morning.apres.0fae.act,confidence.level = 0.9999)

# Night
shew9999.0fae.act.night <- qcc(night.avant.0fae.act, type = "xbar", 
                               newdata = night.apres.0fae.act,confidence.level = 0.9999)

# For day-time
# Put all results in a list
shew.0fae.act.morning.list <- list(shew95.0fae.act.morning, shew997.0fae.act.morning, 
                                   shew9999.0fae.act.morning)

# Extract the alarms
shew.0fae.act.morning.alertes <- lapply(shew.0fae.act.morning.list, function(x) x$violations[["beyond.limits"]])

# Extract the CIs
shew.0fae.act.morning.CIs <- lapply(shew.0fae.act.morning.list, function(x) x$confidence.level)

# Combine them into a single dataframe:
shew.0fae.act.morning.df <- map2_dfr(shew.0fae.act.morning.alertes, shew.0fae.act.morning.CIs,
                                     ~tibble(alerts=.x, CI_sigma = .y))

# Classification and stats of alarms for downstream analyses
# Day-time
shew.0fae.act.morning.pos <- shew.0fae.act.morning.df %>%
  mutate(Fox_ID = '0fae',
         Measure='Activity',
         Time_period = 'Morning',
         Algorithm = 'Shewhart') %>%
  arrange(., CI_sigma, alerts) %>%
  mutate(Calibration = if_else(alerts <= 10,'Calibration','Test')) %>%
  group_by(consec.group = cumsum(alerts != lag(alerts) + 1 | is.na(alerts != lag(alerts) + 1))) %>%
  mutate(consec.group = ifelse(alerts <= 10,NA,consec.group)) %>%
  group_by(consec.group) %>%
  mutate(n.alerts.group = n()) %>%
  mutate(n.alerts.group = ifelse(alerts <= 10,NA,n.alerts.group)) %>%
  ungroup() %>%
  mutate(single.alert = ifelse(n.alerts.group==1,'Y','N')) %>%
  mutate(single.alert = ifelse(alerts <= 10,NA,single.alert))

# Repeat for Night
# Put all results in a list
shew.0fae.act.night.list <- list(shew95.0fae.act.night, shew997.0fae.act.night, 
                                 shew9999.0fae.act.night)

# Extract the alarms
shew.0fae.act.night.alertes <- lapply(shew.0fae.act.night.list, function(x) x$violations[["beyond.limits"]])

# Extract the CIs
shew.0fae.act.night.CIs <- lapply(shew.0fae.act.night.list, function(x) x$confidence.level)

# Combine them into a single dataframe:
shew.0fae.act.night.df <- map2_dfr(shew.0fae.act.night.alertes, shew.0fae.act.night.CIs,
                                   ~tibble(alerts=.x, CI_sigma = .y))

# Classification and stats of alarms for downstream analyses
shew.0fae.act.night.pos <- shew.0fae.act.night.df %>%
  mutate(Fox_ID = '0fae',
         Measure='Activity',
         Time_period = 'Night',
         Algorithm = 'Shewhart') %>%
  arrange(., CI_sigma, alerts) %>%
  mutate(Calibration = if_else(alerts <= 10,'Calibration','Test')) %>%
  group_by(consec.group = cumsum(alerts != lag(alerts) + 1 | is.na(alerts != lag(alerts) + 1))) %>%
  mutate(consec.group = ifelse(alerts <= 10,NA,consec.group)) %>%
  group_by(consec.group) %>%
  mutate(n.alerts.group = n()) %>%
  mutate(n.alerts.group = ifelse(alerts <= 10,NA,n.alerts.group)) %>%
  ungroup() %>%
  mutate(single.alert = ifelse(n.alerts.group==1,'Y','N')) %>%
  mutate(single.alert = ifelse(alerts <= 10,NA,single.alert))
###################################################################################################################


###################################################################################################################
# EWMA algorithm ####
####################################################################################################################

# EWMA 2s 
# Day-time
ewma2s.0fae.act.morning = ewma(morning.avant.0fae.act, lambda = 0.3, nsigmas = 2, 
                               newdata = morning.apres.0fae.act, 
                               add.stats = FALSE,
                               title='',ylab='Activity',xlab='')

# Night
ewma2s.0fae.act.night = ewma(night.avant.0fae.act, lambda = 0.3, nsigmas = 2, 
                             newdata = night.apres.0fae.act, 
                             add.stats = FALSE,
                             title='',ylab='Activity',xlab='')

# EWMA 3s 
# Day-time
ewma3s.0fae.act.morning = ewma(morning.avant.0fae.act, lambda = 0.3, nsigmas = 3, 
                               newdata = morning.apres.0fae.act, 
                               add.stats = FALSE,
                               title='',ylab='Activity',xlab='') 


# Night
ewma3s.0fae.act.night = ewma(night.avant.0fae.act, lambda = 0.3, nsigmas = 3, 
                             newdata = night.apres.0fae.act, 
                             add.stats = FALSE,
                             title='',ylab='Activity',xlab='')

# EWMA 4s 
#Day-time
ewma4s.0fae.act.morning = ewma(morning.avant.0fae.act, lambda = 0.3, nsigmas = 4, 
                               newdata = morning.apres.0fae.act, 
                               add.stats = FALSE,
                               title='',ylab='Activity',xlab='')

# Night
ewma4s.0fae.act.night = ewma(night.avant.0fae.act, lambda = 0.3, nsigmas = 4, 
                             newdata = night.apres.0fae.act, 
                             add.stats = FALSE,
                             title='',ylab='Activity',xlab='')


# Day-time
# Put all results in a list
ewma.0fae.act.morning.list <- list(ewma2s.0fae.act.morning, ewma3s.0fae.act.morning, 
                                   ewma4s.0fae.act.morning)

# Extract the alarms
ewma.0fae.act.morning.alertes <- lapply(ewma.0fae.act.morning.list, function(x) x$violations)

# Extract the CIs
ewma.0fae.act.morning.CIs <- lapply(ewma.0fae.act.morning.list, function(x) x$nsigmas)

# Combine them into a single dataframe:
ewma.0fae.act.morning.df <- map2_dfr(ewma.0fae.act.morning.alertes, ewma.0fae.act.morning.CIs,
                                     ~tibble(alerts=.x, CI_sigma = .y))


# Classification and stats of alarms for downstream analyses
ewma.0fae.act.morning.pos <- ewma.0fae.act.morning.df %>%
  mutate(Fox_ID = '0fae',
         Measure='Activity',
         Time_period = 'Morning',
         Algorithm = 'EWMA') %>%
  arrange(., CI_sigma, alerts) %>%
  mutate(Calibration = if_else(alerts <= 10,'Calibration','Test')) %>%
  group_by(consec.group = cumsum(alerts != lag(alerts) + 1 | is.na(alerts != lag(alerts) + 1))) %>%
  mutate(consec.group = ifelse(alerts <= 10,NA,consec.group)) %>%
  group_by(consec.group) %>%
  mutate(n.alerts.group = n()) %>%
  mutate(n.alerts.group = ifelse(alerts <= 10,NA,n.alerts.group)) %>%
  ungroup() %>%
  mutate(single.alert = ifelse(n.alerts.group==1,'Y','N')) %>%
  mutate(single.alert = ifelse(alerts <= 10,NA,single.alert))

# Repeat for Night
# Put all results in a list
ewma.0fae.act.night.list <- list(ewma2s.0fae.act.night, ewma3s.0fae.act.night, ewma4s.0fae.act.night)

# Extract the alarms
ewma.0fae.act.night.alertes <- lapply(ewma.0fae.act.night.list, function(x) x$violations)

# Extract the CIs
ewma.0fae.act.night.CIs <- lapply(ewma.0fae.act.night.list, function(x) x$nsigmas)

# Combine them into a single dataframe:
ewma.0fae.act.night.df <- map2_dfr(ewma.0fae.act.night.alertes, ewma.0fae.act.night.CIs,
                                   ~tibble(alerts=.x, CI_sigma = .y))

# Classification and stats of alarms for downstream analyses
ewma.0fae.act.night.pos <- ewma.0fae.act.night.df %>%
  mutate(Fox_ID = '0fae',
         Measure='Activity',
         Time_period = 'Night',
         Algorithm = 'EWMA') %>%
  arrange(., CI_sigma, alerts) %>%
  mutate(Calibration = if_else(alerts <= 10,'Calibration','Test')) %>%
  group_by(consec.group = cumsum(alerts != lag(alerts) + 1 | is.na(alerts != lag(alerts) + 1))) %>%
  mutate(consec.group = ifelse(alerts <= 10,NA,consec.group)) %>%
  group_by(consec.group) %>%
  mutate(n.alerts.group = n()) %>%
  mutate(n.alerts.group = ifelse(alerts <= 10,NA,n.alerts.group)) %>%
  ungroup() %>%
  mutate(single.alert = ifelse(n.alerts.group==1,'Y','N')) %>%
  mutate(single.alert = ifelse(alerts <= 10,NA,single.alert))
###################################################################################################################


###################################################################################################################
# Combine and calculate metrics for all models for comparison ####
####################################################################################################################

# Combine ALL the dataframes with results from all models into one giant dataframe
df.0fae.alerts <- shew.0fae.temp.24h.pos %>%
  bind_rows(., shew.0fae.temp.morning.pos, shew.0fae.temp.night.pos, 
            ewma.0fae.temp.24h.pos, ewma.0fae.temp.morning.pos,ewma.0fae.temp.night.pos,
            shew.0fae.act.24h.pos, shew.0fae.act.morning.pos,shew.0fae.act.night.pos,
            ewma.0fae.act.24h.pos,ewma.0fae.act.morning.pos, ewma.0fae.act.night.pos) %>%
  mutate(consec.alert.death=ifelse(alerts==28 & single.alert=='N',T,F )) %>%
  group_by(Measure, Time_period,CI_sigma) %>%
  mutate(num.alarms.cal = sum(Calibration=='Calibration')) %>%
  mutate(total.alarms = sum(Calibration!='Calibration')) %>%
  ungroup() %>%
  mutate(num.alarms.cal = ifelse(Calibration=='Calibration',num.alarms.cal,NA))

# Identify measures / algo / parameters with (consecutive) alarms before death
df.0fae.alerts.bf.death <- df.0fae.alerts %>%
  filter(consec.alert.death==T) %>%
select(Fox_ID,Measure,Time_period,Algorithm,CI_sigma,consec.alert.death,
       n.alerts.group) %>%
  distinct()

# Quantify number of single alarms per algo / parameter
df.0fae.alerts.single <- df.0fae.alerts %>%
  filter(Calibration=='Test') %>%
  select(Fox_ID,Measure,Time_period,Algorithm,CI_sigma, Calibration,
         consec.group,single.alert) %>%
  group_by(Fox_ID, Measure, Time_period,Algorithm,CI_sigma) %>%
  summarise(n.single.alert=sum(single.alert == "Y"))

# Quantify number of alarms in the calibration per measures / algo / parameters 
df.0fae.alerts.cal <- df.0fae.alerts %>%
  filter(Calibration=='Calibration') %>%
  select(Fox_ID,Measure,Time_period,Algorithm,CI_sigma, num.alarms.cal) %>%
  group_by(Fox_ID, Measure, Time_period, Algorithm,CI_sigma) %>%
  distinct()

# Quantify total alarms  
df.0fae.alerts.tot <- df.0fae.alerts %>%
  select(Fox_ID,Measure,Time_period,Algorithm,CI_sigma, total.alarms) %>%
  #group_by(Fox_ID, Measure, Time_period, Algorithm,CI_sigma) %>%
  distinct()

# Combine metrics into a single data frame
df.0fae.alerts.summary <- df.0fae.alerts.single %>%
  full_join(., df.0fae.alerts.bf.death, by=c('Fox_ID','Measure','Time_period','Algorithm','CI_sigma')) %>%
  full_join(., df.0fae.alerts.cal, by=c('Fox_ID','Measure','Time_period','Algorithm','CI_sigma')) %>%
  full_join(., df.0fae.alerts.tot, by=c('Fox_ID','Measure','Time_period','Algorithm','CI_sigma')) %>%
  select(Fox_ID, Measure, Time_period,Algorithm, CI_sigma,consec.alert.death,num.alarms.cal,
         n.alerts.group, n.single.alert, total.alarms) %>%
  mutate(num.alarms.cal = replace_na(num.alarms.cal, 0)) %>%
  arrange(num.alarms.cal,desc(n.alerts.group), n.single.alert)

####################################################################################################################
