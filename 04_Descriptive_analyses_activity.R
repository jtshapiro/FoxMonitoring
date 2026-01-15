####################################################################################################################
# Analysis of implant data from foxes for:
# Shapiro et al.
# Potential for real-time health and welfare monitoring in experimental rabies infection in red fox (Vulpes vulpes) 
# using implants
# 
# Script 4: For each fox, calculates summary statistics for activity and performs t-tests to compare  
#           calibration and  monitoring periods
#          
#
# Uses the following data frames created in Script 01_Load_data.R :
#      df_0fae_act2, df_0faf_act2, df_0fb1_act2, df_0fb0_act2 
# 
# Script tested for R version 4.1.2
####################################################################################################################


####################################################################################################################
# Load packages ####
####################################################################################################################
# Load packages (install if necessary)

library(tidyverse)
####################################################################################################################


####################################################################################################################
# Fox 0fae ####
####################################################################################################################

#  Daily (24h) ####
df.0fae.act.descr <- df_0fae_act2 %>%  
  mutate(timePeriod = floor_date(date_time_min, "15minutes")) %>%
  group_by(timePeriod) %>%
  # Note : data collected by implant for some days after death, need to filter out
  # Note : probably due to timezone issue in R or tidyverse must specifiy 19:00 to keep data points up to 17h on 18-08
  filter(timePeriod <= "2022-08-18 19:00:00") %>%
  summarise(Activity = sum(Activity)) %>%
  mutate(timePeriod = floor_date(timePeriod, "24hours")) %>%
  group_by(timePeriod) %>%
  summarise(Activity = mean(Activity))

# Summary overall : 
summary(df.0fae.act.descr)

# Split data into calibration and monitoring periods :
avant_0fae.act.descr <- df.0fae.act.descr %>%
  filter(timePeriod >= "2022-07-9") %>%
  filter(timePeriod <= "2022-07-19")

apres_0fae.act.descr <- df.0fae.act.descr %>%
  filter(timePeriod > "2022-07-19") 

# Summaries for each
summary(avant_0fae.act.descr)

summary(apres_0fae.act.descr)

# t-test
t.test(avant_0fae.act.descr$Activity, apres_0fae.act.descr$Activity)
####################################################################################################################


####################################################################################################################
# Fox 0fae ####
####################################################################################################################

#  Daily (24h) ####
df.0fb0.act.descr <- df_0fb0_act2 %>%  
  mutate(timePeriod = floor_date(date_time_min, "15minutes")) %>%
  group_by(timePeriod) %>%
  summarise(Activity = sum(Activity)) %>%
  mutate(timePeriod = floor_date(timePeriod, "24hours")) %>%
  group_by(timePeriod) %>%
  summarise(Activity = mean(Activity))

# Summary overall
summary(df.0fb0.act.descr)

# Split data into calibration and monitoring periods :
avant_0fb0.act.descr <- df.0fb0.act.descr %>%
  filter(timePeriod >= "2022-07-9") %>%
  filter(timePeriod <= "2022-07-19")

apres_0fb0.act.descr <- df.0fb0.act.descr %>%
  filter(timePeriod > "2022-07-19") 

# Summaries for each :
summary(avant_0fb0.act.descr)

summary(apres_0fb0.act.descr)

# t-test
t.test(avant_0fb0.act.descr$Activity, apres_0fb0.act.descr$Activity)
####################################################################################################################


####################################################################################################################
# Fox 0faf ####
####################################################################################################################

#  Daily (24h) ####
df.0faf.act.descr <- df_0faf_act2 %>%  
  mutate(timePeriod = floor_date(date_time_min, "15minutes")) %>%
  group_by(timePeriod) %>%
  summarise(Activity = sum(Activity)) %>%
  mutate(timePeriod = floor_date(timePeriod, "24hours")) %>%
  group_by(timePeriod) %>%
  summarise(Activity = mean(Activity))

# Summary overall
summary(df.0faf.act.descr)

# Split data into calibration and monitoring periods :
avant_0faf.act.descr <- df.0faf.act.descr %>%
  filter(timePeriod >= "2022-07-9") %>%
  filter(timePeriod <= "2022-07-19")

apres_0faf.act.descr <- df.0faf.act.descr %>%
  filter(timePeriod > "2022-07-19") 

# Summaries of each :
summary(avant_0faf.act.descr)

summary(apres_0faf.act.descr)

# t-test
t.test(avant_0faf.act.descr$Activity, apres_0faf.act.descr$Activity)
####################################################################################################################


####################################################################################################################
# Fox 0fb1 ####
####################################################################################################################

#  Daily (24h) ####
df.0fb1.act.descr <- df_0fb1_act2 %>%  
  mutate(timePeriod = floor_date(date_time_min, "15minutes")) %>%
  group_by(timePeriod) %>%
  summarise(Activity = sum(Activity)) %>%
  mutate(timePeriod = floor_date(timePeriod, "24hours")) %>%
  group_by(timePeriod) %>%
  summarise(Activity = mean(Activity))

# Summary overall
summary(df.0fb1.act.descr)

# Split data into calibration and monitoring periods :
avant_0fb1.act.descr <- df.0fb1.act.descr %>%
  filter(timePeriod >= "2022-07-9") %>%
  filter(timePeriod <= "2022-07-19")

apres_0fb1.act.descr <- df.0fb1.act.descr %>%
  filter(timePeriod > "2022-07-19") 

# Summaries for each :
summary(avant_0fb1.act.descr)

summary(apres_0fb1.act.descr)


# t-test
t.test(avant_0fb1.act.descr$Activity, apres_0fb1.act.descr$Activity)
####################################################################################################################

