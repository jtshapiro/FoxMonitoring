####################################################################################################################
# Analysis of implant data from foxes for:
# Shapiro et al.
# Potential for real-time health and welfare monitoring in experimental rabies infection in red fox (Vulpes vulpes) 
# using implants
# 
# Script 2: Recreates Figure 1, plots of temperature and activity data aggregated by 15 min
# 
# Uses the following data frames created in Script 01_Load_data.R :
#      df_0fae2, df_0fae_act2, df_0faf2, df_0faf_act2, df_0fb1.2, df_0fb1_act2, df_0fb0.2, df_0fb0_act2
# 
# Script tested for R version 4.1.2
####################################################################################################################


####################################################################################################################
# Load packages ####
####################################################################################################################
# Load packages (install if necessary)

library(tidyverse)
library(ggpubr)
####################################################################################################################

####################################################################################################################
# Missing dates ####
####################################################################################################################

# Create a sequence for the dates missing data with NA values for temperature and activity
# For temperature :
missingdates.temp <- seq(as.Date('2022-07-28'),as.Date('2022-08-08'),by = 'day') %>%
  as.data.frame() %>%
  rename(., timePeriod=.) %>%
  add_column(Temperature = NA)

# For activity
missingdates.act <- seq(as.Date('2022-07-28'),as.Date('2022-08-08'),by = 'day') %>%
  as.data.frame() %>%
  rename(., timePeriod=.) %>%
  add_column(Activity = NA)
####################################################################################################################


####################################################################################################################
# Create Line Plots ####
####################################################################################################################

####################################################################################################################
# Fox 0fae -- Temperature ####
####################################################################################################################

# Aggregate raw data into 15-min intervals 
df.0fae.temp.24h.lp <- df_0fae2 %>%  
  mutate(timePeriod = floor_date(date_time_min, "15minutes")) %>%
  group_by(timePeriod) %>%
  summarise(Temperature = mean(Temp)) %>%
  filter(timePeriod >= "2022-07-9") %>%
  # Note : probably due to timezone issue in R or tidyverse must specifiy 19:00 to keep data points up to 17h on 18-08
  filter(timePeriod <= "2022-08-18 19:00:00") %>%
  bind_rows(missingdates.temp)

# Create plot
raw.0fae.temp <- ggplot(data=df.0fae.temp.24h.lp, aes(x=timePeriod, y=Temperature))+
  geom_line() +
  geom_point() +
  geom_vline(xintercept = (as.Date('2022-08-18 00:00:00')),linetype='twodash',linewidth=1.5,
             color='red') +
  labs(
    x = "Date",
    y = 'Temperature (°C)') +
  ylim(36,40) +
  theme_classic() +
  scale_x_datetime(date_breaks = "2 days", date_labels = "%Y/%m/%d",expand = c(0,0)) +
  geom_line(data = dplyr::filter(df.0fae.temp.24h.lp, is.na(Temperature)==FALSE), linetype = "dashed",linewidth=0.7) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size=15),
        axis.title.x=element_text(size=18),
        axis.text.y=element_text(size=15),
        axis.title.y=element_text(size=18))
####################################################################################################################

  
####################################################################################################################
# Fox 0fae -- Activity ####
####################################################################################################################

# Aggregate raw data into 15-min intervals 
df.0fae.act.24h.lp <- df_0fae_act2 %>%  
  mutate(timePeriod = floor_date(date_time_min, "15minutes")) %>%
  group_by(timePeriod) %>%
  summarise(Activity = sum(Activity)) %>%
  filter(timePeriod >= "2022-07-9") %>%
  # Note : due to timezone issue must specifiy 19:00 to keep data points up to 17h on 18-08
  filter(timePeriod <= "2022-08-18 19:00:00") %>%
  bind_rows(missingdates.act)

# Create plot
raw.0fae.act <- ggplot(data=df.0fae.act.24h.lp, aes(x=timePeriod, y=Activity))+
  geom_line() +
  geom_point() +
  geom_vline(xintercept = (as.Date('2022-08-18 00:00:00')),linetype='twodash',linewidth=1.5,
             color='red') +
  labs(
    x = "Date",
    y = 'Activity (g)') +
  ylim(0,8) +
  theme_classic() +
  scale_x_datetime(date_breaks = "2 days", date_labels = "%Y/%m/%d",expand = c(0,0)) +
  geom_line(data = dplyr::filter(df.0fae.act.24h.lp, is.na(Activity)==FALSE), linetype = "dashed",linewidth=0.7) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size=15),
        axis.title.x=element_text(size=18),
        axis.text.y=element_text(size=15),
        axis.title.y=element_text(size=18))
####################################################################################################################


####################################################################################################################
# Fox 0fb1 -- Temperature ####
####################################################################################################################

# Aggregate raw data into 15-min intervals 
df.0fb1.temp.24h.lp <- df_0fb1.2 %>%  
  mutate(timePeriod = floor_date(date_time_min, "15minutes")) %>%
  group_by(timePeriod) %>%
  summarise(Temperature = mean(Temp)) %>%
  filter(timePeriod >= "2022-07-9") %>%
  bind_rows(missingdates.temp) %>%
  filter(timePeriod <= "2022-08-05") %>%
  mutate(Temperature = case_when(is.na(Temperature) & timePeriod==as.Date("2022-08-04 00:00:00") ~ 38.38842,
                                 TRUE ~ Temperature)) %>%
  mutate(fig.col = case_when(timePeriod==as.Date("2022-08-04 00:00:00") ~ "white",
                             TRUE ~ "black"))

# Create plot
raw.0fb1.temp <- ggplot(data=df.0fb1.temp.24h.lp, aes(x=timePeriod, y=Temperature))+
  geom_line() +
  geom_point(aes(col = fig.col, shape=fig.col), show.legend=FALSE) +
  scale_color_manual(values=c('black','white')) +
  scale_shape_manual(values=c(16, 7))+
  geom_vline(xintercept = (as.Date('2022-08-04 00:00:00')),linetype='twodash',linewidth=1,
             color='red') +
  labs(
    x = "Date",
    y = 'Temperature (°C)') +
  ylim(36,40) +
  theme_classic() +
  scale_x_datetime(date_breaks = "2 days", date_labels = "%Y/%m/%d") +
  geom_line(data = dplyr::filter(df.0fb1.temp.24h.lp, is.na(Temperature)==FALSE), linetype = "dashed",linewidth=0.7) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size=15),
        axis.title.x=element_text(size=18),
        axis.text.y=element_text(size=15),
        axis.title.y=element_text(size=18))
####################################################################################################################


####################################################################################################################
# Fox 0fb1 -- Activity ####
####################################################################################################################

# Aggregate raw data into 15-min intervals 
df.0fb1.act.24h.lp <- df_0fb1_act2 %>%  
  mutate(timePeriod = floor_date(date_time_min, "15minutes")) %>%
  group_by(timePeriod) %>%
  summarise(Activity = sum(Activity)) %>%
  filter(timePeriod >= "2022-07-9") %>%
  filter(timePeriod <= "2022-08-18") %>%
  bind_rows(missingdates.act) %>%
  filter(timePeriod <= "2022-08-05") %>%
  mutate(Activity = case_when(is.na(Activity) & timePeriod==as.Date("2022-08-04 00:00:00") ~ 1.1,
                                 TRUE ~ Activity)) %>%
  mutate(fig.col = case_when(timePeriod==as.Date("2022-08-04 00:00:00") ~ "white",
                             TRUE ~ "black"))
  
# Create plot
raw.0fb1.act <- ggplot(data=df.0fb1.act.24h.lp, aes(x=timePeriod, y=Activity))+
  geom_line() +
  geom_point(aes(col = fig.col, shape=fig.col), show.legend=FALSE) +
  scale_color_manual(values=c('black','white')) +
  scale_shape_manual(values=c(16, 7))+
  geom_vline(xintercept = (as.Date('2022-08-04 00:00:00')),linetype='twodash',linewidth=1,
             color='red') +
  labs(
    x = "Date",
    y = 'Activity (g)') +
  ylim(0,8) +
  theme_classic() +
  scale_x_datetime(date_breaks = "2 days", date_labels = "%Y/%m/%d") +
  geom_line(data = dplyr::filter(df.0fb1.act.24h.lp, is.na(Activity)==FALSE), 
            linetype = "dashed", linewidth=0.7) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size=15),
        axis.title.x=element_text(size=18),
        axis.text.y=element_text(size=15),
        axis.title.y=element_text(size=18))
####################################################################################################################


####################################################################################################################
# Fox 0faf -- Temperature ####
####################################################################################################################

# Aggregate raw data into 15-min intervals
df.0faf.temp.24h.lp <- df_0faf2 %>%  
  mutate(timePeriod = floor_date(date_time_min, "15minutes")) %>%
  group_by(timePeriod) %>%
  summarise(Temperature = mean(Temp)) %>%
  filter(timePeriod >= "2022-07-9") %>%
  bind_rows(missingdates.temp) %>%
  filter(timePeriod <= "2022-08-09") %>%
  mutate(Temperature = case_when(is.na(Temperature) & timePeriod==as.Date("2022-08-08 00:00:00") ~ 38.58632,
                                 TRUE ~ Temperature)) %>%
  mutate(fig.col = case_when(timePeriod==as.Date("2022-08-08 00:00:00") ~ "white",
                             TRUE ~ "black"))

# Create plot
raw.0faf.temp <- ggplot(data=df.0faf.temp.24h.lp, aes(x=timePeriod, y=Temperature))+
  geom_line() +
  geom_point(aes(col = fig.col, shape=fig.col), show.legend=FALSE) +
  scale_color_manual(values=c('black','white')) +
  scale_shape_manual(values=c(16, 7))+
  geom_vline(xintercept = (as.Date('2022-08-08 00:00:00')),linetype='twodash',linewidth=1,
             color='red') +
  labs(
    x = "Date",
    y = 'Temperature (°C)') +
  ylim(36,40) +
  theme_classic() +
  scale_x_datetime(date_breaks = "2 days", date_labels = "%Y/%m/%d") +
  geom_line(data = dplyr::filter(df.0faf.temp.24h.lp, is.na(Temperature)==FALSE), 
            linetype = "dashed",linewidth=0.7) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size=15),
        axis.title.x=element_text(size=18),
        axis.text.y=element_text(size=15),
        axis.title.y=element_text(size=18))
####################################################################################################################


####################################################################################################################
# Fox 0faf -- Activity ####
####################################################################################################################

# Aggregate raw data into 15-min intervals
df.0faf.act.24h.lp <- df_0faf_act2 %>%  
  mutate(timePeriod = floor_date(date_time_min, "15minutes")) %>%
  group_by(timePeriod) %>%
  summarise(Activity = sum(Activity)) %>%
  filter(timePeriod >= "2022-07-9") %>%
  bind_rows(missingdates.act) %>%
  filter(timePeriod <= "2022-08-09") %>%
  mutate(Activity = case_when(is.na(Activity) & timePeriod==as.Date("2022-08-08 00:00:00") ~ 0.69,
                                 TRUE ~ Activity)) %>%
  mutate(fig.col = case_when(timePeriod==as.Date("2022-08-08 00:00:00") ~ "white",
                             TRUE ~ "black"))

# Create plot
raw.0faf.act <- ggplot(data=df.0faf.act.24h.lp, aes(x=timePeriod, y=Activity))+
  geom_line() +
  geom_point(aes(col = fig.col, shape=fig.col), show.legend=FALSE) +
  scale_color_manual(values=c('black','white')) +
  scale_shape_manual(values=c(16, 7))+
  geom_vline(xintercept = (as.Date('2022-08-08 00:00:00')),linetype='twodash',linewidth=1,
             color='red') +
  labs(
    x = "Date",
    y = 'Activity (g)') +
  ylim(0,8) +
  theme_classic() +
  scale_x_datetime(date_breaks = "2 days", date_labels = "%Y/%m/%d") +
  geom_line(data = dplyr::filter(df.0faf.act.24h.lp, is.na(Activity)==FALSE), 
            linetype = "dashed",linewidth=0.7) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size=15),
        axis.title.x=element_text(size=18),
        axis.text.y=element_text(size=15),
        axis.title.y=element_text(size=18))
####################################################################################################################


####################################################################################################################
# Fox 0fb0 -- Temperature ####
####################################################################################################################

# Aggregate raw data into 15-min intervals
df.0fb0.temp.24h.lp <- df_0fb0.2 %>%  
  mutate(timePeriod = floor_date(date_time_min, "15minutes")) %>%
  group_by(timePeriod) %>%
  summarise(Temperature = mean(Temp)) %>%
  filter(timePeriod >= "2022-07-9") %>%
  bind_rows(missingdates.temp)

# Create plot
raw.0fb0.temp <- ggplot(data=df.0fb0.temp.24h.lp, aes(x=timePeriod, y=Temperature))+
  geom_line() +
  geom_point() +
  #geom_vline(xintercept = as.numeric(as.Date('2022-07-19 23:45:00')),linetype='dashed',linewidth=0.5) +
  labs(
    x = "Date",
    y = 'Temperature (°C)') +
  ylim(36,40) +
  theme_classic() +
  scale_x_datetime(date_breaks = "4 days", date_labels = "%Y/%m/%d") +
  geom_line(data = dplyr::filter(df.0fb0.temp.24h.lp, is.na(Temperature)==FALSE), linetype = "dashed",linewidth=0.7) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size=15),
        axis.title.x=element_text(size=18),
        axis.text.y=element_text(size=15),
        axis.title.y=element_text(size=18))
####################################################################################################################


####################################################################################################################
# Fox 0fb0 -- Activity ####
####################################################################################################################

# Aggregate raw data into 15-min intervals
df.0fb0.act.24h.lp <- df_0fb0_act2 %>%  
  mutate(timePeriod = floor_date(date_time_min, "15minutes")) %>%
  group_by(timePeriod) %>%
  summarise(Activity = sum(Activity)) %>%
  filter(timePeriod >= "2022-07-9") %>%
  bind_rows(missingdates.act)


raw.0fb0.act <- ggplot(data=df.0fb0.act.24h.lp, aes(x=timePeriod, y=Activity))+
  geom_line() +
  geom_point() +
  labs(
    x = "Date",
    y = 'Activity (g)') +
  ylim(0,8) +
  theme_classic() +
  scale_x_datetime(date_breaks = "4 days", date_labels = "%Y/%m/%d") +
  geom_line(data = dplyr::filter(df.0fb0.act.24h.lp, is.na(Activity)==FALSE), linetype = "dashed",linewidth=0.7) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size=15),
        axis.title.x=element_text(size=18),
        axis.text.y=element_text(size=15),
        axis.title.y=element_text(size=18))
####################################################################################################################


####################################################################################################################
# Combined figure ####
####################################################################################################################

# Combine all plots into a single figure
rawpanel <- ggarrange(raw.0fae.temp,raw.0fae.act,
                      raw.0faf.temp,raw.0faf.act,
                      raw.0fb1.temp,raw.0fb1.act,
                      raw.0fb0.temp,raw.0fb0.act,
                       labels = c("A.", "B.", "C.",'D.','E.','F.','G.','H.'),
                      hjust = 0.01,
                       ncol = 2, nrow = 4,
                      font.label=list(color="black",size=24))

ggsave(rawpanel, filename='rawpanels.png',units='cm',width = 68, height=52)
####################################################################################################################

