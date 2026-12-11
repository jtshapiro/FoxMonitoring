####################################################################################################
# Analysis video data from foxes for:
# Shapiro et al.
# The potential of video recordings and artificial intelligence for real-time monitoring of the 
# health and welfare of captive foxes (Vulpes vulpes)
# 
# 
# Full analyses for data from videos and anomaly detection for fox B 
#
#
# Authors : Mathilda ALHAMADAH, Julie Teresa SHAPIRO
#
# 
# Script tested for R version 4.1.2
####################################################################################################


####################################################################################################
####################################################################################################
#### Set-up ####
####################################################################################################
####################################################################################################
# Starting data set : 
dat.foxB

# Load necessary packages
# Install first if necessary

library(tidyverse)
library(qcc)

####################################################################################################


####################################################################################################
####################################################################################################
#### Data aggregation and creation of indicators ####
####################################################################################################
####################################################################################################


####################################################################################################
#### Indicators 1-4 : Time spent in each posture or not visible ####
####################################################################################################

# First aggregation : 1h, except for changes in position, 2h

# Calculate the frequency of postures lying/ sitting/ standing / not visible
# by timestep (chosen) (Indicators 1-4)

# Using the following function 'frequency_position'

frequency_position <- function(data,
                               interval_seconds,
                               existing_data_percent) {
  data <- data %>% arrange(Date_Time) #sort by date
  
  start_time <- min(data$Date_Time)   #oldest frame
  end_time <- max(data$Date_Time)     #newest frame
  
  #Cut between these 2 frames depending on the time interval
  intervals <- seq(from = start_time, to = end_time, by = interval_seconds)
  
  
  df_counts <- data.frame(                       #create the new df
    start_time = intervals[-length(intervals)],  #drop the last time
    end_time = intervals[-1]                     #drop the first time
  )
  
  #Create the 4 posture variables
  df_counts <- df_counts %>%
    rowwise() %>%               #for each line
    mutate(
      lying = sum(data$Date_Time >= start_time & data$Date_Time < end_time & data$class_id == 0, na.rm = TRUE),       #count lying
      standing = sum(data$Date_Time >= start_time & data$Date_Time < end_time & data$class_id == 1, na.rm = TRUE),       #count standing
      sitting = sum(data$Date_Time >= start_time & data$Date_Time < end_time & data$class_id == 2, na.rm = TRUE),       #count sitting
      not_visible = sum(data$Date_Time >= start_time & data$Date_Time < end_time & data$class_id == 3, na.rm = TRUE)      #count not visible
    )
  
  #But keep it as numbers only if at least x% of data are not NA
  df_counts <- df_counts %>%
    #for those 4 columns
    mutate(across(c(sitting, standing, lying, not_visible),
                  #if less than x% of existing data
                  ~ if_else(sum(sitting, lying, standing, not_visible, na.rm = TRUE)/interval_seconds < (existing_data_percent / 100),
                            #then assign NA to each variable
                            NA,
                            #else : do nothing
                            .)))
  
  return(df_counts)
}


# Apply the function to the data for the desired time interval in seconds
# interval_seconds = the timestep you want in seconds. Example : 60min*60 = 3600 seconds.
frequency_position_1h_05_07_to_08_08_2022 <-
  frequency_position(data = dat.foxB,
                     interval_seconds = 3600,
                     existing_data_percent = 50)

# NOTE : This made us have lines outside the 8h-21h gap again. We want to remove them :
  
# Function to remove them : 
filter_8h_21h <- function(data, time_column){
  data <- data %>%
    filter(hour({{time_column}}) >= 8 & hour({{time_column}}) < 21)
  return(data)
}

# Apply the above function 'filter_8h_21h' to the data
frequency_position_1h_8h_21h_05_07_to_08_08_2022 <-
  filter_8h_21h(data = frequency_position_1h_05_07_to_08_08_2022,
                time_column = start_time)


# Remove useless data
rm(frequency_position_1h_05_07_to_08_08_2022)

# Remove again data of day 08/07 between 9h6m57 and 10h14m09s. 
# Since they have already been removed in the original dat.foxB, their value is 0 for each variable. But we don't want to have #zeros if we removed the data, we want to have NAs. So we are just going to assign "NA" to these data
  
# Function to do this
remove_anesthesia <- function(data){
  
  data <- data %>%
    mutate(
      #Define what's in the time we want to drop
      in_interval = end_time >= as.POSIXct("2022-07-08 09:06:57") & start_time <= as.POSIXct("2022-07-08 10:14:09"),
      #If in the time : NA, else : normal value
      sitting = if_else(in_interval, NA, sitting),
      standing = if_else(in_interval, NA, standing),
      lying = if_else(in_interval, NA, lying),
      not_visible = if_else(in_interval, NA, not_visible)
    ) %>%
    select(-in_interval)  #Remove temporary variable
  
  return(data)
}

# Apply the above function 'remove_anesthesia' to the data
frequency_position_1h_8h_21h_05_07_to_08_08_2022 <- remove_anesthesia(frequency_position_1h_8h_21h_05_07_to_08_08_2022)

# Daily aggregation
# Create a day variable and add it to the data 
frequency_position_1h_8h_21h_05_07_to_08_08_2022 <- 
  frequency_position_1h_8h_21h_05_07_to_08_08_2022 %>% 
  mutate(day = as.Date(start_time))

#Aggregate by day with QCC function
# Function for aggregation :
aggregate_by_day_1.1 <- function(frequency_position_data, time) {
  
  variable_name <- paste("lying_byday", time, sep = "_")
  assign(variable_name, qcc.groups(data = frequency_position_data$lying, #lying counts only
                                   sample = frequency_position_data$day), 
         envir = .GlobalEnv)
  
  variable_name <- paste("sitting_byday", time, sep = "_")
  assign(variable_name, qcc.groups(data = frequency_position_data$sitting, #sitting counts only
                                   sample = frequency_position_data$day), 
         envir = .GlobalEnv)
  
  variable_name <- paste("standing_byday", time, sep = "_")
  assign(variable_name, qcc.groups(data = frequency_position_data$standing, #standing counts only
                                   sample = frequency_position_data$day), 
         envir = .GlobalEnv)
  
  variable_name <- paste("not_visible_byday", time, sep = "_")
  assign(variable_name, qcc.groups(data = frequency_position_data$not_visible, #not_visible counts only
                                   sample = frequency_position_data$day), 
         envir = .GlobalEnv)
}

# Apply the above function 'aggregate_by_day_1.1' to the data :
aggregate_by_day_1.1(frequency_position_1h_8h_21h_05_07_to_08_08_2022, time = "1h")

# Applying the function creates following dataframes :
sitting_byday_1h
standing_byday_1h
lying_byday_1h
not_visible_byday_1h

# These dataframes will be used further down for both anomaly detection and summary statistics

####################################################################################################


####################################################################################################
#### Indicator 5 : Activity score
####################################################################################################

# First recode the postures
# Change posture code to lying < sitting < standing (instead of lying < standing < sitting)
posture_123 <- function(data){
  data <- data %>% 
    mutate(increasing_code = case_when(name=="lying" ~ 0,
                                       name=="sitting" ~ 1,
                                       name=="standing" ~ 2,
                                       name=="not visible" ~ NA, #to avoid having it in the sum
                                       TRUE ~ NA)) #if none of the 4 above (normally doesn't happen), then NA
}

# Apply the above function 'posture_123' to the data set
reliable_data_8h_21h_05_07_to_08_08_2022_posture_code <- posture_123(dat.foxB)

# Create the activity score :
# Function to calculate the activity score per time interval
amount_activity <- function(data, interval_seconds) {
  data <- data %>% arrange(Date_Time)
  
  start_time <- min(data$Date_Time)
  end_time <- max(data$Date_Time)
  
  intervals <- seq(from = start_time, to = end_time, by = interval_seconds)
  
  df_counts <- data.frame(
    interval_start = intervals[-length(intervals)],
    interval_end = intervals[-1]
  )
  
  df_counts <- df_counts %>%
    rowwise() %>%
    mutate(
      # Filter without NA values to compute the total_activity score
      valid_values = list(data$increasing_code[data$Date_Time >= interval_start & data$Date_Time < interval_end & !is.na(data$increasing_code)]),
      total_activity = sum(valid_values,
                           na.rm = FALSE) / 2, # Divide by 2 to get a max of 1. There should not be any NA remaining.
      # Compute the number of not NA values
      no_na_count = length(valid_values),
      # Compute the activity_proportion score depending on not NA values
      # To do later : add a filter so that if too many NAs the proportion is not computed ? 
      activity_proportion = ifelse(no_na_count > 0, total_activity / no_na_count, NA)
    ) %>%
    select(-valid_values, -no_na_count) # Remove temporary columns
  
  return(df_counts)
}

# Apply above function 'amount_acitivity' to the data set
#1h
activity_score_1h_05_07_to_08_08_2022 <- amount_activity(data = reliable_data_8h_21h_05_07_to_08_08_2022_posture_code,
                                                         interval_seconds = 3600)

# Remove useless data
rm(reliable_data_8h_21h_05_07_to_08_08_2022_posture_code)

# Remove again the 21h-8h gap :
# Function to remove the 21h-8h gap that has been re-created by the amount_activity function
filter_8h_21h <- function(data, time_column){
  data <- data %>% 
    filter(hour({{time_column}}) >= 8 & hour({{time_column}}) < 21)
  return(data)
}

# Apply function
activity_score_1h_8h_21h_05_07_to_08_08_2022 <- filter_8h_21h(data = activity_score_1h_05_07_to_08_08_2022,
                                                              time_column = interval_start)

# Remove useless data :
rm(activity_score_1h_05_07_to_08_08_2022)

# Create a variable to replace time & skip gaps :

# Useful to skip the 21h-8h gap when plotting/ analyzing
add_compressed_time_variable <- function(data) {
  data$compressed_time <- seq_len(nrow(data))-1 #-1 to make it start with 0
  return(data)
}

# Apply function
activity_score_1h_8h_21h_05_07_to_08_08_2022_compressed_time <- add_compressed_time_variable(activity_score_1h_8h_21h_05_07_to_08_08_2022)


rm(activity_score_1h_8h_21h_05_07_to_08_08_2022)

# Add a day variable to aggregate :
activity_score_1h_8h_21h_05_07_to_08_08_2022_compressed_time <- activity_score_1h_8h_21h_05_07_to_08_08_2022_compressed_time %>%
  mutate(day = as.Date(interval_start))

# Aggregate by day with this function : 
aggregate_by_day_2 <- function(activity_score, time) {
    variable_name <- paste("activity_score_byday", time, sep = "_") #create variable name : activity_score_byday_time
    assign(variable_name, qcc.groups(data = activity_score_1h_8h_21h_05_07_to_08_08_2022_compressed_time$activity_proportion,
                                     sample = activity_score_1h_8h_21h_05_07_to_08_08_2022_compressed_time$day),                
           envir = .GlobalEnv)    #put it in global environment directly
    
}

# Apply the function
aggregate_by_day_2(activity_score_1h_8h_21h_05_07_to_08_08_2022_compressed_time, time='1h')

# This creates the dataframe : 
activity_score_byday_1h

# This dataframe will be used further down for both anomaly detection and summary statistics
####################################################################################################


####################################################################################################
#### Indicator 6 : Changes in posture
####################################################################################################

# Function 1 : Detect time changes
amount_posture_changes <- function(
  data,
  time_seconds){ 
  
  # Temporary variable : not_visible & NAs replaced by NAs
  data <- data %>% 
    mutate(posture_no_NA = case_when(
      name == "not visible" ~ NA,  #NA if not visible
      is.na(name) ~ NA,            #NA if NA
      TRUE ~ name)                 #else : posture name
    )  
  
  # Refill NAs (= real NAs + not_visible) with latest posture seen
  data <- data %>%
    fill(posture_no_NA)           
  
  
  # Detect position changes
  data_valid <- data %>%
    arrange(Date_Time) %>%  #Sort by date
    # Movement : if posture != posture at previous time (skip NAs & not_visible)
    mutate(Position_change = posture_no_NA != lag(posture_no_NA, default = first(posture_no_NA)))
  
  # Final dataset
  result <- changes_by_group_time(data_valid, time_gap = time_seconds)
  
  # Remove data if too many NAs
  
  
  # Set the allowed % of NAs depending on time intervals
  if(time_seconds < 3600){      #if groups < 1h
    proportion_NA <- 0.05               #max 5% of NA
  }else{
    proportion_NA <- 0.5                #else : max 50% of NA
  }
  
  # Maximum amount of NAs by interval, depending on interval length
  max_na <- floor(time_seconds*proportion_NA) #round if not integer
  
  # If too much NAs in interval : interval is NA
  result <- result %>% 
    mutate(Nb_changes = ifelse(Nb_NA > max_na, NA, Nb_changes)) 
  
  # If the time_group starts at 21h, set value to NA because there is only 1 data (maximum)
  # Other way to do : provide creating a time group starting at 21h because maximum 1 data
  result[hour(result$Time_group)==21,]$Nb_changes <- NA
  
  # Return result
  return(result)
  
}


# Function 2 : Calculate sum of posture changes by chosen time unit (2h)
changes_by_group_time <- function(data, time_gap) {
  data %>%
    arrange(Date_Time) %>% #order by date & time
    
    #make time groups
    mutate(Time_group =
             as.POSIXct(floor                   # floor = to give the same value to all the dates that should be in the same time group
                        (as.numeric(Date_Time)  #convert every date into a number
                          / time_gap)           #so that doing +1 = changing of interval
                        * time_gap,  #group dates by time_gap intervals
                        origin = "1970-01-01")) %>% #convert numbers back to dates (origin = the reference date used by POSIXct. It was also used as a reference when we did as.numeric(Date_Time), but it was implicit)
    
    group_by(Time_group) %>%      #create groups
    summarise(                    #to make only 1 line per group & sum up the informations of all the lines
      Nb_changes = sum(Position_change, na.rm = TRUE), #number of changes = sum of changes
      Nb_NA = sum(is.na(name))                         #sum NAs
    ) %>%
    ungroup()               #always ungroup after group_by
}


# Number of changes per 2h :
amount_changes_2h_data_8h_21h_05_07_to_08_08_2022 <- amount_posture_changes(reliable_data_8h_21h_05_07_to_08_08_2022, 7200)

# Create a day variable to aggregate by day per 2h
amount_changes_2h_data_8h_21h_05_07_to_08_08_2022 <- amount_changes_2h_data_8h_21h_05_07_to_08_08_2022 %>%
  mutate(day = as.Date(Time_group))

# Aggregate by day :
posture_changes_byday_2h <- qcc.groups(
  data = amount_changes_2h_data_8h_21h_05_07_to_08_08_2022$Nb_changes,
  sample = amount_changes_2h_data_8h_21h_05_07_to_08_08_2022$day)

# Creates dataframe : 
posture_changes_byday_2h

# This dataframe will be used further down for both anomaly detection and summary statistics

####################################################################################################


####################################################################################################
#### Summary statistics for each indicator ####
####################################################################################################
# Create a dataframe for each indicator
# Use the summary() function to get summary statistics for each

####################################################################################################
#### Indicators 1-4 : Time spent in each posture or not visible ####
####################################################################################################

# Lying
summ.lying <- lying_byday_1h %>%
  as.data.frame(.) %>%
  rownames_to_column(., var='date') %>%
  pivot_longer(!date, names_to = "interval", values_to = "seconds") %>%
  drop_na(.) %>%
  group_by(date) %>%
  mutate(daily.avg.sec = mean(seconds)) %>%
  mutate(daily.avg.min = daily.avg.sec/60)

# Not visible
summ.not.vis <- not_visible_byday_1h %>%
  as.data.frame(.) %>%
  rownames_to_column(., var='date') %>%
  pivot_longer(!date, names_to = "interval", values_to = "seconds") %>%
  drop_na(.) %>%
  group_by(date) %>%
  mutate(daily.avg.sec = mean(seconds)) %>%
  mutate(daily.avg.min = daily.avg.sec/60)

# Standing
summ.standing <- standing_byday_1h %>%
  as.data.frame(.) %>%
  rownames_to_column(., var='date') %>%
  pivot_longer(!date, names_to = "interval", values_to = "seconds") %>%
  drop_na(.) %>%
  group_by(date) %>%
  mutate(daily.avg.sec = mean(seconds)) %>%
  mutate(daily.avg.min = daily.avg.sec/60)

# Sitting
summ.sitting <- sitting_byday_1h %>%
  as.data.frame(.) %>%
  rownames_to_column(., var='date') %>%
  pivot_longer(!date, names_to = "interval", values_to = "seconds") %>%
  drop_na(.) %>%
  group_by(date) %>%
  mutate(daily.avg.sec = mean(seconds)) %>%
  mutate(daily.avg.min = daily.avg.sec/60)
####################################################################################################

####################################################################################################
#### Indicator 5 : Activity score ####
####################################################################################################

# Activity score
summ.act.score <- activity_score_byday_1h %>%
  as.data.frame(.) %>%
  rownames_to_column(., var='date') %>%
  pivot_longer(!date, names_to = "interval", values_to = "score") %>%
  drop_na(.) %>%
  group_by(date) %>%
  mutate(daily.avg.score = mean(score))
####################################################################################################

####################################################################################################
#### Indicator 6 : Changes in posture ####
####################################################################################################
# Posture changes
summ.post.change <- posture_changes_byday_2h %>%
  as.data.frame(.) %>%
  rownames_to_column(., var='date') %>%
  pivot_longer(!date, names_to = "interval", values_to = "changes") %>%
  drop_na(.) %>%
  group_by(date) %>%
  mutate(daily.avg.changes = mean(changes))
####################################################################################################


####################################################################################################
####################################################################################################
#### Anomaly detection with Shewhart algorithm ####
####################################################################################################
####################################################################################################
# Data preparation for ggplot2

# The following two functions integrate functions from qcc package integrated into function 
# with ggplot plotting to apply Shewhart algorithm and plot in a single function

data_prep_xbarchart_ggplot <- function(data_calibration,
                                       data_test){
  
  # Create variables
  n_calib <- nrow(data_calibration)
  n_total <- nrow(data_calibration) + nrow(data_test)
  
  # Create QCC object
  q <- qcc(data = data_calibration,     
           type = "xbar",                                
           newdata = data_test, plot = FALSE)
  
  # Dataframe with needed information
  qcc_data <- data.frame(
    Date = seq(1,(length(q$statistics) + length(q$newstats)), 1),
    Value = rep(NA, n_total), #vector of NA, same length as total observations
    UCL = q$limits[, 2],      #get UCL from QCC
    LCL = q$limits[, 1],      #get LCL from QCC
    Nb_values = rep(NA, n_total))  #vector of NA, same length as total observations
  
  # Adapt dataframe
  qcc_data$Value[1:n_calib] <- q$statistics     #fill Value variable
  qcc_data$Value[(n_calib+1):n_total] = q$newstats
  qcc_data$Date[1:n_calib] <- rownames(q$data)  #fill Date variable
  qcc_data$Date[(n_calib+1):n_total] <- rownames(q$newdata)
  
  qcc_data$Date <- factor(qcc_data$Date, levels = qcc_data$Date) #Date as factor
  
  qcc_data$Nb_values[1:n_calib] <- q$sizes      #fill Nb_values variable
  qcc_data$Nb_values[(n_calib+1):n_total] <- q$newsizes
  
  # Add variable of 1 SD (the value depends on the amount of NA during this day)
  qcc_data$SD <- q$std.dev/sqrt(qcc_data$Nb_values) #get 2sd & 3sd by multiplying
  
  # Make a TRUE/FALSE variable if OOC or not
  qcc_data$Out_3sd <- with(qcc_data, Value > UCL | Value < LCL)
  qcc_data$Out_2sd <- with(qcc_data, Value > q$center+2*SD | Value < q$center-2*SD)
  
  
  # Add conditions for rule2 (2/3 following points > 2sigma from the center)
  
  # Check if each point is at <1sd distance from mean + check if up/down
  qcc_data <- qcc_data %>%
    mutate(more_2sd_distance = case_when(
      Value > q$center + 2*SD ~ 1,  #more than 2sd distance from mean, positive side
      Value < q$center - 2*SD ~ -1, #more than 2sd distance from mean, negative side
      TRUE ~ 0                  #within [mean +/- 2sd]
    )) %>%
  
  
  
  qcc_data <- qcc_data %>% 
    mutate(OutOfControl = case_when(
      
      # The 2 rules I want on my chart
      Out_3sd == TRUE ~ "Rule 1",
      Rule2 > 0 ~ "Rule 2",
      TRUE ~ "In control"))
  
  output <- list(qcc_data, q$center)
  
  # Return data
  return(output)
  
}

# Function to plot the prepped data 
plot_xbarchart_ggplot <- function(data_calibration,
                                  data_test,
                                  title,
                                  subtitle,
                                  indicator_name
){
  
  # Get the data & the center
  data_and_center <- data_prep_xbarchart_ggplot(data_calibration = data_calibration,
                                                data_test = data_test) #prepare data
  qcc_data <- data_and_center[[1]] #get the data
  center <- data_and_center[[2]]   #get the mean value for calibration period
  
  # Plot the graph
  
  ggplot(qcc_data, aes(x = Date)) +
    # Lines
    geom_vline(xintercept=10.5, linetype='dashed', color='darkgrey', size=0.8) +  #missing data
    geom_vline(xintercept=11.5, linetype='dashed', color='darkgrey', size=0.8) +  #missing data
    geom_hline(aes(yintercept = center), color = "red", linetype = "solid") + #Mean
    geom_line(aes(y = Value, group = 1), color = "black") +
    geom_line(aes(y = UCL, group = 1), color = "blue", linetype = "solid") + #UCL
    geom_line(aes(y = LCL, group = 1), color = "blue", linetype = "solid") + #LCL
    #2SD
    geom_line(aes(y = center + 2*SD,
                  group = 1), color = "blue", linetype = "dashed" ) +  #+2 sd
    geom_line(aes(y = center - 2*SD,
                  group = 1), color = "blue", linetype = "dashed" ) +  #-2 sd
    # Dots
    geom_point(aes(y = Value, color = OutOfControl), size = 2) +
    # Legend
    scale_color_manual(values = c(
      "Rule 1" = "#D23428",
      "Rule 2" = "yellow2",
      "In control" = "black"
    )) +
    # Labels
    labs(x = "Date",
      y = indicator_name,
      color = "Out of control data"
    ) +
    theme_minimal() +
    # Rotate axis labels (dates)
    theme(axis.text.x = element_text(angle = 45, hjust = 1)) 
  
}
####################################################################################################

####################################################################################################
#### Plot the graphs ! ####
####################################################################################################
# Apply the above functions to apply the Shewhart algorithm to each indicator and plot


####################################################################################################
#### Indicators 1-4 : time per posture or not visible ####
####################################################################################################

    # Lying
plot_xbarchart_ggplot(data_calibration = lying_byday_1h[1:10,],
                      data_test = lying_byday_1h[c(30, 32:35),])

    # Sitting 
plot_xbarchart_ggplot(data_calibration = sitting_byday_1h[1:10,],
                      data_test = sitting_byday_1h[c(30, 32:35),])

    # Sitting 
plot_xbarchart_ggplot(data_calibration = sitting_byday_1h[1:10,],
                      data_test = sitting_byday_30min[c(30, 32:35),])

    # Standing
plot_xbarchart_ggplot(data_calibration = standing_byday_1h[1:10,],
                      data_test = standing_byday_1h[c(30, 32:35),])

    # Not_visible
plot_xbarchart_ggplot(data_calibration = not_visible_byday_1h[1:10,],
                      data_test = not_visible_byday_1h[c(30, 32:35),],
                      title = "Xbar chart for indicator 1.1 : Not visible",
                      subtitle = "Every hour, for fox 4313",
                      indicator_name = "Amount of moments with not visible fox")
####################################################################################################

####################################################################################################
#### Indicator 5 : Activity score ####
####################################################################################################
plot_xbarchart_ggplot(data_calibration = activity_score_byday_1h[1:10,],
                      data_test = activity_score_byday_1h[c(30, 32:35),])

####################################################################################################

####################################################################################################
#### Indicator 6 : Posture changes ####
####################################################################################################
plot_xbarchart_ggplot(data_calibration = posture_changes_byday_2h[1:10,],
                      data_test = posture_changes_byday_2h[11:15,])
####################################################################################################

####################################################################################################
#### FIN ####
####################################################################################################