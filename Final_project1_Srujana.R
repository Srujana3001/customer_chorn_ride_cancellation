#installing and loading the packages
install.packages("mice")
install.packages("VIM")
install.packages("dplyr")
install.packages("missForest")
install.packages("ggplot2")
install.packages("lubridate")
install.packages("hms")
install.packages("writexl")
install.packages("fastDummies")
install.packages("class")
install.packages("ROSE")
install.packages("e1071")
#set of packages  required for miss forest to work
install.packages(c("randomForest", "foreach", "itertools", "iterators", "doRNG"))
install.packages("rpart")
install.packages("geosphere")
install.packages("caret")
install.packages("rpart.plot")
install.packages("pROC")

library(mice)
library(VIM)
library(dplyr)
library(missForest)
library(ggplot2)
library(lubridate)
library(hms)
library(writexl)
library(fastDummies)
library(class)
library(ROSE)
library(e1071)
library(randomForest)
library(rpart)
library(geosphere)
library(caret)
library(rpart.plot)
library(pROC)


################################################
############data exploration and understanding

#loading  datasets
sar <- read.csv("C:/Users/sruja/Downloads/SAR Rental (1).csv")

#Exploring the  dataset
head(sar)
str(sar)

##########################################################

#correction of datatypes
sar$package_id <- as.factor(sar$package_id)
sar$travel_type_id <- as.factor(sar$travel_type_id)
sar$online_booking <- as.factor(sar$online_booking)
sar$mobile_site_booking <- as.factor(sar$mobile_site_booking)
sar$Car_Cancellation <- as.factor(sar$Car_Cancellation)
sar$from_date <- as.POSIXct(sar$from_date, format = "%m/%d/%Y %H:%M")
sar$to_date <- as.POSIXct(sar$to_date, format = "%m/%d/%Y %H:%M", tz = "UTC")
sar$booking_created <- as.POSIXct(sar$booking_created, format = "%m/%d/%Y %H:%M")

sar$user_id <- as.factor(sar$user_id)
sar$vehicle_model_id <- as.factor(sar$vehicle_model_id)
sar$from_area_id <- as.factor(sar$from_area_id)
sar$to_area_id <- as.factor(sar$to_area_id)
sar$from_city_id <- as.factor(sar$from_city_id)
sar$to_city_id <- as.factor(sar$to_city_id)


# convert time to and date to date and time
sar$from_time <- format(sar$from_date, format = "%H:%M:%S")
sar$from_date <- as.Date(sar$from_date)  


sar$to_time <- format(sar$to_date, format = "%H:%M:%S")
sar$to_date <- as.Date(sar$to_date)

sar$booking_created_time <- format(as.POSIXct(sar$booking_created), format = "%H:%M:%S")
sar$booking_created_date <- as.Date(sar$booking_created)



sar$from_time <- hms::as_hms(sar$from_time)
sar$to_time <- hms::as_hms(sar$to_time)
sar$booking_created_time <- hms::as_hms(sar$booking_created_time)
########################################################

###removed booking created as its information is
#present as date and row is not needed
# Drop original booking_created column
sar <- sar %>% select(-booking_created,-row.)

# Check the structure
str(sar)

######################################

#summarization of rawdata
summary(sar)

##################################################
#Distribution of data in raw dataset

num_cols <- c("from_lat", "from_long", "to_lat", "to_long")

# getting distribution for numerical by density and histogram
for (col in num_cols) {
  print(
    ggplot(sar, aes_string(x = col)) +
      geom_histogram(aes(y = ..density..), bins = 30, fill = "lightgreen", alpha = 0.5) +
      geom_density(color = "maroon", size = 1) +
      ggtitle(paste("Distribution of", col)) +
      theme_minimal()
  )
}


# cat columns
categorical_cols <- sar[, sapply(sar, is.factor), drop = FALSE]

# counting levels
unique_counts <- sapply(categorical_cols, function(x) length(unique(na.omit(x))))

unique_counts

#date and time distribution
date_time_df <- sar[, c("from_date", "to_date", "booking_created_date", 
                        "from_time", "to_time", "booking_created_time")]

# getting time by extracting hours by secounds
time_columns <- c("from_time", "to_time", "booking_created_time")
date_time_df[time_columns] <- lapply(date_time_df[time_columns], function(x) x / 3600)

# looping for every time variable
for (col in names(date_time_df)) {
  
  binwidth <- ifelse(col %in% time_columns, 1, 1) 
  #trying to create bandwidth by 1hour 
  
  p <- ggplot(date_time_df, aes_string(x = col)) +
    geom_histogram(binwidth = binwidth, fill = "pink", color = "black") +
    labs(title = paste("Distribution of", col), y = "Frequency") +
    theme_minimal()
  
  print(p)
}

#deleting rows with 1970 as they are error because all other dates are in 2013
deleted_rows <- sar %>% filter(to_date == "1970-01-01")
print(deleted_rows)

#data after remocing 1970 rows
sar <- sar %>% filter(to_date != "1970-01-01" | is.na(to_date))

#no of rows after deleting 1970 dates
nrow(sar)

#########################################
## CHECKING FOR ZERO VALUES

# Check for zero values in raw data
zero_counts <- sapply(sar, function(x) sum(x == 0, na.rm = TRUE))
zero_counts


##############################################
##CHECKING FOR MISSING VALUES IN RAW DATA


# missing values in the dataset
missing_summary <- colSums(is.na(sar))
print(missing_summary)

###################################################

###FILLING MISSING VALUES ACCORDING TO BUSINESS REQUIREMENTS
##AND INFORMATION GIVEN BY SAR COMPANY

# need package_id to character
sar$package_id <- as.character(sar$package_id)

# packageid is only availabe for type 3
sar$package_id[sar$travel_type_id %in% c(1, 2)] <- "0"

# back to the factor 
sar$package_id <- as.factor(sar$package_id)

# need area ids to character
sar$from_area_id <- as.character(sar$from_area_id)
sar$to_area_id <- as.character(sar$to_area_id)

#only tavel type 2 has area id
sar$from_area_id[sar$travel_type_id %in% c(1, 3)] <- 0
sar$to_area_id[sar$travel_type_id %in% c(1, 3)] <- 0

sar$from_area_id <- as.factor(sar$from_area_id)
sar$to_area_id <- as.factor(sar$to_area_id)

sar$from_city_id <- as.character(sar$from_city_id)
sar$to_city_id <- as.character(sar$to_city_id)


#only city id  only in traveltype 1
sar$from_city_id[sar$travel_type_id %in% c(2, 3)] <- 0
sar$to_city_id[sar$travel_type_id %in% c(2, 3)] <- 0



sar$from_city_id <- as.factor(sar$from_city_id)
sar$to_city_id <- as.factor(sar$to_city_id)

#Missing values after primary imputation
missing_summary <- colSums(is.na(sar))
print(missing_summary)

#######################################################

############ imputing with miss forest

#create numerical variables
numeric <- sar[, sapply(sar, is.numeric)]


##set seed for the imputing and combining the
#numrerical and categorical data

set.seed(123)  
impute <- missForest(numeric)

sar_num <- impute$ximp

sar_cat <- sar[, !sapply(sar, is.numeric)] 

imputed_data <- cbind(sar_num, sar_cat)
head(imputed_data)
colSums(is.na(imputed_data))


#removing to_date and time
imputed_data <- imputed_data[, !(names(imputed_data) %in% c("to_date",
                                            "from_city_id","to_time"))]
colSums(is.na(imputed_data))




##################################################################
############ DISTRIBUTION AFTER IMPUTATION

sar_imp <- imputed_data

num_cols2 <- c("from_lat", "from_long", "to_lat", "to_long")

# looking for density plots  and histogram with numerical
for (col in num_cols2) {
  print(
    ggplot(sar_imp, aes_string(x = col)) +
      geom_histogram(aes(y = ..density..), bins = 30, fill = "lightgreen", alpha = 0.5) +
      geom_density(color = "maroon", size = 1) +
      ggtitle(paste("Distribution of", col)) +
      theme_minimal()
  )
}

categorical_level <-sapply(sar_imp[, sapply(sar_imp, is.factor), drop = FALSE],
                           function(x) length(unique(na.omit(x))))
categorical_level

#looking for categorical distribution
table(sar_imp$travel_type_id)
table(sar_imp$package_id)
table(sar_imp$online_booking)
table(sar_imp$mobile_site_booking)
table(sar_imp$Car_Cancellation)
table(sar_imp$vehicle_model_id)



##looking for distribution in the date and time by creating dataframes and
#loop through them date and time by looping through the function of histogram
#creating 1hr band width in the time


date_time_df2 <- sar[, c("from_date",  "booking_created_date", 
                         "from_time","booking_created_time")]


time_columns2 <- c("from_time", "booking_created_time")
date_time_df2[time_columns2] <- lapply(date_time_df2[time_columns2], function(x) x / 3600)

#loop through each time variable by 1hour width
for (col in names(date_time_df2)) {
  
  binwidth <- ifelse(col %in% time_columns2, 1, 1)  
  
 
 p <- ggplot(date_time_df2, aes_string(x = col)) +
    geom_histogram(binwidth = binwidth, fill = "pink", color = "black") +
    labs(title = paste("Distribution of", col), y = "Frequency") +
    theme_minimal()
  
  print(p)
}

#######################################################
######### CAR CANCELLATION BY VARIABLES IN DATASET


new_sar <- sar_imp
head(new_sar)

str(sar_imp)


# for cancellations change it to numeric
new_sar$Car_Cancellation <- as.numeric(as.character(new_sar$Car_Cancellation))


# calculating total car cancellations
total_cancellations <- sum(new_sar$Car_Cancellation, na.rm = TRUE)
print(paste("Total Cancellations in Dataset:", total_cancellations))  


categorical_vars1 <- c("vehicle_model_id", "package_id", "travel_type_id",
                        "to_city_id", "online_booking",
                       "mobile_site_booking")

for (cat_var in categorical_vars1) {
  
  cancellation_df <- new_sar %>%
    filter(Car_Cancellation == 1) %>%
    count(!!sym(cat_var), name = "Cancellations")  
  
  #calculated the cancellations by category and contribution of them to overall
  #cancellations
  total_category_cancellations <- sum(cancellation_df$Cancellations)
  print(paste("Total Cancellations for", cat_var, ":", total_category_cancellations))  

  cancellation_df$Contribution <- round((cancellation_df$Cancellations / total_cancellations) * 100, 2)
  
  # Print results
  print(cancellation_df)
  
  #defining the colors for the customizing the graph
  my_colors <- c( "#984EA3",  "#FF7F00",  "#377EB8", "#4DAF4A",   "#FFFF33",
                      "#A65628", "#F781BF",  "#999999", "#66C2A5")
  
  # Plot cancellations by category with custom colors
  p <- ggplot(cancellation_df, aes(x = !!sym(cat_var), y = Cancellations, fill = !!sym(cat_var))) +
    geom_bar(stat = "identity", show.legend = FALSE) +
    geom_text(aes(label = Cancellations), vjust = -0.5, size = 3) + 
    labs(title = paste("Cancellations by", cat_var), x = cat_var, y = "Number of Cancellations") +
    scale_fill_manual(values = my_colors) +  
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))  
  
  print(p)
  
}

#Cancellations by from_date by grouping by year,month and day
new_sar %>%
  group_by(year = year(from_date), month = month(from_date), day = day(from_date)) %>%
  summarise(cancellations = sum(as.numeric(as.character(Car_Cancellation)), na.rm = TRUE)) %>%
  ggplot(aes(x = as.Date(paste(year, month, day, sep = "-")))) +
  geom_line(aes(y = cancellations)) +
  labs(title = "Car Cancellations by from date",
       x = "Date",
       y = "Number of Cancellations") +
  theme_minimal() +
  theme(panel.grid = element_blank())

#cancellations by booking date by grouping by year,month and day
new_sar %>% 
  group_by(year = year(booking_created_date), month = month(booking_created_date), day = day(booking_created_date)) %>% 
  summarise(cancellations = sum(as.numeric(as.character(Car_Cancellation)), na.rm = TRUE), .groups = "drop") %>% 
  ggplot(aes(x = as.Date(paste(year, month, day, sep = "-")))) + 
  geom_line(aes(y = cancellations)) + 
  labs(title = "Car Cancellations by Booking date", 
       x = "Date", 
       y = "Number of Cancellations") + 
  theme_minimal() + 
  theme(panel.grid = element_blank())


# Vizualization by heatmap through from_lat and from_long
ggplot(new_sar, aes(x = round(from_long, 1), y = round(from_lat, 1))) +
  geom_bin2d(aes(fill = ..count..), bins = 30) +
  scale_fill_gradient(low = "lightgreen", high = "maroon") +
  labs(title = "Heatmap of Car Cancellations by from long and lat",
       x = "Longitude ",
       y = "Latitude",
       fill = "Cancellations") +
  theme_minimal()


# Vizualization by heatmap through to_lat and to_long
ggplot(new_sar, aes(x = round(to_long, 1), y = round(to_lat, 1))) +
  geom_bin2d(aes(fill = ..count..), bins = 30) +
  scale_fill_gradient(low = "lightgreen", high = "maroon") +
  labs(title = "Heatmap of Car Cancellations by to_long and lat",
       x = "Longitude ",
       y = "Latitude",
       fill = "Cancellations") +
  theme_minimal()

#########################################################
##########CREATE BOOKING HOURS#################

#extracting the hour from booking time
new_sar <- new_sar %>%
  mutate(booking_hour = hour(booking_created_time))  

# Calculating  the cancellation rate for each booking hour
summary_data <- new_sar %>%
  group_by(booking_hour) %>%
  summarize(
    total_bookings = n(),
    cancellations = sum(as.numeric(as.character(Car_Cancellation)), na.rm = TRUE),
    cancellation_rate = cancellations / total_bookings * 100
  )

#ploting the graph for  each booking hour by cancellations
ggplot(summary_data, aes(x = booking_hour, y = cancellations)) +
  geom_bar(stat = "identity", fill = "orange") +
  labs(
    title = "Cancellations by Booking Hour",
    x = "Booking Hour",
    y = "Number of Cancellations"
  ) +
  theme_minimal()

#plotting the cancellation rate
ggplot(summary_data, aes(x = booking_hour, y = cancellation_rate)) +
  geom_line(color = "red", size = 1) +
  geom_point(color = "darkred", size = 2) +
  labs(
    title = "Cancellation Rate by Booking Hour",
    x = "Booking Hour",
    y = "Cancellation Rate (%)"
  ) +
  theme_minimal()


new_sar <- new_sar %>%  select(-booking_created_time)

head(new_sar)

#####################################
######create distance

head(new_sar)
haversine_distance <- function(from_lat, from_long, to_lat, to_long) {
  distHaversine(c(from_long, from_lat), c(to_long, to_lat))
}

# calculating the distance by haversine distance 
new_sar$distance <- mapply(haversine_distance, 
                           new_sar$from_lat, new_sar$from_long, 
                           new_sar$to_lat, new_sar$to_long)

# changing distance to kms
new_sar$distance_km <- round(new_sar$distance / 1000,2)

#removing original columns as they are not needed anymore
new_sar <- new_sar %>%  select(-from_lat, -from_long, -to_lat, -to_long,-distance )

head(new_sar)


#########################################################
############## CREATE WEEKDAY ###########################

date_df <- new_sar

#creating the weekday from the from_date to looking which day they 
# are travelling 

date_df <- date_df %>%
  mutate(weekday = weekdays(from_date))

head(date_df)

######### seeing its importance #######################

# changing car cancellations to numeric for calculations again
date_df$Car_Cancellation <- as.numeric(as.character(date_df$Car_Cancellation))


# calculating the cancellations for everyday in the week
cancellations_by_weekday <- date_df %>%
  filter(Car_Cancellation == 1) %>%
  group_by(weekday) %>%
  summarise(total_cancellations = n())

# bar chart which visualize above summary ti show
# weekday and cancellations on that day
ggplot(cancellations_by_weekday, aes(x = reorder(weekday, -total_cancellations), 
                                     y = total_cancellations, fill = weekday)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = total_cancellations), vjust = -0.5, size = 3) +  
  labs(title = "Cancellations by Weekday",
       x = "Weekday",
       y = "Total Cancellations") +
  scale_fill_manual(values = my_colors) +  
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) 


#grouping cancellations by each date and displaying top
#10 cancellations
top_cancellations <- date_df %>%
  filter(Car_Cancellation == 1) %>%
  group_by(from_date) %>%
  summarise(cancellations_count = n(), .groups = "drop") %>%
  arrange(desc(cancellations_count)) %>%
  head(10)  

# weekday is dadded to summary to see what days are they
top_cancellations <- top_cancellations %>%
  mutate(weekday = weekdays(as.Date(from_date)))


print(top_cancellations)

# Encoding the weekday to the numbers by mapping them 1 to 7
weekday_mapping <- c("Monday" = 1, "Tuesday" = 2, "Wednesday" = 3, "Thursday" = 4, "Friday" = 5, "Saturday" = 6, "Sunday" = 7)

date_df <- date_df %>%
  mutate(weekdays = as.integer(factor(weekday, levels = names(weekday_mapping), labels = weekday_mapping)))


date_df<- date_df %>% select(-weekday)
head(date_df)
################################################################
####### create travel time 

travelling <- date_df


# creating a time they are travelling in a day by diving them to early maorning
#to the night by the time intervals as 0-3 as midnight, 3-7 as earlymorning,
#7-12 morning, 12-17 afternoon, 17-21 as evening and night

travelling <-  travelling  %>%
  mutate(
    from_time = as.POSIXct(from_time),  
    travel_time = cut(
      as.numeric(format(from_time, "%H")), 
      breaks = c(-Inf, 3, 7, 12, 17, 21, Inf),  
      labels = c("Midnight", "Early Morning", "Morning", "Afternoon", "Evening", "Night"),
      right = FALSE  
    )
  )


head(travelling)

##encoding the travel_time into the numbers
# from 1 to 6

# Assuming 'travel_time' is already a factor with categories "Midnight", "Early Morning", etc.
travelling <- travelling %>%
  mutate(
    travel_timings = case_when(
      travel_time == "Midnight" ~ 1,
      travel_time == "Early Morning" ~ 2,
      travel_time == "Morning" ~ 3,
      travel_time == "Afternoon" ~ 4,
      travel_time == "Evening" ~ 5,
      travel_time == "Night" ~ 6
      
    )
  )


# removing original time and trvale_time before encoding
travelling <- travelling %>%
  select(-travel_time,-from_time)



head(travelling)

########################################extracted
extaract <-travelling


##extracting the day, month and year from the from_date and 
##booking date

extaract$from_date <- as.Date(extaract$from_date)
extaract$booking_created_date <- as.Date(extaract$booking_created_date)

extaract$from_day <- day(extaract$from_date)
extaract$from_month <- month(extaract$from_date)
extaract$from_year <- year(extaract$from_date)

extaract$booking_day <- day(extaract$booking_created_date)
extaract$booking_month <- month(extaract$booking_created_date)
extaract$booking_year <- year(extaract$booking_created_date)



head(extaract)

##removing the original dates and year because year is same for all
##the records

extaract <- extaract %>%
  select(-from_date,-booking_created_date,-from_year,-booking_year)

head(extaract)
#########################################
##############################################################

## Changes the data types for the created features in the dataframe
##converting categorical  to factors 


seasons <- extaract
str(seasons)

seasons$weekdays <- as.factor(seasons$weekdays)
seasons$travel_timings <- as.factor(seasons$travel_timings)
seasons$Car_Cancellation<- as.factor(seasons$Car_Cancellation)
seasons$from_day <- as.factor(seasons$from_day)
seasons$from_month <- as.factor(seasons$from_month)
seasons$booking_day <- as.factor(seasons$booking_day)
seasons$booking_month <- as.factor(seasons$booking_month)

str(seasons)

################################################

###removing the identities for the analysis and features 
#which are not useful in the processiong 
season <- seasons %>% select(-user_id,-package_id,-from_area_id,-to_area_id,
                            -to_city_id)

relevant_data <- season


head(relevant_data)
str(relevant_data)
#####################################################
#######looking for possibility of dimension reduction

#perform chi square for the categorical data
chisq.test(table(seasons$weekdays, seasons$Car_Cancellation))
chisq.test(table(seasons$vehicle_model_id, seasons$Car_Cancellation))
chisq.test(table(seasons$travel_type_id, seasons$Car_Cancellation))
chisq.test(table(seasons$online_booking, seasons$Car_Cancellation))
chisq.test(table(seasons$mobile_site_booking, seasons$Car_Cancellation))
chisq.test(table(seasons$travel_timings, seasons$Car_Cancellation))
chisq.test(table(seasons$from_day, seasons$Car_Cancellation))
chisq.test(table(seasons$from_month, seasons$Car_Cancellation))
chisq.test(table(seasons$booking_day, seasons$Car_Cancellation))
chisq.test(table(seasons$booking_month, seasons$Car_Cancellation))


# randomforest modeling for feature importance
rf_model <- randomForest(Car_Cancellation ~ ., data = relevant_data , importance = TRUE, ntree = 100)
rf_model$importance


################################################

# set seed is fixed to make sure same partition is reproduced 
#when generated again
set.seed(123)

# divinding data into 70 and 30 ratio
train_index <- createDataPartition(relevant_data$travel_type_id, p = 0.7, list = FALSE)

# 70% of training data
train_data <- relevant_data[train_index, ]

# the other 30% of data
remaining_data <- relevant_data[-train_index, ]

# dividing the 30% into half for test data and validation data
test_val_index <- createDataPartition(remaining_data$travel_type_id, p = 0.5, list = FALSE)
test_data <- remaining_data[test_val_index, ]
validation_data <- remaining_data[-test_val_index, ]

dim(train_data)
dim(test_data)
dim(validation_data)

# distribution of cancellations in the
#datasets
table(train_data$Car_Cancellation)
table(test_data$Car_Cancellation)
table(validation_data$Car_Cancellation)

#######################################
#########MODELING BEFORE BALANCING THE TARGET

########################################
######### DECISION TREE

# Training  the  Decision Tree model with training set
#and testing it on the testing set of data to look for performace a 
#confusionn matrix is created and plotting the tree generated by 
#decision tree model

dt_model1 <- rpart(Car_Cancellation ~ ., data = train_data, method = "class")
summary(dt_model1)

#rules of tree uncomment 
#rpart.rules(dt_model1)

#testing on test
dt_pred1 <- predict(dt_model1, test_data, type = "class")

#confusion matrix and plotting 
dt_cm1 <- confusionMatrix(dt_pred1, as.factor(test_data$Car_Cancellation), positive="1")
print(dt_cm1)
rpart.plot(dt_model1)

#########################################
####### NAIVE BAYES

# Creating amodel by naive bayes and test it on the test data and generating a
#confusion matrix to evaluate the performce of the model
nb_model1 <- naiveBayes(Car_Cancellation ~ ., data = train_data)

print(nb_model1)

summary(nb_model1)


nb_pred1 <- predict(nb_model1,test_data )


nb_cm1 <- confusionMatrix(nb_pred1, as.factor(test_data$Car_Cancellation), positive="1")
print(nb_cm1)

########################################
########### RANDOM FOREST

# developing the randomforest model and testing it with test model
#evaluating the performance by confusion matrix
rf_model1 <- randomForest(Car_Cancellation ~ ., data = train_data)

summary(rf_model1)
print(rf_model1)

rf_pred1 <- predict(rf_model1, test_data)

# Evaluate model performance
rf_cm1 <- confusionMatrix(rf_pred1, as.factor(test_data$Car_Cancellation), positive="1")
print(rf_cm1)

#This model gives the feature importance generated by the 
#model and developing the model by this important features
print(rf_model1$importance)

#creating a data frame just for this important feature and dataset for this data
important_features <- c("distance_km", "booking_day", "booking_hour", "from_day", "travel_timings")

train_data_important <- train_data[, c(important_features, "Car_Cancellation")]
test_data_important <- test_data[, c(important_features, "Car_Cancellation")]
validation_data_important <- validation_data[, c(important_features, "Car_Cancellation")]

# Retrain model
rf_model2 <- randomForest(Car_Cancellation ~ ., data = train_data_important, classwt = c("0" = 1, "1" = 2000))
# Predict on the test set
rf_pred2 <- predict(rf_model2, test_data_important)

# Evaluate model performance
rf_cm2 <- confusionMatrix(rf_pred2, as.factor(test_data_important$Car_Cancellation), positive="1")
print(rf_cm2)

########################################################
########### BALANCING TRAINING DATASET


# balancing the dataset by using rose which apply both over sampling and
#undersampling
balanced_data <- ROSE(Car_Cancellation ~ ., data = train_data, seed = 123)$data

table(balanced_data$Car_Cancellation)

####################################
########## Random forest model

# redeveloping the random forest  and
# using the balanced data set and check performance and 
#evaluating the model by confu
rf_model3 <- randomForest(Car_Cancellation ~ ., data = balanced_data,
                           classwt = c("0" = 1, "1" = 10000))

rf_pred3 <- predict(rf_model3, test_data)


rf_cm3 <- confusionMatrix(rf_pred3, as.factor(test_data$Car_Cancellation), positive="1")
print(rf_cm3)


########################################
######## Naive Bayes Model 

##developed a new naive bayes model with balanced dataset and test
# data set and evaluating the model

nb_model2 <- naiveBayes(Car_Cancellation ~ ., data = balanced_data)

nb_pred2 <- predict(nb_model2,test_data )

nb_cm2 <- confusionMatrix(nb_pred2, as.factor(test_data$Car_Cancellation), positive="1")
print(nb_cm2)

###########################################
############# Decision Tree

##developed a new decision tree with balanced dataset and test
# data set and evaluating the model

weights <- ifelse(balanced_data$Car_Cancellation == 1, 1.25, 1)  

dt_model3 <- rpart(Car_Cancellation ~ booking_day+from_day+booking_month+
                     from_month+vehicle_model_id, data = balanced_data, 
                   method = "class", 
                   control = rpart.control(cp = 0.05, minsplit = 20, minbucket = 20),
                   weights = weights)


dt_pred3 <- predict(dt_model3, test_data, type = "class")
dt_cm3 <- confusionMatrix(dt_pred3, as.factor(test_data$Car_Cancellation), positive = "1")
print(dt_cm3)
rpart.plot(dt_model3)


#########################################
##############modeling with different set of predictors

## create new data frame with the different set predictors by
## considering the factor influencing the cancellations
## by removing others

new_set <- relevant_data

new_set <- new_set %>% select(-mobile_site_booking,-from_day,-booking_day,
                              -booking_month,-from_month)
str(new_set)

new_set$cancel_by_driver  <- ifelse(new_set$vehicle_model_id %in% c(12, 89, 28, 65) &
                                      new_set$Car_Cancellation == 1, 1, 0)

new_set <- new_set %>% select(-vehicle_model_id)
str(new_set)

new_set$cancel_by_driver <- as.factor(new_set$cancel_by_driver)

####################################################


## creating the dummy variables for the categorical data and removing the first
#dummy variables to remove the multi colinearity and the original columns

library(fastDummies)


new_set <- dummy_cols(new_set, 
                      select_columns = c("travel_type_id", "online_booking", "weekdays", "travel_timings",
                                         "cancel_by_driver"), 
                      remove_first_dummy = TRUE, 
                      remove_selected_columns = TRUE)

####################################################

## creating the normalization function which normalize the data in the 
#range of the minimum and maximimum 

normalize <- function(x) {
  return((x - min(x)) / (max(x) - min(x)))
}

numeric_cols <- sapply(new_set, is.numeric)

##apply in the normalization for numerical data
new_set_scaled <- new_set
new_set_scaled[, numeric_cols] <- lapply(new_set_scaled[, numeric_cols], 
                                         function(x) normalize(x))


head(new_set_scaled)

######################################

#set seed for reproducability and data partition
#for knn model
set.seed(123)  
index_train <- createDataPartition(new_set_scaled$Car_Cancellation, p = 0.7, list = FALSE)

train_data <- new_set_scaled[index_train, ]
remaining_data <- new_set_scaled[-index_train, ]

index_test_val <- createDataPartition(remaining_data$Car_Cancellation, p = 0.5, list = FALSE)

test_data <- remaining_data[index_test_val, ]
valid_data <- remaining_data[-index_test_val, ]


dim(train_data)  
dim(test_data)   
dim(valid_data) 

#checking for the cancellation distribution
table(train_data$Car_Cancellation)
table(test_data$Car_Cancellation)
table(valid_data$Car_Cancellation)

#######################################################

# separting the predictors and cancellations 
train_X <- train_data[, -which(names(train_data) == "Car_Cancellation")]
train_Y <- train_data$Car_Cancellation
test_X <- test_data[, -which(names(test_data) == "Car_Cancellation")]
test_Y <- test_data$Car_Cancellation
valid_X <- valid_data[, -which(names(valid_data) == "Car_Cancellation")]
valid_Y <- valid_data$Car_Cancellation

# k value for working on model
k <- 5

knn_preds <- knn(train_X, test_X, train_Y, k = k)


confusionMatrix(knn_preds, as.factor(test_Y), positive = "1")

# k tunning for the best k
knntuning <- tune.knn(x = train_X, y = train_Y, k = 1:30)
print(knntuning)
summary(knntuning)

knn_test_preds <- knn(train = train_X, test = test_X, cl = train_Y, k = 1)
confusionMatrix(knn_test_preds, as.factor(test_Y), positive = "1")


#######################################################################
################ VALIDATING THE MODEL

## testing the models on the validation/ hold out dataset

dt_validation <- predict(dt_model3, validation_data, type = "class")

dt_validation <- confusionMatrix(dt_validation, as.factor(validation_data$Car_Cancellation), positive="1")
print(dt_validation)


nb_validation <- predict(nb_model2,validation_data )

nb_validation <- confusionMatrix(nb_validation, as.factor(validation_data$Car_Cancellation), positive="1")
print(nb_validation)

rf_validation <- predict(rf_model2,validation_data )

rf_validation <- confusionMatrix(rf_validation, as.factor(validation_data$Car_Cancellation), positive="1")
print(rf_validation)

##################################################################
########## Knn on validaation

## testing the models on the validation/ hold out dataset

knn_preds2 <- knn(train_X, valid_X, train_Y, k = k)
confusionMatrix(knn_preds2, as.factor(valid_Y), positive = "1")



#####################################################
#############MODEL EVALUATION 

##plotting roc curve 

dt_prob <- predict(dt_model3,validation_data , type = "prob")
roc_dt1 <- roc(validation_data$Car_Cancellation, dt_prob[,2])
auc_dt1 <- auc(roc_dt1)
plot(roc_dt1, col = "purple", main = paste("Decision Tree ROC Curve (AUC =", round(auc_dt1, 3), ")"))


knn_preds <- knn(train = train_X, test = test_X, cl = train_Y, k = k, prob = TRUE)

# probabilities for knn model
k_probs <- attr(knn_preds, "prob")

# need to adjust the probabilities for the class dectection of cancellations
k_probs <- ifelse(knn_preds == "1", k_probs, 1 - k_probs)

# roc curve and auc
roc_curve1 <- roc(test_Y, k_probs)  
auc_value1 <- auc(roc_curve1)              
plot(roc_curve1, col = "maroon", main = paste("KNN ROC Curve (AUC =", round(auc_value1, 3), ")"))

