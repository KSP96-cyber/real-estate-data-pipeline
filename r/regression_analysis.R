library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)
library(survival)
library(ggfortify)
library(ranger)
library(survminer)

data <- read.csv("comparables_properties.csv", header = TRUE, stringsAsFactors = FALSE)

head(data)
str(data)
colnames(data)
summary(data)

colSums(is.na(data))

#data$comparables_bathrooms[is.na(data$comparables_bathrooms)] <- median(data$comparables_bathrooms, na.rm = TRUE)
#data$comparables_bedrooms[is.na(data$comparables_bedrooms)] <- median(data$comparables_bedrooms, na.rm = TRUE)
#data$comparables_squareFootage[is.na(data$comparables_squareFootage)] <- median(data$comparables_squareFootage, na.rm = TRUE)
#data$comparables_lotSize[is.na(data$comparables_lotSize)] <- median(data$comparables_lotSize, na.rm = TRUE)
#data$comparables_yearBuilt[is.na(data$comparables_yearBuilt)] <- median(data$comparables_yearBuilt, na.rm = TRUE)

data = as.data.frame(data)

#price_median <- median(data$comparables_price, na.rm = TRUE)
#price_binary = ifelse(data$comparables_price < price_median, "low", "high"); price_binary
#data$price_binary = price_binary
#########################################################################################
##Regression Model

# Train regression model to predict Days on Market
#Model for Residential Properties (Condo)

residential <- data[data$comparables_propertyType == "Condo", ]

residential <- residential[, !colnames(residential) %in% c("comparables_id", "comparables_lotSize", "comparables_propertyType")]

price_median <- median(residential$comparables_price, na.rm = TRUE)
price_binary = ifelse(residential$comparables_price < price_median, "low", "high"); price_binary
residential$price_binary = price_binary

colnames(residential)
colSums(is.na(residential))
str(residential)
residential<- na.omit(residential) # remov raws

table(residential$comparables_city)

# Train model with Random Forest (ranger)
rf_model_residential <- ranger(
  comparables_daysOnMarket ~ ., 
  data = residential, 
  importance = "permutation",
  splitrule = "extratrees",
  seed = 43
)


rf_model_residential$variable.importance
# Print model summary
print(rf_model_residential)
####################################################################################################
#determine a cutoff year for splitting the data
hist(residential$comparables_yearBuilt, 
     main = "Distribution of Property Year Built", 
     xlab = "Year Built", 
     col = "blue", 
     breaks = 20)

# Define cutoff (adjust based on histogram)
cutoff_year <- 2000 

# Create subsets
residential_old <- residential[residential$comparables_yearBuilt <= cutoff_year, ]
residential_new <- residential[residential$comparables_yearBuilt > cutoff_year, ]

# Train model for old properties/Compare MSE, R², and feature importance to see if splitting improves predictions.
rf_model_old <- ranger(
  comparables_daysOnMarket ~ ., 
  data = residential_old, 
  importance = "permutation",
  splitrule = "extratrees",
  seed = 43
)

# Train model for new properties
rf_model_new <- ranger(
  comparables_daysOnMarket ~ ., 
  data = residential_new, 
  importance = "permutation",
  splitrule = "extratrees",
  seed = 43
)

# Print model results
print(rf_model_old)
print(rf_model_new)

# Compare MSE for old vs. new models/ If separate models reduce MSE, it’s better to train old & new buildings separately.
print(paste("MSE (Old Buildings):", rf_model_old$prediction.error))
print(paste("MSE (New Buildings):", rf_model_new$prediction.error))

#################################################################################################
# Split data into sold and unsold residential properties
sold_residential <- residential[residential$comparables_status == 1, ]   # Sold properties
unsold_residential <- residential[residential$comparables_status == 0, ] # Unsold properties

# Predict for unsold properties
unsold_prediction <- predict(rf_model_residential, unsold_residential)
unsold_residential$predicted_daysOnMarket <- unsold_prediction$predictions

# Compare actual vs. predicted
head(data.frame(
  actual = unsold_residential$comparables_daysOnMarket,
  predicted = unsold_residential$predicted_daysOnMarket,
  error = (unsold_residential$comparables_daysOnMarket - unsold_residential$predicted_daysOnMarket)
))

# Calculate the expected days on market for unsold properties
mean_predicted_days <- round(mean(unsold_residential$predicted_daysOnMarket, na.rm = TRUE), 2)
print(paste("Expected Days on Market for Unsold Properties:", mean_predicted_days))

# Expected days on market by city
expected_days_by_city <- unsold_residential %>%
  group_by(comparables_city) %>%
  summarise(Expected_Days = round(mean(predicted_daysOnMarket, na.rm = TRUE), 2)) %>%
  arrange(desc(Expected_Days))

print(expected_days_by_city)

# Expected days on market by price category (high/low)
expected_days_by_price <- unsold_residential %>%
  group_by(price_binary) %>%
  summarise(Expected_Days = round(mean(predicted_daysOnMarket, na.rm = TRUE), 2)) %>%
  arrange(desc(Expected_Days))

print(expected_days_by_price)
#####################################################################################################
###Visualization
####The bar plot will show which cities have higher prediction errors.
# Calculate MAE per city
city_errors <- unsold_residential %>%
  group_by(comparables_city) %>%
  summarise(
    Mean_Error = mean(abs(comparables_daysOnMarket - predicted_daysOnMarket), na.rm = TRUE)
  )

# Plot error per city
ggplot(city_errors, aes(x = reorder(comparables_city, Mean_Error), y = Mean_Error)) +
  geom_bar(stat = "identity", fill = "blue") +
  coord_flip() +  # Flip for better readability
  labs(title = "Mean Absolute Prediction Error by City", x = "City", y = "Mean Absolute Error (Days)") +
  theme_minimal()
table(unsold_residential$comparables_city)
####The plot will compare the average error for old and new buildings.
# Define cutoff year (e.g., properties built before 2000 are 'Old')
cutoff_year <- 2000
unsold_residential$building_age <- ifelse(unsold_residential$comparables_yearBuilt < cutoff_year, "Old", "New")

# Compute Mean Absolute Error for old vs. new buildings
building_errors <- unsold_residential %>%
  group_by(building_age) %>%
  summarise(
    Mean_Error = mean(abs(comparables_daysOnMarket - predicted_daysOnMarket), na.rm = TRUE)
  )

# Plot error for old vs. new buildings
ggplot(building_errors, aes(x = building_age, y = Mean_Error, fill = building_age)) +
  geom_bar(stat = "identity") +
  labs(title = "Prediction Error: Old vs. New Buildings", x = "Building Age", y = "Mean Absolute Error (Days)") +
  theme_minimal()

####The scatter plot will reveal if predictions are systematically biased.(how well predictions align with actual values)
ggplot(unsold_residential, aes(x = comparables_daysOnMarket, y = predicted_daysOnMarket, color = building_age)) +
  geom_point(alpha = 0.6) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "red") + # Ideal prediction line
  labs(title = "Actual vs. Predicted Days on Market (Old vs. New Buildings)",
       x = "Actual Days on Market", y = "Predicted Days on Market") +
  theme_minimal()

####The boxplot will show how prediction errors vary within old vs. new properties.
ggplot(unsold_residential, aes(x = building_age, y = abs(comparables_daysOnMarket - predicted_daysOnMarket), fill = building_age)) +
  geom_boxplot() +
  labs(title = "Prediction Error Distribution: Old vs. New Buildings",
       x = "Building Age", y = "Absolute Prediction Error (Days)") +
  theme_minimal()

##################################################################
# Установить 2x2 макет для графиков
par(mfrow=c(2,2))   # 2x2 grid
par(mar=c(5, 5, 4, 2))  # Adjust margins (bottom, left, top, right)

# Histogram of predicted days on market
hist(unsold_residential$predicted_daysOnMarket, 
     main="Predicted Days on Market", 
     col="blue", breaks=30, xlab="Days", ylab="Frequency")

##Check the Distribution of Errors
hist(unsold_residential$comparables_daysOnMarket - unsold_residential$predicted_daysOnMarket,
     main = "Distribution of Prediction Errors",
     xlab = "Prediction Error (Actual - Predicted)",
     col = "blue",
     breaks = 30)

# Boxplot of predicted days
boxplot(unsold_residential$predicted_daysOnMarket, 
        main="Boxplot of Predicted Days on Market", col="gray")

# Actual vs. Predicted Scatter Plot
plot(unsold_residential$comparables_daysOnMarket, 
     unsold_residential$predicted_daysOnMarket, 
     main="Actual vs. Predicted Days on Market", 
     xlab="Actual Days", ylab="Predicted Days", col="blue", pch=16)
abline(0,1, col="red") # Ideal prediction line

# Feature importance
barplot(rf_model_residential$variable.importance, 
        main="Feature Importance", horiz=TRUE, las=2, col="darkgreen")
###########################################################################################################
###########################################################################################################
##########################################################################################################
# Train regression model to predict Days on Market
#Model for Residential Properties Land Chicago

land <- data[data$comparables_propertyType == "Land", ]

land <- land[, !colnames(land) %in% c("comparables_id", "comparables_squareFootage", "comparables_propertyType",
                                                           "comparables_bathrooms", "comparables_bedrooms")]

price_median <- median(land$comparables_price, na.rm = TRUE)
price_binary = ifelse(land$comparables_price < price_median, "low", "high"); price_binary
land$price_binary = price_binary

colnames(land)
colSums(is.na(land))
str(land)
land<- na.omit(land) # remov raws

table(land$comparables_city)

# Train model with Random Forest (ranger)
rf_model_land <- ranger(
  comparables_daysOnMarket ~ ., 
  data = land, 
  importance = "permutation",
  splitrule = "extratrees",
  seed = 43
)


rf_model_land$variable.importance
# Print model summary
print(rf_model_land)
####################################################################################################
#determine a cutoff year for splitting the data
hist(land$comparables_yearBuilt, 
     main = "Distribution of Property Year Built", 
     xlab = "Year Built", 
     col = "blue", 
     breaks = 20)

# Define cutoff (adjust based on histogram)
cutoff_year <- 2000 

# Create subsets
land_old <- land[land$comparables_yearBuilt <= cutoff_year, ]
land_new <- land[land$comparables_yearBuilt > cutoff_year, ]
table(land_old$comparables_yearBuilt)
table(land_new$comparables_yearBuilt)

# Train model for old properties/Compare MSE, R², and feature importance to see if splitting improves predictions.
rf_model_old <- ranger(
  comparables_daysOnMarket ~ ., 
  data = land_old, 
  importance = "permutation",
  splitrule = "extratrees",
  seed = 43
)

# Train model for new properties
rf_model_new <- ranger(
  comparables_daysOnMarket ~ ., 
  data = land_new, 
  importance = "permutation",
  splitrule = "extratrees",
  seed = 43
)

# Print model results
print(rf_model_old)
print(rf_model_new)

# Compare MSE for old vs. new models/ If separate models reduce MSE, it’s better to train old & new buildings separately.
print(paste("MSE (Old Buildings):", rf_model_old$prediction.error))
print(paste("MSE (New Buildings):", rf_model_new$prediction.error))

#################################################################################################
# Split data into sold and unsold residential properties
sold_land <- land[land$comparables_status == 1, ]   # Sold properties
unsold_land <- land[land$comparables_status == 0, ] # Unsold properties

# Predict for unsold properties
unsold_prediction <- predict(rf_model_land, unsold_land)
unsold_land$predicted_daysOnMarket <- unsold_prediction$predictions

# Compare actual vs. predicted
head(data.frame(
  actual = unsold_land$comparables_daysOnMarket,
  predicted = unsold_land$predicted_daysOnMarket,
  error = (unsold_land$comparables_daysOnMarket - unsold_land$predicted_daysOnMarket)
))

# Calculate the expected days on market for unsold properties
mean_predicted_days <- round(mean(unsold_land$predicted_daysOnMarket, na.rm = TRUE), 2)
print(paste("Expected Days on Market for Unsold Properties Land:", mean_predicted_days))

# Expected days on market by price category (high/low)
expected_days_by_price <- unsold_land %>%
  group_by(price_binary) %>%
  summarise(Expected_Days = round(mean(predicted_daysOnMarket, na.rm = TRUE), 2)) %>%
  arrange(desc(Expected_Days))

print(expected_days_by_price)
#####################################################################################################
###Visualization
####The plot will compare the average error for old and new buildings.
# Define cutoff year (e.g., properties built before 2000 are 'Old')
cutoff_year <- 2000
unsold_land$land_age <- ifelse(unsold_land$comparables_yearBuilt < cutoff_year, "Old", "New")

# Compute Mean Absolute Error for old vs. new buildings
land_errors <- unsold_land %>%
  group_by(land_age) %>%
  summarise(
    Mean_Error = mean(abs(comparables_daysOnMarket - predicted_daysOnMarket), na.rm = TRUE)
  )

# Plot error for old vs. new buildings
ggplot(land_errors, aes(x = land_age, y = Mean_Error, fill = land_age)) +
  geom_bar(stat = "identity") +
  labs(title = "Prediction Error: Old vs. New Land", x = "Land Age", y = "Mean Absolute Error (Days)") +
  theme_minimal()

####The scatter plot will reveal if predictions are systematically biased.(how well predictions align with actual values)
ggplot(unsold_land, aes(x = comparables_daysOnMarket, y = predicted_daysOnMarket, color = land_age)) +
  geom_point(alpha = 0.6) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "red") + # Ideal prediction line
  labs(title = "Actual vs. Predicted Days on Market (Old vs. New Land)",
       x = "Actual Days on Market", y = "Predicted Days on Market") +
  theme_minimal()

####The boxplot will show how prediction errors vary within old vs. new properties.
ggplot(unsold_land, aes(x = land_age, y = abs(comparables_daysOnMarket - predicted_daysOnMarket), fill = land_age)) +
  geom_boxplot() +
  labs(title = "Prediction Error Distribution: Old vs. New Land",
       x = "Land Age", y = "Absolute Prediction Error (Days)") +
  theme_minimal()

##################################################################
# Установить 2x2 макет для графиков
par(mfrow=c(2,2))   # 2x2 grid
par(mar=c(5, 5, 4, 2))  # Adjust margins (bottom, left, top, right)

# Histogram of predicted days on market
hist(unsold_land$predicted_daysOnMarket, 
     main="Predicted Days on Market", 
     col="blue", breaks=30, xlab="Days", ylab="Frequency")

##Check the Distribution of Errors
hist(unsold_land$comparables_daysOnMarket - unsold_land$predicted_daysOnMarket,
     main = "Distribution of Prediction Errors",
     xlab = "Prediction Error (Actual - Predicted)",
     col = "blue",
     breaks = 30)

# Boxplot of predicted days
boxplot(unsold_land$predicted_daysOnMarket, 
        main="Boxplot of Predicted Days on Market", col="gray")

# Actual vs. Predicted Scatter Plot
plot(unsold_land$comparables_daysOnMarket, 
     unsold_land$predicted_daysOnMarket, 
     main="Actual vs. Predicted Days on Market", 
     xlab="Actual Days", ylab="Predicted Days", col="blue", pch=16)
abline(0,1, col="red") # Ideal prediction line

# Feature importance
barplot(rf_model_land$variable.importance, 
        main="Feature Importance", horiz=TRUE, las=2, col="darkgreen")


























