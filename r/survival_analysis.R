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

data$comparables_bathrooms[is.na(data$comparables_bathrooms)] <- median(data$comparables_bathrooms, na.rm = TRUE)
data$comparables_bedrooms[is.na(data$comparables_bedrooms)] <- median(data$comparables_bedrooms, na.rm = TRUE)
data$comparables_squareFootage[is.na(data$comparables_squareFootage)] <- median(data$comparables_squareFootage, na.rm = TRUE)
data$comparables_lotSize[is.na(data$comparables_lotSize)] <- median(data$comparables_lotSize, na.rm = TRUE)
data$comparables_yearBuilt[is.na(data$comparables_yearBuilt)] <- median(data$comparables_yearBuilt, na.rm = TRUE)

data = as.data.frame(data)

price_median <- median(data$comparables_price, na.rm = TRUE)
price_binary = ifelse(data$comparables_price < price_median, "low", "high"); price_binary
data$price_binary = price_binary


##################                                                                       
##Гистограмма покажет, сколько объектов продается в каждом диапазоне дней.
ggplot(data, aes(x = comparables_daysOnMarket)) +
  geom_histogram(binwidth = 20, fill = "blue", color = "black", alpha = 0.7) +
  labs(title = "Distribution of Days on Market",
       x = "Days on Market",                                                                                                                                                                                                         
       y = "Frequency") +
  theme_minimal()

#################
Surv(data$comparables_daysOnMarket, data$comparables_status)

# Simple Kaplan Meier plot
mykm1 <- survfit(Surv(data$comparables_daysOnMarket, data$comparables_status) ~ 1, data = data)
plot(mykm1, mark.time = TRUE)

ggsurvplot(mykm1, data = data, mark.time = TRUE)
summary(mykm1)

# Stratified KM plot

mykm2 <- survfit(Surv(data$comparables_daysOnMarket, data$comparables_status) ~ price_binary, data = data) 
par(mar = c(4,4,2,1))
plot(mykm2, mark.time = TRUE)

# Advanced plot
autoplot(mykm2)
summary(mykm2)
max(data$comparables_daysOnMarket, na.rm = TRUE)
summary(mykm2, time = 314)
# Log Rank Test
#survdiff() → Statistical test (checks if survival curves are significantly different).

survival::survdiff(survival::Surv(data$comparables_daysOnMarket, data$comparables_status) ~ data$price_binary)

###
##
##survfit() → Estimates survival curves (used for visualization and modeling).compare High vs Low price groups
# Kaplan-Meier Survival Curves for High vs Low Prices
km_fit <- survfit(Surv(comparables_daysOnMarket, comparables_status) ~ price_binary, data = data)

ggsurvplot(km_fit, data = data,
           conf.int = TRUE,           # Show confidence intervals
           pval = TRUE,               # Display p-value
           risk.table = TRUE,         # Show number at risk table
           palette = "Dark2",         # Improve color scheme
           ggtheme = theme_minimal(), # Apply minimal ggplot2 theme
           xlim = c(0, 500),          # Adjust time axis range
           break.time.by = 50,        # Set tick marks every 50 days
           title = "Kaplan-Meier Survival Curve: High vs. Low Prices",
           xlab = "Days on Market",
           ylab = "Survival Probability")


####################
ggplot(data, aes(x = comparables_daysOnMarket)) +
  geom_density(fill = "red", alpha = 0.5) +
  labs(title = "Density Plot of Days on Market", x = "Days on Market", y = "Density") +
  theme_minimal()
##############################################################
## Cox Proportional Hazard
##Cox Proportional Hazards Model to analyze how much price affects time on the market, controlling for other variables.
cox<- coxph(Surv(data$comparables_daysOnMarket, data$comparables_status) ~ price_binary + comparables_squareFootage +
              comparables_yearBuilt  + comparables_propertyType + comparables_bathrooms + comparables_bedrooms +
              comparables_city, data = data)
summary(cox)
coxfit <- survfit(cox)
autoplot(coxfit)
##
# Create a data frame with correctly converted decimal values
risk_factors <- data.frame(
  Factor = c("price_low", "squareFootage", "yearBuilt", "propertyTypeLand",
             "propertyTypeSingle Family", "propertyTypeTownhouse", "bathrooms", "bedrooms",
             "Los Angeles", "Manhattan", "New York", "Seattle"),
  
  Coefficient = c(-0.1769, -0.0001852, 0.005374, -2.323, 
                  1.395, -1.217, 0.1149, 0.05748, 
                  -1.183, -0.1831, -1.555, -0.8968),
  
  Hazard_Ratio = c(0.8379, 0.9998, 1.005, 0.09795, 
                   4.034, 0.296, 1.122, 1.059, 
                   0.3064, 0.8327, 0.2112, 0.4079),
  
  P_Value = c(0.49141, 0.01499, 0.01450, 0.00000121, 
              0.00833, 0.10207, 0.57961, 0.88886, 
              0.00575, 0.70032, 0.00170, 0.05771)
)

# Print the table
print(risk_factors)

##
ggplot(risk_factors, aes(x = reorder(Factor, Coefficient), y = Coefficient, fill = Coefficient > 0)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  theme_minimal() +
  labs(title = "Risk Factors (Cox Model Coefficients)", x = "Factor", y = "Coefficient") +
  scale_fill_manual(name = "Effect", values = c("red", "green"), labels = c("Negative", "Positive"))


##
# Sort factors by hazard ratio
risk_factors <- risk_factors[order(risk_factors$Hazard_Ratio), ]
##
# Create a horizontal bar plot
ggplot(risk_factors, aes(x = reorder(Factor, Hazard_Ratio), y = Hazard_Ratio, fill = Hazard_Ratio > 1)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  theme_minimal() +
  labs(title = "Risk Factors (Cox Model Coefficients)", 
       x = "Risk Factor", 
       y = "Risk Score(Hazard Ratio)") +
  scale_fill_manual(name = "Effect", values = c("red", "green"), labels = c("Slower Sale", "Faster Sale")) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "black") # Baseline Hazard Ratio at 1

########
## Aalens additive regresson

aalen <- aareg(Surv(data$comparables_daysOnMarket, data$comparables_status) ~ price_binary + comparables_squareFootage +
                 comparables_yearBuilt  + comparables_propertyType + comparables_bathrooms + comparables_bedrooms +
                 comparables_city, data = data)

autoplot(aalen)
summary(aalen)
autoplot(aalen) + 
  ggtitle("Aalen's Additive Model - Housing Market") +
  theme_minimal()



############################
streefit = ranger(Surv(data$comparables_daysOnMarket, data$comparables_status) ~ price_binary + comparables_squareFootage +
                    comparables_yearBuilt  + comparables_propertyType + comparables_bathrooms + comparables_bedrooms +
                    comparables_city, data = data,
                  importance = "permutation",
                  splitrule = "extratrees",
                  seed = 43)
streetfit$variable.importance
# Average the survival models
death_time = streefit$unique.death.times; death_time
surv_prob = data.frame(streefit$survival); surv_prob
avg_prob = sapply(surv_prob,mean); avg_prob


# Plot the survival tree model- average
par(mar = c(4,4,2,1))
plot(death_time, avg_prob,
     type = "s",
     ylim = c(0,1),
     col = "red", lwd = 2, bty = "n",
     ylab = "survival Probability", xlab = "Time on Days",
     main = "Survival Tree Model\nAverage Survival Curve")


##########################################################################################
# 
streefit$variable.importance

ggplot(data, aes(x = comparables_price, y = comparables_daysOnMarket)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", col = "red") +
  labs(title = "Зависимость времени продажи от цены",
       x = "Price ($)", y = "DaysOnMarket") +
  theme_minimal()
##
ggplot(data, aes(x = comparables_squareFootage, y = comparables_daysOnMarket)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", col = "blue") +
  labs(title = "Зависимость времени продажи от площади",
       x = "Square Footage", y = "DaysOnMarket") +
  theme_minimal()
##

ggplot(data, aes(x = comparables_propertyType, y = comparables_daysOnMarket)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", col = "green") +
  labs(title = "Зависимость времени продажи от Property Type",
       x = "Property Type", y = "DaysOnMarket") +
  theme_minimal()

##
boxplot(comparables_daysOnMarket ~ price_binary, data = data, main = "Days on Market by Price", col = c("red", "blue"))
#################################################################
#### Comparison Model
##set up for ggplot
# Dataframe for KM
kmdf <- data.frame(mykm1$time, mykm1$surv,
                   KM = rep("KM", 146))

names(kmdf) <-c("Time in Days", "Survival Probability", "Model")

# Dataframe for Cox PH Model

coxdf <- data.frame(coxfit$time, coxfit$surv,
                    COX = rep("COX", 146))
names(coxdf) <- c("Time in Days", "Survival Probability", "Model")

# Dataframe for Random Forest
rfdf <-  data.frame(death_time, avg_prob,
                    RF = rep("RF", 82))
names(rfdf) <- c("Time in Days", "Survival Probability", "Model")

##
plotdf <- rbind(kmdf, coxdf, rfdf)

p <- ggplot(plotdf, aes(x = plotdf[,1],
                        y = plotdf[,2],
                        color = plotdf[,3]))

p + geom_step(size = 1.5) +
  labs(x = "Time in Days",
       y = "survival Probability",
       color = "",
       title = "Comparison Plot of\n3 Main Survival Models") +
  theme(plot.title = element_text(hjust = 0.5))  


#########################################################################################
##Regression Model

# Train regression model to predict Days on Market
# Train the model with selected variables
# Remove 'comparables_id' (it should not be in training)
train_data <- data[, !colnames(data) %in% c("comparables_id")]

# Log transformation to improve prediction of high `daysOnMarket`
train_data$comparables_daysOnMarket <- log1p(train_data$comparables_daysOnMarket)

# Add categorical feature
train_data$daysOnMarket_Category <- ifelse(train_data$comparables_daysOnMarket > log1p(180), "Long", "Short")
train_data$daysOnMarket_Category <- as.factor(train_data$daysOnMarket_Category)

# Scale numerical features
train_data$comparables_price <- scale(train_data$comparables_price)
train_data$comparables_squareFootage <- scale(train_data$comparables_squareFootage)
train_data$comparables_lotSize <- scale(train_data$comparables_lotSize)
train_data$comparables_yearBuilt <- scale(train_data$comparables_yearBuilt)
colnames(train_data)
# Train model with Random Forest (ranger)
rf_model <- ranger(
  comparables_daysOnMarket ~ .,
  data = train_data, 
  importance = "permutation",
  num.trees = 1000,    # Increase the number of trees for better accuracy
  max.depth = 25,      # Allow deeper decision trees to capture long `daysOnMarket`
  min.node.size = 3,   # Reduce node size so model captures small patterns
  sample.fraction = 0.8  # Boost learning with random subsampling
)

rf_model$variable.importance
# Print model summary
print(rf_model)
####################################################################################################
#Predict How Many Days a New Listing Will Take to Sell
# New property example (fill with real values)
new_property <- data.frame(
  comparables_id = NA,  # ID is not needed for prediction
  comparables_city = "Los Angeles",
  comparables_propertyType = "Condo",
  comparables_bedrooms = 2,
  comparables_bathrooms = 1,
  comparables_squareFootage = 1200,
  comparables_lotSize = 20000,
  comparables_yearBuilt = 1980,
  comparables_price = 750000,
  comparables_status = 0,  # Not sold yet
  price_binary = "low"
)
# Predict days on market
prediction = predict(rf_model, new_property)$predictions
 # Show prediction
print(paste("Predicted days on market:", round(prediction)))
######################################################################################
##Predict for All Unsold Properties
#### PREPARE UNSOLD PROPERTIES ####
unsold_properties <- train_data[train_data$comparables_status == 0, ]
colnames(unsold_properties)
colSums(is.na(unsold_properties))
str(unsold_properties)

# Apply SAME feature scaling as training (to prevent data leakage)
price_center <- attr(scale(train_data$comparables_price), "scaled:center")
price_scale <- attr(scale(train_data$comparables_price), "scaled:scale")

sqft_center <- attr(scale(train_data$comparables_squareFootage), "scaled:center")
sqft_scale <- attr(scale(train_data$comparables_squareFootage), "scaled:scale")

lot_center <- attr(scale(train_data$comparables_lotSize), "scaled:center")
lot_scale <- attr(scale(train_data$comparables_lotSize), "scaled:scale")

year_center <- attr(scale(train_data$comparables_yearBuilt), "scaled:center")
year_scale <- attr(scale(train_data$comparables_yearBuilt), "scaled:scale")
##
unsold_properties$comparables_price <- scale(unsold_properties$comparables_price, 
                                             center = price_center, 
                                             scale = price_scale)

unsold_properties$comparables_squareFootage <- scale(unsold_properties$comparables_squareFootage, 
                                                     center = sqft_center, 
                                                     scale = sqft_scale)

unsold_properties$comparables_lotSize <- scale(unsold_properties$comparables_lotSize, 
                                               center = lot_center, 
                                               scale = lot_scale)

unsold_properties$comparables_yearBuilt <- scale(unsold_properties$comparables_yearBuilt, 
                                                 center = year_center, 
                                                 scale = year_scale)


# Ensure 'daysOnMarket_Category' is included
unsold_properties$daysOnMarket_Category <- ifelse(unsold_properties$comparables_daysOnMarket > log1p(180), "Long", "Short")
unsold_properties$daysOnMarket_Category <- as.factor(unsold_properties$daysOnMarket_Category)

#### MAKE PREDICTIONS ####
unsold_prediction <- predict(rf_model, unsold_properties)

# Convert predictions back to real values
unsold_properties$prediction_value <- expm1(unsold_prediction$predictions)

# Prevent too low predictions (below 30 days)
unsold_properties$prediction_value <- pmax(unsold_properties$prediction_value, 30)

#### COMPARE ACTUAL VS. PREDICTED ####
head(data.frame(
  actual = expm1(unsold_properties$comparables_daysOnMarket),  # Convert actual values back to real scale
  predicted = unsold_properties$prediction_value,              # Already in real scale
  error = abs(expm1(unsold_properties$comparables_daysOnMarket) - unsold_properties$prediction_value)  # Real absolute error
))

#### ERROR METRICS ####
# Mean Absolute Error (MAE)
mae_real <- mean(abs(expm1(unsold_properties$comparables_daysOnMarket) - unsold_properties$prediction_value))
print(paste("MAE (Real Scale):", mae_real))

# Mean Squared Error (MSE)
mse_real <- mean((expm1(unsold_properties$comparables_daysOnMarket) - unsold_properties$prediction_value)^2)
print(paste("MSE (Real Scale):", mse_real))


########Visualization all bars
# Установить 2x2 макет для графиков
par(mfrow=c(2,2))   # 2x2 grid
par(mar=c(5, 5, 4, 2))  # Adjust margins (bottom, left, top, right)

# Histogram of predicted days on market
hist(unsold_properties$prediction_value, 
     main="Predicted Days on Market", 
     col="blue", breaks=30, xlab="Days", ylab="Frequency")

# Boxplot of predicted days
boxplot(unsold_properties$prediction_value, 
        main="Boxplot of Predicted Days on Market", col="gray")

# Actual vs. Predicted Scatter Plot
plot(expm1(unsold_properties$comparables_daysOnMarket), 
     unsold_properties$prediction_value, 
     main="Actual vs. Predicted Days on Market", 
     xlab="Actual Days", ylab="Predicted Days", col="blue", pch=16)
abline(0,1, col="red") # Ideal prediction line

# Feature importance
barplot(rf_model$variable.importance, 
        main="Feature Importance", horiz=TRUE, las=2, col="darkgreen")

# Восстановить стандартные настройки
par(mfrow=c(1,1))



unsold_properties$error <- abs(expm1(unsold_properties$comparables_daysOnMarket) - unsold_properties$prediction_value)
head(unsold_properties[order(-unsold_properties$error), ])
table(train_data$comparables_propertyType)
















