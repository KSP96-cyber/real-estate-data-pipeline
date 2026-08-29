
colnames(property_df)  # Display all column names
# Rename lastSalePrice to SalePrice
property_df$SalePrice <- property_df$lastSalePrice
# Extract 2023 Property Taxes
property_df$PropertyTaxes <- property_df$propertyTaxes$`2023`$total

# Extract 2023 Tax Assessments
property_df$TaxAssessment <- property_df$taxAssessments$`2023`$value

# Find missing values in key financial columns
missing_data <- property_df[is.na(property_df$PropertyTaxes) | 
                              is.na(property_df$TaxAssessment) | 
                              is.na(property_df$SalePrice),
                            c("formattedAddress", "SalePrice", "PropertyTaxes", "TaxAssessment")]

# Display missing data
print(missing_data)
# Remove properties with missing financial data
property_df <- property_df[!is.na(property_df$PropertyTaxes) & 
                             !is.na(property_df$TaxAssessment) & 
                             !is.na(property_df$SalePrice), ]

# Confirm removal by checking the number of remaining rows
print(nrow(property_df))  # Should be less than 18 if missing data was removed

# Verify that all financial data columns are complete
sum(is.na(property_df$PropertyTaxes))   
sum(is.na(property_df$TaxAssessment))   
sum(is.na(property_df$SalePrice)) 

head(property_df[, c("formattedAddress", "SalePrice", "PropertyTaxes", "TaxAssessment")])

str(property_df)

property_cleaned <- property_df[, c("formattedAddress", "SalePrice", "PropertyTaxes", 
                                    "TaxAssessment", "bathrooms", "bedrooms", "city", 
                                    "propertyType", "squareFootage", "yearBuilt", 
                                    "lotSize", "zipCode", "zoning")]
# Reset row numbers after deletion
rownames(property_cleaned) <- NULL

write.csv(property_cleaned, "property_cleaned.csv", row.names = FALSE)
##################################################################################
library(dplyr)

# Compute Price Per Square Foot
property_cleaned <- property_cleaned %>%
  mutate(
    PricePerSqFt = SalePrice / squareFootage,
    
    # Compute Tax Rate (as a percentage of Sale Price)
    TaxRate = (PropertyTaxes / SalePrice) * 100,
    
    # Compute Assessment-to-Sale Ratio
    AssessmentToSaleRatio = (TaxAssessment / SalePrice) * 100,
    
    # Compute Market Valuation Spread
    MarketValuationSpread = SalePrice - TaxAssessment,
    
    # Compute Property Tax Burden per square foot
    PropertyTaxBurden = PropertyTaxes / squareFootage
  )

# Display Summary Statistics
summary(property_cleaned[, c("PricePerSqFt", "TaxRate", "AssessmentToSaleRatio", "MarketValuationSpread", "PropertyTaxBurden")])
colnames(property_cleaned)

# Save the financial analysis results
write.csv(property_cleaned, "financial_analysis_results.csv", row.names = FALSE)

# View Data Structure
str(property_cleaned)
##########################################################################
## Sensitive Analysis
# Step 1: Increase Property Taxes by 10% and recalculate TaxRate
property_cleaned$New_PropertyTaxes <- property_cleaned$PropertyTaxes * 1.10
property_cleaned$New_TaxRate <- (property_cleaned$New_PropertyTaxes / property_cleaned$SalePrice) * 100

# Step 2: Increase Tax Assessment by 10% and recalculate AssessmentToSaleRatio
property_cleaned$New_TaxAssessment <- property_cleaned$TaxAssessment * 1.10
property_cleaned$New_AssessmentToSaleRatio <- (property_cleaned$New_TaxAssessment / property_cleaned$SalePrice) * 100

# Step 3: View Updated Data
head(property_cleaned[, c("SalePrice", "PropertyTaxes", "TaxRate", "New_TaxRate", 
                          "TaxAssessment", "New_TaxAssessment", "AssessmentToSaleRatio", "New_AssessmentToSaleRatio")])

# Step 4: Summary Statistics for Comparison
summary(property_cleaned[, c("TaxRate", "New_TaxRate", "AssessmentToSaleRatio", "New_AssessmentToSaleRatio")])
write.csv(property_cleaned, "financial_analysis_results.csv", row.names = FALSE)
colnames(property_cleaned)
############################################################################################
library(ggplot2)


# 1. Histogram of Price per Square Foot
ggplot(property_cleaned, aes(x = PricePerSqFt)) +
  geom_histogram(binwidth = 50, fill = "steelblue", color = "black", alpha = 0.7) +
  geom_density(aes(y = ..count..), color = "red", size = 1) +  
  labs(title = "Histogram of Price per Square Foot",
       x = "Price per Square Foot ($)",
       y = "Frequency") +
  theme_minimal()

# 2. Scatter Plot of Sale Price vs. Property Tax Rate
ggplot(property_cleaned, aes(x = TaxRate, y = SalePrice)) +
  geom_point(color = "blue", alpha = 0.6) +
  geom_smooth(method = "lm", color = "red", se = FALSE) +  
  labs(title = "Scatter Plot of Sale Price vs. Property Tax Rate",
       x = "Property Tax Rate",
       y = "Sale Price ($)") +
  theme_minimal()

# 3. Box Plot of Assessment-to-Sale Ratios
ggplot(property_cleaned, aes(y = AssessmentToSaleRatio)) +
  geom_boxplot(fill = "lightblue", color = "black", outlier.color = "red", outlier.size = 2) +
  labs(title = "Box Plot of Assessment-to-Sale Ratios",
       y = "Assessment-to-Sale Ratio") +
  theme_minimal()
##################################################################
library(ggplot2)
library(dplyr)
library(car)

property_data <- read.csv("financial_analysis_results.csv")

str(property_data)
summary(property_data)

# Linear Regression Model
model <- lm(SalePrice ~ PropertyTaxes + squareFootage, data = property_data)
summary(model)



ggplot(property_data, aes(x = PropertyTaxes, y = SalePrice)) +
  geom_point(color = "blue", alpha = 0.6) +  # Точки данных
  geom_smooth(method = "lm", color = "red") +  # Линейная регрессия
  labs(title = "Regression Analysis: Sale Price vs. Property Taxes",
       x = "Property Taxes ($)",
       y = "Sale Price ($)") +
  theme_minimal()

# Variance Inflation Factor (VIF) 
vif(model)  
cor(property_data[, c("PropertyTaxes", "squareFootage", "SalePrice")])
plot(model, which = 2)  # Проверяет, нормально ли распределены ошибки
plot(model, which = 1)  # Если есть паттерн, то модель не учитывает важный фактор
























