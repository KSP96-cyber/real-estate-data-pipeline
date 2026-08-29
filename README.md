# Real Estate Data Pipeline & Analysis

A data engineering and analytics project using real-world US real estate data.

The project demonstrates an end-to-end workflow from API data collection and MongoDB storage to data cleaning, financial analysis, regression modelling, and survival analysis in R.

## Project Pipeline

RentCast API → Python → MongoDB → R → Data Cleaning → Statistical Analysis

## Technologies

- Python
- MongoDB
- R
- RentCast API
- pandas
- requests
- pymongo
- mongolite
- dplyr
- ggplot2

## Data Collection

Python scripts retrieve real estate data from the RentCast API, including:

- Property records
- Property value estimates
- Market statistics
- Rental market statistics

The data is stored in a local MongoDB database for further processing and analysis.

API credentials are read from environment variables and are not stored in the repository.

## MongoDB to R

`setup_files.R` connects R to MongoDB and loads the stored collections into R data frames for analysis.

This allows the API collection process and the statistical analysis workflow to remain separate.

## Data Cleaning and Financial Analysis

`property_cleaned.R` prepares property data for analysis, including:

- Handling missing financial data
- Extracting property tax and tax assessment information
- Calculating price per square foot
- Calculating property tax rates
- Comparing tax assessments with sale prices
- Sensitivity analysis
- Exploratory visualizations

## Regression Analysis

`regression_analysis.R` explores property-market relationships and predictive modelling, including regression and Random Forest analysis.

## Survival Analysis

`survival_analysis.R` analyzes time-to-sale patterns using survival-analysis techniques.

## Project Structure

    real-estate-data-pipeline/
    ├── python/
    │   ├── data_pipeline.py
    │   ├── fetch_market_statistics.py
    │   ├── fetch_market_statistics_rental.py
    │   ├── fetch_property_records.py
    │   └── fetch_value_estimates.py
    │
    ├── r/
    │   ├── setup_files.R
    │   ├── property_cleaned.R
    │   ├── regression_analysis.R
    │   ├── survival_analysis.R
    │   └── comparables_properties.csv
    │
    └── README.md

## Purpose

This project was developed to practice building a complete real-world data workflow: collecting external API data, storing and processing it in MongoDB, cleaning and transforming data, and performing statistical and predictive analysis.