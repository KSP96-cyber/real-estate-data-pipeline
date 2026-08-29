library(mongolite)
library(jsonlite)



# Подключение к коллекциям в MongoDB
market_stats <- mongo(collection = "MarketStatistics", db = "real_estate_db", url = "mongodb://localhost:27017")
property_records <- mongo(collection = "PropertyRecords", db = "real_estate_db", url = "mongodb://localhost:27017")
value_estimates <- mongo(collection = "ValueEstimates", db = "real_estate_db", url = "mongodb://localhost:27017")
market_stats_rental <- mongo(collection = "MarketStatisticsRent", db = "real_estate_db", url = "mongodb://localhost:27017")

market_df <- market_stats$find('{}')
property_df <- property_records$find('{}')
value_df <- value_estimates$find('{}')
market_rental_df <- market_stats_rental$find('{}')

# Преобразуем загруженные данные в data frame
market_df <- as.data.frame(market_df)
property_df <- as.data.frame(property_df)
value_df <- as.data.frame(value_df)
market_rental_df <- as.data.frame(market_rental_df)

# Сохраняем их в R среде
save(market_df, file = "market_df.RData")
save(property_df, file = "property_df.RData")
save(value_df, file = "value_df.RData")
save(market_rental_df, file = "market_rental_df.RData")

# Чтобы загрузить их позже без повторного подключения к MongoDB
load("market_df.RData")
load("property_df.RData")
load("value_df.RData")
load("market_rental_df.RData")

# Вывести структуру данных
str(market_df)
str(property_df)
str(value_df)
str(market_rental_df)

head(property_df)





