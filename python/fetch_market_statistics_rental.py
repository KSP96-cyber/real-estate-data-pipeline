import requests
import pymongo
import time

# MongoDB Connection
client = pymongo.MongoClient("mongodb://localhost:27017/")
db = client["real_estate_db"]
collection = db["MarketStatisticsRent"]

# API Configuration
API_KEY = "YOUR_RENTCAST_API_KEY"
BASE_URL = "https://api.rentcast.io/v1/markets"

# Parameters for Market Statistics API
zip_code = "98101"
data_type = "Rental"  # Fetch sale market statistics
history_range = 12  # Retrieve last 12 months of data

# Function to fetch market statistics
def fetch_market_statistics():
    print(f"Fetching market statistics for ZIP {zip_code}")
    params = {
        "zipCode": zip_code,
        "dataType": data_type,
        "historyRange": history_range
    }
    headers = {"accept": "application/json", "X-Api-Key": API_KEY}
    
    response = requests.get(BASE_URL, params=params, headers=headers)
    if response.status_code == 200:
        data = response.json()
        collection.update_one(
            {"zipCode": zip_code}, 
            {"$set": data}, 
            upsert=True
        )
        print(f"✅ Successfully saved market statistics for ZIP {zip_code}")
    else:
        print(f"❌ Failed to fetch market statistics: {response.status_code}")
    
    time.sleep(1)  # To avoid hitting API rate limits

# Run script
if __name__ == "__main__":
    fetch_market_statistics()