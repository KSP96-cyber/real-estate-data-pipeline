import requests
import pymongo
import time

# MongoDB Connection
client = pymongo.MongoClient("mongodb://localhost:27017/")
db = client["real_estate_db"]
collection = db["PropertyRecords"]

# API Configuration
API_KEY = "YOUR_RENTCAST_API_KEY"
BASE_URL = "https://api.rentcast.io/v1/properties"

# Parameters for Property Records API
city = "Los Angeles"
state = "CA"
property_type = "Condo"
bedrooms = 2
bathrooms = 1
sale_date_range = 365  # Fetch properties sold in the last 12 months
limit = 20  # Number of properties to fetch

# Function to fetch property records
def fetch_property_records():
    print(f"Fetching property records for {city}, {state} - {property_type}, {bedrooms} bed, {bathrooms} bath")
    params = {
        "city": city,
        "state": state,
        "propertyType": property_type,
        "bedrooms": bedrooms,
        "bathrooms": bathrooms,
        "saleDateRange": sale_date_range,
        "limit": limit
    }
    headers = {"accept": "application/json", "X-Api-Key": API_KEY}
    
    response = requests.get(BASE_URL, params=params, headers=headers)
    if response.status_code == 200:
        print("Response Body:", response.text)

        data = response.json()
        for property_data in data:
            collection.update_one(
                {"formattedAddress": property_data["formattedAddress"]}, 
                {"$set": property_data}, 
                upsert=True
            )
        print(f"✅ Successfully saved {len(data)} property records.")
    else:
        print(f"❌ Failed to fetch property records: {response.status_code}")
        # After response = requests.get(...)
    if response.status_code == 400:
        print(f"❌ Failed to fetch value estimates: {response.status_code}")
        print(f"Response Body: {response.text}")  # Print detailed error message
    time.sleep(1)  # To avoid hitting API rate limits
    
# Run script
if __name__ == "__main__":
    fetch_property_records()
