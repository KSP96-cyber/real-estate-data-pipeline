import requests
import pymongo
import time

# MongoDB Connection
client = pymongo.MongoClient("mongodb://localhost:27017/")
db = client["real_estate_db"]
collection = db["ValueEstimates"]

# API Configuration
API_KEY = "YOUR_RENTCAST_API_KEY"
BASE_URL = "https://api.rentcast.io/v1/avm/value"

# Define multiple locations and property types to fetch diverse data
property_list = [
    {"latitude": 34.0522, "longitude": -118.2437, "propertyType": "Condo", "bedrooms": 2, "bathrooms": 1, "squareFootage": 1200},
    {"latitude": 40.7128, "longitude": -74.0060, "propertyType": "Single Family", "bedrooms": 3, "bathrooms": 2, "squareFootage": 1800},
    {"latitude": 41.8781, "longitude": -87.6298, "propertyType": "Multi-Family", "bedrooms": 4, "bathrooms": 2, "squareFootage": 2400},
    {"latitude": 47.6062, "longitude": -122.3321, "propertyType": "Townhouse", "bedrooms": 2, "bathrooms": 2, "squareFootage": 1500},
]

# Function to fetch value estimates
def fetch_value_estimates():
    for property_info in property_list:
        for days_old in [30, 90, 180, 365]:  # Fetch different market conditions
            params = {
                "latitude": property_info["latitude"],
                "longitude": property_info["longitude"],
                "propertyType": property_info["propertyType"],
                "bedrooms": property_info["bedrooms"],
                "bathrooms": property_info["bathrooms"],
                "squareFootage": property_info["squareFootage"],
                "daysOld": days_old,
                "compCount": 25,  # Maximize comparable properties
                "maxRadius": 10,  # Fetch comparables within a 5-mile radius
            }

            headers = {"accept": "application/json", "X-Api-Key": API_KEY}
            print(f"🔍 Fetching: {params}")

            response = requests.get(BASE_URL, params=params, headers=headers)

            if response.status_code == 200:
                data = response.json()
                
                # Check for duplicates before inserting
                if not collection.find_one({"latitude": params["latitude"], "longitude": params["longitude"], "daysOld": days_old}):
                    collection.insert_one(data)
                    print("✅ Successfully saved value estimate data.")
                else:
                    print("🔄 Duplicate data detected, skipping insert.")
                
            else:
                print(f"❌ Failed to fetch: {response.status_code}")
                print(f"Response: {response.text}")

            time.sleep(1)  # Prevent exceeding API rate limits

# Run the script
if __name__ == "__main__":
    fetch_value_estimates()

