import requests
import pymongo
import pandas as pd
import os
import time

# 🔌 MongoDB Connection
client = pymongo.MongoClient("mongodb://localhost:27017/")
db = client["real_estate_db"]
property_collection = db["PropertyRecords"]
estimate_collection = db["PropertyEstimates"]
housing_collection = db["housing_data"]

# 🏡 RentCast API Configuration
API_KEY = os.getenv("RENTCAST_API_KEY")
PROPERTY_TYPE = "Single Family"
BEDROOMS = 4
BATHROOMS = 2
SQUARE_FOOTAGE = 1600
COMP_COUNT = 5

# 📌 List of addresses for Property Estimates (update as needed)
addresses = [
    "5500 Grand Lake Dr, San Antonio, TX, 78244",
    "1600 Amphitheatre Pkwy, Mountain View, CA, 94043",
    "400 Broad St, Seattle, WA, 98109"
]

# 📂 CSV File Path (Update with correct path)
CSV_FILE_PATH = os.path.join(os.path.dirname(__file__), "Housing.csv")

# 🔄 Step 1: Fetch Property Estimates from RentCast
def fetch_property_estimates():
    for address in addresses:
        print(f"🔍 Fetching data for {address}")

        value_url = f"https://api.rentcast.io/v1/avm/value?address={address}&propertyType={PROPERTY_TYPE}&bedrooms={BEDROOMS}&bathrooms={BATHROOMS}&squareFootage={SQUARE_FOOTAGE}&compCount={COMP_COUNT}"
        rent_url = f"https://api.rentcast.io/v1/avm/rent/long-term?address={address}&propertyType={PROPERTY_TYPE}&bedrooms={BEDROOMS}&bathrooms={BATHROOMS}&squareFootage={SQUARE_FOOTAGE}&compCount={COMP_COUNT}"

        headers = {"accept": "application/json", "X-Api-Key": API_KEY}
        value_response = requests.get(value_url, headers=headers)
        rent_response = requests.get(rent_url, headers=headers)

        if value_response.status_code == 200 and rent_response.status_code == 200:
            value_data = value_response.json()
            rent_data = rent_response.json()

            property_data = {
                "address": address,
                "latitude": value_data.get("latitude"),
                "longitude": value_data.get("longitude"),
                "value_estimate": value_data.get("price"),
                "value_range_low": value_data.get("priceRangeLow"),
                "value_range_high": value_data.get("priceRangeHigh"),
                "rent_estimate": rent_data.get("rent"),
                "rent_range_low": rent_data.get("rentRangeLow"),
                "rent_range_high": rent_data.get("rentRangeHigh"),
                "comparables": value_data.get("comparables", []) + rent_data.get("comparables", [])
            }

            # ✅ Prevent Duplicates: Update or Insert
            estimate_collection.update_one(
                {"address": address},  
                {"$set": property_data},  
                upsert=True  
            )
            print(f"✅ Successfully saved/updated data for {address}")

        else:
            print(f"❌ Error fetching data for {address}: Value Status {value_response.status_code}, Rent Status {rent_response.status_code}")

        time.sleep(1)  # Prevent API rate limits

# 📂 Step 2: Import Housing Data from CSV to MongoDB
def import_housing_csv():
    if os.path.exists(CSV_FILE_PATH):
        print(f"📂 Importing Housing Data from {CSV_FILE_PATH}...")
        df = pd.read_csv(CSV_FILE_PATH)

        # Convert DataFrame to dictionary for MongoDB
        data = df.to_dict(orient="records")

        # Insert into MongoDB (Avoid duplicates)
        for record in data:
            housing_collection.update_one(
                {"id": record.get("id")},
                {"$set": record},
                upsert=True
            )

        print(f"✅ Successfully imported {len(data)} housing records into MongoDB.")

    else:
        print("❌ CSV file not found!")

# 🚀 Run the full Data Pipeline
def run_data_pipeline():
    print("\n🚀 Running Data Pipeline...\n")

    if API_KEY:
        fetch_property_estimates()
    else:
        print("RentCast API key not found. Skipping API request.")

    import_housing_csv()

    print("\n🎉 Data Pipeline Completed!")

# ✅ Run the pipeline
if __name__ == "__main__":
    run_data_pipeline()