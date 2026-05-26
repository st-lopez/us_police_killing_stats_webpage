import pandas as pd
import time
from opencage.geocoder import OpenCageGeocode


# Your OpenCage API key (replace this with your actual API key)
API_KEY = 'cb22ee2a1af747f592b88e58420fb6e5'
# Initialize the geolocator with your API key
geocoder = OpenCageGeocode(API_KEY)




# Load the dataset
data = pd.read_csv('PoliceKillingsUS.csv', encoding='latin1')

# Create a new column with the combination of city and state
data['address'] = data['city'] + ', ' + data['state'] + ', USA'

# Get the unique combinations of city and state
df = data['address'].drop_duplicates().reset_index(drop=True)




# Function to get coordinates for a city, state pair
def get_coordinates(address):
    retries = 3  # Number of retries
    for i in range(retries):
        try:
            query = address
            result = geocoder.geocode(query)
            if result:
                print(f"{address} is done")
                return result[0]['geometry']['lat'], result[0]['geometry']['lng']
        except Exception as e:
            print(f"Error with {address}: {e} - Retrying {i+1}/{retries}")
            time.sleep(1)  # Wait 2 seconds before retrying
    return None, None

# Add latitude and longitude to the DataFrame
df['lat'], df['lng'] = zip(*df.apply(lambda row: get_coordinates(row['address']), axis=1))


# Save results to a CSV file
df.to_csv('city_coordinates.csv', index=False)

print("Coordinates added successfully!")
