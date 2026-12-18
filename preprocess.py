import json
import os
from numpy import float64
import pandas as pd
import geopandas as gpd
from shapely.geometry import Point
import requests
from pathlib import Path

UPPER_LIMIT = 10000
LOWER_LIMIT = 0
YEAR_UPPER_LIMIT = 2030
YEAR_LOWER_LIMIT = 1900

output_directory = Path("./GIS_INPUT_FILES")

#response = requests.get("https://rentalregistry.ca/api/v1/housings/45.699301402668424,-73.462597429541,45.390018221593814,-73.98892860629882")

# Open JSON, create dataframe
with open("housing.json") as fp:
    data = json.load(fp)
    housing = data["data"]["housings"]
housing_df = pd.DataFrame(housing)

# convert columns
housing_df['price'] = pd.to_numeric(housing_df['price'], errors="coerce")
housing_df["number_of_closed_room"] = pd.to_numeric(housing_df["number_of_closed_room"], errors="coerce")
housing_df["year"] = pd.to_numeric(housing_df["year"], errors="coerce")
housing_df.to_csv("raw/housing.csv")

print(f"Rents over {UPPER_LIMIT} threshold: ", len(housing_df[housing_df.price > UPPER_LIMIT]))
print(f"Rents below {LOWER_LIMIT} threshold: ", len(housing_df[housing_df.price < LOWER_LIMIT]))

print(f"Rents over half {UPPER_LIMIT} ({UPPER_LIMIT//2}) threshold: ", len(housing_df[housing_df.price > UPPER_LIMIT//2]))

# Filter
housing_df = housing_df.drop(housing_df[(housing_df.price <= LOWER_LIMIT) | (housing_df.price > UPPER_LIMIT)].index)
housing_df = housing_df.drop(housing_df[(housing_df.year < YEAR_LOWER_LIMIT) | (housing_df.year > YEAR_UPPER_LIMIT)].index)


# Drop unused columns
housing_df = housing_df.drop(columns = [
    "heating_included",
    "electricity_included",
    "gaz_included",
    "appliance_included",
    "appliance_selected",
    "furnishing_included",
    "parking_included",
    "indoor_parking",
    "outdoor_parking",
    "external_access",
    "type_access",
    "animal_allowed"
    ])


# refrigerator;oven;dishwasher;microwave;washer;dryer

geometry = [Point(xy) for xy in zip( housing_df.longitude,housing_df.latitude,)]
repeat_df = housing_df[housing_df.duplicated(subset=["address_slug"], keep=False)]

housing_df.to_csv(output_directory / "housing_filtered.csv")
repeat_df.to_csv(output_directory / "repeated_housing.csv")

gdf = gpd.GeoDataFrame(data=housing_df, crs="EPSG:4326", geometry=geometry)
os.makedirs(output_directory / "housing_filtered", exist_ok=True)
gdf.to_file(output_directory / "housing_filtered" / 'housing_filtered.shp')
gdf.to_file(output_directory / "housing_filtered" / 'housing_filtered.geojson')


gdf = gpd.GeoDataFrame(data=repeat_df, crs="EPSG:4326", geometry=[Point(xy) for xy in zip( repeat_df.longitude,repeat_df.latitude,)])
os.makedirs(output_directory / "housing_repeat", exist_ok=True)
gdf.to_file(output_directory / "housing_repeat" / 'housing_filtered.shp')
gdf.to_file(output_directory / "housing_repeat" / 'housing_filtered.geojson')


