import requests
import pandas as pd
from time import sleep

BASE_URL = "https://data.austintexas.gov/resource/fdj4-gpfu.json"

select_cols = [
    "incident_report_number",
    "occ_date_time",
    "occ_date",
    "occ_time",
    "family_violence",
    "crime_type",
    "ucr_category",
    "category_description",
    "council_district",
    "sector",
    "district",
    "location_type",
    "clearance_status"
]

all_rows = []
limit = 50000
offset = 0

where_clause = (
    "occ_date between '2025-01-01T00:00:00' and '2025-12-31T23:59:59'"
)

while True:
    params = {
        "$select": ",".join(select_cols),
        "$where": where_clause,
        "$limit": limit,
        "$offset": offset,
        "$order": "occ_date_time ASC"
    }

    r = requests.get(BASE_URL, params=params, timeout=60)
    r.raise_for_status()
    batch = r.json()

    if not batch:
        break

    all_rows.extend(batch)
    print(f"Pulled {len(batch)} rows; total so far = {len(all_rows)}")
    offset += limit
    sleep(0.2)

df = pd.DataFrame(all_rows)
df.to_csv("austin_apd_crime_reports_2025.csv", index=False)

print("Saved to austin_apd_crime_reports_2025.csv")
print(df.head())
print(df.columns.tolist())
print("Total rows:", len(df))
