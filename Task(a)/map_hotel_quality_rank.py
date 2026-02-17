import pandas as pd

# Input CSV (original stays unchanged)
path = r"ABI-CIS6008-SEP-2025-Dataset\Question-(a)\HOTELS_2025.csv"

# Read data
df = pd.read_csv(path)

# Map low/medium/high -> 0/1/2
mapping = {"low": 0, "medium": 1, "high": 2}

# Replace values in the same column position (order unchanged)
df["HotelQualityRank"] = (
    df["HotelQualityRank"].astype(str).str.strip().str.lower().map(mapping)
)

# Check for unexpected values
bad = df[df["HotelQualityRank"].isna()]["HotelQualityRank"].unique()
if len(bad) > 0:
    print("Unmapped values:", bad)

# Output CSV (numeric version)
out_path = r"ABI-CIS6008-SEP-2025-Dataset\Question-(a)\HOTELS_2025.csv"
df.to_csv(out_path, index=False)
print("saved:", out_path)
