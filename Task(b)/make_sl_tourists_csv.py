import pandas as pd
from pathlib import Path

# Input Excel
base_dir = Path(r"C:\Users\PC\Desktop\ABI Dataset")
excel_path = base_dir / "ABI-CIS6008-SEP-2025-Dataset" / "Question-(b)" / "All_Countries_Jan_August_2025.xlsx"

# Output CSV
out_path = base_dir / "ABI-CIS6008-SEP-2025-Dataset" / "Question-(b)" / "SL_Tourists-2025.csv"

# Read raw sheet (first sheet)
raw = pd.read_excel(excel_path, sheet_name=0, header=None)

# Header row index in this file
header_row = 2
cols = raw.iloc[header_row].tolist()

# Build dataframe from rows after header
df = raw.iloc[header_row + 1 :].copy()
df.columns = cols

# Drop empty columns
df = df.dropna(axis=1, how="all")

# Remove repeated header rows and empty rows
df = df[df["Country"].notna()]
df = df[df["Country"].astype(str).str.strip().str.lower() != "country"]

# Keep only required columns
out = df[["Country", "Total"]].copy()
out["Country"] = out["Country"].astype(str).str.strip()
out["Total"] = pd.to_numeric(out["Total"], errors="coerce")

# Drop rows with missing totals
out = out.dropna(subset=["Total"])

# Save
out.to_csv(out_path, index=False)
print(f"Saved: {out_path}")
