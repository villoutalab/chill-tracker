"""Build web/assets/places.json: ZIP codes and place names of the tracker's region,
for the "Find nearest" box on the page.

Usage: python3 -I tools/build_places.py <zcta_dir> <zip_names.csv> <out.json>

  zcta_dir       folder with the three state files of
                 https://github.com/OpenDataDE/State-zip-code-GeoJSON
                 (ri_..., ct_..., ma_..._zip_codes_geo.min.json): U.S. Census Bureau 2010
                 ZIP Code Tabulation Areas. Only each area's internal point is used.
  zip_names.csv  all_us_zipcodes.csv of https://github.com/midwire/free_zipcode_data
                 (GeoNames postal codes, CC BY). Only the ZIP -> post-office name link is
                 used; its coordinates are not (several are kilometres off).

A place name gets the mean internal point of its ZIP code areas. Rhode Island towns that
have no post office of their own name get the villages listed in TOWN_VILLAGES.
"""
import csv
import glob
import json
import os
import sys

zcta_dir, names_csv, out = sys.argv[1], sys.argv[2], sys.argv[3]
LON0, LON1, LAT0, LAT1 = -72.75, -70.45, 40.95, 42.55      # the page's map
STATE = {"44": "RI", "09": "CT", "25": "MA"}

zips = {}
for path in sorted(glob.glob(os.path.join(zcta_dir, "*_zip_codes_geo.min.json"))):
    for f in json.load(open(path, encoding="utf-8"))["features"]:
        p = f["properties"]
        lat, lon = float(p["INTPTLAT10"]), float(p["INTPTLON10"])
        if LON0 <= lon <= LON1 and LAT0 <= lat <= LAT1:
            zips[p["ZCTA5CE10"]] = (lat, lon, STATE.get(p["STATEFP10"], ""))

groups = {}
for r in csv.DictReader(open(names_csv, encoding="utf-8")):
    z = r["code"]
    if z in zips and r["state"] == zips[z][2] and r["city"].strip():
        groups.setdefault((r["city"].strip(), r["state"]), []).append(z)

TOWN_VILLAGES = {
    ("South Kingstown", "RI"): ["Wakefield", "Kingston", "Peace Dale", "West Kingston"],
    ("Burrillville", "RI"): ["Harrisville", "Pascoag", "Mapleville", "Oakland", "Glendale"],
    ("Glocester", "RI"): ["Chepachet", "Harmony"],
    ("Scituate", "RI"): ["North Scituate", "Hope", "Clayville"],
    ("Richmond", "RI"): ["Wyoming", "Carolina", "Shannock", "Kenyon", "Wood River Junction"],
    ("New Shoreham", "RI"): ["Block Island"],
}
for (town, st), villages in TOWN_VILLAGES.items():
    zs = [z for v in villages for z in groups.get((v, st), [])]
    if zs and (town, st) not in groups:
        groups[(town, st)] = zs

towns = []
for (name, st), zs in sorted(groups.items(), key=lambda kv: (kv[0][1] != "RI", kv[0][1], kv[0][0])):
    lat = sum(zips[z][0] for z in zs) / len(zs)
    lon = sum(zips[z][1] for z in zs) / len(zs)
    towns.append([name, st, round(lat, 3), round(lon, 3)])

doc = {
    "note": "ZIP code areas: U.S. Census Bureau, 2010 ZCTA internal points. Place names: GeoNames postal codes (CC BY). Built by tools/build_places.py.",
    "zips": {z: [round(v[0], 3), round(v[1], 3)] for z, v in sorted(zips.items())},
    "towns": towns,
}
with open(out, "w", encoding="utf-8") as f:
    json.dump(doc, f, separators=(",", ":"), ensure_ascii=False)
print(len(zips), "ZIP code areas,", len(towns), "place names,", os.path.getsize(out), "bytes")
for probe in [("Westerly", "RI"), ("Foster", "RI"), ("South Kingstown", "RI"), ("Scituate", "RI"), ("Burrillville", "RI"), ("Richmond", "RI"), ("Willimantic", "CT"), ("New Bedford", "MA"), ("Worcester", "MA")]:
    print(probe, [t for t in towns if (t[0], t[1]) == probe])
dup = {}
for t in towns: dup.setdefault(t[0], []).append(t[1])
print("names in more than one state:", sorted(k for k, v in dup.items() if len(v) > 1))
