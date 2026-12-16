# EDAV-Project-NYCRideSharePricing
This project looks for the cheapest place in each NYC borough to get picked up by an Uber or Lyft. 
We compare fare per mile across 250 pickup zones, using 12 months of trips (Oct 2025 – Sep 2026, about 244 million trips).

MAIN FINDINGS: 
Prices fall as you move away from Manhattan. Midtown and SoHo cost about $10 per mile. 
The outer edges of Queens, the Bronx and Staten Island cost about $5.
The cheapest pickup zone in each borough is at its edge: City Island (Bronx), Bellerose (Queens), Charleston/Tottenville (Staten Island), Coney Island (Brooklyn) and Inwood (Manhattan).
Weekday rush hour costs the most. In Manhattan, a weekday 5pm pickup costs about twice as much per mile as a weekend early-morning pickup.
The ranking holds up after adjusting for trip length. The cheapest zone stays the same in 4 of 5 boroughs; Queens is the exception.

DATA SOURCES: 
| Data | Source | Used For |
| High Volume For-Hire Vehicle (HVFHV) trip records | NYC TLC Trip Record Data: the 12 monthly files fhvhv_tripdata_2025-10.parquet through fhvhv_tripdata_2026-09.parquet | Fare, fees, miles, trip time, pickup zone and pickup time for every Uber and Lyft trip |
| Taxi zone lookup | NYC TLC (data/raw/taxi_zone_lookup.csv) | Zone ID -> zone name and borough |
| NYC Taxi Zones | NYC Open Data (data/raw/NYC_Taxi_Zones_20261119.csv) | Zone shapes for maps |
| Pickups and Drop-offs by Taxi Zone and Industry | NYC Open Data (data/raw/Pickups_and_Drop-offs_by_Taxi_Zone_and_Industry_20261119.csv) | Monthly trip counts by zone |

We used one .parquet file per month of data from October 2025 to September 2026. The filenames are structured as follows: fhvhv_tripdata_2025-10.parquet

On the TLC page these are listed as "High Volume For-Hire Vehicle Trip Records (PARQUET)" under each month. The script downloads them from https://d37ci6vzurychx.cloudfront.net/trip-data/fhvhv_tripdata_YYYY-MM.parquet.

The raw trip files are not in this repo: each month is about 400–500 MB. R/build_rideshare_with_miles.R downloads them again.

REPRODUCTION INSTRUCTIONS:
1. Open EDAV-Project-NYCRideSharePricing.Rproj in RStudio. All paths are relative to the project folder.
2. Install the packages: tidyverse, arrow, sf, scales, leaflet, htmlwidgets, geojsonsf.
3. Run the scripts in this order:

| Step | Script | Description | Output | 
|  1   | R/build_rideshare_with_miles.R | Downloads each month of TLC trips, cleans, summarizes, then deletes the raw file. NOTE: This is slow because it is about 6GB of downloads. | data/final/monthly_summaries/*.parquet, data/final/rideshare_clean_miles.parquet |
|  2   | 	R/clean_data.R | 	Cleans the zone lookup, zone shapes and demand data, then joins them to the trip summary | data/final/rideshare_merged.parquet, data/final/taxi_zones.rds, data/final/monthly_demand.parquet |
|  3   | R/eda.R | 	Builds the zone summaries and makes every figure | Everything in figures/

DATA CLEANING: 
- Speed: Each monthly file is opened with arrow::open_dataset(), so it is never fully loaded into memory
- Drop impossible trips: We keep trips of 0–100 miles and 0–4 hours with a base fare above $0 and a known pickup zone
- Rider price = base fare + tolls + black car fund + sales tax + congestion surcharge + airport fee + congestion pricing (CBD) fee. Tips are excluded. Missing fee values are set to $0
- Summarize: One row = year × month × pickup zone × pickup hour × weekday or weekend, with totals for trips, fare, miles and time
- Filter zones (in R/eda.R): Remove the airports (Newark, JFK, LaGuardia), which add an airport fee, and zones with fewer than about 1,000 trips a month
- Fare per mile = total rider price ÷ total trip miles for a zone

REPOSITORY STRUCTURE: 
├── EDAV-Project-NYCRideSharePricing.Rproj   RStudio project; open this first
├── README.md
├── Pradhan_Grossman_EDAV_Final_Report.pdf  Findings report
├── R/
│   ├── build_rideshare_with_miles.R   Step 1: download, clean and summarize TLC trips
│   ├── clean_data.R                   Step 2: clean and join zones, shapes and demand
│   ├── eda.R                          Step 3: zone summaries and all figures
│   ├── analyze_fares.R                (empty)
│   └── archive/                       Earlier pipeline, not used for the final results
│       ├── get_fares.R                Old version: downloaded 2020–2026 base fares with DuckDB
│       ├── summarize_fares.R          Old version: combined the monthly CSVs from get_fares.R
│       └── map.R                      (empty)
├── app.R                              (empty)
├── notebooks/
│   └── exploration.qmd                (empty)
├── data/
│   ├── raw/                           Small source files (zone lookup, zone shapes, demand)
│   └── final/                         Cleaned data used by eda.R
└── figures/                           All plots and summary tables

DATA FILES: located in data/final/
| File | Made By (Step in 'Reproduction Instructions') | What it holds | 
| monthly_summaries/summary_YYYY-MM.parquet | Step 1 | 	One summary per month, Oct 2025 – Sep 2026 | 
| rideshare_clean_miles.parquet | Step 1 | 	All 12 monthly summaries combined, with average fare, fare per mile and average miles | 
| rideshare_merged.parquet | Step 2 | The trip summary joined to zone names and boroughs. This is the main analysis file. | 
| taxi_zones.rds | Step 2 | Zone shapes (sf object) for the maps | 
| monthly_demand.parquet | Step 2 |	Monthly pickups and drop-offs by zone and industry | 
| rideshare_clean.parquet | Earlier pipeline | Older summary of base fares without miles; not used by the current scripts | 

FIGURES: located in figures/
All figures are made by R/eda.R. The section number is the comment header in the script.
| File | eda.R section | Description | 
| 01_annual_fares.png | 2 | Average fare by year | 
| 02_monthly_fares.png | 3 | Monthly fare trend | 
| 03_hourly_fares.png | 4 | Average fare by pickup hour | 
| 04_weekday_weekend.png | 5 | Weekday vs. weekend fares | 
| 05_zone_rankings.png | 6 | Cheapest and most expensive zones by average fare (not per mile) | 
| 06_volume_vs_fare.png | 7 | Trip volume vs. average fare per zone | 
| 07_nyc_fare_heatmap.png | 8 | Map of average base fare by pickup zone | 
| annual_fares.png, pickup_zone_fares.png | None | Drafts from earlier pipeline, not made by current scripts | 
| 08_miles_vs_fare.png | 9 | Average fare vs. average trip miles per zone. Longer trips cost more, which is why we use fare per mile. | 
| 09_fare_per_mile_by_borough.png | 10 | Distribution of fare per mile across zones in each borough (box plot with points) | 
| 10_cheapest_by_borough.png | 11 | Dot plot of the 5 cheapest and 5 priciest zones in each borough, by fare per mile | 
| 11_fare_per_mile_map.png | 12 | Map of fare per mile by pickup zone. Prices fall from Manhattan outward. Gray = airports or zones with too few trips. | 
| 12_hour_heatmap.png | 13 | Heatmap of fare per mile by pickup hour × weekday or weekend, one panel per borough | 
| 13_cheapest_distance_adjusted.png | 14 | Robustness check: the 5 cheapest zones per borough after adjusting for trip length (residuals from lm(avg_fare ~ avg_miles)) | 

TABLES: located in figures/
All tables are made by R/eda.R. The section number is the comment header in the script.
| File | eda.R section | Description | 
| cheapest_per_borough.csv | 11 | Cheapest zone in each borough, with fare per mile, average fare and average miles | 
| cheapest_distance_adjusted.csv | 14 | Cheapest zone per borough by fare per mile vs. after adjusting for trip length, with the Spearman rank agreement | 
| borough_cheapest_priciest | 16 | Cheapest and priciest neighborhood per borough by fair per mile after adjusting for trip length |

LIMITATIONS: 
- Fare per mile favors long trips, because the fixed base fare is spread over more miles. Section 14 of eda.R checks this
- Tips and surge pricing are not in the data
- Pickup zone only: we do not look at where trips end
- One year (Oct 2025 – Sep 2026), entirely after congestion pricing started