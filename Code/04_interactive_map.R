## Part 4: Interactive Map Data_________________________________________________

# This script:
## 1) Calculates metro-wide comparison values for the popups (official median income,
##    population-weighted averages, household-weighted car-free share)
## 2) Prepares the fields each tract popup needs (travel mode, distance, nearby counts, priority score)
## 3) Builds a mask that fades everything outside the metro area

# Inputs:
## Output/site_df.rds                       tracts with tiers and priority scores (from script 03)
## Output/banks_sf.rds                      bank branch points (from script 01)
## Output/cu_sf.rds                         credit union branch points (from script 01)
## Output/afs_sf.rds                        pawnshop and check casher points (from script 01)
## Output/cbsa.rds                          CBSA boundary (from script 01)
## APIs: Census ACS 2019-2023 (B19013, metro median household income)
## API key stored in .Renviron: CENSUS_API_KEY

# Outputs (read by the web map in docs/):
## docs/data/tracts.geojson                 tract shapes with tier, score, and popup fields
## docs/data/banks.geojson                  bank and credit union points
## docs/data/afs.geojson                    pawnshop and check casher points
## docs/data/cbsa.geojson                   dashed metro boundary outline
## docs/data/mask.geojson                   fade everything outside the metro
## docs/data/metro.json                     metro comparison values and the starting map view
## Versions/package_versions_04.csv         package versions used in this script

# The web map itself is in docs/ (index.html, css/style.css, js/map.js)

# Note: the info card text in docs/index.html (Key Findings, regression table) is manually written.
## If scripts 02 or 03 are rerun and results change via APIs, update those numbers to match.



# Setup_________________________________________________________________________

# libraries
if (!requireNamespace("here", quietly = TRUE)) install.packages("here")
if (!requireNamespace("jsonlite", quietly = TRUE)) install.packages("jsonlite")
if (!requireNamespace("sf", quietly = TRUE)) install.packages("sf")
if (!requireNamespace("tidycensus", quietly = TRUE)) install.packages("tidycensus")
if (!requireNamespace("tidyverse", quietly = TRUE)) install.packages("tidyverse")
if (!requireNamespace("tigris", quietly = TRUE)) install.packages("tigris")
if (!requireNamespace("servr", quietly = TRUE)) install.packages("servr")

library(here)             # for building file paths from the project root
library(jsonlite)         # for writing metro values as JSON
library(sf)               # for spatial analysis and GeoJSON export
library(tidycensus)       # for Census API (metro median income)
library(tidyverse)        # for data manipulation


# set environment
here::i_am("Code/04_interactive_map.R")
list.files(here::here())                                                        # check project folders


# This script needs your own API Keys. They are stored in .Renviron on your computer.
## 1) Get a free Census API key: https://api.census.gov/data/key_signup.html
## 2) Run "usethis::edit_r_environ()" to open your .Renviron file
## 3) Add this line with your own keys, then save and restart R:
##      CENSUS_API_KEY=your_census_key
## 4) Check: "Sys.getenv("CENSUS_API_KEY")" should print your key




# set API keys (opens .Renviron if any key hasn't been set up yet)
keys <- "CENSUS_API_KEY"                                                        # Census API (ACS, TIGER)

# keys that are empty or not set
missing_keys <- keys[Sys.getenv(keys) == ""] 

if (length(missing_keys) > 0) {
  usethis::edit_r_environ()                                                     # open .Renviron to add keys
  stop("Missing API keys: ", paste(missing_keys, collapse = ", "),
       ". Add them to .Renviron, save, restart R, then rerun this script.")
}

census_api_key(Sys.getenv("CENSUS_API_KEY"))


# check that input files are in place
input_files <- here::here("Output", c("site_df.rds", "banks_sf.rds", "cu_sf.rds",
                                      "afs_sf.rds", "cbsa.rds"))
missing_files <- input_files[!file.exists(input_files)]

if (length(missing_files) > 0) {
  stop("Missing input files:\n", paste(missing_files, collapse = "\n"),
       "\nRun scripts 01 to 03 first.")
}


# read inputs
site_df       <- readRDS(here::here("Output", "site_df.rds"))                   # tracts with tiers and scores (from script 03)
banks_sf      <- readRDS(here::here("Output", "banks_sf.rds"))                  # bank points (from script 01)
cu_sf         <- readRDS(here::here("Output", "cu_sf.rds"))                     # credit union points (from script 01)
afs_sf        <- readRDS(here::here("Output", "afs_sf.rds"))                    # pawnshop and check casher points (from script 01)
cbsa_boundary <- readRDS(here::here("Output", "cbsa.rds"))                      # CBSA boundary (from script 01)



# Metro Comparison Values_______________________________________________________

# official metro median household income (medians can't be averaged from tracts)
metro_income <- get_acs(geography = "cbsa",
                        variables = "B19013_001",                               # median household income (2023 dollars), official CBSA value
                        year = 2023,
                        survey = "acs5") %>%
  filter(GEOID == "35620") %>%                                                  # NY metro CBSA
  pull(estimate)                                                                # extract the number

metro_income                                                                    # $97,334


# metro averages for the popup (population-weighted)
# e.g. metro poverty % = (people in poverty in every tract, added up) / (people in every tract, added up)
metro <- site_df %>%
  st_drop_geometry() %>%
  summarise(across(c(poverty_pct, bach_or_higher_pct, black_pct, hispanic_pct,
                     asian_pct, foreign_born_pct, renter_pct, public_transit_pct),
                   ~ weighted.mean(.x, total_population, na.rm = TRUE)))        # .x = each column


# metro share of car-free households (household-weighted)
metro_car_free <- site_df %>%
  st_drop_geometry() %>%
  summarise(x = weighted.mean(pct_no_vehicle, households, na.rm = TRUE)) %>%
  pull(x)                                                                       # extract the number

metro_car_free                                                                  # about 31%



# Tract Fields (Map and Popups)_________________________________________________

# county names from GEOID (5-digit state + county FIPS), for the popup header
county_lookup <- tigris::fips_codes %>%
  transmute(cfips = paste0(state_code, county_code),                            # e.g. 36 + 081 = 36081
            county = paste0(county, ", ", state))                               # e.g. Queens County, NY


map_df <- site_df %>%
  mutate(
    # shorter tier labels (dplyr:: avoids car package's recode())
    tier = dplyr::recode(tier,
                         "Tier 1: Banking Desert" = "Banking Desert",
                         "Tier 2: AFS Majority"   = "AFS Majority"),

    # priority score classes (fixed quarters); served tracts have no score (NA)
    score_class = as.character(cut(score,
                                   breaks = c(0, 0.25, 0.50, 0.75, 1),
                                   labels = c("Low", "Moderate", "High", "Very High"),
                                   include.lowest = TRUE)),                     # include a score of exactly 0

    # how the nearest-bank distance was measured: walking network, driving network, or straight-line
    dist_mode = case_when(
      is.infinite(access_dist_m) ~ "straight",                                  # no route found
      use_walk                   ~ "walk",                                      # urban: walking network
      use_drive                  ~ "drive",                                     # suburban: driving network
      TRUE                       ~ "straight"                                   # fallback tracts
    ),
    dist_m   = round(if_else(is.infinite(access_dist_m), dist_bank_m, access_dist_m)), # meters shown in the popup
    trip_min = if_else(dist_mode == "straight", NA_real_, round(tier_min)),     # walk or drive minutes (none for straight-line)

    # what "nearby" means for the counts, by tract type
    count_scope = case_when(
      use_walk ~ "within 15-min walk",                                          # urban: walking network
      dense    ~ "within 1.25 km",                                              # urban fallback: straight-line
      TRUE     ~ "in tract"                                                     # suburban: inside the tract
    ),

    # flag tracts within 1.5 minutes of the 15-minute cutoff (1 = yes)
    near = as.integer(is.finite(tier_min) & abs(tier_min - 15) <= 1.5),

    area_type = tools::toTitleCase(area_type),                                  # urban -> Urban
    top10     = as.integer(top10),                                              # TRUE/FALSE -> 1/0 for GeoJSON
    score     = round(score, 2),
    cfips     = substr(GEOID, 1, 5)                                             # county FIPS from GEOID
  ) %>%
  left_join(county_lookup, by = "cfips") %>%                                    # add county name
  mutate(across(c(pct_no_vehicle, poverty_pct, bach_or_higher_pct, black_pct, hispanic_pct,
                  asian_pct, foreign_born_pct, renter_pct, public_transit_pct),
                ~ round(.x, 1))) %>%                                            # 1 decimal is all the popup shows (smaller file)
  select(GEOID, county, tier, area_type, near,                                  # keep only what the map needs
         dist_mode, dist_m, trip_min, banks_near, afs_near, count_scope,
         score, score_class, top10,
         total_population, med_income, pct_no_vehicle, poverty_pct, bach_or_higher_pct,
         black_pct, hispanic_pct, asian_pct, foreign_born_pct, renter_pct, public_transit_pct)



# convert EPSG 26918 (meters) to longitude/latitude (EPSG 4326) for the web map
tracts_web <- map_df %>%
  st_transform(4326)



# Points, Outline, and Mask_____________________________________________________

# points limited to the CBSA (filter in 26918, then convert to 4326); geometry only
banks_web <- bind_rows(banks_sf %>% select(geometry), cu_sf %>% select(geometry)) %>%  # banks + credit unions
  st_filter(cbsa_boundary) %>%
  st_transform(4326)

afs_web <- afs_sf %>%
  select(geometry) %>%                                                          # pawnshops + check cashers
  st_filter(cbsa_boundary) %>%
  st_transform(4326)

# CBSA outline
cbsa_web <- cbsa_boundary %>%
  select(geometry) %>%
  st_simplify(dTolerance = 20, preserveTopology = TRUE) %>%                     # outline only
  st_transform(4326)

# mask: fade everything outside the CBSA
sf::sf_use_s2(FALSE)                                                            # flat geometry: treat the map like a sheet of paper (s2 treats the Earth as a sphere)
outer <- st_as_sfc(st_bbox(c(xmin = -180, ymin = -85, xmax = 180, ymax = 85),   # a rectangle covering the whole world
                           crs = 4326))
mask_web <- st_sf(geometry = st_difference(outer, st_union(cbsa_web)))          # the world rectangle minus the CBSA
sf::sf_use_s2(TRUE)                                                             # switch spherical geometry back on



# Export________________________________________________________________________

data_dir <- here::here("docs", "data")
dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)                    # create docs/data if it doesn't exist

# write one GeoJSON file; 5 decimal places ≈ 1 m
write_geojson <- function(x, name) {
  st_write(x, file.path(data_dir, paste0(name, ".geojson")),
           driver = "GeoJSON",
           delete_dsn = TRUE, quiet = TRUE)
}

write_geojson(tracts_web, "tracts")
write_geojson(banks_web,  "banks")
write_geojson(afs_web,    "afs")
write_geojson(cbsa_web,   "cbsa")
write_geojson(mask_web,   "mask")


# starting view: the five NYC boroughs
nyc_bounds <- tracts_web %>%
  filter(substr(GEOID, 1, 5) %in% c("36005", "36047", "36061", "36081", "36085")) %>%
  st_bbox() %>%
  as.numeric() %>%
  round(5)

# metro values for the popups, plus the starting view
write_json(c(list(income = metro_income,
                  car_free = round(metro_car_free, 1)),
             as.list(round(metro, 1)),                                          # poverty_pct...
             list(nyc_bounds = nyc_bounds)),
           file.path(data_dir, "metro.json"),
           auto_unbox = TRUE, pretty = TRUE)


# check file sizes (MB)
round(file.size(list.files(data_dir, full.names = TRUE)) / 1e6, 2)


# record package versions used in this script
dir.create(here::here("Versions"), showWarnings = FALSE)                        # create Versions folder if it doesn't exist

pkgs <- c("here", "jsonlite", "sf", "tidycensus", "tidyverse", "tigris")

versions <- tibble(package = pkgs,
                   version = map_chr(pkgs, ~ as.character(packageVersion(.x)))) # for each package (.x), get its installed version as text

write_csv(versions, here::here("Versions", "package_versions_04.csv"))
