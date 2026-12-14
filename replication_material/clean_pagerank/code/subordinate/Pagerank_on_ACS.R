
################################################################################
# Generate ACS rankings
# August 2025
################################################################################

library(tidyverse)
library(sf)
library(tigris)
library(readr)
library(readxl)
library(reticulate)
library(corrplot)
library(purrr)
library(data.table)

options(tigris_use_cache = TRUE)


################################################################################
# Rolling 5 years
################################################################################


py$wd <- wd

# Paths

input_dir <- paste0(wd, "/data/rankings")
output_dir <- paste0(wd, "/output")
py_script <- paste0(code_dir, "/subordinate/run_acs_rolling5_pagerank.py")

# Run Python PageRank generator

use_python(python_path, required = FALSE)
reticulate::py_run_string(sprintf("wd = r'%s'", wd))
source_python(py_script)

output_dir <- paste0(wd, "/output") # undo python script change to path

# Get all rolling average files only

all_files <- list.files(input_dir, pattern = ".*_rolling5_\\d{4}_pagerank_.*\\.csv$", full.names = TRUE)


# Load and rename each file

dt_list <- list()

for (file in all_files) {
  fname <- basename(file)
  year <- str_extract(fname, "\\d{4}")
  var <- str_match(fname, "_pagerank_(.*)\\.csv$")[, 2]
  new_col <- paste0(var, "_", year)
  
  dt <- fread(file)
  setnames(dt, old = names(dt)[2], new = new_col)  # rename pagerank column
  
  # rename metro column to "metro"
  metro_col <- names(dt)[str_detect(names(dt), "metro|cbsa|GEOID")]
  setnames(dt, old = metro_col, new = "metro")
  dt[, metro := as.character(metro)]
  
  dt_list[[length(dt_list) + 1]] <- dt[, .(metro, get(new_col))]  # keep only metro + new column
  setnames(dt_list[[length(dt_list)]], old = "V2", new = new_col)
}

# Merge all data.tables by "metro"

merged_dt <- reduce(dt_list, full_join, by = "metro")

# Create rank columns (highest PageRank gets rank 1)
rank_cols <- names(merged_dt)[names(merged_dt) != "metro"]

merged_dt <- merged_dt %>%
  mutate(across(
    all_of(rank_cols),
    ~ rank(-., ties.method = "min"),
    .names = "rank_{.col}"
  ))


# Merge with CBSA names and geometry (Census July 2023 delineation)
#
# The metro codes in the ACS data are IPUMS MET2013 codes (2013 delineation).
#   Step 1: look up each code in the July 2023 CBSA list; no match -> NA
#   Step 2: for the NAs, use the 2013 -> 2023 crosswalk
#   Step 3: stop if any metro is still without a name

# "Rest of state" units created in Clean_ACS.R (STATEFIP + 100000) are not metros
merged_dt <- merged_dt %>%
  filter(as.numeric(metro) < 100000)

# Step 1: July 2023 names, matched on the CBSA code

met_names_df <- read.csv(paste0(raw_dir, "/cbsa2fipsxw.csv" ))
met_names_df <- select(met_names_df, c(cbsacode, cbsatitle)) %>%
  distinct()

met_names_df$metro <- as.character(met_names_df$cbsacode)

merged_dt <- left_join(merged_dt, select(met_names_df, metro, cbsatitle), by = "metro")
merged_dt$metro_name <- merged_dt$cbsatitle                                  # NA if the code is not in the 2023 list
merged_dt$cbsa_2023  <- ifelse(is.na(merged_dt$cbsatitle), NA, merged_dt$metro)
merged_dt <- select(merged_dt, -cbsatitle)

# Step 2: 2013 -> 2023 crosswalk for the codes that failed in step 1

cbsa_xwalk <- read.csv(paste0(code_dir, "/subordinate/cbsa_2013_to_2023_crosswalk.csv"),
                       colClasses = "character")
cbsa_xwalk$cbsa_2023[cbsa_xwalk$cbsa_2023 == ""] <- NA

xw_row  <- match(merged_dt$metro, cbsa_xwalk$cbsa_2013)
to_fill <- is.na(merged_dt$metro_name) & !is.na(xw_row)

merged_dt$metro_name[to_fill] <- cbsa_xwalk$metro_name[xw_row[to_fill]]
merged_dt$cbsa_2023[to_fill]  <- cbsa_xwalk$cbsa_2023[xw_row[to_fill]]

# Step 3: no metro may be left without a name

if (any(is.na(merged_dt$metro_name))) {
  stop("ACS metro codes with no 2023 name (add them to cbsa_2013_to_2023_crosswalk.csv): ",
       paste(merged_dt$metro[is.na(merged_dt$metro_name)], collapse = ", "))
}

merged_dt <- merged_dt %>%
  relocate(metro, metro_name) %>%
  arrange(metro)

# Geometry: 2023 CBSA boundaries, matched on the 2023 code
# (metros with no 2023 CBSA of their own are not in the map file)

metros <- core_based_statistical_areas(cb = TRUE, year = 2023) %>%
  st_transform(4326) %>%
  select(GEOID, geometry)

geo_merged <- metros %>%
  inner_join(filter(merged_dt, !is.na(cbsa_2023)), by = c("GEOID" = "cbsa_2023")) %>%
  rename(NAME = metro_name) %>%
  relocate(GEOID, NAME) %>%
  select(-metro)

merged_dt <- merged_dt %>%
  select(!matches("^industry_ _\\d{4}$|^rank_industry_ _\\d{4}$")) %>%
  select(-cbsa_2023)

# Save

write_csv(
  merged_dt %>%
    rename_with(~ str_replace_all(., c("PER" = "_individual", "HH" = "_household"))),
  file.path(output_dir, "acs_rolling5_pagerank.csv")
)

st_write(geo_merged, file.path(output_dir, "acs_rolling5_pagerank.geojson"),
         driver = "GeoJSON", delete_dsn = TRUE)


################################################################################
# Check consistency by year
################################################################################

# Identify relevant columns
flow_cols <- names(merged_dt)[str_detect(names(merged_dt), "^total_flowPER_\\d{4}$")]

# Create a wide-format table of top 20 metro names for each year
top20_table <- map(flow_cols, function(colname) {
  merged_dt %>%
    arrange(desc(.data[[colname]])) %>%
    slice_head(n = 20) %>%
    pull(metro_name)
}) %>%
  set_names(str_extract(flow_cols, "\\d{4}")) %>%  # Use years as column names
  as_tibble() %>%
  mutate(Rank = row_number()) %>%
  relocate(Rank)

write_csv(top20_table, file.path(output_dir, "acs_rolling5_top20.csv") )


# Identify relevant columns
Hisp_flow_cols <- names(merged_dt)[str_detect(names(merged_dt), "^total_flowPER_\\d{4}$")]

# Create a wide-format table of top 20 metro names for each year
Hisp_top20_table <- map(Hisp_flow_cols, function(colname) {
  merged_dt %>%
    arrange(desc(.data[[colname]])) %>%
    slice_head(n = 20) %>%
    pull(metro_name)
}) %>%
  set_names(str_extract(flow_cols, "\\d{4}")) %>%  # Use years as column names
  as_tibble() %>%
  mutate(Rank = row_number()) %>%
  relocate(Rank)
Hisp_top20_table

# Identify relevant columns
kids18_flow_cols <- names(merged_dt)[str_detect(names(merged_dt), "^kids_flow_kids_u18_\\d{4}$")]

# Create a wide-format table of top 20 metro names for each year
kids18_top20_table <- map(kids18_flow_cols, function(colname) {
  merged_dt %>%
    arrange(desc(.data[[colname]])) %>%
    slice_head(n = 20) %>%
    pull(metro_name)
}) %>%
  set_names(str_extract(flow_cols, "\\d{4}")) %>%  # Use years as column names
  as_tibble() %>%
  mutate(Rank = row_number()) %>%
  relocate(Rank)
kids18_top20_table


