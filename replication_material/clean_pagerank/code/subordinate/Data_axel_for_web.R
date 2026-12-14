library(tidyverse)
library(sf)
library(tigris)
options(tigris_use_cache = TRUE)

# === File paths ===
crosswalk_path <- file.path(wd, "data/raw/mast_tract_to_district_crosswalk.csv")
pagerank_path  <- file.path(wd, "data/rankings/pagerank_data_axle_all_nbhd_2019_2023.csv")
output_dir     <- file.path(wd, "output")

# === Load crosswalk ===
crosswalk <- read_csv(
  crosswalk_path,
  col_types = cols(
    geoid10 = col_character(),
    district_id = col_double(),
    .default = col_guess()
  )
) %>%
  mutate(
    GEOID = sub("^0+", "", geoid10),
    district_id = as.integer(district_id)
  )

# === Load national PageRank data ===
pagerank_df <- read_csv(pagerank_path, show_col_types = FALSE) %>%
  rename(eigen = rank) %>%
  mutate(district_id = as.integer(district_id)) %>%
  arrange(desc(eigen)) %>%
  mutate(rank = rank(-eigen, ties.method = "min"))

# === Load all tract geometries (nationwide) ===
message("→ Loading all US tracts...")
tracts_us <- tracts(cb = TRUE, year = 2019) %>%
  st_transform(4326) %>%
  mutate(GEOID = sub("^0+", "", as.character(GEOID)))

# === Merge with crosswalk ===
message("→ Merging with crosswalk...")
tracts_with_district <- tracts_us %>%
  left_join(crosswalk, by = "GEOID") %>%
  filter(!is.na(district_id))

# === Dissolve to district level ===
message("→ Dissolving geometries to districts...")
districts <- tracts_with_district %>%
  group_by(district_id) %>%
  summarize(geometry = st_union(geometry), .groups = "drop") %>%
  st_as_sf()

# === Merge with national PageRank ===
message("→ Joining with PageRank data...")
merged <- inner_join(districts, pagerank_df, by = "district_id")

cat(glue::glue("✔ {nrow(merged)} of {nrow(pagerank_df)} districts successfully matched.\n"))

# === Export ===
st_write(merged, file.path(output_dir, "axel_national.geojson"), delete_dsn = TRUE)
write_csv(st_drop_geometry(merged), file.path(output_dir, "axel_national.csv"))

# === Optional plot ===
ggplot(merged) +
  geom_sf(aes(fill = rank), color = NA) +
  scale_fill_viridis_c(option = "plasma", direction = -1, na.value = "grey80") +
  labs(title = "National Neighborhood PageRank (Data Axel)", fill = "Rank") +
  theme_minimal()
