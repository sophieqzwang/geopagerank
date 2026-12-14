###############################################################################
# IRS PageRank processing and summaries: metros + counties
# Output filenames include "IRS" and "11_21_2025"
###############################################################################

library(tidyverse)
library(sf)
library(corrplot)
library(tigris)
library(knitr)

options(tigris_use_cache = TRUE)

# ---------------------------------------------------------------------------
# Paths (set wd before running)
# ---------------------------------------------------------------------------
# Example:
# wd <- "G:/.shortcut-targets-by-id/1boJDCakyAAS94F5KjSRVfXd4ICmDvdRP/Measuring and Pricing Neighborhood Characteristics/clean_pagerank"

input_dir  <- file.path(wd, "data", "rankings")
output_dir <- file.path(wd, "output")

###############################################################################
# 1. COUNTY-LEVEL IRS PAGERANK
###############################################################################


irs_county <- read.csv(paste0(output_dir, "/irs_county_pagerank_combined.csv"))

irs_county <- irs_county %>%
  select(c(name, fips, state, statefp, irs_county_eigen_2001, 
           irs_county_eigen_2011, irs_county_eigen_2021, irs_county_rank_2001, 
           irs_county_rank_2011, irs_county_rank_2021))


# County label: "County, State"
irs_county <- irs_county %>%
  mutate(county_state = paste0(name, ", ", state))

# Top 50 in 2001
top_2001 <- irs_county %>%
  filter(!is.na(irs_county_rank_2001)) %>%
  arrange(irs_county_rank_2001) %>%
  slice_head(n = 50) %>%
  transmute(
    rank = row_number(),
    `2001` = county_state
  )

# Top 50 in 2011
top_2011 <- irs_county %>%
  filter(!is.na(irs_county_rank_2011)) %>%
  arrange(irs_county_rank_2011) %>%
  slice_head(n = 50) %>%
  transmute(
    rank = row_number(),
    `2011` = county_state
  )

# Top 50 in 2021
top_2021 <- irs_county %>%
  filter(!is.na(irs_county_rank_2021)) %>%
  arrange(irs_county_rank_2021) %>%
  slice_head(n = 50) %>%
  transmute(
    rank = row_number(),
    `2021` = county_state
  )

# Merge into 51×4 table: rank, 2001, 2011, 2021
top_table <- top_2001 %>%
  full_join(top_2011, by = "rank") %>%
  full_join(top_2021, by = "rank") %>%
  arrange(rank)

# Inspect
top_table

# LaTeX table for Overleaf
latex_tab <- kable(
  top_table,
  format   = "latex",
  booktabs = TRUE,
  caption  = "Top 50 counties by IRS PageRank in 2001, 2011, and 2021."
)

# Write to .tex file (adjust output_dir if needed)
writeLines(
  latex_tab,
  file.path(output_dir, "IRS_county_top50_2001_2011_2021_11_21_2025.tex")
)


###############################################################################
# 1. Correlation matrix: eigenvalues (2001, 2011, 2021)
###############################################################################

eigen_mat <- irs_county %>%
  select(irs_county_eigen_2001,
         irs_county_eigen_2011,
         irs_county_eigen_2021) %>%
  # drop rows with any missing value for these years
  tidyr::drop_na()

eigen_corr <- cor(eigen_mat, use = "pairwise.complete.obs")

# Clean labels
colnames(eigen_corr) <- c("2001", "2011", "2021")
rownames(eigen_corr) <- c("2001", "2011", "2021")

png(file = file.path(output_dir,
                     "IRS_county_corr_eigen_2001_2011_2021_11_21_2025.png"),
    width = 800, height = 700, res = 150)
corrplot(
  eigen_corr,
  method = "color",
  type   = "upper",
  tl.col = "black",
  tl.cex = 1.2,
  number.cex  = 1.1,
  addCoef.col = "white",
  title  = "Correlation of IRS County PageRank (Eigenvalues)\n2001, 2011, 2021",
  mar    = c(0, 0, 3, 0)
)
dev.off()

###############################################################################
# 2. Correlation matrix: rankings (2001, 2011, 2021)
###############################################################################

rank_mat <- irs_county %>%
  select(irs_county_rank_2001,
         irs_county_rank_2011,
         irs_county_rank_2021) %>%
  tidyr::drop_na()

rank_corr <- cor(rank_mat, use = "pairwise.complete.obs")

colnames(rank_corr) <- c("2001", "2011", "2021")
rownames(rank_corr) <- c("2001", "2011", "2021")

png(file = file.path(output_dir,
                     "IRS_county_corr_rank_2001_2011_2021_11_21_2025.png"),
    width = 800, height = 700, res = 150)
corrplot(
  rank_corr,
  method = "color",
  type   = "upper",
  tl.col = "black",
  tl.cex = 1.2,
  number.cex  = 1.1,
  addCoef.col = "white",
  title  = "Correlation of IRS County PageRanks\n2001, 2011, 2021",
  mar    = c(0, 0, 3, 0)
)
dev.off()


################################################################################
# 3. page rank vs change
################################################################################

growth <- read.csv(paste0(wd, "/data/processed/irs_Out_2021.csv"))

come <- growth %>%
  filter(FIPS_Dest != FIPS_Origin) %>%
  group_by(FIPS_Dest) %>%
  reframe(
    come = sum(irs_pop, na.rm = TRUE)
  ) %>%
  ungroup() 

go <- growth %>%
  filter(FIPS_Dest != FIPS_Origin) %>%
  group_by(FIPS_Origin) %>%
  reframe(
    go = sum(irs_pop, na.rm = TRUE)
  )   %>%
  ungroup()
names(go)[1] <- "FIPS_Dest"

growth <- full_join(come, go); rm(come, go)

growth <- growth %>%
  mutate(
    growth = (come - go) / (come + go)
  )

names(growth)[1] <- "fips"


irs_county <- full_join(irs_county, growth); rm(growth)

irs_county_bin <- irs_county %>%
  mutate(bin = ntile(irs_county_rank_2021, 20)) %>%
  group_by(bin) %>%
  reframe(
    gbin = mean(growth, na.rm = TRUE),
    rbin = mean(irs_county_rank_2021, na.rm = TRUE)
  ) %>%
  ungroup()

png(file = file.path(output_dir,
                     "IRS_county_rank_growth_2021_binscatter.png"),
    width = 800, height = 700, res = 150)

ggplot(data = irs_county_bin, aes(x = rbin, y = gbin )) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  labs(x = "County PageRank", y = "County Population Growth (% of movers)", 
       title = "PageRank and Population growth, 2021") +
  theme_minimal()

dev.off()


irs_county_bin <- irs_county %>%
  filter(irs_county_rank_2021 <= 200) %>%
  mutate(bin = ntile(irs_county_rank_2021, 20)) %>%
  group_by(bin) %>%
  reframe(
    gbin = mean(growth, na.rm = TRUE),
    rbin = mean(irs_county_rank_2021, na.rm = TRUE)
  ) %>%
  ungroup()

png(file = file.path(output_dir,
                     "IRS_county_rank_growth_2021_top_200_binscatter.png"),
    width = 800, height = 700, res = 150)

ggplot(data = irs_county_bin, aes(x = rbin, y = gbin )) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  labs(x = "County PageRank", y = "County Population Growth (% of movers)", 
       title = "PageRank and Population growth, 2021") +
  theme_minimal()

dev.off()



