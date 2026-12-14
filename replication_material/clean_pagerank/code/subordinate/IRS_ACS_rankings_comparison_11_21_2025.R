library(tidyverse)
library(knitr)

# ------------------------------------------------------------------
# Paths
# ------------------------------------------------------------------
#wd <- "G:/.shortcut-targets-by-id/1boJDCakyAAS94F5KjSRVfXd4ICmDvdRP/Measuring and Pricing Neighborhood Characteristics/clean_pagerank"

input_dir  <- file.path(wd, "data", "rankings")
output_dir <- file.path(wd, "output")  # as in earlier work



irs_metro <- read.csv(paste0(input_dir, "/pagerank_irs_Out_2021_metro.csv"))
names(irs_metro)[1:2] <- c("metro", "irs_eigen")

acs_metro <- read.csv(paste0(input_dir, "/total_flows_metro_rolling5_2019_pagerank_total_flowHH.csv"))
names(acs_metro) <- c("metro", "acs_eigen")

metro_df <- full_join(acs_metro, irs_metro)
cor(metro_df$acs_eigen, metro_df$irs_eigen, use = "complete.obs")


################################################################################
# Now all years as table
################################################################################

# Years to use for ACS (rolling-5-year windows)
acs_years <- 2005:2019

# Function to compute correlation for a single year
yearly_corr <- function(yr) {
  acs_path <- file.path(
    input_dir,
    paste0("total_flows_metro_rolling5_", yr, "_pagerank_total_flowHH.csv")
  )
  irs_path <- file.path(
    input_dir,
    paste0("pagerank_irs_Out_", yr, "_metro.csv")
  )
  
  if (!file.exists(acs_path) || !file.exists(irs_path)) {
    message("Skipping year ", yr, ": missing file(s).")
    return(NULL)
  }
  
  irs_metro <- read.csv(irs_path)
  names(irs_metro)[1:2] <- c("metro", "irs_eigen")
  
  acs_metro <- read.csv(acs_path)
  names(acs_metro)[1:2] <- c("metro", "acs_eigen")
  
  metro_df <- full_join(acs_metro, irs_metro, by = "metro")
  
  tibble(
    year        = yr,
    correlation = cor(metro_df$acs_eigen, metro_df$irs_eigen, use = "complete.obs")
  )
}

# Compute correlations for all years, drop years that were skipped
corr_df <- map_dfr(acs_years, yearly_corr) %>%
  arrange(-year)

# LaTeX table: correlation by year
latex_tab <- knitr::kable(
  corr_df,
  format   = "latex",
  booktabs = TRUE,
  caption  = "Correlation between ACS and IRS metro PageRank eigenvalues"
)

writeLines(
  latex_tab,
  file.path(output_dir, "ACS_IRS_metro_pagerank_corr_by_year_11_21_2025.tex")
)

all_df <- inner_join(acs_metro, irs_metro)
all_df$acs_rank <- rank(all_df$acs_eigen)
all_df$irs_rank <- rank(all_df$irs_eigen)
