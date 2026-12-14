################################################################################
# ACS Metro PageRank: correlations + top-50 tables (latest year only)
# Uses pagerank_*_metro_rolling5_YYYY_*.csv files in data/rankings
################################################################################

library(tidyverse)
library(corrplot)
library(knitr)
library(tigris)

options(tigris_use_cache = TRUE)

# ---------------------------------------------------------------------
# 0. Paths
# ---------------------------------------------------------------------

# Set your project root
wd <- "G:/.shortcut-targets-by-id/1boJDCakyAAS94F5KjSRVfXd4ICmDvdRP/Measuring and Pricing Neighborhood Characteristics/clean_pagerank"

input_dir  <- file.path(wd, "data", "rankings")
output_dir <- file.path(wd, "output")  # as in earlier work

# ---------------------------------------------------------------------
# 1. Determine latest available ACS year (from total flowHH files)
# ---------------------------------------------------------------------

total_files <- list.files(
  input_dir,
  pattern = "^total_flows_metro_rolling5_\\d{4}_pagerank_total_flowHH\\.csv$",
  full.names = FALSE
)

if (length(total_files) == 0) {
  stop("No total_flows_metro_rolling5_YYYY_pagerank_total_flowHH.csv files found.")
}

years_found <- str_extract(total_files, "\\d{4}") %>% as.integer()
acs_year    <- max(years_found, na.rm = TRUE)
message("Using ACS rolling-5-year window starting ", acs_year)

# ---------------------------------------------------------------------
# 2. Metro labels (CBSA names)
# ---------------------------------------------------------------------

cbsa_geo <- core_based_statistical_areas(cb = TRUE, year = 2023) %>%
  transmute(
    metro = as.numeric(GEOID),
    metro_label = NAME
  )

# ---------------------------------------------------------------------
# 3. Helpers for suffix -> labels and for reading group files
# ---------------------------------------------------------------------

# Map suffix strings to nice labels
pretty_from_suffix <- function(suffix) {
  dplyr::case_when(
    # Overall
    suffix == "flowHH"  ~ "Total (HH weights)",
    suffix == "flowPER" ~ "Total (person weights)",
    
    # Age
    suffix == "25_35"   ~ "Age 25–35",
    suffix == "35_65"   ~ "Age 35–65",
    suffix == "65plus"  ~ "Age 65+",
    
    # Education
    suffix == "NoCollege"   ~ "No college",
    suffix == "SomeCollege" ~ "Some college",
    suffix == "BA"          ~ "Bachelor's",
    suffix == "Grad"        ~ "Graduate",
    
    # Race/ethnicity
    suffix %in% c("Black", "Hispanic", "White") ~ suffix,
    
    # Kids – allow both cleaned and raw strings
    suffix %in% c("NoKids", "no_kids")      ~ "No kids",
    suffix %in% c("WithKids", "with_kids")  ~ "With kids",
    suffix %in% c("KidsU18", "kids_u18")    ~ "Kids < 18",
    
    # Tenure
    suffix == "Owner"  ~ "Owner",
    suffix == "Renter" ~ "Renter",
    suffix == "NA"     ~ "Tenure Unknown",
    
    # Industry top-level NAICS
    #suffix %in% as.character(1:9) ~ paste0("NAICS ", suffix),
    # Industry top-level NAICS
    suffix %in% c("1","2","3","4","5","6","7","8","9") ~ dplyr::case_match(
      suffix,
      "1" ~ "Agriculture, Forestry, Fishing & Hunting",
      "2" ~ "Mining, Quarrying, Oil & Gas",
      "3" ~ "Utilities",
      "4" ~ "Construction",
      "5" ~ "Manufacturing",
      "6" ~ "Wholesale Trade",
      "7" ~ "Retail Trade",
      "8" ~ "Transportation & Warehousing",
      "9" ~ "Information"
    ),
    
    suffix == "X"                 ~ "Not in labor force / other",
    
    # Fallback: replace underscores with spaces
    TRUE ~ str_replace_all(suffix, "_", " ")
  )
}

# Extract suffixes from eigen or rank colnames
suffix_from_cols <- function(cols, type = c("eigen", "rank")) {
  type   <- match.arg(type)
  prefix <- stringr::str_extract(cols[1], paste0("^.+", type, "_"))
  sub(prefix, "", cols)
}

# Main wrapper: colnames -> pretty labels
pretty_labels_from_cols <- function(cols, type = c("eigen", "rank")) {
  suffix <- suffix_from_cols(cols, type = type)
  pretty_from_suffix(suffix)
}

# Standardize suffixes from file names (especially kids)
standardize_suffix <- function(suffix_raw) {
  s <- suffix_raw
  
  # Drop leading "flow_" if present
  s <- ifelse(startsWith(s, "flow_"), substr(s, 6, nchar(s)), s)
  
  # Map specific kids patterns
  s <- dplyr::case_when(
    s == "no_kids"       ~ "NoKids",
    s == "with_kids"     ~ "WithKids",
    s == "kids_u18"      ~ "KidsU18",
    TRUE ~ s
  )
  
  s
}

# Read all pagerank_* files matching pattern for a given year, and build wide df:
# metro, acs_metro_eigen_<suffix>, acs_metro_rank_<suffix>, ...
load_group_wide <- function(pattern) {
  files <- list.files(
    input_dir,
    pattern = pattern,
    full.names = TRUE
  )
  
  if (length(files) == 0) {
    warning("No files matched pattern: ", pattern)
    return(NULL)
  }
  
  dfs <- purrr::map(files, function(f) {
    base <- basename(f)
    
    # Take the part after "pagerank_<group>_" and before ".csv"
    suffix_raw <- sub("^.*_pagerank_[^_]+_", "", base)
    suffix_raw <- sub("\\.csv$", "", suffix_raw)
    suffix     <- standardize_suffix(suffix_raw)
    
    col_eigen <- paste0("acs_metro_eigen_", suffix)
    col_rank  <- paste0("acs_metro_rank_",  suffix)
    
    df <- readr::read_csv(f, show_col_types = FALSE)
    
    if (!all(c("metro", "pagerank") %in% names(df))) {
      stop("File ", f, " must have columns 'metro' and 'pagerank'.")
    }
    
    df2 <- df %>%
      transmute(
        metro = as.numeric(metro),
        !!col_eigen := pagerank
      )
    
    df2 <- df2 %>%
      mutate(
        !!col_rank := rank(-.data[[col_eigen]], ties.method = "min")
      )
    
    df2
  })
  
  wide <- purrr::reduce(dfs, full_join, by = "metro") %>%
    filter(!is.na(metro))
  
  wide
}

# Correlation plots (eigen + ranks) with learned labels
save_corr_plots <- function(df, eigen_cols, rank_cols, title_prefix, file_prefix) {
  # Eigen
  mat_eigen <- df %>%
    select(all_of(eigen_cols)) %>%
    drop_na()
  
  corr_eigen <- cor(mat_eigen, use = "pairwise.complete.obs")
  eigen_labels <- pretty_labels_from_cols(eigen_cols, type = "eigen")
  colnames(corr_eigen) <- eigen_labels
  rownames(corr_eigen) <- eigen_labels
  
  png(file = file.path(output_dir,
                       paste0(file_prefix, "_eigen_corr_11_21_2025.png")),
      width = 1000, height = 900, res = 150)
  # corrplot(corr_eigen,
  #          method = "color",
  #          type   = "upper",
  #          tl.col = "black",
  #          tl.cex = 0.9,
  #          title  = paste0(title_prefix, " (eigenvalues)"),
  #          mar    = c(0, 0, 3, 0))
  corrplot(
    corr_eigen,
    method = "color",
    type   = "upper",
    is.corr = FALSE,
    col    = gray.colors(10, start = 0.5, end = 0),
    col.lim = range(corr_eigen, na.rm = TRUE),
    tl.col = "black",
    tl.cex = 0.9,
    addCoef.col = "white",
    number.cex = 0.6,
    #title  = paste0(title_prefix, " (eigenvalues)"),
    mar    = c(0, 0, 3, 0)
  )
  dev.off()
  
  # Ranks
  mat_rank <- df %>%
    select(all_of(rank_cols)) %>%
    drop_na()
  
  corr_rank <- cor(mat_rank, use = "pairwise.complete.obs")
  rank_labels <- pretty_labels_from_cols(rank_cols, type = "rank")
  colnames(corr_rank) <- rank_labels
  rownames(corr_rank) <- rank_labels
  
  png(file = file.path(output_dir,
                       paste0(file_prefix, "_rank_corr_11_21_2025.png")),
      width = 1000, height = 900, res = 150)
  # corrplot(corr_rank,
  #          method = "color",
  #          type   = "upper",
  #          tl.col = "black",
  #          tl.cex = 0.9,
  #          title  = paste0(title_prefix, " (ranks)"),
  #          mar    = c(0, 0, 3, 0))
  corrplot(
    corr_eigen,
    method = "color",
    type   = "upper",
    is.corr = FALSE,
    col    = gray.colors(10, start = 0.5, end = 0),
    col.lim = range(corr_eigen, na.rm = TRUE),
    tl.col = "black",
    tl.cex = 0.9,
    addCoef.col = "white",
    number.cex = 0.6,
    #title  = paste0(title_prefix, " (ranks)"),
    mar    = c(0, 0, 3, 0)
  )
  dev.off()
}

# Top-50 LaTeX table, one column per subgroup, labels learned from colnames
make_top50_table <- function(df, rank_cols, name_col,
                             caption, tex_filename) {
  
  col_labels <- pretty_labels_from_cols(rank_cols, type = "rank")
  
  top_list <- purrr::map2(rank_cols, col_labels, function(rc, lab) {
    df %>%
      filter(!is.na(.data[[rc]])) %>%
      arrange(.data[[rc]]) %>%
      slice_head(n = 50) %>%
      transmute(
        rank = row_number(),
        !!lab := .data[[name_col]]
      )
  })
  
  tab <- purrr::reduce(top_list, full_join, by = "rank") %>%
    arrange(rank)
  
  latex_tab <- knitr::kable(
    tab,
    format   = "latex",
    booktabs = TRUE,
    caption  = caption
  )
  
  writeLines(latex_tab, file.path(output_dir, tex_filename))
}

# ---------------------------------------------------------------------
# 4. Build group datasets for latest ACS year
# ---------------------------------------------------------------------

# Overall (flowHH, flowPER)
acs_total <- load_group_wide(
  pattern = paste0("^total_flows_metro_rolling5_", acs_year,
                   "_pagerank_total_.*\\.csv$")
)

# Age (25_35, 35_65, 65plus)
acs_age <- load_group_wide(
  pattern = paste0("^age_flows_metro_rolling5_", acs_year,
                   "_pagerank_age_.*\\.csv$")
)

# Education (NoCollege, SomeCollege, BA, Grad)
acs_educ <- load_group_wide(
  pattern = paste0("^education_flows_metro_rolling5_", acs_year,
                   "_pagerank_educ_.*\\.csv$")
)

# Race/Ethnicity (Black, Hispanic, White)
acs_race <- load_group_wide(
  pattern = paste0("^race_flows_metro_rolling5_", acs_year,
                   "_pagerank_race_.*\\.csv$")
)

# Having children
acs_kids <- load_group_wide(
  pattern = paste0("^flow_kids_rolling5_", acs_year,
                   "_pagerank_kids_.*\\.csv$")
)

# Housing tenure
acs_tenure <- load_group_wide(
  pattern = paste0("^flow_tenure_rolling5_", acs_year,
                   "_pagerank_tenure_.*\\.csv$")
)

# Industry (top-level NAICS)
acs_industry <- load_group_wide(
  pattern = paste0("^industry_flows_metro_rolling5_", acs_year,
                   "_pagerank_industry_.*\\.csv$")
)

# ---------------------------------------------------------------------
# 5. Attach metro names (where available)
# ---------------------------------------------------------------------

attach_metro_names <- function(df) {
  if (is.null(df)) return(NULL)
  df %>%
    left_join(cbsa_geo, by = "metro") %>%
    mutate(
      metro_label = if_else(is.na(metro_label),
                            as.character(metro),
                            metro_label)
    )
}

acs_total    <- attach_metro_names(acs_total)
acs_age      <- attach_metro_names(acs_age)
acs_educ     <- attach_metro_names(acs_educ)
acs_race     <- attach_metro_names(acs_race)
acs_kids     <- attach_metro_names(acs_kids)
acs_tenure   <- attach_metro_names(acs_tenure)
acs_industry <- attach_metro_names(acs_industry)

# ---------------------------------------------------------------------
# 6. Correlation plots and top-50 tables for each group
# ---------------------------------------------------------------------

# Helper to get eigen/rank columns robustly
get_cols <- function(df, eigen_prefix, rank_prefix) {
  if (is.null(df)) return(list(eigen = character(0), rank = character(0)))
  
  all_cols <- names(df)
  
  eigen_cols <- all_cols[startsWith(all_cols, eigen_prefix)]
  rank_cols  <- all_cols[startsWith(all_cols,  rank_prefix)]
  
  list(eigen = eigen_cols, rank = rank_cols)
}


# Overall
cols_total <- get_cols(acs_total, "acs_metro_eigen_", "acs_metro_rank_")
if (length(cols_total$eigen) > 0) {
  save_corr_plots(
    df           = acs_total,
    eigen_cols   = cols_total$eigen,
    rank_cols    = cols_total$rank,
    title_prefix = paste0("ACS metro PageRank (overall, ", acs_year, ")"),
    file_prefix  = paste0("ACS_metro_overall_", acs_year)
  )
  
  make_top50_table(
    df          = acs_total,
    rank_cols   = cols_total$rank,
    name_col    = "metro_label",
    caption     = paste0("Top 50 metros by ACS PageRank rank (overall, ", acs_year, ")."),
    tex_filename = paste0("ACS_metro_top50_overall_", acs_year, "_11_21_2025.tex")
  )
}

# Age
cols_age <- get_cols(acs_age, "acs_metro_eigen_", "acs_metro_rank_")
if (length(cols_age$eigen) > 0) {
  save_corr_plots(
    df           = acs_age,
    eigen_cols   = cols_age$eigen,
    rank_cols    = cols_age$rank,
    title_prefix = paste0("ACS metro PageRank by age (", acs_year, ")"),
    file_prefix  = paste0("ACS_metro_age_", acs_year)
  )
  
  make_top50_table(
    df          = acs_age,
    rank_cols   = cols_age$rank,
    name_col    = "metro_label",
    caption     = paste0("Top 50 metros by ACS PageRank rank, by age group (", acs_year, ")."),
    tex_filename = paste0("ACS_metro_top50_age_", acs_year, "_11_21_2025.tex")
  )
}

# Education
cols_educ <- get_cols(acs_educ, "acs_metro_eigen_", "acs_metro_rank_")
if (length(cols_educ$eigen) > 0) {
  save_corr_plots(
    df           = acs_educ,
    eigen_cols   = cols_educ$eigen,
    rank_cols    = cols_educ$rank,
    title_prefix = paste0("ACS metro PageRank by education (", acs_year, ")"),
    file_prefix  = paste0("ACS_metro_education_", acs_year)
  )
  
  make_top50_table(
    df          = acs_educ,
    rank_cols   = cols_educ$rank,
    name_col    = "metro_label",
    caption     = paste0("Top 50 metros by ACS PageRank rank, by education (", acs_year, ")."),
    tex_filename = paste0("ACS_metro_top50_education_", acs_year, "_11_21_2025.tex")
  )
}

# Race/Ethnicity
cols_race <- get_cols(acs_race, "acs_metro_eigen_", "acs_metro_rank_")
if (length(cols_race$eigen) > 0) {
  save_corr_plots(
    df           = acs_race,
    eigen_cols   = cols_race$eigen,
    rank_cols    = cols_race$rank,
    title_prefix = paste0("ACS metro PageRank by race/ethnicity (", acs_year, ")"),
    file_prefix  = paste0("ACS_metro_race_", acs_year)
  )
  
  make_top50_table(
    df          = acs_race,
    rank_cols   = cols_race$rank,
    name_col    = "metro_label",
    caption     = paste0("Top 50 metros by ACS PageRank rank, by race/ethnicity (", acs_year, ")."),
    tex_filename = paste0("ACS_metro_top50_race_", acs_year, "_11_21_2025.tex")
  )
}

# Kids
cols_kids <- get_cols(acs_kids, "acs_metro_eigen_", "acs_metro_rank_")
if (length(cols_kids$eigen) > 0) {
  save_corr_plots(
    df           = acs_kids,
    eigen_cols   = cols_kids$eigen,
    rank_cols    = cols_kids$rank,
    title_prefix = paste0("ACS metro PageRank by presence of children (", acs_year, ")"),
    file_prefix  = paste0("ACS_metro_kids_", acs_year)
  )
  
  make_top50_table(
    df          = acs_kids,
    rank_cols   = cols_kids$rank,
    name_col    = "metro_label",
    caption     = paste0("Top 50 metros by ACS PageRank rank, by children in household (", acs_year, ")."),
    tex_filename = paste0("ACS_metro_top50_kids_", acs_year, "_11_21_2025.tex")
  )
}

# Tenure
cols_tenure <- get_cols(acs_tenure, "acs_metro_eigen_", "acs_metro_rank_")
if (length(cols_tenure$eigen) > 0) {
  save_corr_plots(
    df           = acs_tenure,
    eigen_cols   = cols_tenure$eigen,
    rank_cols    = cols_tenure$rank,
    title_prefix = paste0("ACS metro PageRank by housing tenure (", acs_year, ")"),
    file_prefix  = paste0("ACS_metro_tenure_", acs_year)
  )
  
  make_top50_table(
    df          = acs_tenure,
    rank_cols   = cols_tenure$rank,
    name_col    = "metro_label",
    caption     = paste0("Top 50 metros by ACS PageRank rank, by housing tenure (", acs_year, ")."),
    tex_filename = paste0("ACS_metro_top50_tenure_", acs_year, "_11_21_2025.tex")
  )
}

# Industry
cols_industry <- get_cols(acs_industry, "acs_metro_eigen_", "acs_metro_rank_")
if (length(cols_industry$eigen) > 0) {
  save_corr_plots(
    df           = acs_industry,
    eigen_cols   = cols_industry$eigen,
    rank_cols    = cols_industry$rank,
    title_prefix = paste0("ACS metro PageRank by industry (top-level NAICS, ", acs_year, ")"),
    file_prefix  = paste0("ACS_metro_industry_", acs_year)
  )
  
  make_top50_table(
    df          = acs_industry,
    rank_cols   = cols_industry$rank,
    name_col    = "metro_label",
    caption     = paste0("Top 50 metros by ACS PageRank rank, by industry (top-level NAICS, ", acs_year, ")."),
    tex_filename = paste0("ACS_metro_top50_industry_", acs_year, "_11_21_2025.tex")
  )
}
