
# Compare changes in eigenvalues with home price changes
# 3/19/2026

library(tidyverse)
library(knitr)
library(data.table)
library(kableExtra)
library(xtable)
library(tigris)
library(sf)

################################################################################
# Paths (wd and raw_dir are set in Master.R)
################################################################################

input_dir  <- file.path(wd, "output")
output_dir <- file.path(wd, "output", "12_5_2025")
raw_data <- raw_dir

################################################################################
# IRS metros: Top 30 in 2001–2002, show 2001 rank, 2021 rank, and improvement
################################################################################

library(dplyr)
library(tibble)
library(xtable)

irs_metro <- read.csv(file.path(input_dir, "irs_pagerank_combined.csv")) %>%
  select(name, cbsa, irs_metro_eigen_2001, irs_metro_eigen_2021)


# ranks (1 = best)
irs_metro_ranked <- irs_metro %>%
  filter(is.finite(irs_metro_eigen_2001), is.finite(irs_metro_eigen_2021)) %>%
  mutate(
    rank_2001 = rank(-irs_metro_eigen_2001, ties.method = "first"),
    rank_2021 = rank(-irs_metro_eigen_2021, ties.method = "first")
  )

n_top <- 30

# Subset to top 30 in 2001–2002 and compute improvement = rank_2001 - rank_2021
top30_2001 <- irs_metro_ranked %>%
  filter(rank_2001 <= n_top) %>%
  mutate(
    improvement = rank_2001 - rank_2021,
    improvement_fmt = ifelse(improvement > 0,
                             paste0("+", improvement),
                             as.character(improvement))
  ) %>%
  arrange(desc(improvement), rank_2001) %>%
  transmute(
    Metro = name,
    `Rank 2001--2002` = rank_2001,
    `Rank 2021--2022` = rank_2021,
    Improvement = improvement_fmt
  ) %>%
  mutate(row_id = row_number()) %>%
  column_to_rownames("row_id")

xt <- xtable(
  top30_2001,
  digits = 0,
  align  = c("l", rep("l", ncol(top30_2001)))
)

header <- paste(
  "\\multicolumn{4}{c}{Top 30 Metros in 2001--2002: Rank Change by 2021--2022} \\\\",
  "\\cmidrule(l){1-4}",
  "Metro & Rank 2001--2002 & Rank 2021--2022 & Improvement \\\\",
  sep = "\n"
)

add <- list(pos = list(0), command = header)

print(
  xt,
  include.rownames = FALSE,
  include.colnames = FALSE,
  booktabs = TRUE,
  sanitize.text.function = identity,
  add.to.row = add,
  file = file.path(output_dir, "irs_metro_top30_2001_rank_change_2021.tex")
)


################################################################################
# Now eigenvalue changes
################################################################################

library(dplyr)
library(tibble)
library(xtable)

irs_metro <- read.csv(file.path(input_dir, "irs_pagerank_combined.csv")) %>%
  select(name, cbsa, irs_metro_eigen_2001, irs_metro_eigen_2021)


# ranks (1 = best)
irs_metro_ranked <- irs_metro %>%
  filter(is.finite(irs_metro_eigen_2001), is.finite(irs_metro_eigen_2021)) %>%
  mutate(
    rank_2001 = rank(-irs_metro_eigen_2001, ties.method = "first"),
    rank_2021 = rank(-irs_metro_eigen_2021, ties.method = "first")
  )

n_top <- 30

# Subset to top 30 in 2001–2002 and compute improvement = rank_2001 - rank_2021
top30_2001 <- irs_metro_ranked %>%
  filter(rank_2001 <= n_top) %>%
  mutate(
    improvement = irs_metro_eigen_2021 - irs_metro_eigen_2001,
    improvement_fmt = ifelse(improvement > 0,
                             paste0("+", improvement),
                             as.character(improvement))
  ) %>%
  arrange(desc(improvement), rank_2001) %>%
  transmute(
    Metro = name,
    `Rank 2001--2002` = rank_2001,
    `Rank 2021--2022` = rank_2021,
    Improvement = improvement_fmt
  ) %>%
  mutate(row_id = row_number()) %>%
  column_to_rownames("row_id")

xt <- xtable(
  top30_2001,
  digits = 0,
  align  = c("l", rep("l", ncol(top30_2001)))
)

header <- paste(
  "\\multicolumn{4}{c}{Top 30 Metros in 2001--2002: Eigenvalue Change by 2021--2022} \\\\",
  "\\cmidrule(l){1-4}",
  "Metro & Rank 2001--2002 & Rank 2021--2022 & Improvement \\\\",
  sep = "\n"
)

add <- list(pos = list(0), command = header)

print(
  xt,
  include.rownames = FALSE,
  include.colnames = FALSE,
  booktabs = TRUE,
  sanitize.text.function = identity,
  add.to.row = add,
  file = file.path(output_dir, "irs_metro_top30_2001_eigenvalue_change_2021.tex")
)

################################################################################
# Eigenvalue change regression
################################################################################

library(dplyr)
library(tibble)
library(xtable)

irs_metro <- read.csv(file.path(input_dir, "irs_pagerank_combined.csv")) %>%
  select(name, cbsa, irs_metro_eigen_2001, irs_metro_eigen_2008, irs_metro_eigen_2021) %>%
  mutate(eigen_change = irs_metro_eigen_2021 - irs_metro_eigen_2001,
         rank_2001 = rank(-irs_metro_eigen_2001, ties.method = "first"),
         rank_2021 = rank(-irs_metro_eigen_2021, ties.method = "first"),
         rank_change = rank_2001 - rank_2021
  )

cor(irs_metro$rank_change, irs_metro$eigen_change, use = "complete.obs")

plot(y = irs_metro$rank_change, x = irs_metro$eigen_change)

zillow_df <- read.csv(file.path(raw_data, "County_zhvi_uc_sfrcondo_tier_0.33_0.67_sm_sa_month.csv")) %>%
  mutate(
    state_fips  = str_pad(StateCodeFIPS, 2, pad = "0"),
    county_fips = str_pad(MunicipalCodeFIPS, 3, pad = "0"),
    fips = as.integer(paste0(state_fips, county_fips))
  ) %>%
  select(fips, X2001.12.31, X2021.12.31) %>%
  mutate(price_change = X2021.12.31 - X2001.12.31,
         log_price_change = log(X2021.12.31) - log(X2001.12.31))

county_to_cbsa <- read.csv(file.path(raw_data, "cbsa2fipsxw_2023.csv")) %>%
  mutate(
    state_fips  = str_pad(fipsstatecode, 2, pad = "0"),
    county_fips = str_pad(fipscountycode, 3, pad = "0"),
    fips = paste0(state_fips, county_fips)
  ) %>%
  mutate(fips = as.integer(fips)) %>%
  rename(cbsa = cbsacode) %>%
  select(c(cbsa, fips))

pops <- read.csv(file.path(raw_data, "PopulationEstimates.csv")) %>%
  rename(fips = FIPStxt) %>%
  select(Value, fips)



zillow_df <- inner_join(zillow_df, county_to_cbsa)
zillow_df <- inner_join(zillow_df, pops)
zillow_df <- zillow_df %>% 
  distinct(fips, .keep_all = TRUE) %>%
  filter(!is.na(`X2001.12.31`), !is.na(`X2021.12.31`))

irs_metro <- inner_join(irs_metro, zillow_df)

irs_metro <- filter(irs_metro)


# irs_metro <- irs_metro %>%
#   group_by(cbsa) %>%
#   reframe(
#     X2001.12.31 = weighted.mean(X2001.12.31, w = Value),
#     X2021.12.31 = weighted.mean(X2021.12.31, w = Value),  
#     price_change = weighted.mean(price_change, w = Value),
#     log_price_change = weighted.mean(log_price_change, w = Value),
#     irs_metro_eigen_2001 = weighted.mean(irs_metro_eigen_2001, w = Value),
#     irs_metro_eigen_2008 = weighted.mean(irs_metro_eigen_2008, w = Value),
#     irs_metro_eigen_2021 = weighted.mean(irs_metro_eigen_2021, w = Value),
#     eigen_change = weighted.mean(eigen_change, w = Value),  
#     rank_2001 = weighted.mean(rank_2001, w = Value), 
#     rank_2021 = weighted.mean(rank_2021, w = Value), 
#     rank_change = weighted.mean(rank_change, w = Value)   
#   )

irs_metro <- irs_metro %>%
  group_by(cbsa) %>%
  reframe(
    X2001.12.31 = weighted.mean(X2001.12.31, w = Value, na.rm = TRUE),
    X2021.12.31 = weighted.mean(X2021.12.31, w = Value, na.rm = TRUE),
    price_change = X2021.12.31 - X2001.12.31,
    log_price_change = log(X2021.12.31) - log(X2001.12.31),
    irs_metro_eigen_2001 = first(irs_metro_eigen_2001),
    irs_metro_eigen_2008 = first(irs_metro_eigen_2008),
    irs_metro_eigen_2021 = first(irs_metro_eigen_2021),
    eigen_change = first(eigen_change),
    rank_2001 = first(rank_2001),
    rank_2021 = first(rank_2021),
    rank_change = first(rank_change)
  )

summary(lm(log_price_change  ~ eigen_change, irs_metro))
summary(lm(log(X2021.12.31)  ~ eigen_change, irs_metro))

reg1 <- lm(log_price_change ~ eigen_change, irs_metro)
reg2 <- lm(log(X2021.12.31) ~ eigen_change, irs_metro)

reg_table <- tibble(
  Term = c("Eigen change", "Constant", "Observations", "R-squared"),
  `Price change` = c(
    sprintf("%.4f\n(%.4f)", coef(summary(reg1))["eigen_change", "Estimate"], coef(summary(reg1))["eigen_change", "Std. Error"]),
    sprintf("%.4f\n(%.4f)", coef(summary(reg1))["(Intercept)", "Estimate"], coef(summary(reg1))["(Intercept)", "Std. Error"]),
    nobs(reg1),
    sprintf("%.3f", summary(reg1)$r.squared)
  ),
  `2021 price level` = c(
    sprintf("%.4f\n(%.4f)", coef(summary(reg2))["eigen_change", "Estimate"], coef(summary(reg2))["eigen_change", "Std. Error"]),
    sprintf("%.4f\n(%.4f)", coef(summary(reg2))["(Intercept)", "Estimate"], coef(summary(reg2))["(Intercept)", "Std. Error"]),
    nobs(reg2),
    sprintf("%.3f", summary(reg2)$r.squared)
  )
)

library(stargazer)

stargazer(
  reg1, reg2,
  type = "latex",
  title = "Regression results",
  column.labels = c("2001-2021 Log price change", "2021 Log price level"),
  dep.var.labels.include = FALSE,
  covariate.labels = c("Eigen change"),
  omit.stat = c("adj.rsq", "f", "ser"),
  digits = 4
)

ggplot(irs_metro, aes(x = eigen_change, y = log_price_change)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    x = "Change in IRS metro eigenvector centrality, 2001 to 2021",
    y = "Change in Zillow log price index, 2001 to 2021",
    title = "House price growth vs. change in metro centrality"
  ) +
  theme_minimal()

ggplot(irs_metro, aes(x = eigen_change, y = log(X2021.12.31))) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    x = "Change in IRS metro eigenvector centrality, 2001 to 2021",
    y = "Zillow log price index in 2021",
    title = "2021 house prices vs. change in metro centrality"
  ) +
  theme_minimal()

# flip to eigen on log prices

summary(lm(eigen_change ~ log_price_change, irs_metro))
summary(lm(eigen_change ~ log(X2021.12.31), irs_metro))

reg1_flip <- lm(eigen_change ~ log_price_change, irs_metro)
reg2_flip <- lm(eigen_change ~ log(X2021.12.31), irs_metro)

stargazer(
  reg1_flip, reg2_flip,
  type = "latex",
  title = "Regression results",
  column.labels = c("Eigen change on log price change", "Eigen change on 2021 log price level"),
  dep.var.labels = c("Eigen change"),
  covariate.labels = c("Log price change", "2021 log price level"),
  omit.stat = c("adj.rsq", "f", "ser"),
  digits = 4
)

ggplot(irs_metro, aes(x = log_price_change, y = eigen_change)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    x = "Log Zillow price change, 2001 to 2021",
    y = "Change in IRS metro eigenvector centrality, 2001 to 2021",
    title = "Change in metro centrality vs. house price growth"
  ) +
  theme_minimal()

ggplot(irs_metro, aes(x = log(X2021.12.31), y = eigen_change)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    x = "Log Zillow price index in 2021",
    y = "Change in IRS metro eigenvector centrality, 2001 to 2021",
    title = "Change in metro centrality vs. 2021 house prices"
  ) +
  theme_minimal()


# zillow coverage

zillow_df <- read.csv(file.path(raw_data, "County_zhvi_uc_sfrcondo_tier_0.33_0.67_sm_sa_month.csv"))
zillow_df <- zillow_df[,10:323]
znames <- names(zillow_df)
znames <- gsub("X", "", znames)
znames <- gsub("\\.", "/", znames)

zillow_df <- !is.na(zillow_df)
valuesz <- colSums(zillow_df)

zillow_coverage <- data.frame(date = as.Date(znames, format = "%Y/%m/%d"), count = valuesz)

ggplot(aes(x = date, y = count), data = zillow_coverage) +
  geom_line() +
  theme_minimal()


################################################################################
# Generate regression tables with level controls
################################################################################

library(stargazer)

irs_metro_regs <- irs_metro %>%
  filter(
    !is.na(log_price_change),
    !is.na(eigen_change),
    !is.na(irs_metro_eigen_2001),
    !is.na(irs_metro_eigen_2021)
  )

write_reg_file <- function(df, file_name, table_title) {
  reg <- lm(log_price_change ~ eigen_change + irs_metro_eigen_2001, data = df)
  
  stargazer(
    reg,
    type = "latex",
    title = table_title,
    dep.var.labels = "2001--2021 log price change",
    covariate.labels = c("Eigen change, 2001--2021", "Eigen level, 2001"),
    omit.stat = c("adj.rsq", "f", "ser"),
    digits = 4,
    out = file.path(output_dir, "regs", file_name)
  )
}

# all metros
write_reg_file(
  irs_metro_regs,
  "reg_all_metros_ranked_by_2021_eigen.tex",
  "Log price change on eigen change and 2001 eigen level: All metros"
)

write_reg_file(
  irs_metro_regs,
  "reg_all_metros_ranked_by_eigen_change.tex",
  "Log price change on eigen change and 2001 eigen level: All metros"
)

# top 100 and top 200 by 2021 eigen level
irs_top100_2021 <- irs_metro_regs %>%
  arrange(desc(irs_metro_eigen_2021)) %>%
  slice_head(n = 100)

irs_top200_2021 <- irs_metro_regs %>%
  arrange(desc(irs_metro_eigen_2021)) %>%
  slice_head(n = 200)

write_reg_file(
  irs_top100_2021,
  "reg_top100_by_2021_eigen.tex",
  "Log price change on eigen change and 2001 eigen level: Top 100 by 2021 eigen"
)

write_reg_file(
  irs_top200_2021,
  "reg_top200_by_2021_eigen.tex",
  "Log price change on eigen change and 2001 eigen level: Top 200 by 2021 eigen"
)

# top 100 and top 200 by eigen change
irs_top100_change <- irs_metro_regs %>%
  arrange(desc(eigen_change)) %>%
  slice_head(n = 100)

irs_top200_change <- irs_metro_regs %>%
  arrange(desc(eigen_change)) %>%
  slice_head(n = 200)

write_reg_file(
  irs_top100_change,
  "reg_top100_by_eigen_change.tex",
  "Log price change on eigen change and 2001 eigen level: Top 100 by eigen change"
)

write_reg_file(
  irs_top200_change,
  "reg_top200_by_eigen_change.tex",
  "Log price change on eigen change and 2001 eigen level: Top 200 by eigen change"
)


resid_df <- irs_metro %>%
  mutate(
    y_resid = resid(lm(log_price_change ~ irs_metro_eigen_2001, data = ., na.action = na.exclude)),
    x_resid = resid(lm(eigen_change ~ irs_metro_eigen_2001, data = ., na.action = na.exclude))
  )

ggplot(resid_df, aes(x = x_resid, y = y_resid)) +
  geom_point(alpha = 0.5, na.rm = TRUE) +
  geom_smooth(method = "lm", se = TRUE, na.rm = TRUE) +
  labs(
    x = "Eigen change (residualized on 2001 eigenvalue)",
    y = "Log price change (residualized on 2001 eigenvalue)",
    title = "Residualized relationship"
  ) +
  theme_minimal()

################################################################################
# Generate regression tables: no level controls
################################################################################

library(stargazer)

irs_metro_regs <- irs_metro %>%
  filter(
    !is.na(log_price_change),
    !is.na(eigen_change),
    !is.na(irs_metro_eigen_2001),
    !is.na(irs_metro_eigen_2021),
    !is.na(X2001.12.31)
  )

write_reg_file_no_control <- function(df, file_name, table_title) {
  reg <- lm(log_price_change ~ eigen_change, data = df)
  
  stargazer(
    reg,
    type = "latex",
    title = table_title,
    dep.var.labels = "2001--2021 log price change",
    covariate.labels = c("Eigen change, 2001--2021"),
    omit.stat = c("adj.rsq", "f", "ser"),
    digits = 4,
    out = file.path(output_dir, "regs", file_name)
  )
}

# all metros
write_reg_file_no_control(
  irs_metro_regs,
  "reg_no_control_all_metros_by_2021_eigen.tex",
  "Log price change on eigen change: All metros"
)

write_reg_file_no_control(
  irs_metro_regs,
  "reg_no_control_all_metros_by_eigen_change.tex",
  "Log price change on eigen change: All metros"
)

# top 100 and top 200 by 2021 eigen level
irs_top100_2021 <- irs_metro_regs %>%
  arrange(desc(irs_metro_eigen_2021)) %>%
  slice_head(n = 100)

irs_top200_2021 <- irs_metro_regs %>%
  arrange(desc(irs_metro_eigen_2021)) %>%
  slice_head(n = 200)

write_reg_file_no_control(
  irs_top100_2021,
  "reg_no_control_top100_by_2021_eigen.tex",
  "Log price change on eigen change: Top 100 by 2021 eigen"
)

write_reg_file_no_control(
  irs_top200_2021,
  "reg_no_control_top200_by_2021_eigen.tex",
  "Log price change on eigen change: Top 200 by 2021 eigen"
)

# top 100 and top 200 by eigen change
irs_top100_change <- irs_metro_regs %>%
  arrange(desc(eigen_change)) %>%
  slice_head(n = 100)

irs_top200_change <- irs_metro_regs %>%
  arrange(desc(eigen_change)) %>%
  slice_head(n = 200)

write_reg_file_no_control(
  irs_top100_change,
  "reg_no_control_top100_by_eigen_change.tex",
  "Log price change on eigen change: Top 100 by eigen change"
)

write_reg_file_no_control(
  irs_top200_change,
  "reg_no_control_top200_by_eigen_change.tex",
  "Log price change on eigen change: Top 200 by eigen change"
)


################################################################################
# Generate regression tables: eigen change on price change
# with and without 2001 price controls
################################################################################

write_reg_file_flip_no_control <- function(df, file_name, table_title) {
  reg <- lm(eigen_change ~ log_price_change, data = df)
  
  stargazer(
    reg,
    type = "latex",
    title = table_title,
    dep.var.labels = "Eigen change, 2001--2021",
    covariate.labels = c("Log price change, 2001--2021"),
    omit.stat = c("adj.rsq", "f", "ser"),
    digits = 4,
    out = file.path(output_dir, "regs", file_name)
  )
}

write_reg_file_flip_with_control <- function(df, file_name, table_title) {
  reg <- lm(eigen_change ~ log_price_change + log(X2001.12.31), data = df)
  
  stargazer(
    reg,
    type = "latex",
    title = table_title,
    dep.var.labels = "Eigen change, 2001--2021",
    covariate.labels = c("Log price change, 2001--2021", "Log price level, 2001"),
    omit.stat = c("adj.rsq", "f", "ser"),
    digits = 4,
    out = file.path(output_dir, "regs", file_name)
  )
}

# all metros
write_reg_file_flip_no_control(
  irs_metro_regs,
  "reg_flip_no_control_all_metros_by_2021_eigen.tex",
  "Eigen change on log price change: All metros"
)

write_reg_file_flip_with_control(
  irs_metro_regs,
  "reg_flip_with_2001_price_control_all_metros_by_2021_eigen.tex",
  "Eigen change on log price change with 2001 price control: All metros"
)

write_reg_file_flip_no_control(
  irs_metro_regs,
  "reg_flip_no_control_all_metros_by_eigen_change.tex",
  "Eigen change on log price change: All metros"
)

write_reg_file_flip_with_control(
  irs_metro_regs,
  "reg_flip_with_2001_price_control_all_metros_by_eigen_change.tex",
  "Eigen change on log price change with 2001 price control: All metros"
)

# top 100 and top 200 by 2021 eigen level
write_reg_file_flip_no_control(
  irs_top100_2021,
  "reg_flip_no_control_top100_by_2021_eigen.tex",
  "Eigen change on log price change: Top 100 by 2021 eigen"
)

write_reg_file_flip_with_control(
  irs_top100_2021,
  "reg_flip_with_2001_price_control_top100_by_2021_eigen.tex",
  "Eigen change on log price change with 2001 price control: Top 100 by 2021 eigen"
)

write_reg_file_flip_no_control(
  irs_top200_2021,
  "reg_flip_no_control_top200_by_2021_eigen.tex",
  "Eigen change on log price change: Top 200 by 2021 eigen"
)

write_reg_file_flip_with_control(
  irs_top200_2021,
  "reg_flip_with_2001_price_control_top200_by_2021_eigen.tex",
  "Eigen change on log price change with 2001 price control: Top 200 by 2021 eigen"
)

# top 100 and top 200 by eigen change
write_reg_file_flip_no_control(
  irs_top100_change,
  "reg_flip_no_control_top100_by_eigen_change.tex",
  "Eigen change on log price change: Top 100 by eigen change"
)

write_reg_file_flip_with_control(
  irs_top100_change,
  "reg_flip_with_2001_price_control_top100_by_eigen_change.tex",
  "Eigen change on log price change with 2001 price control: Top 100 by eigen change"
)

write_reg_file_flip_no_control(
  irs_top200_change,
  "reg_flip_no_control_top200_by_eigen_change.tex",
  "Eigen change on log price change: Top 200 by eigen change"
)

write_reg_file_flip_with_control(
  irs_top200_change,
  "reg_flip_with_2001_price_control_top200_by_eigen_change.tex",
  "Eigen change on log price change with 2001 price control: Top 200 by eigen change"
)


################################################################################
# County-level analysis
# Save county regression tables to output_dir/regs/county
################################################################################

library(stargazer)

irs_county <- read.csv(file.path(input_dir, "irs_county_pagerank_combined.csv")) %>%
  select(name, fips, irs_county_eigen_2001, irs_county_eigen_2021) %>%
  mutate(
    eigen_change = irs_county_eigen_2021 - irs_county_eigen_2001,
    rank_2001 = rank(-irs_county_eigen_2001),
    rank_2021 = rank(-irs_county_eigen_2021),
    rank_change = rank_2001 - rank_2021
  )

zillow_county <- read.csv(file.path(raw_data, "County_zhvi_uc_sfrcondo_tier_0.33_0.67_sm_sa_month.csv")) %>%
  mutate(
    state_fips  = str_pad(StateCodeFIPS, 2, pad = "0"),
    county_fips = str_pad(MunicipalCodeFIPS, 3, pad = "0"),
    fips = as.integer(paste0(state_fips, county_fips))
  ) %>%
  select(fips, X2001.12.31, X2021.12.31) %>%
  distinct(fips, .keep_all = TRUE) %>%
  filter(!is.na(X2001.12.31), !is.na(X2021.12.31)) %>%
  mutate(
    price_change = X2021.12.31 - X2001.12.31,
    log_price_change = log(X2021.12.31) - log(X2001.12.31)
  )

irs_county <- irs_county %>%
  inner_join(zillow_county, by = "fips")

irs_county_regs <- irs_county %>%
  filter(
    !is.na(log_price_change),
    !is.na(eigen_change),
    !is.na(irs_county_eigen_2001),
    !is.na(irs_county_eigen_2021),
    !is.na(X2001.12.31)
  )

################################################################################
# County plots
################################################################################

ggplot(irs_county, aes(x = eigen_change, y = log_price_change)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    x = "Change in IRS county eigenvector centrality, 2001 to 2021",
    y = "Change in Zillow log price index, 2001 to 2021",
    title = "County house price growth vs. change in county centrality"
  ) +
  theme_minimal()

ggplot(irs_county, aes(x = eigen_change, y = log(X2021.12.31))) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    x = "Change in IRS county eigenvector centrality, 2001 to 2021",
    y = "Zillow log price index in 2021",
    title = "2021 county house prices vs. change in county centrality"
  ) +
  theme_minimal()

ggplot(irs_county, aes(x = log_price_change, y = eigen_change)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    x = "Log Zillow price change, 2001 to 2021",
    y = "Change in IRS county eigenvector centrality, 2001 to 2021",
    title = "Change in county centrality vs. county house price growth"
  ) +
  theme_minimal()

ggplot(irs_county, aes(x = log(X2021.12.31), y = eigen_change)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    x = "Log Zillow price index in 2021",
    y = "Change in IRS county eigenvector centrality, 2001 to 2021",
    title = "Change in county centrality vs. 2021 county house prices"
  ) +
  theme_minimal()

resid_df_county <- irs_county %>%
  mutate(
    y_resid = resid(lm(log_price_change ~ irs_county_eigen_2001, data = ., na.action = na.exclude)),
    x_resid = resid(lm(eigen_change ~ irs_county_eigen_2001, data = ., na.action = na.exclude))
  )

ggplot(resid_df_county, aes(x = x_resid, y = y_resid)) +
  geom_point(alpha = 0.5, na.rm = TRUE) +
  geom_smooth(method = "lm", se = TRUE, na.rm = TRUE) +
  labs(
    x = "County eigen change (residualized on 2001 eigenvalue)",
    y = "County log price change (residualized on 2001 eigenvalue)",
    title = "Residualized county relationship"
  ) +
  theme_minimal()

################################################################################
# County regression writers
################################################################################

write_county_reg_file <- function(df, file_name, table_title) {
  reg <- lm(log_price_change ~ eigen_change + irs_county_eigen_2001, data = df)
  
  stargazer(
    reg,
    type = "latex",
    title = table_title,
    dep.var.labels = "2001--2021 log price change",
    covariate.labels = c("Eigen change, 2001--2021", "Eigen level, 2001"),
    omit.stat = c("adj.rsq", "f", "ser"),
    digits = 4,
    out = file.path(output_dir, "regs", "county", file_name)
  )
}

write_county_reg_file_no_control <- function(df, file_name, table_title) {
  reg <- lm(log_price_change ~ eigen_change, data = df)
  
  stargazer(
    reg,
    type = "latex",
    title = table_title,
    dep.var.labels = "2001--2021 log price change",
    covariate.labels = c("Eigen change, 2001--2021"),
    omit.stat = c("adj.rsq", "f", "ser"),
    digits = 4,
    out = file.path(output_dir, "regs", "county", file_name)
  )
}

write_county_reg_file_flip_no_control <- function(df, file_name, table_title) {
  reg <- lm(eigen_change ~ log_price_change, data = df)
  
  stargazer(
    reg,
    type = "latex",
    title = table_title,
    dep.var.labels = "Eigen change, 2001--2021",
    covariate.labels = c("Log price change, 2001--2021"),
    omit.stat = c("adj.rsq", "f", "ser"),
    digits = 4,
    out = file.path(output_dir, "regs", "county", file_name)
  )
}

write_county_reg_file_flip_with_control <- function(df, file_name, table_title) {
  reg <- lm(eigen_change ~ log_price_change + log(X2001.12.31), data = df)
  
  stargazer(
    reg,
    type = "latex",
    title = table_title,
    dep.var.labels = "Eigen change, 2001--2021",
    covariate.labels = c("Log price change, 2001--2021", "Log price level, 2001"),
    omit.stat = c("adj.rsq", "f", "ser"),
    digits = 4,
    out = file.path(output_dir, "regs", "county", file_name)
  )
}

################################################################################
# County samples
################################################################################

irs_county_top100_2021 <- irs_county_regs %>%
  arrange(desc(irs_county_eigen_2021)) %>%
  slice_head(n = 100)

irs_county_top200_2021 <- irs_county_regs %>%
  arrange(desc(irs_county_eigen_2021)) %>%
  slice_head(n = 200)

irs_county_top100_change <- irs_county_regs %>%
  arrange(desc(eigen_change)) %>%
  slice_head(n = 100)

irs_county_top200_change <- irs_county_regs %>%
  arrange(desc(eigen_change)) %>%
  slice_head(n = 200)

################################################################################
# County regressions: with 2001 eigen controls
################################################################################

write_county_reg_file(
  irs_county_regs,
  "reg_all_counties_by_2021_eigen.tex",
  "Log price change on eigen change and 2001 eigen level: All counties"
)

write_county_reg_file(
  irs_county_regs,
  "reg_all_counties_by_eigen_change.tex",
  "Log price change on eigen change and 2001 eigen level: All counties"
)

write_county_reg_file(
  irs_county_top100_2021,
  "reg_top100_counties_by_2021_eigen.tex",
  "Log price change on eigen change and 2001 eigen level: Top 100 counties by 2021 eigen"
)

write_county_reg_file(
  irs_county_top200_2021,
  "reg_top200_counties_by_2021_eigen.tex",
  "Log price change on eigen change and 2001 eigen level: Top 200 counties by 2021 eigen"
)

write_county_reg_file(
  irs_county_top100_change,
  "reg_top100_counties_by_eigen_change.tex",
  "Log price change on eigen change and 2001 eigen level: Top 100 counties by eigen change"
)

write_county_reg_file(
  irs_county_top200_change,
  "reg_top200_counties_by_eigen_change.tex",
  "Log price change on eigen change and 2001 eigen level: Top 200 counties by eigen change"
)

################################################################################
# County regressions: no level controls
################################################################################

write_county_reg_file_no_control(
  irs_county_regs,
  "reg_no_control_all_counties_by_2021_eigen.tex",
  "Log price change on eigen change: All counties"
)

write_county_reg_file_no_control(
  irs_county_regs,
  "reg_no_control_all_counties_by_eigen_change.tex",
  "Log price change on eigen change: All counties"
)

write_county_reg_file_no_control(
  irs_county_top100_2021,
  "reg_no_control_top100_counties_by_2021_eigen.tex",
  "Log price change on eigen change: Top 100 counties by 2021 eigen"
)

write_county_reg_file_no_control(
  irs_county_top200_2021,
  "reg_no_control_top200_counties_by_2021_eigen.tex",
  "Log price change on eigen change: Top 200 counties by 2021 eigen"
)

write_county_reg_file_no_control(
  irs_county_top100_change,
  "reg_no_control_top100_counties_by_eigen_change.tex",
  "Log price change on eigen change: Top 100 counties by eigen change"
)

write_county_reg_file_no_control(
  irs_county_top200_change,
  "reg_no_control_top200_counties_by_eigen_change.tex",
  "Log price change on eigen change: Top 200 counties by eigen change"
)

################################################################################
# County regressions: eigen change on price change, with and without 2001 price
################################################################################

write_county_reg_file_flip_no_control(
  irs_county_regs,
  "reg_flip_no_control_all_counties_by_2021_eigen.tex",
  "Eigen change on log price change: All counties"
)

write_county_reg_file_flip_with_control(
  irs_county_regs,
  "reg_flip_with_2001_price_control_all_counties_by_2021_eigen.tex",
  "Eigen change on log price change with 2001 price control: All counties"
)

write_county_reg_file_flip_no_control(
  irs_county_regs,
  "reg_flip_no_control_all_counties_by_eigen_change.tex",
  "Eigen change on log price change: All counties"
)

write_county_reg_file_flip_with_control(
  irs_county_regs,
  "reg_flip_with_2001_price_control_all_counties_by_eigen_change.tex",
  "Eigen change on log price change with 2001 price control: All counties"
)

write_county_reg_file_flip_no_control(
  irs_county_top100_2021,
  "reg_flip_no_control_top100_counties_by_2021_eigen.tex",
  "Eigen change on log price change: Top 100 counties by 2021 eigen"
)

write_county_reg_file_flip_with_control(
  irs_county_top100_2021,
  "reg_flip_with_2001_price_control_top100_counties_by_2021_eigen.tex",
  "Eigen change on log price change with 2001 price control: Top 100 counties by 2021 eigen"
)

write_county_reg_file_flip_no_control(
  irs_county_top200_2021,
  "reg_flip_no_control_top200_counties_by_2021_eigen.tex",
  "Eigen change on log price change: Top 200 counties by 2021 eigen"
)

write_county_reg_file_flip_with_control(
  irs_county_top200_2021,
  "reg_flip_with_2001_price_control_top200_counties_by_2021_eigen.tex",
  "Eigen change on log price change with 2001 price control: Top 200 counties by 2021 eigen"
)

write_county_reg_file_flip_no_control(
  irs_county_top100_change,
  "reg_flip_no_control_top100_counties_by_eigen_change.tex",
  "Eigen change on log price change: Top 100 counties by eigen change"
)

write_county_reg_file_flip_with_control(
  irs_county_top100_change,
  "reg_flip_with_2001_price_control_top100_counties_by_eigen_change.tex",
  "Eigen change on log price change with 2001 price control: Top 100 counties by eigen change"
)

write_county_reg_file_flip_no_control(
  irs_county_top200_change,
  "reg_flip_no_control_top200_counties_by_eigen_change.tex",
  "Eigen change on log price change: Top 200 counties by eigen change"
)

write_county_reg_file_flip_with_control(
  irs_county_top200_change,
  "reg_flip_with_2001_price_control_top200_counties_by_eigen_change.tex",
  "Eigen change on log price change with 2001 price control: Top 200 counties by eigen change"
)

################################################################################
# Consolidated tables
################################################################################

################################################################################
# Consolidated metro tables: no-controls regressions in one 3-column table
# Columns: Full sample, Top 20 by 2021 eigen, Top 100 by 2021 eigen
################################################################################

library(dplyr)
library(stargazer)

irs_metro_regs <- irs_metro %>%
  filter(
    !is.na(log_price_change),
    !is.na(eigen_change),
    !is.na(rank_2001),
    !is.na(rank_2021),
    !is.na(irs_metro_eigen_2001),
    !is.na(irs_metro_eigen_2021)
  ) %>%
  mutate(
    improvement = rank_2001 - rank_2021   # positive = improvement
  )

irs_top200_2021 <- irs_metro_regs %>%
  arrange(desc(irs_metro_eigen_2021)) %>%
  slice_head(n = 200)

irs_top100_2021 <- irs_metro_regs %>%
  arrange(desc(irs_metro_eigen_2021)) %>%
  slice_head(n = 100)

################################################################################
# Table 1: log price change on eigen change (no controls)
################################################################################

reg_all_eigen_nc    <- lm(log_price_change ~ eigen_change, data = irs_metro_regs)
reg_top200_eigen_nc  <- lm(log_price_change ~ eigen_change, data = irs_top200_2021)
reg_top100_eigen_nc <- lm(log_price_change ~ eigen_change, data = irs_top100_2021)

stargazer(
  reg_all_eigen_nc, reg_top200_eigen_nc, reg_top100_eigen_nc,
  type = "latex",
  title = "Log Price Change on Eigenvalue Change",
  dep.var.labels = "2001--2021 Log Price Change",
  column.labels = c("Full Sample", "Top 200", "Top 100"),
  covariate.labels = c("Eigenvalue Change (2001--2021)"),
  omit.stat = c("adj.rsq", "f", "ser"),
  digits = 4,
  out = file.path(output_dir, "regs", "reg_no_control_combined_full_top200_top100.tex")
)

################################################################################
# Table 2: log price change on improvement (rank change, no controls)
# improvement = rank_2001 - rank_2021, so positive = good
################################################################################

reg_all_improve_nc    <- lm(log_price_change ~ improvement, data = irs_metro_regs)
reg_top200_improve_nc  <- lm(log_price_change ~ improvement, data = irs_top200_2021)
reg_top100_improve_nc <- lm(log_price_change ~ improvement, data = irs_top100_2021)

stargazer(
  reg_all_improve_nc, reg_top200_improve_nc, reg_top100_improve_nc,
  type = "latex",
  title = "Log Price Change on Rank Improvement",
  dep.var.labels = "2001--2021 Log Price Change",
  column.labels = c("Full Sample", "Top 200", "Top 100"),
  covariate.labels = c("Improvement in Rank (2001--2021)"),
  omit.stat = c("adj.rsq", "f", "ser"),
  digits = 4,
  out = file.path(output_dir, "regs", "reg_improvement_no_control_combined_full_top200_top100.tex")
)


################################################################################
# Rank improvement regressions WITH initial rank control (no file output)
# Columns: Full sample, Top 200, Top 100
################################################################################

library(dplyr)
library(stargazer)

irs_metro_regs <- irs_metro %>%
  filter(
    !is.na(log_price_change),
    !is.na(rank_2001),
    !is.na(rank_2021),
    !is.na(irs_metro_eigen_2021)
  ) %>%
  mutate(
    improvement = rank_2001 - rank_2021   # positive = improvement
  )

irs_top200_2021 <- irs_metro_regs %>%
  arrange(desc(irs_metro_eigen_2021)) %>%
  slice_head(n = 200)

irs_top100_2021 <- irs_metro_regs %>%
  arrange(desc(irs_metro_eigen_2021)) %>%
  slice_head(n = 100)

# regressions with initial rank control
reg_all    <- lm(log_price_change ~ improvement + rank_2001, data = irs_metro_regs)
reg_top200 <- lm(log_price_change ~ improvement + rank_2001, data = irs_top200_2021)
reg_top100 <- lm(log_price_change ~ improvement + rank_2001, data = irs_top100_2021)

stargazer(
  reg_all, reg_top200, reg_top100,
  type = "latex",
  title = "Log price change on rank improvement with initial rank control",
  dep.var.labels = "2001--2021 log price change",
  column.labels = c("Full sample", "Top 200", "Top 100"),
  covariate.labels = c("Rank improvement (2001--2021)", "Rank, 2001"),
  omit.stat = c("adj.rsq", "f", "ser"),
  digits = 4
)

################################################################################
# BLS wages data metro
# Keep all old MSA -> CBSA matches from the crosswalk
# Then merge to IRS metro and only then collapse to unique CBSA rows
################################################################################

library(readxl)
library(dplyr)
library(stargazer)

#---------------------------#
# Crosswalk: keep ALL old MSA -> CBSA matches
#---------------------------#

crosswalk_all <- read_xls(file.path(raw_data, "FR05_CBSA_MSA_XWALK_pub.xls")) %>%
  transmute(
    old_msa = as.character(`Old MSA`),
    cbsa = as.numeric(`New MSA - if blank then rural area (set equal to first 2 digits of ssa code)`)
  ) %>%
  filter(
    !is.na(old_msa),
    !is.na(cbsa),
    nchar(old_msa) == 4
  ) %>%
  distinct(old_msa, cbsa)

#---------------------------#
# 2001 wages: old MSA codes
# Keep all crosswalked matches
#---------------------------#

wage01_1 <- read_xls(file.path(raw_data, "oes01ma/MSA_2001_dl_1.xls"))
wage01_2 <- read_xls(file.path(raw_data, "oes01ma/MSA_2001_dl_2.xls"))
wage01_3 <- read_xls(file.path(raw_data, "oes01ma/MSA_2001_dl_3.xls"))

wage01_all <- bind_rows(wage01_1, wage01_2, wage01_3) %>%
  filter(occ_title == "Industry Total") %>%
  transmute(
    old_msa = as.character(area),
    mean01 = as.numeric(a_mean),
    median01 = as.numeric(a_median)
  ) %>%
  filter(!is.na(old_msa)) %>%
  inner_join(crosswalk_all, by = "old_msa")

#---------------------------#
# 2021 wages: CBSA codes
#---------------------------#

wage21 <- read_xlsx(file.path(raw_data, "oesm21ma/oesm21ma/MSA_M2021_dl.xlsx")) 
#wage21_2 <- read_xlsx(file.path(raw_data, "oesm21ma/oesm21ma/BOS_M2021_dl.xlsx"))

#wage21 <- rbind(wage21, wage21_2)

wage21 <- wage21 %>%
  filter(OCC_TITLE == "All Occupations") %>%
  transmute(
    cbsa = as.numeric(AREA),
    mean21 = as.numeric(A_MEAN),
    median21 = as.numeric(A_MEDIAN)
  ) %>%
  filter(!is.na(cbsa)) %>%
  distinct(cbsa, .keep_all = TRUE)

#---------------------------#
# IRS metro data: unique CBSA rows
# This is the sample you ultimately want
#---------------------------#

irs_unique <- irs_metro %>%
  transmute(
    cbsa = as.numeric(cbsa),
    irs_metro_eigen_2001,
    irs_metro_eigen_2021,
    rank_2001,
    rank_2021
  ) %>%
  distinct(cbsa, .keep_all = TRUE)

#---------------------------#
# Merge in this order:
# 2001 wages (many-to-many through crosswalk)
# -> 2021 wages by cbsa
# -> IRS by cbsa
# -> then collapse duplicates at cbsa using the IRS-defined sample
#---------------------------#

wages_regs <- wage01_all %>%
  inner_join(wage21, by = "cbsa") %>%
  inner_join(irs_unique, by = "cbsa") %>%
  group_by(cbsa) %>%
  reframe(
    mean01 = mean(mean01, na.rm = TRUE),
    median01 = mean(median01, na.rm = TRUE),
    mean21 = first(mean21),
    median21 = first(median21),
    irs_metro_eigen_2001 = first(irs_metro_eigen_2001),
    irs_metro_eigen_2021 = first(irs_metro_eigen_2021),
    rank_2001 = first(rank_2001),
    rank_2021 = first(rank_2021)
  ) %>%
  mutate(
    eigen_change = irs_metro_eigen_2021 - irs_metro_eigen_2001,
    improvement = rank_2001 - rank_2021,
    log_wage_change = log(mean21) - log(mean01)
  ) %>%
  filter(
    !is.na(log_wage_change),
    !is.na(eigen_change),
    !is.na(improvement),
    !is.na(irs_metro_eigen_2021)
  )

wages_top200 <- wages_regs %>%
  arrange(desc(irs_metro_eigen_2021)) %>%
  slice_head(n = 200)

wages_top100 <- wages_regs %>%
  arrange(desc(irs_metro_eigen_2021)) %>%
  slice_head(n = 100)

################################################################################
# Table 1: log wage change on eigenvalue change
################################################################################

reg_wage_eigen_full   <- lm(log_wage_change ~ eigen_change, data = wages_regs)
reg_wage_eigen_top200 <- lm(log_wage_change ~ eigen_change, data = wages_top200)
reg_wage_eigen_top100 <- lm(log_wage_change ~ eigen_change, data = wages_top100)

stargazer(
  reg_wage_eigen_full, reg_wage_eigen_top200, reg_wage_eigen_top100,
  type = "latex",
  title = "Log Wage Change on Eigenvalue Change",
  dep.var.labels = "2001--2021 Log Wage Change",
  column.labels = c("Full Sample", "Top 200", "Top 100"),
  covariate.labels = c("Eigenvalue Change (2001--2021)"),
  omit.stat = c("adj.rsq", "f", "ser"),
  digits = 4
)

################################################################################
# Table 2: log wage change on rank improvement
################################################################################

reg_wage_improve_full   <- lm(log_wage_change ~ improvement, data = wages_regs)
reg_wage_improve_top200 <- lm(log_wage_change ~ improvement, data = wages_top200)
reg_wage_improve_top100 <- lm(log_wage_change ~ improvement, data = wages_top100)

stargazer(
  reg_wage_improve_full, reg_wage_improve_top200, reg_wage_improve_top100,
  type = "latex",
  title = "Log Wage Change on Rank Improvement",
  dep.var.labels = "2001--2021 Log Wage Change",
  column.labels = c("Full Sample", "Top 200", "Top 100"),
  covariate.labels = c("Improvement in Rank (2001--2021)"),
  omit.stat = c("adj.rsq", "f", "ser"),
  digits = 4
)


################################################################################
# BLS wages data metro: 2011 to 2021
# 2011 files already use CBSA-style AREA codes, so no crosswalk is needed
################################################################################

library(readxl)
library(dplyr)
library(stargazer)

#---------------------------#
# 2011 wages: CBSA codes
#---------------------------#

wage11_1 <- read_xls(file.path(raw_data, "MSA_M2011_dl_1_AK_IN.xls"))
wage11_2 <- read_xls(file.path(raw_data, "MSA_M2011_dl_2_KS_NY.xls"))
wage11_3 <- read_xls(file.path(raw_data, "MSA_M2011_dl_3_OH_WY.xls"))

wage11 <- bind_rows(
  wage11_1 %>% mutate(across(everything(), as.character)),
  wage11_2 %>% mutate(across(everything(), as.character)),
  wage11_3 %>% mutate(across(everything(), as.character))
) %>%
  filter(OCC_TITLE == "All Occupations") %>%
  transmute(
    cbsa = as.numeric(AREA),
    mean11 = as.numeric(A_MEAN),
    median11 = as.numeric(A_MEDIAN)
  ) %>%
  filter(!is.na(cbsa)) %>%
  distinct(cbsa, .keep_all = TRUE)

#---------------------------#
# 2021 wages: CBSA codes
#---------------------------#

wage21 <- read_xlsx(file.path(raw_data, "oesm21ma/oesm21ma/MSA_M2021_dl.xlsx")) %>%
  filter(OCC_TITLE == "All Occupations") %>%
  transmute(
    cbsa = as.numeric(AREA),
    mean21 = as.numeric(A_MEAN),
    median21 = as.numeric(A_MEDIAN)
  ) %>%
  filter(!is.na(cbsa)) %>%
  distinct(cbsa, .keep_all = TRUE)

#---------------------------#
# IRS metro data: unique CBSA rows
#---------------------------#

irs_metro <- read.csv(file.path(input_dir, "irs_pagerank_combined.csv")) %>%
  select(name, cbsa, irs_metro_eigen_2011, irs_metro_eigen_2021) %>%
  mutate(rank_2011 = rank(-irs_metro_eigen_2011, na.last =TRUE), rank_2021 = rank(-irs_metro_eigen_2021, na.last = TRUE))

irs_unique <- irs_metro %>%
  transmute(
    cbsa = as.numeric(cbsa),
    irs_metro_eigen_2021,
    irs_metro_eigen_2011,
    rank_2021,
    rank_2011
  ) %>%
  distinct(cbsa, .keep_all = TRUE)

#---------------------------#
# Merge wages to IRS metro data
#---------------------------#

wages_regs <- wage11 %>%
  inner_join(wage21, by = "cbsa") %>%
  inner_join(irs_unique, by = "cbsa") %>%
  mutate(
    eigen_change = irs_metro_eigen_2021 - irs_metro_eigen_2011,
    improvement = rank_2011 - rank_2021,
    log_wage_change = log(mean21) - log(mean11)
  ) %>%
  filter(
    !is.na(log_wage_change),
    !is.na(eigen_change),
    !is.na(improvement),
    !is.na(irs_metro_eigen_2011)
  )

wages_top200 <- wages_regs %>%
  arrange(desc(irs_metro_eigen_2011)) %>%
  slice_head(n = 200)

wages_top100 <- wages_regs %>%
  arrange(desc(irs_metro_eigen_2011)) %>%
  slice_head(n = 100)

################################################################################
# Table 1: log wage change on eigenvalue change
################################################################################

reg_wage_eigen_full   <- lm(log_wage_change ~ eigen_change, data = wages_regs)
reg_wage_eigen_top200 <- lm(log_wage_change ~ eigen_change, data = wages_top200)
reg_wage_eigen_top100 <- lm(log_wage_change ~ eigen_change, data = wages_top100)

stargazer(
  reg_wage_eigen_full, reg_wage_eigen_top200, reg_wage_eigen_top100,
  type = "latex",
  title = "Log Wage Change on Eigenvalue Change",
  dep.var.labels = "2011--2021 Log Wage Change",
  column.labels = c("Full Sample", "Top 200", "Top 100"),
  covariate.labels = c("Eigenvalue Change (2011--2021)"),
  omit.stat = c("adj.rsq", "f", "ser"),
  digits = 4
)

################################################################################
# Table 2: log wage change on rank improvement
################################################################################

reg_wage_improve_full   <- lm(log_wage_change ~ improvement, data = wages_regs)
reg_wage_improve_top200 <- lm(log_wage_change ~ improvement, data = wages_top200)
reg_wage_improve_top100 <- lm(log_wage_change ~ improvement, data = wages_top100)

stargazer(
  reg_wage_improve_full, reg_wage_improve_top200, reg_wage_improve_top100,
  type = "latex",
  title = "Log Wage Change on Rank Improvement",
  dep.var.labels = "2011--2021 Log Wage Change",
  column.labels = c("Full Sample", "Top 200", "Top 100"),
  covariate.labels = c("Improvement in Rank (2011--2021)"),
  omit.stat = c("adj.rsq", "f", "ser"),
  digits = 4
)


