
################################################################################
# Master file to produce geopagerank
# August 2025
################################################################################

# insert path to the raw data folder (read only: nothing is written here)
raw_dir <- "G:/.shortcut-targets-by-id/1boJDCakyAAS94F5KjSRVfXd4ICmDvdRP/Measuring and Pricing Neighborhood Characteristics/clean_pagerank/data/raw"

# insert path to the clean_pagerank folder of the GitHub repository
# (intermediate data and all output are written here; scripts are run from its code folder)
wd <- "C:/Users/claireym/Desktop/geopagerank/replication_material/clean_pagerank"
code_dir <- paste0(wd, "/code")

# Set to python location
python_path <- "C:/Users/claireym/AppData/Local/Python/pythoncore-3.14-64/python.exe"


################################################################################
# Setup
################################################################################

# folders written by the scripts
for (d in c("data/processed", "data/rankings", "data/irs_acs_subset", "output", "output/12_5_2025")) {
  dir.create(file.path(wd, d), recursive = TRUE, showWarnings = FALSE)
}

library(reticulate)
use_python(python_path, required = FALSE)
py$wd <- wd
py_run_string(paste0("raw_dir = r'''", raw_dir, "'''"))

################################################################################
################################################################################
#
# Start analysis
#
################################################################################
################################################################################

################################################################################
# Process raw data
################################################################################

# Take raw ACS data and make subsets 
source(paste0(code_dir, "/subordinate/Clean_ACS.R"))

# Take raw IRS data and clean
library(reticulate)

py_run_string(paste0("wd = r'''", wd, "'''"))
source_python(paste0(code_dir, "/subordinate/irs_data_clean.py"))

# Data Axel not local


################################################################################
# Generate rankings
################################################################################

# Generate ACS rankings
source(paste0(code_dir, "/subordinate/Pagerank_on_ACS.R"))

# Generate IRS county rankings
library(reticulate)

py_run_string(paste0("wd = r'''", wd, "'''"))
source_python(paste0(code_dir, "/subordinate/IRS_metro_pageranks.py"))

# Generate IRS metro rankings
library(reticulate)

py_run_string(paste0("wd = r'''", wd, "'''"))
source_python(paste0(code_dir, "/subordinate/geo_pagerank.py"))

# Generate Data Axel ranking
# source_python(paste0(code_dir, "/subordinate/data_axel_pagerank.py))


################################################################################
# Make clean outputs
################################################################################

# ACS data already clean

# IRS data
source(paste0(code_dir, "/subordinate/make_one_IRS_file.R"))

# Data Axel
# source(paste0(code_dir, "/subordinate/Data_axel_for_web.R"))


################################################################################
# For Overleaf 11/21/2025
################################################################################


#source(paste0(code_dir, "/subordinate/ACS_Overleaf_11_21_2025.R"))

#source(paste0(code_dir, "/subordinate/IRS_Overleaf_11_21_2025.R"))

#source(paste0(code_dir, "/subordinate/IRS_ACS_rankings_comparison_11_21_2025.R"))


################################################################################
# For Overleaf 12/05/2025
################################################################################

# RUN IRS metro ranking on ACS subset
py_run_string(paste0("wd = r'''", wd, "'''"))
source_python(paste0(code_dir, "/subordinate/replicate_ACS_IRS_comparison_12_4_2025.py"))

# compare ACS and IRS results on the same set of metros; also generate many plots
source(paste0(code_dir, "/subordinate/IRS_metro_rankings_12_4_2025.R"))








