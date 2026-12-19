# =============================================================================
# 01_load_data.R: Read the raw data
#   Input : data/raw_walmart_data.csv
#   Output: walmart_raw (data frame, 6435 rows x 8 columns)
# =============================================================================

walmart_raw <- read.csv("data/raw_walmart_data.csv", stringsAsFactors = FALSE)
