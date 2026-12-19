# =============================================================================
# 02_clean_data.R: Data preprocessing
#   Input : walmart_raw 
#   Output: walmart 
#           data/preprocessed_walmart_data.csv
# =============================================================================
library(dplyr)
library(lubridate)

# -----------------------------------------------------------------------------
# Step 1. Check the structure
#   Input : walmart_raw
#   Output: printed dimensions, column types and summary statistics
# -----------------------------------------------------------------------------
print(dim(walmart_raw))   # 6435 rows (45 stores x 143 weeks), 8 columns
str(walmart_raw)
print(summary(walmart_raw))

# -----------------------------------------------------------------------------
# Step 2. Missing values
#   Input : walmart_raw
#   Output: walmart_raw with no NAs. Economic variables are filled with the
#           median of the same store; rows with missing sales are dropped.
# -----------------------------------------------------------------------------
na_count <- colSums(is.na(walmart_raw))
cat("Number of NAs per column:\n"); print(na_count)
if (sum(na_count) > 0) {
  walmart_raw <- walmart_raw %>%
    group_by(Store) %>%
    mutate(across(c(Temperature, Fuel_Price, CPI, Unemployment),
                  ~ ifelse(is.na(.x), median(.x, na.rm = TRUE), .x))) %>%
    ungroup() %>%
    filter(!is.na(Weekly_Sales))
}

# -----------------------------------------------------------------------------
# Step 3. Duplicate rows
#   Input : walmart_raw
#   Output: printed number of duplicated rows and duplicated (Store, Date) pairs
# -----------------------------------------------------------------------------
cat("Fully duplicated rows:", sum(duplicated(walmart_raw)), "\n")
cat("Duplicated (Store, Date) pairs:", sum(duplicated(walmart_raw[, c("Store", "Date")])), "\n")

# -----------------------------------------------------------------------------
# Step 4. Convert data types
#   Input : walmart_raw
#   Output: walmart, without duplicates, sorted by Store and Date, with
#           Date as Date (from dd-mm-yyyy), Store and Holiday_Flag as factors
# -----------------------------------------------------------------------------
walmart <- walmart_raw %>%
  distinct() %>%
  mutate(
    Date         = dmy(Date),
    Store        = factor(Store),
    Holiday_Flag = factor(Holiday_Flag, levels = c(0, 1),
                          labels = c("Non-holiday", "Holiday"))
  ) %>%
  arrange(Store, Date)
stopifnot(!anyNA(walmart$Date))

# -----------------------------------------------------------------------------
# Step 5. Plausibility checks
#   Input : walmart
#   Output: printed time range, weeks per store, non-positive sales,
#           ranges of the economic variables and the flagged holiday weeks
# -----------------------------------------------------------------------------
cat("Time range:", format(min(walmart$Date)), "->", format(max(walmart$Date)), "\n")
weeks_per_store <- table(walmart$Store)
cat("Weeks per store: min =", min(weeks_per_store), ", max =", max(weeks_per_store), "\n")
cat("Weeks with sales <= 0:", sum(walmart$Weekly_Sales <= 0), "\n")
print(summary(walmart[, c("Temperature", "Fuel_Price", "CPI", "Unemployment")]))
cat("Weeks flagged as Holiday:\n")
print(sort(unique(walmart$Date[walmart$Holiday_Flag == "Holiday"])))

# -----------------------------------------------------------------------------
# Step 6. Outliers (1.5*IQR rule within each store)
#   Input : walmart
#   Output: walmart with a new logical column Outlier (flagged, not removed)
#   Each store is checked against its own sales, because sales levels differ a
#   lot across stores. Outliers are kept because most are holiday-season peaks.
# -----------------------------------------------------------------------------
walmart <- walmart %>%
  group_by(Store) %>%
  mutate(Q1 = quantile(Weekly_Sales, 0.25),
         Q3 = quantile(Weekly_Sales, 0.75),
         Outlier = Weekly_Sales < Q1 - 1.5 * (Q3 - Q1) |
                   Weekly_Sales > Q3 + 1.5 * (Q3 - Q1)) %>%
  ungroup() %>%
  select(-Q1, -Q3)

print(table(walmart$Outlier))
outlier_check <- walmart %>%
  filter(Outlier) %>%
  summarise(n_outliers = n(),
            in_holiday = sum(Holiday_Flag == "Holiday"),
            in_Nov_Dec = sum(month(Date) %in% c(11, 12)))
print(outlier_check)

# -----------------------------------------------------------------------------
# Step 7. Create new variables
#   Input : walmart
#   Output: walmart with Year, Month, Week and Holiday_Type
#   Holiday_Type splits Holiday_Flag into the 4 holidays and adds
#   "Pre-Christmas" (weeks ending 11-24 Dec), the busiest weeks, which the data
#   does not flag. Each Date is the Friday that ends the week (Sat-Fri).
# -----------------------------------------------------------------------------
walmart <- walmart %>%
  mutate(Year  = year(Date),
         Month = factor(month(Date, label = TRUE), ordered = FALSE),
         Week  = isoweek(Date),
         Holiday_Type = case_when(
           Holiday_Flag == "Holiday" & month(Date) == 2  ~ "Super Bowl",
           Holiday_Flag == "Holiday" & month(Date) == 9  ~ "Labor Day",
           Holiday_Flag == "Holiday" & month(Date) == 11 ~ "Thanksgiving",
           Holiday_Flag == "Holiday" & month(Date) == 12 ~ "Christmas",
           month(Date) == 12 & day(Date) >= 11 & day(Date) <= 24 ~ "Pre-Christmas",
           TRUE ~ "None"),
         Holiday_Type = factor(Holiday_Type,
                               levels = c("None", "Super Bowl", "Labor Day", "Thanksgiving",
                                          "Pre-Christmas", "Christmas")))
print(walmart %>% filter(Holiday_Type != "None") %>% distinct(Date, Holiday_Type) %>% arrange(Date))

# -----------------------------------------------------------------------------
# Step 8. Save the preprocessed data
#   Input : walmart
#   Output: data/preprocessed_walmart_data.csv 
# -----------------------------------------------------------------------------
cat("Data after preprocessing:", nrow(walmart), "rows,", ncol(walmart), "columns\n")
write.csv(walmart %>% mutate(Date = format(Date, "%Y-%m-%d"),
                             across(where(is.factor), as.character)),
          "data/preprocessed_walmart_data.csv", row.names = FALSE)
