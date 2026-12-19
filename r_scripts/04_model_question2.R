# =============================================================================
# 04_model_question2.R: Q2 models. Forecast the next 12 weeks for one store
#   Input : walmart (from 02_clean_data.R)
#   Output: train_q2, test_q2, lm_q2, rf_q2, pred_naive
# =============================================================================
library(dplyr)
library(randomForest)

# -----------------------------------------------------------------------------
# Step 1. Train / test split
#   Input : walmart, store_id, h
#   Output: train_q2 (first 131 weeks), test_q2 (last 12 weeks)
#   Split by time: past weeks train the models, the last 12 weeks test them.
# -----------------------------------------------------------------------------
store_id <- 1
h <- 12

store_df <- walmart %>% filter(Store == store_id) %>% arrange(Date)
train_q2 <- head(store_df, nrow(store_df) - h)
test_q2  <- tail(store_df, h)
cat("Store", store_id, "- Train:", nrow(train_q2), "weeks | Test:", nrow(test_q2), "weeks\n")

# -----------------------------------------------------------------------------
# Step 2. Linear regression
#   Input : train_q2
#   Output: f_q2, lm_q2
# -----------------------------------------------------------------------------
f_q2 <- Weekly_Sales ~ Month + Holiday_Type + Temperature + Fuel_Price + CPI + Unemployment
lm_q2 <- lm(f_q2, data = train_q2)
print(summary(lm_q2))

# -----------------------------------------------------------------------------
# Step 3. Random forest
#   Input : train_q2, f_q2
#   Output: rf_q2 (500 trees)
# -----------------------------------------------------------------------------
set.seed(42)
rf_q2 <- randomForest(f_q2, data = train_q2, ntree = 500)
print(rf_q2)

# -----------------------------------------------------------------------------
# Step 4. Baseline: same week last year
#   Input : store_df
#   Output: pred_naive (sales of the same 12 weeks one year (52 weeks) earlier)
#   Not a model: a model is only useful if it beats this rule.
# -----------------------------------------------------------------------------
n_store    <- nrow(store_df)
pred_naive <- store_df$Weekly_Sales[(n_store - h + 1):n_store - 52]
