# =============================================================================
# 05_evaluation_question2.R: Q2 evaluation on the 12 test weeks
#   Input : test_q2, lm_q2, rf_q2, pred_naive (from 04_model_question2.R)
#   Output: outputs/table3_question2_evaluation.csv
#           outputs/fig7_question2_predicted_vs_actual.png
# =============================================================================
library(ggplot2)

# -----------------------------------------------------------------------------
# Step 1. Evaluate on the 12 test weeks
#   Input : test_q2, lm_q2, rf_q2, pred_naive
#   Output: q2_eval (RMSE, MAE, MAPE) -> outputs/table3_question2_evaluation.csv
#   Lower is better for all three metrics.
# -----------------------------------------------------------------------------
metrics <- function(actual, pred) {
  c(RMSE = sqrt(mean((actual - pred)^2)),
    MAE  = mean(abs(actual - pred)),
    MAPE = mean(abs((actual - pred) / actual)) * 100)
}

pred_lm <- predict(lm_q2, newdata = test_q2)
pred_rf <- predict(rf_q2, newdata = test_q2)

q2_eval <- rbind(Baseline_Same_Week_Last_Year = metrics(test_q2$Weekly_Sales, pred_naive),
                 Linear_Regression           = metrics(test_q2$Weekly_Sales, pred_lm),
                 Random_Forest               = metrics(test_q2$Weekly_Sales, pred_rf))
print(round(q2_eval, 2))
write.csv(round(q2_eval, 2), "outputs/table3_question2_evaluation.csv")

# -----------------------------------------------------------------------------
# Step 2. Predicted vs actual plot
#   Input : test_q2, pred_naive, pred_lm, pred_rf, q2_eval
#   Output: outputs/fig7_question2_predicted_vs_actual.png (metrics shown in the legend)
# -----------------------------------------------------------------------------
pred_df <- data.frame(
  Date   = rep(test_q2$Date, 4),
  Sales  = c(test_q2$Weekly_Sales, pred_naive, pred_lm, pred_rf) / 1e6,
  Series = factor(rep(c("Actual", "Baseline: same week last year",
                        "Linear regression", "Random forest"), each = h),
                  levels = c("Actual", "Baseline: same week last year",
                             "Linear regression", "Random forest"))
)
fmt_metrics <- function(m) sprintf("RMSE %s | MAE %s | MAPE %.2f%%",
                                   format(round(m["RMSE"]), big.mark = ","),
                                   format(round(m["MAE"]), big.mark = ","), m["MAPE"])
legend_labels <- c(
  "Actual"                        = "Actual",
  "Baseline: same week last year" = paste0("Baseline: same week last year\n",
                                           fmt_metrics(q2_eval["Baseline_Same_Week_Last_Year", ])),
  "Linear regression"             = paste0("Linear regression\n",
                                           fmt_metrics(q2_eval["Linear_Regression", ])),
  "Random forest"                 = paste0("Random forest\n",
                                           fmt_metrics(q2_eval["Random_Forest", ]))
)
p_pred <- ggplot(pred_df, aes(Date, Sales, colour = Series)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.5) +
  scale_colour_manual(values = c("Actual" = "black",
                                 "Baseline: same week last year" = "grey60",
                                 "Linear regression" = "#2166AC",
                                 "Random forest" = "#B2182B"),
                      labels = legend_labels) +
  guides(colour = guide_legend(ncol = 2)) +
  labs(title = paste("Store", store_id, "- predicted vs actual sales (12 test weeks)"),
       subtitle = "Legend: error of each method on the 12 test weeks (lower is better)",
       x = NULL, y = "Weekly sales (million USD)", colour = NULL) +
  theme_minimal() +
  theme(legend.position = "bottom")
print(p_pred)
ggsave("outputs/fig7_question2_predicted_vs_actual.png", p_pred, width = 9, height = 5.5, dpi = 300)
