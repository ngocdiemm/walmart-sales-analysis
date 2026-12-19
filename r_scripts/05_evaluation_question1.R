# =============================================================================
# 05_evaluation_question1.R: Q1 evaluation
#   Input : fe_fit, re_fit (from 04_model_question1.R)
#   Output: printed Hausman test (chosen model)
#           outputs/table2_question1_model_fit.csv
# =============================================================================
library(plm)

# -----------------------------------------------------------------------------
# Step 1. Hausman test
#   Input : fe_fit, re_fit
#   Output: hausman (printed test and chosen model)
#   p < 0.05 -> fixed effects; otherwise -> random effects.
# -----------------------------------------------------------------------------
hausman <- phtest(fe_fit, re_fit)
print(hausman)
cat("Hausman p-value =", round(hausman$p.value, 3), "->",
    ifelse(hausman$p.value < 0.05, "fixed effects", "random effects"), "is chosen\n")

# -----------------------------------------------------------------------------
# Step 2. Goodness of fit
#   Input : re_fit
#   Output: q1_fit -> outputs/table2_question1_model_fit.csv
#   R2 = share of the within-store variation explained by the model.
# -----------------------------------------------------------------------------
q1_fit <- data.frame(
  Model = "Panel random effects",
  R2    = summary(re_fit)$r.squared["rsq"]
)
print(q1_fit)
write.csv(q1_fit, "outputs/table2_question1_model_fit.csv", row.names = FALSE)
