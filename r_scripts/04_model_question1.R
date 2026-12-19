# =============================================================================
# 04_model_question1.R: Q1 model. Which factors drive weekly sales?
#   Input : walmart (from 02_clean_data.R)
#   Output: fe_fit, re_fit
#           outputs/table1_question1_re_coefficients.csv
#           outputs/fig7_question1_effects.png
# =============================================================================
library(dplyr)
library(plm)
library(ggplot2)

# -----------------------------------------------------------------------------
# Step 1. Standardize the economic variables
#   Input : walmart
#   Output: walmart with Temperature_z, Fuel_Price_z, CPI_z, Unemployment_z
#           (mean 0, SD 1, so their coefficients are comparable)
# -----------------------------------------------------------------------------
walmart <- walmart %>%
  mutate(Temperature_z  = as.numeric(scale(Temperature)),
         Fuel_Price_z   = as.numeric(scale(Fuel_Price)),
         CPI_z          = as.numeric(scale(CPI)),
         Unemployment_z = as.numeric(scale(Unemployment)))

# -----------------------------------------------------------------------------
# Step 2. Model formula
#   Input : variable names
#   Output: f_q1
#   log(Weekly_Sales): a coefficient b means a 100*(exp(b)-1) % change in sales.
#   Month controls for the season; Holiday_Type gives one effect per holiday.
# -----------------------------------------------------------------------------
f_q1 <- log(Weekly_Sales) ~ Temperature_z + Fuel_Price_z + CPI_z + Unemployment_z +
  Holiday_Type + Month

# -----------------------------------------------------------------------------
# Step 3. Panel models: fixed effects and random effects
#   Input : walmart, f_q1
#   Output: walmart_panel (index: Store, Date), fe_fit, re_fit
#   Fitted on all 6435 store-weeks (45 stores x 143 weeks).
# -----------------------------------------------------------------------------
walmart_panel <- pdata.frame(walmart, index = c("Store", "Date"))

fe_fit <- plm(f_q1, data = walmart_panel, model = "within")
re_fit <- plm(f_q1, data = walmart_panel, model = "random")
print(summary(fe_fit))
print(summary(re_fit))

# -----------------------------------------------------------------------------
# Step 4. Coefficient table (random effects)
#   Input : re_fit
#   Output: coef_table -> outputs/table1_question1_re_coefficients.csv
#   RE_pct = % change in sales for +1 SD of an economic variable,
#   a holiday week vs a normal week, or a month vs January.
# -----------------------------------------------------------------------------
terms_q1 <- names(coef(re_fit))[-1]
coef_table <- data.frame(
  RE_estimate  = coef(re_fit)[terms_q1],
  RE_pct       = 100 * (exp(coef(re_fit)[terms_q1]) - 1),
  RE_p         = summary(re_fit)$coefficients[terms_q1, 4]
)
print(round(coef_table, 4))
write.csv(round(coef_table, 4), "outputs/table1_question1_re_coefficients.csv")

# -----------------------------------------------------------------------------
# Step 5. Effect chart
#   Input : re_fit
#   Output: outputs/fig7_question1_effects.png (% change with 95% confidence interval)
# -----------------------------------------------------------------------------
re_coefs <- summary(re_fit)$coefficients[terms_q1, ]
effects_df <- data.frame(
  term = terms_q1,
  est  = re_coefs[, 1],
  se   = re_coefs[, 2]
) %>%
  mutate(Pct   = 100 * (exp(est) - 1),
         Low   = 100 * (exp(est - 1.96 * se) - 1),
         High  = 100 * (exp(est + 1.96 * se) - 1),
         Group = case_when(grepl("^Month", term)        ~ "Season (vs January)",
                           grepl("^Holiday_Type", term) ~ "Holiday week (vs normal week)",
                           TRUE                         ~ "Economy (+1 SD)"),
         Label = gsub("^Month|^Holiday_Type|_z$", "", term),
         Label = gsub("_", " ", Label),
         Label = reorder(Label, Pct))

p_effects <- ggplot(effects_df, aes(Pct, Label, colour = Group)) +
  geom_vline(xintercept = 0, colour = "grey50") +
  geom_errorbar(aes(xmin = Low, xmax = High), width = 0.3, orientation = "y") +
  geom_point(size = 2.5) +
  geom_text(aes(label = sprintf("%+.1f%%", Pct)), vjust = -0.9, size = 2.8,
            show.legend = FALSE) +
  facet_grid(Group ~ ., scales = "free_y", space = "free_y") +
  scale_colour_manual(values = c("Season (vs January)"           = "#2166AC",
                                 "Holiday week (vs normal week)" = "#B2182B",
                                 "Economy (+1 SD)"               = "grey30")) +
  labs(title = "What drives weekly sales? Effect on sales within the same store",
       subtitle = "Random effects model, log(sales); bars = 95% confidence interval",
       x = "% change in weekly sales", y = NULL) +
  theme_minimal() +
  theme(legend.position = "none",
        strip.text.y = element_text(angle = 0, hjust = 0, face = "bold"))
print(p_effects)
ggsave("outputs/fig7_question1_effects.png", p_effects, width = 9, height = 7, dpi = 300)
