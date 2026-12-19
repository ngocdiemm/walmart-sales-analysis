# =============================================================================
# 03_eda.R: Exploratory data analysis
#   Input : walmart (from 02_clean_data.R)
#   Output: outputs/fig1-fig6, fig9 and printed test results
# =============================================================================
library(dplyr)
library(tidyr)
library(ggplot2)


# -----------------------------------------------------------------------------
# Step 1. Trend over time (time series plot)
#   Input : walmart
#   Output: outputs/fig1_sales_trend.png
#   Total sales of all stores per week; holiday weeks marked in red.
# -----------------------------------------------------------------------------
total_weekly <- walmart %>%
  group_by(Date) %>%
  summarise(Total_Sales  = sum(Weekly_Sales) / 1e6,
            Holiday_Flag = first(Holiday_Flag), .groups = "drop") %>%
  mutate(Holiday_Name = case_when(
    Holiday_Flag != "Holiday" ~ NA_character_,
    month(Date) == 2  ~ "Super Bowl",
    month(Date) == 9  ~ "Labor Day",
    month(Date) == 11 ~ "Thanksgiving",
    month(Date) == 12 ~ "Christmas"))
holiday_weeks <- filter(total_weekly, Holiday_Flag == "Holiday")

p_trend <- ggplot(total_weekly, aes(Date, Total_Sales)) +
  geom_line(colour = "steelblue") +
  geom_point(data = holiday_weeks, aes(colour = "Holiday week"), size = 2.5) +
  geom_label(data = holiday_weeks, aes(label = Holiday_Name),
             colour = "#B2182B", size = 2.6, vjust = -0.6,
             linewidth = 0, fill = alpha("white", 0.8)) +
  scale_colour_manual(values = c("Holiday week" = "#B2182B"), name = NULL) +
  scale_x_date(date_breaks = "1 month", date_labels = "%b %Y",
               expand = expansion(mult = c(0.03, 0.01))) +
  labs(title = "Total weekly sales, all 45 stores",
       x = NULL, y = "Sales (million USD)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 7),
        panel.grid.minor.x = element_blank(),
        legend.position = "top")
print(p_trend)
ggsave("outputs/fig1_sales_trend.png", p_trend, width = 11, height = 5, dpi = 300)

# -----------------------------------------------------------------------------
# Step 2. Average sales by store (bar plot)
#   Input : walmart
#   Output: outputs/fig2_sales_by_store.png
# -----------------------------------------------------------------------------
store_avg <- walmart %>%
  group_by(Store) %>%
  summarise(Avg_Sales = mean(Weekly_Sales) / 1e6, .groups = "drop")

p_store <- ggplot(store_avg, aes(reorder(Store, -Avg_Sales), Avg_Sales)) +
  geom_col(fill = "steelblue") +
  labs(title = "Average weekly sales by store", x = "Store", y = "Sales (million USD)") +
  theme_minimal(base_size = 10) +
  theme(panel.grid.major.x = element_blank())
print(p_store)
ggsave("outputs/fig2_sales_by_store.png", p_store, width = 11, height = 4.5, dpi = 300)

# -----------------------------------------------------------------------------
# Step 3. Holiday vs non-holiday weeks (boxplot + Welch t-test)
#   Input : walmart
#   Output: printed summary table and t-test
#           outputs/fig3_holiday_effect.png
#   H0: mean sales in holiday weeks = mean sales in non-holiday weeks.
# -----------------------------------------------------------------------------
holiday_table <- walmart %>%
  group_by(Holiday_Flag) %>%
  summarise(n = n(),
            Mean_Sales   = mean(Weekly_Sales),
            Median_Sales = median(Weekly_Sales), .groups = "drop")
print(holiday_table)

holiday_test <- t.test(Weekly_Sales ~ Holiday_Flag, data = walmart)
print(holiday_test)

p_holiday <- ggplot(walmart, aes(Holiday_Flag, Weekly_Sales / 1e6, fill = Holiday_Flag)) +
  geom_boxplot(outlier.alpha = 0.3, show.legend = FALSE) +
  labs(title = "Weekly sales: holiday vs non-holiday weeks",
       x = NULL, y = "Weekly sales (million USD)") +
  theme_minimal()
print(p_holiday)
ggsave("outputs/fig3_holiday_effect.png", p_holiday, width = 6, height = 4.5, dpi = 300)

# -----------------------------------------------------------------------------
# Step 4. Sales by month (boxplot + one-way ANOVA)
#   Input : walmart
#   Output: printed ANOVA table
#           outputs/fig4_sales_by_month.png
#   H0: mean sales are equal across the 12 months.
# -----------------------------------------------------------------------------
month_anova <- aov(Weekly_Sales ~ Month, data = walmart)
print(summary(month_anova))

p_month <- ggplot(walmart, aes(Month, Weekly_Sales / 1e6)) +
  geom_boxplot(fill = "steelblue", alpha = 0.6, outlier.alpha = 0.3) +
  labs(title = "Weekly sales by month", x = NULL, y = "Weekly sales (million USD)") +
  theme_minimal()
print(p_month)
ggsave("outputs/fig4_sales_by_month.png", p_month, width = 8, height = 4.5, dpi = 300)

# -----------------------------------------------------------------------------
# Step 5. Outliers by month (bar plot)
#   Input : walmart (column Outlier)
#   Output: outlier_month (outlier count per month)
#           outputs/fig5_outliers_by_month.png
# -----------------------------------------------------------------------------
outlier_month <- walmart %>%
  filter(Outlier) %>%
  count(Month, .drop = FALSE) %>%
  mutate(Season = ifelse(Month %in% c("Nov", "Dec"), "Nov-Dec (holiday season)", "Other months"))

p_out <- ggplot(outlier_month, aes(Month, n, fill = Season)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = n), vjust = -0.4, size = 3.5) +
  scale_fill_manual(values = c("Nov-Dec (holiday season)" = "#B2182B", "Other months" = "grey70"),
                    name = NULL) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = paste0("Number of outliers by month (", sum(outlier_month$n), " in total)"),
       x = NULL, y = "Number of outlier weeks") +
  theme_minimal() +
  theme(panel.grid.major.x = element_blank(), legend.position = "top")
print(p_out)
ggsave("outputs/fig5_outliers_by_month.png", p_out, width = 8, height = 4.5, dpi = 300)

# -----------------------------------------------------------------------------
# Step 6. Correlation matrix (heatmap)
#   Input : walmart
#   Output: printed correlation matrix
#           outputs/fig6_correlation.png
# -----------------------------------------------------------------------------
num_vars <- walmart %>%
  mutate(Holiday = as.integer(Holiday_Flag == "Holiday")) %>%
  select(Weekly_Sales, Holiday, Temperature, Fuel_Price, CPI, Unemployment)

cor_mat <- cor(num_vars)
print(round(cor_mat, 3))

cor_long <- as.data.frame(as.table(cor_mat)) %>% rename(r = Freq)
p_cor <- ggplot(cor_long, aes(Var1, Var2, fill = r)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.2f", r)), size = 3) +
  scale_y_discrete(limits = rev(colnames(cor_mat))) +
  scale_fill_gradient2(low = "#B2182B", mid = "white", high = "#2166AC",
                       midpoint = 0, limits = c(-1, 1)) +
  labs(title = "Correlation matrix", x = NULL, y = NULL) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
print(p_cor)
ggsave("outputs/fig6_correlation.png", p_cor, width = 6.5, height = 5.5, dpi = 300)

# -----------------------------------------------------------------------------
# Step 7. Sales by month with outlier weeks (combines fig4 and fig5)
#   Input : walmart, outlier_month
#   Output: outputs/fig9_sales_outliers_by_month.png
#   Grey boxes = sales per month; points = outlier weeks, red for Nov-Dec;
#   numbers on top = outliers per month.
# -----------------------------------------------------------------------------
y_top <- max(walmart$Weekly_Sales) / 1e6 * 1.06
outlier_pts <- walmart %>%
  filter(Outlier) %>%
  mutate(Season = ifelse(Month %in% c("Nov", "Dec"), "Nov-Dec (holiday season)", "Other months"))

p_month_out <- ggplot(walmart, aes(Month, Weekly_Sales / 1e6)) +
  geom_boxplot(fill = "grey90", colour = "grey50", outlier.shape = NA, width = 0.6) +
  geom_jitter(data = outlier_pts, aes(colour = Season),
              width = 0.15, height = 0, size = 1.3, alpha = 0.75) +
  geom_text(data = outlier_month, aes(Month, y_top, label = n, colour = Season),
            inherit.aes = FALSE, fontface = "bold", size = 3.5, show.legend = FALSE) +
  scale_colour_manual(values = c("Nov-Dec (holiday season)" = "#B2182B", "Other months" = "grey45"),
                      name = "Outlier weeks:") +
  labs(title = "Weekly sales by month, with outlier weeks",
       subtitle = paste0("Numbers on top = outlier weeks per month (", sum(outlier_month$n),
                         " in total, flagged within each store)"),
       x = NULL, y = "Weekly sales (million USD)") +
  theme_minimal() +
  theme(panel.grid.major.x = element_blank(), legend.position = "top")
print(p_month_out)
ggsave("outputs/fig9_sales_outliers_by_month.png", p_month_out, width = 9, height = 5, dpi = 300)
