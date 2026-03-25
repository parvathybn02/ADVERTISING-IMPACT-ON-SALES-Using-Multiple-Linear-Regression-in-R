# ============================================================
#   ADVERTISING IMPACT ON SALES - LINEAR REGRESSION PROJECT
#   Complete R Implementation
#   Author: Data Analysis Project
# ============================================================

# ---------------------------------------------------------------
# STEP 1: INSTALL & LOAD REQUIRED PACKAGES
# ---------------------------------------------------------------
# Run this section FIRST if you haven't installed these packages.
# You only need to install once, then just load them.

# install.packages("ggplot2")       # For beautiful graphs
# install.packages("corrplot")      # For correlation plots
# install.packages("dplyr")         # For data manipulation
# install.packages("gridExtra")     # For arranging plots
# install.packages("caret")         # For model evaluation

library(ggplot2)
library(corrplot)
library(dplyr)
library(gridExtra)

cat("✅ All packages loaded successfully!\n")

# ---------------------------------------------------------------
# STEP 2: CREATE THE DATASET
# ---------------------------------------------------------------
# This dataset contains advertising spend (in $thousands) and
# resulting sales (in $thousands) across 200 observations.

set.seed(42)  # For reproducibility - ensures same results each run
n <- 200      # Number of observations

# Generate advertising data for 4 channels
TV        <- round(runif(n, 10, 300), 2)    # TV ads: $10K - $300K
Radio     <- round(runif(n,  5, 100), 2)    # Radio: $5K - $100K
Newspaper <- round(runif(n,  1,  80), 2)    # Newspaper: $1K - $80K
Online    <- round(runif(n, 20, 250), 2)    # Online: $20K - $250K

# Sales formula: TV and Online have strong impact, Radio moderate, Newspaper low
# Adding some random noise (epsilon) to simulate real-world variation
Sales <- round(
  3.0 +
  0.045 * TV +
  0.030 * Radio +
  0.008 * Newspaper +
  0.038 * Online +
  rnorm(n, mean = 0, sd = 1.5),  # Random error term
  2
)

# Combine into a data frame
advertising <- data.frame(TV, Radio, Newspaper, Online, Sales)

cat("\n✅ Dataset created with", nrow(advertising), "observations and", ncol(advertising), "variables.\n")

# ---------------------------------------------------------------
# STEP 3: EXPLORE THE DATASET
# ---------------------------------------------------------------

cat("\n==============================\n")
cat("  DATASET PREVIEW (First 10 rows)\n")
cat("==============================\n")
print(head(advertising, 10))

cat("\n==============================\n")
cat("  DATASET DIMENSIONS\n")
cat("==============================\n")
cat("Rows (Observations):", nrow(advertising), "\n")
cat("Columns (Variables) :", ncol(advertising), "\n")

cat("\n==============================\n")
cat("  COLUMN NAMES\n")
cat("==============================\n")
print(names(advertising))

cat("\n==============================\n")
cat("  DATA TYPES\n")
cat("==============================\n")
print(str(advertising))

# ---------------------------------------------------------------
# STEP 4: DESCRIPTIVE STATISTICS (EDA - Part 1)
# ---------------------------------------------------------------

cat("\n==============================\n")
cat("  DESCRIPTIVE STATISTICS\n")
cat("==============================\n")
print(summary(advertising))

# Manual statistics table
cat("\n--- Custom Statistics Table ---\n")
stats_table <- advertising %>%
  summarise(across(everything(), list(
    Mean   = ~round(mean(.), 2),
    Median = ~round(median(.), 2),
    SD     = ~round(sd(.), 2),
    Min    = ~round(min(.), 2),
    Max    = ~round(max(.), 2),
    Var    = ~round(var(.), 2)
  )))

# Display neatly
for (col in names(advertising)) {
  cat(sprintf("\n%-12s | Mean: %7.2f | Median: %7.2f | SD: %6.2f | Min: %6.2f | Max: %7.2f\n",
              col,
              mean(advertising[[col]]),
              median(advertising[[col]]),
              sd(advertising[[col]]),
              min(advertising[[col]]),
              max(advertising[[col]])))
}

# ---------------------------------------------------------------
# STEP 5: CORRELATION ANALYSIS (EDA - Part 2)
# ---------------------------------------------------------------

cat("\n==============================\n")
cat("  CORRELATION MATRIX\n")
cat("==============================\n")
cor_matrix <- cor(advertising)
print(round(cor_matrix, 3))

cat("\n--- Correlation with Sales ---\n")
sales_cor <- cor(advertising)[, "Sales"]
sales_cor_sorted <- sort(sales_cor[-5], decreasing = TRUE)  # Exclude Sales itself
for (i in seq_along(sales_cor_sorted)) {
  cat(sprintf("%-12s → Sales Correlation: %.3f\n",
              names(sales_cor_sorted)[i], sales_cor_sorted[i]))
}

# ---------------------------------------------------------------
# STEP 6: EDA VISUALIZATIONS
# ---------------------------------------------------------------
# All plots will be saved to your working directory

cat("\n📊 Generating EDA plots...\n")

# --- PLOT 1: Scatter Plots (each channel vs Sales) ---
p1 <- ggplot(advertising, aes(x = TV, y = Sales)) +
  geom_point(color = "#2196F3", alpha = 0.6, size = 2) +
  geom_smooth(method = "lm", color = "#FF5722", se = TRUE, linewidth = 1.2) +
  labs(title = "TV Advertising vs Sales",
       x = "TV Ad Spend ($000)", y = "Sales ($000)") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

p2 <- ggplot(advertising, aes(x = Radio, y = Sales)) +
  geom_point(color = "#4CAF50", alpha = 0.6, size = 2) +
  geom_smooth(method = "lm", color = "#FF5722", se = TRUE, linewidth = 1.2) +
  labs(title = "Radio Advertising vs Sales",
       x = "Radio Ad Spend ($000)", y = "Sales ($000)") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

p3 <- ggplot(advertising, aes(x = Newspaper, y = Sales)) +
  geom_point(color = "#FF9800", alpha = 0.6, size = 2) +
  geom_smooth(method = "lm", color = "#FF5722", se = TRUE, linewidth = 1.2) +
  labs(title = "Newspaper Advertising vs Sales",
       x = "Newspaper Ad Spend ($000)", y = "Sales ($000)") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

p4 <- ggplot(advertising, aes(x = Online, y = Sales)) +
  geom_point(color = "#9C27B0", alpha = 0.6, size = 2) +
  geom_smooth(method = "lm", color = "#FF5722", se = TRUE, linewidth = 1.2) +
  labs(title = "Online Advertising vs Sales",
       x = "Online Ad Spend ($000)", y = "Sales ($000)") +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

scatter_grid <- grid.arrange(p1, p2, p3, p4, ncol = 2,
                              top = "Scatter Plots: Advertising Channels vs Sales")
ggsave("plot1_scatter_plots.png", scatter_grid, width = 12, height = 9, dpi = 150)
cat("✅ Saved: plot1_scatter_plots.png\n")

# --- PLOT 2: Correlation Heatmap ---
png("plot2_correlation_heatmap.png", width = 800, height = 700)
corrplot(cor_matrix,
         method  = "color",
         type    = "upper",
         addCoef.col = "black",
         tl.col  = "black",
         tl.srt  = 45,
         col     = colorRampPalette(c("#1565C0", "white", "#B71C1C"))(200),
         title   = "Correlation Heatmap of Advertising Variables",
         mar     = c(0, 0, 2, 0))
dev.off()
cat("✅ Saved: plot2_correlation_heatmap.png\n")

# --- PLOT 3: Distribution Histograms ---
h1 <- ggplot(advertising, aes(x = TV)) +
  geom_histogram(fill = "#2196F3", color = "white", bins = 20, alpha = 0.8) +
  labs(title = "Distribution of TV Ad Spend", x = "TV ($000)", y = "Count") +
  theme_minimal() + theme(plot.title = element_text(face = "bold", hjust = 0.5))

h2 <- ggplot(advertising, aes(x = Radio)) +
  geom_histogram(fill = "#4CAF50", color = "white", bins = 20, alpha = 0.8) +
  labs(title = "Distribution of Radio Ad Spend", x = "Radio ($000)", y = "Count") +
  theme_minimal() + theme(plot.title = element_text(face = "bold", hjust = 0.5))

h3 <- ggplot(advertising, aes(x = Newspaper)) +
  geom_histogram(fill = "#FF9800", color = "white", bins = 20, alpha = 0.8) +
  labs(title = "Distribution of Newspaper Ad Spend", x = "Newspaper ($000)", y = "Count") +
  theme_minimal() + theme(plot.title = element_text(face = "bold", hjust = 0.5))

h4 <- ggplot(advertising, aes(x = Online)) +
  geom_histogram(fill = "#9C27B0", color = "white", bins = 20, alpha = 0.8) +
  labs(title = "Distribution of Online Ad Spend", x = "Online ($000)", y = "Count") +
  theme_minimal() + theme(plot.title = element_text(face = "bold", hjust = 0.5))

h5 <- ggplot(advertising, aes(x = Sales)) +
  geom_histogram(fill = "#F44336", color = "white", bins = 20, alpha = 0.8) +
  labs(title = "Distribution of Sales", x = "Sales ($000)", y = "Count") +
  theme_minimal() + theme(plot.title = element_text(face = "bold", hjust = 0.5))

hist_grid <- grid.arrange(h1, h2, h3, h4, h5, ncol = 3,
                           top = "Variable Distribution Histograms")
ggsave("plot3_histograms.png", hist_grid, width = 14, height = 9, dpi = 150)
cat("✅ Saved: plot3_histograms.png\n")

# --- PLOT 4: Boxplots ---
library(tidyr)
advertising_long <- advertising %>%
  pivot_longer(cols = c(TV, Radio, Newspaper, Online), 
               names_to = "Channel", values_to = "Spend")

box_plot <- ggplot(advertising_long, aes(x = Channel, y = Spend, fill = Channel)) +
  geom_boxplot(alpha = 0.7, outlier.color = "red", outlier.size = 2) +
  scale_fill_manual(values = c("TV" = "#2196F3", "Radio" = "#4CAF50",
                                 "Newspaper" = "#FF9800", "Online" = "#9C27B0")) +
  labs(title = "Boxplot of Advertising Spend by Channel",
       x = "Advertising Channel", y = "Spend ($000)") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5),
        legend.position = "none")

ggsave("plot4_boxplots.png", box_plot, width = 10, height = 6, dpi = 150)
cat("✅ Saved: plot4_boxplots.png\n")

# ---------------------------------------------------------------
# STEP 7: TRAIN-TEST SPLIT
# ---------------------------------------------------------------

cat("\n==============================\n")
cat("  TRAIN-TEST SPLIT (80/20)\n")
cat("==============================\n")

set.seed(123)
train_index <- sample(1:nrow(advertising), size = 0.8 * nrow(advertising))

train_data <- advertising[train_index, ]
test_data  <- advertising[-train_index, ]

cat("Training set size:", nrow(train_data), "observations (80%)\n")
cat("Testing set size :", nrow(test_data),  "observations (20%)\n")

# ---------------------------------------------------------------
# STEP 8: BUILD THE LINEAR REGRESSION MODEL
# ---------------------------------------------------------------

cat("\n==============================\n")
cat("  BUILDING LINEAR REGRESSION MODEL\n")
cat("==============================\n")

# Build model using training data
model <- lm(Sales ~ TV + Radio + Newspaper + Online, data = train_data)

cat("\n--- MODEL SUMMARY ---\n")
print(summary(model))

# Extract key values
model_summary <- summary(model)
r_squared     <- round(model_summary$r.squared, 4)
adj_r_squared <- round(model_summary$adj.r.squared, 4)
f_statistic   <- round(model_summary$fstatistic[1], 2)

cat(sprintf("\n📌 R-Squared        : %.4f (%.1f%% variance explained)\n", r_squared, r_squared * 100))
cat(sprintf("📌 Adjusted R²      : %.4f\n", adj_r_squared))
cat(sprintf("📌 F-Statistic      : %.2f\n", f_statistic))

# Regression Equation
coefs <- round(coef(model), 4)
cat("\n--- REGRESSION EQUATION ---\n")
cat(sprintf("Sales = %.4f + %.4f×TV + %.4f×Radio + %.4f×Newspaper + %.4f×Online\n",
            coefs[1], coefs[2], coefs[3], coefs[4], coefs[5]))

# ---------------------------------------------------------------
# STEP 9: PREDICTIONS & MODEL EVALUATION
# ---------------------------------------------------------------

cat("\n==============================\n")
cat("  MODEL EVALUATION ON TEST DATA\n")
cat("==============================\n")

# Make predictions on test set
predictions <- predict(model, newdata = test_data)

# Calculate error metrics
actual    <- test_data$Sales
residuals <- actual - predictions

MAE  <- round(mean(abs(residuals)), 4)
MSE  <- round(mean(residuals^2), 4)
RMSE <- round(sqrt(MSE), 4)
MAPE <- round(mean(abs(residuals / actual)) * 100, 2)

cat(sprintf("📊 MAE  (Mean Absolute Error)       : %.4f\n", MAE))
cat(sprintf("📊 MSE  (Mean Squared Error)        : %.4f\n", MSE))
cat(sprintf("📊 RMSE (Root Mean Squared Error)   : %.4f\n", RMSE))
cat(sprintf("📊 MAPE (Mean Abs Percentage Error) : %.2f%%\n", MAPE))

# ---------------------------------------------------------------
# STEP 10: DIAGNOSTIC PLOTS
# ---------------------------------------------------------------

cat("\n📊 Generating model diagnostic plots...\n")

# --- PLOT 5: Actual vs Predicted ---
pred_df <- data.frame(Actual = actual, Predicted = predictions)

ap_plot <- ggplot(pred_df, aes(x = Actual, y = Predicted)) +
  geom_point(color = "#2196F3", alpha = 0.6, size = 2.5) +
  geom_abline(slope = 1, intercept = 0, color = "#F44336", linewidth = 1.2, linetype = "dashed") +
  labs(title = "Actual vs Predicted Sales",
       subtitle = paste0("R² = ", r_squared, "  |  RMSE = ", RMSE),
       x = "Actual Sales ($000)", y = "Predicted Sales ($000)") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5, color = "gray40"))

ggsave("plot5_actual_vs_predicted.png", ap_plot, width = 8, height = 6, dpi = 150)
cat("✅ Saved: plot5_actual_vs_predicted.png\n")

# --- PLOT 6: Residuals vs Fitted ---
fitted_vals <- fitted(model)
resid_vals  <- residuals(model)
resid_df    <- data.frame(Fitted = fitted_vals, Residuals = resid_vals)

rv_plot <- ggplot(resid_df, aes(x = Fitted, y = Residuals)) +
  geom_point(color = "#4CAF50", alpha = 0.6, size = 2) +
  geom_hline(yintercept = 0, color = "#F44336", linewidth = 1, linetype = "dashed") +
  geom_smooth(method = "loess", color = "#FF9800", se = FALSE, linewidth = 1) +
  labs(title = "Residuals vs Fitted Values",
       x = "Fitted Values", y = "Residuals") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))

ggsave("plot6_residuals_vs_fitted.png", rv_plot, width = 8, height = 6, dpi = 150)
cat("✅ Saved: plot6_residuals_vs_fitted.png\n")

# --- PLOT 7: Q-Q Plot (Normality of residuals) ---
qq_df <- data.frame(Sample = sort(resid_vals),
                    Theoretical = qnorm(ppoints(length(resid_vals))))

qq_plot <- ggplot(qq_df, aes(x = Theoretical, y = Sample)) +
  geom_point(color = "#9C27B0", alpha = 0.6, size = 2) +
  geom_abline(slope = sd(resid_vals), intercept = mean(resid_vals),
              color = "#F44336", linewidth = 1.2) +
  labs(title = "Q-Q Plot of Residuals",
       subtitle = "Points should follow the red line for normality",
       x = "Theoretical Quantiles", y = "Sample Quantiles") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5, color = "gray40"))

ggsave("plot7_qq_plot.png", qq_plot, width = 8, height = 6, dpi = 150)
cat("✅ Saved: plot7_qq_plot.png\n")

# --- PLOT 8: Coefficient Importance Bar Chart ---
coef_df <- data.frame(
  Variable    = c("TV", "Radio", "Newspaper", "Online"),
  Coefficient = as.numeric(coefs[-1])  # Exclude intercept
) %>% arrange(desc(abs(Coefficient)))

coef_df$Variable <- factor(coef_df$Variable, levels = coef_df$Variable)
coef_df$Color    <- ifelse(coef_df$Coefficient > 0, "#2196F3", "#F44336")

coef_plot <- ggplot(coef_df, aes(x = Variable, y = Coefficient, fill = Color)) +
  geom_bar(stat = "identity", alpha = 0.85, width = 0.6) +
  geom_text(aes(label = round(Coefficient, 4)),
            vjust = -0.5, fontface = "bold", size = 4.5) +
  scale_fill_identity() +
  labs(title = "Regression Coefficients by Advertising Channel",
       subtitle = "Higher value = stronger impact on Sales",
       x = "Advertising Channel", y = "Coefficient Value") +
  theme_minimal(base_size = 13) +
  theme(plot.title    = element_text(face = "bold", hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5, color = "gray40"))

ggsave("plot8_coefficients.png", coef_plot, width = 9, height = 6, dpi = 150)
cat("✅ Saved: plot8_coefficients.png\n")

# --- PLOT 9: Residuals Distribution ---
resid_hist <- ggplot(data.frame(Residuals = resid_vals), aes(x = Residuals)) +
  geom_histogram(aes(y = after_stat(density)), fill = "#FF9800",
                 color = "white", bins = 25, alpha = 0.8) +
  geom_density(color = "#1565C0", linewidth = 1.3) +
  labs(title = "Distribution of Residuals",
       subtitle = "Should be approximately bell-shaped (normal)",
       x = "Residuals", y = "Density") +
  theme_minimal(base_size = 13) +
  theme(plot.title    = element_text(face = "bold", hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5, color = "gray40"))

ggsave("plot9_residuals_distribution.png", resid_hist, width = 8, height = 6, dpi = 150)
cat("✅ Saved: plot9_residuals_distribution.png\n")

# ---------------------------------------------------------------
# STEP 11: PREDICT NEW VALUES (Practical Use)
# ---------------------------------------------------------------

cat("\n==============================\n")
cat("  SALES PREDICTIONS FOR NEW DATA\n")
cat("==============================\n")

new_campaigns <- data.frame(
  Campaign   = c("Campaign A", "Campaign B", "Campaign C", "Campaign D"),
  TV         = c(150, 250, 50, 200),
  Radio      = c(30, 80, 10, 50),
  Newspaper  = c(20, 40, 5, 30),
  Online     = c(100, 200, 40, 150)
)

new_campaigns$Predicted_Sales <- round(
  predict(model, newdata = new_campaigns[, c("TV", "Radio", "Newspaper", "Online")]), 2)

cat("\nPredicted Sales for New Marketing Campaigns:\n")
print(new_campaigns)

# ---------------------------------------------------------------
# STEP 12: FINAL SUMMARY REPORT
# ---------------------------------------------------------------

cat("\n")
cat("╔══════════════════════════════════════════════════════╗\n")
cat("║        FINAL PROJECT SUMMARY REPORT                 ║\n")
cat("╠══════════════════════════════════════════════════════╣\n")
cat(sprintf("║  Dataset Size        : %d observations             ║\n", nrow(advertising)))
cat(sprintf("║  Training Set        : %d observations (80%%)       ║\n", nrow(train_data)))
cat(sprintf("║  Testing Set         : %d observations (20%%)        ║\n", nrow(test_data)))
cat("╠══════════════════════════════════════════════════════╣\n")
cat(sprintf("║  R-Squared           : %-6.4f                       ║\n", r_squared))
cat(sprintf("║  Adjusted R-Squared  : %-6.4f                       ║\n", adj_r_squared))
cat(sprintf("║  RMSE                : %-6.4f                       ║\n", RMSE))
cat(sprintf("║  MAE                 : %-6.4f                       ║\n", MAE))
cat(sprintf("║  MAPE                : %-5.2f%%                       ║\n", MAPE))
cat("╠══════════════════════════════════════════════════════╣\n")
cat("║  CHANNEL IMPACT (by coefficient):                   ║\n")
cat(sprintf("║  1. TV Advertising   : %.4f (HIGHEST)             ║\n", coefs["TV"]))
cat(sprintf("║  2. Online Ads       : %.4f (STRONG)              ║\n", coefs["Online"]))
cat(sprintf("║  3. Radio Ads        : %.4f (MODERATE)            ║\n", coefs["Radio"]))
cat(sprintf("║  4. Newspaper Ads    : %.4f (LOWEST)              ║\n", coefs["Newspaper"]))
cat("╠══════════════════════════════════════════════════════╣\n")
cat("║  PLOTS GENERATED:                                   ║\n")
cat("║  plot1_scatter_plots.png                            ║\n")
cat("║  plot2_correlation_heatmap.png                      ║\n")
cat("║  plot3_histograms.png                               ║\n")
cat("║  plot4_boxplots.png                                 ║\n")
cat("║  plot5_actual_vs_predicted.png                      ║\n")
cat("║  plot6_residuals_vs_fitted.png                      ║\n")
cat("║  plot7_qq_plot.png                                  ║\n")
cat("║  plot8_coefficients.png                             ║\n")
cat("║  plot9_residuals_distribution.png                   ║\n")
cat("╚══════════════════════════════════════════════════════╝\n")

cat("\n✅ PROJECT COMPLETE! Check your working directory for all saved plots.\n")
cat("   Use getwd() to see where files are saved.\n")
