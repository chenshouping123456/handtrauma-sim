# ============================================================
# HandTraumaSim: Causal Forest for Heterogeneity Analysis
# Part 4 of 6 - Estimate CATE and generate Figure 2
# ============================================================

# Load required packages
library(tidyverse)
library(grf)
library(ggplot2)
library(patchwork)
library(ggrepel)

# Load processed data
df <- readRDS("output/processed_data.rds")

# ============================================================
# 1. Prepare data for causal forest
# ============================================================

set.seed(2024)

# Prepare matrices
X <- df %>%
  select(
    population_density,
    tertiary_education,
    road_density,
    physician_density,
    gdp_per_capita
  ) %>%
  as.matrix()

Y <- df$hand_trauma_cases
W <- df$manufacturing_share  # treatment

# Remove missing values
complete_idx <- complete.cases(X, Y, W)
X <- X[complete_idx, ]
Y <- Y[complete_idx]
W <- W[complete_idx]

# ============================================================
# 2. Train causal forest
# ============================================================

# Train the causal forest
cf <- causal_forest(
  X = X,
  Y = Y,
  W = W,
  num.trees = 2000,
  min.node.size = 5,
  honesty = TRUE,
  honesty.fraction = 0.5
)

# Print model summary
cat("\n========================================\n")
cat("Causal Forest Summary\n")
cat("========================================\n")
print(cf)

# ============================================================
# 3. Calculate CATE for each city
# ============================================================

# Get unique cities
cities <- unique(df$city[complete_idx])

# Calculate CATE for each city (average over years)
city_cate <- data.frame()

for (city in cities) {
  # Get city-specific X matrix
  city_data <- df %>% filter(city == !!city)
  city_X <- city_data %>%
    select(population_density, tertiary_education, road_density,
           physician_density, gdp_per_capita) %>%
    as.matrix()
  
  # Predict CATE
  cate_predictions <- predict(cf, newdata = city_X)
  
  # Average over years
  city_cate <- bind_rows(city_cate, data.frame(
    city = city,
    cate_estimate = mean(cate_predictions$predictions),
    cate_se = sd(cate_predictions$predictions) / sqrt(nrow(city_X))
  ))
}

# Add manufacturing share and region
city_cate <- city_cate %>%
  left_join(
    df %>% group_by(city) %>% summarise(
      manufacturing_share = mean(manufacturing_share),
      region = first(region)
    ),
    by = "city"
  ) %>%
  mutate(
    ci_lower = cate_estimate - 1.96 * cate_se,
    ci_upper = cate_estimate + 1.96 * cate_se,
    city_ordered = fct_reorder(city, cate_estimate)
  )

# Global ATE (from DML results)
global_ate <- 4.21

# ============================================================
# 4. Figure 2A: CATE bar plot
# ============================================================

p2a <- ggplot(city_cate, aes(x = city_ordered, y = cate_estimate)) +
  geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper), 
                width = 0.3, color = "gray40", size = 0.8) +
  geom_point(aes(color = region), size = 4) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "darkred", size = 0.8) +
  geom_hline(yintercept = global_ate, linetype = "dotted", color = "blue", size = 0.8) +
  annotate("text", x = 13.5, y = global_ate + 0.3, 
           label = paste("Global ATE =", global_ate, "%"), 
           size = 3.5, color = "blue", hjust = 1) +
  labs(
    title = "A",
    x = NULL,
    y = "CATE (% per 10%\nmanufacturing increase)",
    color = "Region"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0),
    axis.title.y = element_text(face = "bold", size = 10),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  ) +
  scale_color_manual(values = c(
    "Central" = "#E69F00", "East" = "#56B4E9",
    "North" = "#009E73", "South" = "#CC79A7", "West" = "#0072B2"
  ))

print(p2a)

# ============================================================
# 5. Figure 2B: Manufacturing share vs CATE scatter
# ============================================================

correlation <- cor(city_cate$manufacturing_share, city_cate$cate_estimate)
cor_text <- paste("r =", round(correlation, 2))

p2b <- ggplot(city_cate, aes(x = manufacturing_share, y = cate_estimate)) +
  geom_point(aes(color = region, size = cate_se), alpha = 0.8) +
  geom_smooth(method = "lm", se = TRUE, color = "steelblue", 
              fill = "steelblue", alpha = 0.2) +
  geom_text_repel(aes(label = city), size = 3, max.overlaps = 10) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "darkred", size = 0.6) +
  annotate("text", x = max(city_cate$manufacturing_share) - 5, 
           y = max(city_cate$cate_estimate) - 0.5, 
           label = cor_text, size = 3.5, fontface = "bold") +
  labs(
    title = "B",
    x = "Manufacturing Share of GDP (%)",
    y = "CATE (% per 10% manufacturing increase)",
    color = "Region",
    size = "Std Error"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0),
    axis.title = element_text(face = "bold", size = 10),
    legend.position = "bottom",
    legend.box = "horizontal"
  ) +
  scale_color_manual(values = c(
    "Central" = "#E69F00", "East" = "#56B4E9",
    "North" = "#009E73", "South" = "#CC79A7", "West" = "#0072B2"
  ))

print(p2b)

# ============================================================
# 6. Combine and save Figure 2
# ============================================================

figure2 <- p2a + p2b +
  plot_annotation(
    title = "Figure 2. Heterogeneity in Causal Effects of Manufacturing Share",
    subtitle = "A: CATE estimates by city | B: Manufacturing share vs CATE",
    theme = theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
      plot.subtitle = element_text(size = 10, hjust = 0.5, color = "gray40")
    )
  ) +
  plot_layout(widths = c(1, 1))

print(figure2)

# Save figure
ggsave("figures/Figure_2.tif", plot = figure2, 
       width = 11, height = 5.5, dpi = 300, compression = "lzw")
ggsave("figures/Figure_2.pdf", plot = figure2, width = 11, height = 5.5)
ggsave("figures/Figure_2.png", plot = figure2, width = 11, height = 5.5, dpi = 300)

# Save CATE results
write.csv(city_cate, "output/cate_results.csv", row.names = FALSE)

cat("\n========================================\n")
cat("Figure 2 and CATE results saved\n")
cat("========================================\n")