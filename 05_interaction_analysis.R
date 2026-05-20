# ============================================================
# HandTraumaSim: Interaction Effect Analysis
# Part 5 of 6 - Estimate interaction and generate Figure 3
# ============================================================

# Load required packages
library(tidyverse)
library(ggplot2)
library(viridis)
library(interactions)
library(patchwork)

# Load processed data
df <- readRDS("output/processed_data.rds")

# ============================================================
# 1. Prepare data for interaction analysis
# ============================================================

# Standardize variables for interaction model
df_interaction <- df %>%
  mutate(
    manufacturing_centered = manufacturing_share - mean(manufacturing_share),
    physician_centered = physician_density - mean(physician_density),
    interaction_term = manufacturing_centered * physician_centered
  )

# ============================================================
# 2. Fit interaction model
# ============================================================

model_interaction <- lm(
  hand_trauma_cases ~ manufacturing_centered + physician_centered + 
    interaction_term + road_density + population_density + 
    tertiary_education + gdp_per_capita,
  data = df_interaction
)

# Model summary
cat("\n========================================\n")
cat("Interaction Model Summary\n")
cat("========================================\n")
print(summary(model_interaction))

# Extract interaction coefficient
beta_M <- coef(model_interaction)["manufacturing_centered"]
beta_P <- coef(model_interaction)["physician_centered"]
beta_MP <- coef(model_interaction)["interaction_term"]

cat("\nInteraction coefficient (β_MP):", beta_MP, "\n")
cat("95% CI:", confint(model_interaction)["interaction_term", ], "\n")

# ============================================================
# 3. Generate prediction grid for heatmap
# ============================================================

# Define ranges
manufacturing_range <- seq(20, 70, length.out = 50)
physician_range <- seq(1.5, 4.0, length.out = 50)

# Create grid
grid <- expand.grid(
  manufacturing = manufacturing_range,
  physicians = physician_range
)

# Center variables for prediction
grid <- grid %>%
  mutate(
    manufacturing_centered = manufacturing - mean(df$manufacturing_share),
    physician_centered = physicians - mean(df$physician_density),
    interaction_term = manufacturing_centered * physician_centered
  )

# Predict effects (holding other variables at means)
grid$predicted_effect <- predict(model_interaction, 
                                  newdata = grid %>%
                                    mutate(
                                      road_density = mean(df$road_density),
                                      population_density = mean(df$population_density),
                                      tertiary_education = mean(df$tertiary_education),
                                      gdp_per_capita = mean(df$gdp_per_capita)
                                    ))

# ============================================================
# 4. Figure 3A: Interaction heatmap
# ============================================================

p3a <- ggplot(grid, aes(x = manufacturing, y = physicians, fill = predicted_effect)) +
  geom_tile() +
  geom_contour(aes(z = predicted_effect), color = "white", alpha = 0.3, size = 0.3) +
  geom_contour(aes(z = predicted_effect), breaks = 0, color = "red", size = 0.8, linetype = "solid") +
  scale_fill_gradient2(
    low = "darkgreen", mid = "white", high = "darkred",
    midpoint = 0,
    name = "Predicted\nChange in\nCases"
  ) +
  labs(
    title = "A",
    x = "Manufacturing Share of GDP (%)",
    y = "Physician Density (per 1000 population)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0),
    axis.title = element_text(face = "bold"),
    legend.position = "right",
    panel.grid = element_blank()
  )

print(p3a)

# ============================================================
# 5. Figure 3B: Profile plots
# ============================================================

# Select physician levels
physician_levels <- c(1.8, 2.5, 3.3, 4.0)

profile_data <- grid %>%
  filter(physicians %in% physician_levels) %>%
  mutate(physician_label = paste("Physicians =", physicians))

p3b <- ggplot(profile_data, aes(x = manufacturing, y = predicted_effect,
                                 group = factor(physicians), color = factor(physicians))) +
  geom_line(size = 1.2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "darkred", size = 0.6) +
  labs(
    title = "B",
    x = "Manufacturing Share of GDP (%)",
    y = "Predicted Change in Cases",
    color = "Physician Density"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0),
    axis.title = element_text(face = "bold"),
    legend.position = "bottom"
  ) +
  scale_color_viridis_d(option = "plasma", direction = -1)

print(p3b)

# ============================================================
# 6. Figure 3C: Policy zones
# ============================================================

grid <- grid %>%
  mutate(
    policy_zone = case_when(
      predicted_effect < -100 ~ "Optimal",
      predicted_effect < -50 ~ "Protective",
      predicted_effect < 0 ~ "Neutral",
      predicted_effect < 50 ~ "Moderate risk",
      TRUE ~ "High risk"
    )
  )

p3c <- ggplot(grid, aes(x = manufacturing, y = physicians, fill = policy_zone)) +
  geom_tile(alpha = 0.7) +
  geom_contour(aes(z = predicted_effect), breaks = 0, color = "black", size = 0.5, linetype = "dashed") +
  scale_fill_manual(
    values = c(
      "Optimal" = "#2E8B57",
      "Protective" = "#66C2A5",
      "Neutral" = "#FEE08B",
      "Moderate risk" = "#FDAE61",
      "High risk" = "#D53E4F"
    ),
    name = "Policy Zone"
  ) +
  labs(
    title = "C",
    x = "Manufacturing Share of GDP (%)",
    y = "Physician Density (per 1000 population)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0),
    axis.title = element_text(face = "bold"),
    legend.position = "right",
    panel.grid = element_blank()
  )

print(p3c)

# ============================================================
# 7. Combine and save Figure 3
# ============================================================

figure3 <- p3a + p3b + p3c +
  plot_annotation(
    title = "Figure 3. Interaction Effect between Physician Density and Manufacturing Share",
    subtitle = "A: Heatmap | B: Profiles | C: Policy zones",
    theme = theme(
      plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
      plot.subtitle = element_text(size = 10, hjust = 0.5, color = "gray40")
    )
  ) +
  plot_layout(ncol = 3, widths = c(1, 0.8, 1))

print(figure3)

# Save figure
ggsave("figures/Figure_3.tif", plot = figure3, 
       width = 14, height = 5, dpi = 300, compression = "lzw")
ggsave("figures/Figure_3.pdf", plot = figure3, width = 14, height = 5)
ggsave("figures/Figure_3.png", plot = figure3, width = 14, height = 5, dpi = 300)

# Save interaction model
saveRDS(model_interaction, file = "output/interaction_model.rds")

cat("\n========================================\n")
cat("Figure 3 and interaction results saved\n")
cat("========================================\n")