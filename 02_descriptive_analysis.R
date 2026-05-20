# ============================================================
# HandTraumaSim: Descriptive Analysis
# Part 2 of 6 - Generate descriptive statistics and Table 1
# ============================================================

# Load required packages
library(tidyverse)
library(tableone)
library(kableExtra)
library(psych)

# Load processed data
df <- readRDS("output/processed_data.rds")

# ============================================================
# 1. Overall descriptive statistics
# ============================================================

# Select variables for summary
vars_for_summary <- c(
  "hand_trauma_cases",
  "manufacturing_share",
  "physician_density",
  "road_density",
  "gdp_per_capita",
  "population_density",
  "tertiary_education"
)

# Calculate descriptive statistics
desc_stats <- df[vars_for_summary] %>%
  summarise(
    across(everything(), list(
      Mean = ~mean(., na.rm = TRUE),
      SD = ~sd(., na.rm = TRUE),
      Median = ~median(., na.rm = TRUE),
      Min = ~min(., na.rm = TRUE),
      Max = ~max(., na.rm = TRUE)
    ))
  ) %>%
  pivot_longer(everything(), names_to = c("Variable", "Stat"), names_sep = "_")

# Print formatted table
cat("\n========================================\n")
cat("Table 1: Descriptive Statistics\n")
cat("========================================\n")

# Format for Table 1
table1_data <- df %>%
  group_by(year) %>%
  summarise(
    Cases = mean(hand_trauma_cases, na.rm = TRUE),
    Manufacturing = mean(manufacturing_share, na.rm = TRUE),
    Physicians = mean(physician_density, na.rm = TRUE),
    Road = mean(road_density, na.rm = TRUE),
    GDP = mean(gdp_per_capita, na.rm = TRUE)
  )

print(table1_data)

# ============================================================
# 2. Yearly trends
# ============================================================

yearly_trends <- df %>%
  group_by(year) %>%
  summarise(
    total_cases = sum(hand_trauma_cases),
    mean_manufacturing = mean(manufacturing_share),
    mean_physicians = mean(physician_density),
    mean_gdp = mean(gdp_per_capita)
  )

cat("\n========================================\n")
cat("Yearly Trends\n")
cat("========================================\n")
print(yearly_trends)

# ============================================================
# 3. City-level variation
# ============================================================

city_summary <- df %>%
  group_by(city, region) %>%
  summarise(
    mean_cases = mean(hand_trauma_cases),
    mean_manufacturing = mean(manufacturing_share),
    mean_physicians = mean(physician_density),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_cases))

cat("\n========================================\n")
cat("City-Level Summary\n")
cat("========================================\n")
print(city_summary)

# ============================================================
# 4. Correlation matrix
# ============================================================

cor_matrix <- df[vars_for_summary] %>%
  cor(use = "complete.obs")

cat("\n========================================\n")
cat("Correlation Matrix\n")
cat("========================================\n")
print(round(cor_matrix, 3))

# Save correlation matrix
write.csv(cor_matrix, "output/correlation_matrix.csv")

# ============================================================
# 5. Generate Table 1 for manuscript (formatted)
# ============================================================

# Prepare Table 1 data
table1_final <- df %>%
  summarise(
    Variable = c("Hand trauma cases", "Manufacturing share (%)", 
                 "Physician density (per 1000)", "Road density (km/100km²)",
                 "GDP per capita (yuan)", "Population density (per km²)",
                 "Tertiary education (%)"),
    Mean = c(mean(hand_trauma_cases), mean(manufacturing_share),
             mean(physician_density), mean(road_density),
             mean(gdp_per_capita), mean(population_density),
             mean(tertiary_education) * 100),
    SD = c(sd(hand_trauma_cases), sd(manufacturing_share),
           sd(physician_density), sd(road_density),
           sd(gdp_per_capita), sd(population_density),
           sd(tertiary_education) * 100),
    Median = c(median(hand_trauma_cases), median(manufacturing_share),
               median(physician_density), median(road_density),
               median(gdp_per_capita), median(population_density),
               median(tertiary_education) * 100),
    Min = c(min(hand_trauma_cases), min(manufacturing_share),
            min(physician_density), min(road_density),
            min(gdp_per_capita), min(population_density),
            min(tertiary_education) * 100),
    Max = c(max(hand_trauma_cases), max(manufacturing_share),
            max(physician_density), max(road_density),
            max(gdp_per_capita), max(population_density),
            max(tertiary_education) * 100)
  )

# Save Table 1
write.csv(table1_final, "output/Table_1.csv", row.names = FALSE)

cat("\n========================================\n")
cat("Table 1 saved to: output/Table_1.csv\n")
cat("Descriptive analysis complete!\n")
cat("========================================\n")