# ============================================================
# HandTraumaSim: Data Loading and Preparation
# Part 1 of 6 - Load and prepare the panel dataset
# ============================================================

# Clear environment
rm(list = ls())
gc()

# Load required packages
library(tidyverse)
library(janitor)
library(lubridate)

# ============================================================
# 1. Set working directory (modify as needed)
# ============================================================

# Option 1: Set manually
# setwd("~/path/to/your/project")

# Option 2: Use relative path (recommended for reproducibility)
# The script will look for data in ./data/ directory

# Create directories if they don't exist
if (!dir.exists("data")) dir.create("data")
if (!dir.exists("output")) dir.create("output")
if (!dir.exists("figures")) dir.create("figures")

# ============================================================
# 2. Load data from CSV
# ============================================================

# Read the main dataset
# Note: Replace this with your actual data file
data_path <- "data/hunan_handtrauma_2011_2023.csv"

if (file.exists(data_path)) {
  df_raw <- read.csv(data_path, stringsAsFactors = FALSE)
  cat("Data loaded successfully from:", data_path, "\n")
} else {
  # Create simulated data for demonstration
  cat("Data file not found. Generating simulated data for testing...\n")
  
  set.seed(2024)
  
  # City names
  cities <- c("Changsha", "Zhuzhou", "Xiangtan", "Yueyang", "Changde",
              "Hengyang", "Chenzhou", "Yiyang", "Loudi", "Yongzhou",
              "Shaoyang", "Huaihua", "Xiangxi", "Zhangjiajie")
  
  years <- 2011:2023
  
  # Generate panel data
  df_raw <- expand.grid(year = years, city = cities) %>%
    arrange(city, year)
  
  # Add realistic values (based on actual data patterns)
  df_raw <- df_raw %>%
    group_by(city) %>%
    mutate(
      # Base values that vary by city
      manufacturing_base = case_when(
        city %in% c("Changsha", "Zhuzhou", "Xiangtan") ~ 70,
        city %in% c("Yueyang", "Changde", "Hengyang", "Loudi") ~ 60,
        city %in% c("Chenzhou", "Yiyang", "Yongzhou", "Shaoyang") ~ 50,
        TRUE ~ 40
      ),
      physician_base = case_when(
        city == "Changsha" ~ 3.5,
        city %in% c("Zhuzhou", "Xiangtan") ~ 2.8,
        TRUE ~ 2.0
      ),
      # Add year trends
      manufacturing_share = manufacturing_base + rnorm(n(), 0, 2) - (year - 2011) * 0.5,
      physician_density = physician_base + rnorm(n(), 0, 0.1) + (year - 2011) * 0.05,
      road_density = 100 + rnorm(n(), 0, 10) + (year - 2011) * 1,
      gdp_per_capita = 30000 + (year - 2011) * 5000 + rnorm(n(), 0, 5000),
      population_density = 300 + rnorm(n(), 0, 50),
      tertiary_education = 0.08 + (year - 2011) * 0.01 + rnorm(n(), 0, 0.02),
      # Generate outcome based on causal model
      hand_trauma_cases = 500 + 
        50 * (manufacturing_share - 50) / 10 +
        -20 * (physician_density - 2.5) / 0.5 +
        15 * (road_density - 100) / 20 +
        rnorm(n(), 0, 50)
    ) %>%
    ungroup()
  
  # Ensure positive values
  df_raw <- df_raw %>%
    mutate(
      manufacturing_share = pmax(10, pmin(80, manufacturing_share)),
      physician_density = pmax(1.0, pmin(5.0, physician_density)),
      road_density = pmax(50, pmin(200, road_density)),
      gdp_per_capita = pmax(10000, gdp_per_capita),
      population_density = pmax(100, population_density),
      tertiary_education = pmax(0.05, pmin(0.35, tertiary_education)),
      hand_trauma_cases = pmax(0, round(hand_trauma_cases))
    )
  
  cat("Simulated dataset created with", nrow(df_raw), "observations\n")
}

# ============================================================
# 3. Data cleaning and preprocessing
# ============================================================

df <- df_raw %>%
  # Ensure correct data types
  mutate(
    year = as.integer(year),
    city = as.factor(city),
    hand_trauma_cases = as.numeric(hand_trauma_cases),
    manufacturing_share = as.numeric(manufacturing_share),
    physician_density = as.numeric(physician_density),
    road_density = as.numeric(road_density),
    gdp_per_capita = as.numeric(gdp_per_capita),
    population_density = as.numeric(population_density),
    tertiary_education = as.numeric(tertiary_education)
  ) %>%
  # Calculate derived variables
  mutate(
    # Log transformations for skewed variables
    log_gdp = log(gdp_per_capita),
    log_cases = log(hand_trauma_cases + 1),
    # Standardized versions for interaction models
    manufacturing_std = scale(manufacturing_share)[,1],
    physician_std = scale(physician_density)[,1],
    road_std = scale(road_density)[,1],
    gdp_std = scale(log_gdp)[,1],
    # GDP categories (for heterogeneity analysis)
    gdp_category = case_when(
      gdp_per_capita < 50000 ~ "Low",
      gdp_per_capita < 80000 ~ "Medium",
      TRUE ~ "High"
    ),
    # Region classification
    region = case_when(
      city %in% c("Changsha", "Zhuzhou", "Xiangtan") ~ "Central",
      city %in% c("Yueyang", "Changde") ~ "North",
      city %in% c("Hengyang", "Chenzhou", "Yongzhou", "Shaoyang") ~ "South",
      city %in% c("Yiyang", "Loudi") ~ "Central",
      TRUE ~ "West"
    )
  )

# ============================================================
# 4. Data validation and summary
# ============================================================

cat("\n========================================\n")
cat("Data Validation Summary\n")
cat("========================================\n")
cat("Number of observations:", nrow(df), "\n")
cat("Number of cities:", n_distinct(df$city), "\n")
cat("Year range:", min(df$year), "-", max(df$year), "\n")
cat("\nMissing values:\n")
print(colSums(is.na(df)))
cat("\nVariable ranges:\n")
summary(df[c("hand_trauma_cases", "manufacturing_share", 
             "physician_density", "road_density", "gdp_per_capita")])

# ============================================================
# 5. Save processed data
# ============================================================

saveRDS(df, file = "output/processed_data.rds")
write.csv(df, file = "output/processed_data.csv", row.names = FALSE)

cat("\nProcessed data saved to:\n")
cat("  - output/processed_data.rds\n")
cat("  - output/processed_data.csv\n")

# ============================================================
# 6. Session information
# ============================================================

cat("\n========================================\n")
cat("Session Information\n")
cat("========================================\n")
sessionInfo()

cat("\nData preparation complete!\n")