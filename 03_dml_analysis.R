# ============================================================
# HandTraumaSim: Double Machine Learning Analysis
# Part 3 of 6 - Estimate causal effects using DML
# ============================================================

# Load required packages
library(tidyverse)
library(DoubleML)
library(mlr3)
library(mlr3learners)
library(mlr3verse)
library(grf)

# Register learners
lgr::get_logger("mlr3")$set_threshold("warn")

# Load processed data
df <- readRDS("output/processed_data.rds")

# ============================================================
# 1. Prepare data for DML
# ============================================================

# For manufacturing share as treatment
df_manufacturing <- df %>%
  select(
    # Outcome
    hand_trauma_cases,
    # Treatment
    manufacturing_share,
    # Confounders
    population_density,
    tertiary_education,
    road_density,
    physician_density,
    gdp_per_capita
  ) %>%
  drop_na()

# ============================================================
# 2. Double ML estimation for manufacturing share
# ============================================================

# Set up DoubleML model
set.seed(2024)

# Create data object
dml_data_manufacturing <- DoubleMLData$new(
  data = df_manufacturing,
  y_col = "hand_trauma_cases",
  d_cols = "manufacturing_share",
  x_cols = c("population_density", "tertiary_education", 
             "road_density", "physician_density", "gdp_per_capita")
)

# Configure learners
learner_lasso <- lrn("regr.cv_glmnet", s = "lambda.min")
learner_rf <- lrn("regr.ranger", num.trees = 500)

# Estimate using DML with cross-fitting
dml_manufacturing <- DoubleMLPLR$new(
  data = dml_data_manufacturing,
  ml_l = learner_lasso,
  ml_m = learner_rf,
  n_folds = 5
)

# Fit model
dml_manufacturing$fit()

# Extract results
results_manufacturing <- dml_manufacturing$summary()

cat("\n========================================\n")
cat("DML Results: Manufacturing Share\n")
cat("========================================\n")
print(results_manufacturing)

# ============================================================
# 3. Double ML estimation for physician density
# ============================================================

df_physician <- df %>%
  select(
    hand_trauma_cases,
    physician_density,
    population_density,
    tertiary_education,
    road_density,
    manufacturing_share,
    gdp_per_capita
  ) %>%
  drop_na()

dml_data_physician <- DoubleMLData$new(
  data = df_physician,
  y_col = "hand_trauma_cases",
  d_cols = "physician_density",
  x_cols = c("population_density", "tertiary_education", 
             "road_density", "manufacturing_share", "gdp_per_capita")
)

dml_physician <- DoubleMLPLR$new(
  data = dml_data_physician,
  ml_l = learner_lasso,
  ml_m = learner_rf,
  n_folds = 5
)

dml_physician$fit()
results_physician <- dml_physician$summary()

cat("\n========================================\n")
cat("DML Results: Physician Density\n")
cat("========================================\n")
print(results_physician)

# ============================================================
# 4. Double ML estimation for road density
# ============================================================

df_road <- df %>%
  select(
    hand_trauma_cases,
    road_density,
    population_density,
    tertiary_education,
    physician_density,
    manufacturing_share,
    gdp_per_capita
  ) %>%
  drop_na()

dml_data_road <- DoubleMLData$new(
  data = df_road,
  y_col = "hand_trauma_cases",
  d_cols = "road_density",
  x_cols = c("population_density", "tertiary_education", 
             "physician_density", "manufacturing_share", "gdp_per_capita")
)

dml_road <- DoubleMLPLR$new(
  data = dml_data_road,
  ml_l = learner_lasso,
  ml_m = learner_rf,
  n_folds = 5
)

dml_road$fit()
results_road <- dml_road$summary()

cat("\n========================================\n")
cat("DML Results: Road Density\n")
cat("========================================\n")
print(results_road)

# ============================================================
# 5. Combine results into Table 2
# =========================================

table2_results <- bind_rows(
  results_manufacturing %>% mutate(Treatment = "Manufacturing share"),
  results_physician %>% mutate(Treatment = "Physician density"),
  results_road %>% mutate(Treatment = "Road density")
) %>%
  select(Treatment, Estimate, `Std. Error`, `t value`, `Pr(>|t|)`)

# Calculate percentage effects (for 10% increase)
table2_results <- table2_results %>%
  mutate(
    ATE_per_10pct = Estimate * 0.1,
    CI_lower = ATE_per_10pct - 1.96 * (`Std. Error` * 0.1),
    CI_upper = ATE_per_10pct + 1.96 * (`Std. Error` * 0.1),
    P_value = `Pr(>|t|)`
  )

cat("\n========================================\n")
cat("Table 2: Causal Effect Estimates\n")
cat("========================================\n")
print(table2_results %>% select(Treatment, ATE_per_10pct, CI_lower, CI_upper, P_value))

# Save results
write.csv(table2_results, "output/Table_2_dml_results.csv", row.names = FALSE)

# Save DML models for later use
saveRDS(list(
  manufacturing = dml_manufacturing,
  physician = dml_physician,
  road = dml_road
), file = "output/dml_models.rds")

# ============================================================
# 6. Sensitivity analysis: GDP nonlinearity
# ============================================================

# Check for nonlinear GDP effect using splines
library(splines)

df_nonlinear <- df %>%
  mutate(
    log_gdp = log(gdp_per_capita),
    # Create spline terms
    gdp_spline1 = ns(log_gdp, df = 3)[,1],
    gdp_spline2 = ns(log_gdp, df = 3)[,2],
    gdp_spline3 = ns(log_gdp, df = 3)[,3]
  )

# Linear model with splines
model_nonlinear <- lm(
  hand_trauma_cases ~ manufacturing_share + physician_density + 
    road_density + gdp_spline1 + gdp_spline2 + gdp_spline3 +
    population_density + tertiary_education,
  data = df_nonlinear
)

# Detect inflection point using gradient
gdp_seq <- seq(log(10000), log(150000), length.out = 100)
pred_effect <- predict(model_nonlinear, 
                        newdata = data.frame(
                          manufacturing_share = mean(df$manufacturing_share),
                          physician_density = mean(df$physician_density),
                          road_density = mean(df$road_density),
                          population_density = mean(df$population_density),
                          tertiary_education = mean(df$tertiary_education),
                          gdp_spline1 = ns(gdp_seq, df = 3)[,1],
                          gdp_spline2 = ns(gdp_seq, df = 3)[,2],
                          gdp_spline3 = ns(gdp_seq, df = 3)[,3]
                        ))

# Find inflection point (where derivative changes sign)
inflection_idx <- which(diff(sign(diff(pred_effect))) != 0) + 1
if (length(inflection_idx) > 0) {
  gdp_inflection <- exp(gdp_seq[inflection_idx[1]])
  cat("\n========================================\n")
  cat("GDP Inflection Point Detected\n")
  cat("========================================\n")
  cat("Inflection point at approximately:", round(gdp_inflection, 0), "yuan\n")
} else {
  cat("\nNo clear inflection point detected.\n")
  gdp_inflection <- 72000  # Default from literature
}

saveRDS(gdp_inflection, file = "output/gdp_inflection.rds")

cat("\n========================================\n")
cat("DML analysis complete!\n")
cat("========================================\n")