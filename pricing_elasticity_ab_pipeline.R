install.packages(c("DBI", "duckdb", "dplyr", "ggplot2", "grf", "broom"))
# ==============================================================================
# Auto Insurance Renewal Pricing Elasticity & A/B Experimentation Pipeline
# Author: Snigdha Das, Ph.D.
# Stack: SQL (DuckDB), Generalized Linear Models (GLMs), Causal Forests (grf)
# ==============================================================================

library(DBI)
library(duckdb)
library(dplyr)
library(ggplot2)
library(grf)
library(broom)

set.seed(42)

# ------------------------------------------------------------------------------
# 1. SIMULATE REALISTIC AUTO INSURANCE RENEWAL EXPERIMENT DATA (N = 25,000)
# ------------------------------------------------------------------------------
n <- 25000
raw_policies <- data.frame(
  policy_id        = sprintf("POL-%06d", 1:n),
  tenure_years     = sample(1:10, n, replace = TRUE),
  driver_age       = round(rnorm(n, mean = 42, sd = 13)),
  vehicle_value    = round(rlnorm(n, meanlog = 9.9, sdlog = 0.45), 0),
  prior_claims     = rpois(n, lambda = 0.18),
  region_tier      = sample(c("Urban", "Suburban", "Rural"), n, replace = TRUE, prob = c(0.35, 0.45, 0.20)),
  base_premium     = round(rnorm(n, mean = 1150, sd = 240), 2),
  # Randomized A/B Rate-Change Experiment:
  # Control (0): Standard +4% inflation adjustment
  # Treatment (1): +10% targeted rate increase (+6% incremental shock)
  treatment_group  = rbinom(n, size = 1, prob = 0.50)
) %>%
  mutate(
    driver_age   = pmax(19, pmin(85, driver_age)),
    rate_change  = ifelse(treatment_group == 1, 0.10, 0.04),
    quoted_price = round(base_premium * (1 + rate_change), 2),
    # True underlying retention probability with heterogeneous price elasticity:
    # Low-tenure & urban drivers are significantly more price-sensitive
    true_elasticity = -1.4 - 0.65 * (tenure_years <= 2) - 0.35 * (region_tier == "Urban") + 0.015 * driver_age,
    latent_utility  = 1.85 + 0.12 * log(tenure_years) - 0.25 * prior_claims +
      true_elasticity * rate_change,
    prob_renew      = plogis(latent_utility),
    renewed         = rbinom(n, size = 1, prob = prob_renew)
  )

# ------------------------------------------------------------------------------
# 2. SQL DATA ENGINEERING & SAMPLE RATIO MISMATCH (SRM) DIAGNOSTICS
# ------------------------------------------------------------------------------
con <- dbConnect(duckdb::duckdb())
dbWriteTable(con, "policy_quotes", raw_policies)

# Use SQL window functions & CTEs to validate randomization and segment metrics
srm_and_summary <- dbGetQuery(con, "
  WITH group_counts AS (
    SELECT
      treatment_group,
      COUNT(*) AS n_policies,
      AVG(tenure_years) AS avg_tenure,
      AVG(base_premium) AS avg_base_premium,
      AVG(quoted_price) AS avg_quoted_price,
      AVG(renewed) AS renewal_rate,
      AVG(renewed * quoted_price) AS expected_revenue_per_quote
    FROM policy_quotes
    GROUP BY treatment_group
  )
  SELECT
    *,
    ROUND(100.0 * n_policies / SUM(n_policies) OVER (), 2) AS traffic_share_pct
  FROM group_counts
  ORDER BY treatment_group;
")

print("=== SQL Experiment Summary & Traffic Split ===")
print(srm_and_summary)

# Formal Chi-Square Sample Ratio Mismatch (SRM) Check (Expected 50/50 split)
srm_test <- chisq.test(srm_and_summary$n_policies, p = c(0.5, 0.5))
cat(sprintf("\nSRM Diagnostic p-value: %.4f (Pass if > 0.01)\n\n", srm_test$p.value))

dbDisconnect(con, shutdown = TRUE)

# ------------------------------------------------------------------------------
# 3. PARAMETRIC GLM: LOGISTIC REGRESSION & PRICE ELASTICITY ESTIMATION
# ------------------------------------------------------------------------------
glm_model <- glm(
  renewed ~ rate_change * tenure_years + rate_change * region_tier +
    driver_age + prior_claims + log(base_premium),
  data = raw_policies,
  family = binomial(link = "logit")
)

cat("=== GLM Logit Summary (Key Price & Interaction Terms) ===\n")
print(tidy(glm_model) %>% filter(grepl("rate_change", term)))

# Calculate Average Price Elasticity of Demand across portfolio:
# Elasticity = (dP / dRate) * (1 / P)  [here dRate is % change in price]
p_hat <- predict(glm_model, type = "response")
marginal_effect_rate <- coef(glm_model)["rate_change"] +
  coef(glm_model)["rate_change:tenure_years"] * raw_policies$tenure_years +
  coef(glm_model)["rate_change:region_tierSuburban"] * (raw_policies$region_tier == "Suburban") +
  coef(glm_model)["rate_change:region_tierUrban"] * (raw_policies$region_tier == "Urban")

# Point elasticity with respect to price change
raw_policies$glm_elasticity <- marginal_effect_rate * (1 - p_hat) * (1 + raw_policies$rate_change)
cat(sprintf("\nPortfolio Mean Price Elasticity of Renewal: %.3f\n\n", mean(raw_policies$glm_elasticity)))

# ------------------------------------------------------------------------------
# 4. NON-PARAMETRIC CAUSAL FOREST (grf): HETEROGENEOUS TREATMENT EFFECTS (CATE)
# ------------------------------------------------------------------------------
X <- model.matrix(~ tenure_years + driver_age + vehicle_value + prior_claims +
                    region_tier + base_premium - 1, data = raw_policies)
Y <- raw_policies$renewed
W <- raw_policies$treatment_group  # +6% incremental rate shock

cf_model <- causal_forest(X, Y, W, num.trees = 1000, seed = 42)
ate <- average_treatment_effect(cf_model, target.sample = "all")

cat(sprintf("Causal Forest ATE (+6%% Rate Shock on Retention): %.4f (SE: %.4f)\n\n",
            ate["estimate"], ate["std.err"]))

# Predict individual Conditional Average Treatment Effects (CATE)
raw_policies$cate_retention <- predict(cf_model)$predictions

# ------------------------------------------------------------------------------
# 5. POLICY OPTIMIZATION: REVENUE-MAXIMIZING TARGETING RULE
# ------------------------------------------------------------------------------
# Compare uniform rate hike vs. targeted rate hike (only apply +10% hike where
# predicted retention drop is smaller than -3.5 percentage points)
raw_policies <- raw_policies %>%
  mutate(
    optimal_action = ifelse(cate_retention > -0.035, "Apply +10% Rate", "Hold at +4% Base"),
    segment = ifelse(tenure_years <= 2, "New Policyholder (<=2 yrs)", "Tenured Policyholder (>2 yrs)")
  )

# Save visual diagnostic plot for GitHub README
p <- ggplot(raw_policies, aes(x = cate_retention, fill = segment)) +
  geom_density(alpha = 0.55) +
  geom_vline(xintercept = -0.035, linetype = "dashed", color = "black", linewidth = 0.8) +
  labs(
    title = "Heterogeneous Retention Impact of a +6% Incremental Rate Increase",
    subtitle = "Causal Forest (grf) CATE Distribution by Policyholder Tenure | Dashed Line = Optimal Targeting Cutoff",
    x = "Predicted Change in Renewal Probability (CATE)",
    y = "Density",
    fill = "Customer Segment"
  ) +
  theme_minimal(base_size = 12)

ggsave("cate_retention_distribution.png", plot = p, width = 8.5, height = 5, dpi = 300)
cat("Saved diagnostic visualization: cate_retention_distribution.png\n")

