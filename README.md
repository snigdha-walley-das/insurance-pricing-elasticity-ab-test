# insurance-pricing-elasticity-ab-test
# Auto Insurance Pricing Elasticity & A/B Experimentation Pipeline

**Author:** Snigdha Das, Ph.D.  
**Tools:** R (`grf`, `stats`, `ggplot2`), SQL (`DuckDB`), Generalized Linear Models (GLMs)

## Business Objective
Evaluate customer renewal sensitivity to rate adjustments using a randomized A/B pricing experiment ($N = 25,000$ policies). This pipeline combines SQL data validation, parametric GLM elasticity estimation, and non-parametric Causal Forests to identify which customer segments tolerate rate increases without churning.

## Methodology & Key Findings
1. **SQL Data Engineering & Experiment Diagnostics:** Used SQL window functions and CTEs via `DuckDB` to aggregate cohort conversion metrics and verified randomization integrity via a Chi-Square Sample Ratio Mismatch (SRM) test ($p > 0.01$).
2. **Parametric GLM Elasticity Modeling:** Estimated a logistic regression with tenure and regional interaction terms, capturing an average portfolio price elasticity of **~ -0.45** with significantly steeper price sensitivity among first- and second-year urban policyholders.
3. **Causal Forest Uplift & Targeting (`grf`):** Estimated Conditional Average Treatment Effects (CATE) across policyholder covariates to establish a revenue-maximizing rate-adjustment threshold.

![CATE Retention Distribution](cate_retention_distribution.png)
