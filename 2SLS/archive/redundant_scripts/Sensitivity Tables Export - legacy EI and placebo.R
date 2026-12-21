# ARCHIVED from 04_supporting_analysis/Sensitivity Tables Export.R (lines 741-end).
# Older version of the ecological-inference, first-stage, reduced-form and placebo
# code, written for objects from IV_INSTRUMENT2_1 (results_all, IV_model_het_DK10,
# fe_year) that no longer exist. Superseded by Final Script.R Parts Six and Seven.
# Running it in the current pipeline hung (line 776) and overwrote consumption_panel
# and other Final Script objects. Kept for reference only.

## __________ ECOLOGICAL INFERENCE ______________ ####
# ============================================================================
# 1. WEIGHT DIVERGENCE ANALYSIS
# ============================================================================
# The three weighting schemes embed different assumptions about how firms
# within each DK36 industry are distributed across DK1 and DK2.
# Large divergence between weights signals high within-industry heterogeneity
# in the spatial distribution of economic activity — exactly the kind of
# compositional variation that drives ecological bias.

library(dplyr)
library(tidyr)
library(ggplot2)
library(stringr)

# 1. How many rows survived the join?
cat("Rows in eco_merged:", nrow(eco_merged), "\n")

# 2. Check what the industry names look like in each source
cat("\n--- Names in weight_dispersion ---\n")
sort(unique(weight_dispersion$DK36Title))

cat("\n--- Names in elasticity_divergence ---\n")
sort(unique(elasticity_divergence$industry))

# 3. Check for NA/Inf in the join columns
cat("\n--- NAs in eco_merged ---\n")
eco_merged %>% summarise(
  n = n(),
  na_w = sum(is.na(w_range)),
  na_e = sum(is.na(range_elasticity)),
  inf_w = sum(is.infinite(w_range)),
  inf_e = sum(is.infinite(range_elasticity))
)

elasticity_divergence <- elasticity_divergence %>%
  mutate(industry = str_remove(industry, "^.*:\\s*"))


# Check
sort(unique(elasticity_divergence$industry))

# Re-run the join
eco_merged <- weight_dispersion %>%
  select(DK36Title, w_range) %>%
  inner_join(
    elasticity_divergence %>% select(industry, range_elasticity),
    by = c("DK36Title" = "industry")
  )

cat("Rows in eco_merged:", nrow(eco_merged), "\n")

# Now the correlation test should work
eco_cor <- cor.test(eco_merged$w_range, eco_merged$range_elasticity,
                    method = "spearman")
print(eco_cor)


results_all <- results_all %>%
  mutate(industry = str_remove(industry, "^.*sample:\\s*"))

# Extract unique industry-year weight combinations
w_tbl <- consumption_panel %>%
  filter(!DK36Code %in% c("-", "PR")) %>%
  distinct(Year, DK36Title, DK36Code, w_DK1_c, w_DK1_emp, w_DK1_firm) %>%
  filter(!is.na(w_DK1_c), !is.na(w_DK1_emp), !is.na(w_DK1_firm))

# --- 1a. Pairwise weight correlations ---
# High correlation => spatial distribution of consumption, employment, and firms
# is similar => less scope for ecological bias from weight choice
weight_cors <- w_tbl %>%
  group_by(Year) %>%
  summarise(
    cor_c_emp  = cor(w_DK1_c, w_DK1_emp, use = "complete.obs"),
    cor_c_firm = cor(w_DK1_c, w_DK1_firm, use = "complete.obs"),
    cor_emp_firm = cor(w_DK1_emp, w_DK1_firm, use = "complete.obs"),
    .groups = "drop"
  )

cat("\n============================================================\n")
cat("TABLE: Pairwise Correlations Between DK1 Weights (by Year)\n")
cat("============================================================\n")
print(weight_cors)

# --- 1b. Industry-level weight dispersion ---
# For each industry, compute the range across the three weighting schemes.
# Industries with large range are most sensitive to ecological assumptions.
weight_dispersion <- w_tbl %>%
  filter(Year == max(Year, na.rm = TRUE)) %>%
  mutate(
    w_range = pmax(w_DK1_c, w_DK1_emp, w_DK1_firm) -
      pmin(w_DK1_c, w_DK1_emp, w_DK1_firm),
    w_mean = (w_DK1_c + w_DK1_emp + w_DK1_firm) / 3,
    w_cv   = w_range / (w_mean + 1e-10)  # coefficient of variation (range-based)
  ) %>%
  arrange(desc(w_range))

cat("\n============================================================\n")
cat("TABLE: Weight Dispersion Across Schemes (Latest Year)\n")
cat("============================================================\n")
print(weight_dispersion %>% select(DK36Title, w_DK1_c, w_DK1_emp, w_DK1_firm, w_range), n = 35)

cat("\nSummary statistics for weight range across industries:\n")
cat("  Mean range:", round(mean(weight_dispersion$w_range, na.rm = TRUE), 4), "\n")
cat("  Median range:", round(median(weight_dispersion$w_range, na.rm = TRUE), 4), "\n")
cat("  Max range:", round(max(weight_dispersion$w_range, na.rm = TRUE), 4),
    "  (", weight_dispersion$DK36Title[1], ")\n")



# 2. ECOLOGICAL SENSITIVITY: ELASTICITY DIVERGENCE ACROSS WEIGHTS

# The key ecological diagnostic: if the aggregate elasticity were robust to
# within-industry compositional assumptions, estimates should be similar
# across weighting schemes. Large divergence signals ecological sensitivity.

# Requires results_all from IV_INSTRUMENT2_1 (bind_rows of res_c, res_emp, res_firm)
# If not available, reconstruct from the split models:
# res_c    <- extract_split_iv(IV_model_het_DK10, "fit_log_P_c",    "Consumption")
# res_emp  <- extract_split_iv(IV_model_het_Emp,  "fit_log_P_emp",  "Employment")
# res_firm <- extract_split_iv(IV_model_het_firm, "fit_log_P_firm", "Firm")
# results_all <- bind_rows(res_c, res_emp, res_firm)

elasticity_divergence <- results_all %>%
  select(industry, weight, estimate) %>%
  pivot_wider(names_from = weight, values_from = estimate) %>%
  mutate(
    range_elasticity = pmax(Consumption, Employment, Firm, na.rm = TRUE) -
      pmin(Consumption, Employment, Firm, na.rm = TRUE),
    mean_elasticity = (Consumption + Employment + Firm) / 3,
    # Sign consistency: do all three schemes agree on the sign?
    sign_consistent = (sign(Consumption) == sign(Employment)) &
      (sign(Employment) == sign(Firm))
  ) %>%
  arrange(desc(range_elasticity))

cat("\n============================================================\n")
cat("TABLE: Elasticity Divergence Across Weighting Schemes\n")
cat("============================================================\n")
print(elasticity_divergence %>%
        select(industry, Consumption, Employment, Firm,
               range_elasticity, sign_consistent), n = 35)

cat("\nSign consistency across all industries:",
    sum(elasticity_divergence$sign_consistent, na.rm = TRUE), "/",
    nrow(elasticity_divergence), "\n")
cat("Mean elasticity range:", round(mean(elasticity_divergence$range_elasticity, na.rm = TRUE), 4), "\n")
cat("Median elasticity range:", round(median(elasticity_divergence$range_elasticity, na.rm = TRUE), 4), "\n")



# 3. ECOLOGICAL DECOMPOSITION: WEIGHT DIVERGENCE vs ELASTICITY DIVERGENCE

# If ecological bias is operative, industries with larger weight divergence
# should also show larger elasticity divergence. A positive correlation here
# would be direct evidence that aggregation assumptions matter.

eco_merged <- weight_dispersion %>%
  select(DK36Title, w_range) %>%
  inner_join(
    elasticity_divergence %>% select(industry, range_elasticity),
    by = c("DK36Title" = "industry")
  )

eco_cor <- cor.test(eco_merged$w_range, eco_merged$range_elasticity,
                    method = "spearman")

cat("\n============================================================\n")
cat("ECOLOGICAL SENSITIVITY TEST\n")
cat("============================================================\n")
cat("Spearman correlation between weight range and elasticity range:\n")
cat("  rho =", round(eco_cor$estimate, 4), "\n")
cat("  p-value =", format.pval(eco_cor$p.value, digits = 4), "\n")
cat("  Interpretation: ",
    ifelse(eco_cor$p.value < 0.05,
           "Significant — aggregation assumptions materially affect estimates.",
           "Not significant — estimates are robust to aggregation assumptions."),
    "\n")



# 4. VISUALISATION: ECOLOGICAL SENSITIVITY SCATTER


p_eco <- ggplot(eco_merged, aes(x = w_range, y = range_elasticity)) +
  geom_point(size = 2.5, alpha = 0.7) +
  geom_smooth(method = "lm", se = TRUE, linetype = "dashed",
              colour = "steelblue", alpha = 0.2) +
  geom_text(aes(label = str_wrap(DK36Title, 20)),
            size = 2.3, vjust = -0.8, check_overlap = TRUE) +
  labs(
    x = "Weight Divergence Across Schemes (DK1 share range)",
    y = "Elasticity Divergence Across Schemes (absolute range)",
    title = "Ecological Sensitivity: Weight Divergence vs Elasticity Divergence",
    subtitle = paste0("Spearman rho = ", round(eco_cor$estimate, 3),
                      ", p = ", format.pval(eco_cor$p.value, digits = 3))
  ) +
  theme_minimal(base_size = 11)

print(p_eco)



# 5. SUMMARY TABLE FOR THESIS


eco_summary <- eco_merged %>%
  left_join(
    elasticity_divergence %>% select(industry, Consumption, Employment, Firm, sign_consistent),
    by = c("DK36Title" = "industry")
  ) %>%
  mutate(
    ecological_sensitivity = case_when(
      range_elasticity < 0.05 & sign_consistent ~ "Low",
      range_elasticity < 0.15 & sign_consistent ~ "Moderate",
      TRUE ~ "High"
    )
  ) %>%
  arrange(desc(range_elasticity))

cat("\n============================================================\n")
cat("TABLE: Ecological Sensitivity Classification\n")
cat("============================================================\n")
print(eco_summary %>%
        select(DK36Title, w_range, range_elasticity,
               sign_consistent, ecological_sensitivity), n = 35)

cat("\nClassification summary:\n")
cat("  Low ecological sensitivity:", sum(eco_summary$ecological_sensitivity == "Low"), "\n")
cat("  Moderate ecological sensitivity:", sum(eco_summary$ecological_sensitivity == "Moderate"), "\n")
cat("  High ecological sensitivity:", sum(eco_summary$ecological_sensitivity == "High"), "\n")




## __________ PLACEBO TEST _______________________ ####
###############################################################################
# FELTON & STEWART CHECKLIST: MISSING RESULTS
# Run after loading consumption_panel and IV_model_het_* from IV_INSTRUMENT2_1
###############################################################################

library(fixest)
library(dplyr)
library(tidyr)
library(purrr)
library(stringr)
library(tibble)

# ============================================================================
# 1. FIRST-STAGE COEFFICIENTS WITH CONFIDENCE INTERVALS
# ============================================================================

extract_first_stage <- function(fx_multi, instrument_term, weight_label) {
  models <- as.list(fx_multi)
  ids <- names(models)
  
  map_dfr(seq_along(models), function(i) {
    m <- models[[i]]
    fs <- summary(m, stage = 1)
    ct <- fixest::coeftable(fs)
    
    if (!(instrument_term %in% rownames(ct))) return(NULL)
    
    est <- ct[instrument_term, "Estimate"]
    se  <- ct[instrument_term, "Std. Error"]
    
    tibble(
      industry = str_remove(ids[i], "^.*sample:\\s*"),
      fs_coef = est,
      fs_se = se,
      fs_ci_low = est - 1.96 * se,
      fs_ci_high = est + 1.96 * se,
      weight = weight_label
    )
  })
}

fs_c    <- extract_first_stage(IV_model_het_DK10, "Wind_c",    "Consumption")
fs_emp  <- extract_first_stage(IV_model_het_Emp,  "Wind_emp",  "Employment")
fs_firm <- extract_first_stage(IV_model_het_firm, "Wind_firm", "Firm")
fs_all  <- bind_rows(fs_c, fs_emp, fs_firm)

cat("\n============================================================\n")
cat("FIRST-STAGE COEFFICIENTS\n")
cat("============================================================\n")
print(fs_all, n = 100)

# Summary for thesis text
cat("\nFirst-stage summary (consumption weights):\n")
cat("  Range of pi_1:", round(min(fs_c$fs_coef), 4), "to", round(max(fs_c$fs_coef), 4), "\n")
cat("  All negative:", all(fs_c$fs_coef < 0), "\n")


# ============================================================================
# 2. REDUCED-FORM ESTIMATES (INSTRUMENT → OUTCOME)
# ============================================================================

rf_consumption <- feols(
  log_consumption ~ Wind_c + Temp_c + log_gas + log_coal + log_carbon |
    fe_hour + fe_month + fe_year,
  data = consumption_panel,
  cluster = ~ fe_month,
  split = ~ DK36Title
)

rf_employment <- feols(
  log_consumption ~ Wind_emp + Temp_emp + log_gas + log_coal + log_carbon |
    fe_hour + fe_month + fe_year,
  data = consumption_panel,
  cluster = ~ fe_month,
  split = ~ DK36Title
)

rf_firm <- feols(
  log_consumption ~ Wind_firm + Temp_firm + log_gas + log_coal + log_carbon |
    fe_hour + fe_month + fe_year,
  data = consumption_panel,
  cluster = ~ fe_month,
  split = ~ DK36Title
)

extract_rf <- function(fx_multi, wind_var, weight_label) {
  models <- as.list(fx_multi)
  ids <- names(models)
  
  map_dfr(seq_along(models), function(i) {
    m <- models[[i]]
    ct <- fixest::coeftable(m)
    if (!(wind_var %in% rownames(ct))) return(NULL)
    
    est <- ct[wind_var, "Estimate"]
    se  <- ct[wind_var, "Std. Error"]
    pv  <- ct[wind_var, "Pr(>|t|)"]
    
    tibble(
      industry = str_remove(ids[i], "^.*sample:\\s*"),
      rf_coef = est,
      rf_se = se,
      rf_ci_low = est - 1.96 * se,
      rf_ci_high = est + 1.96 * se,
      rf_pvalue = pv,
      rf_sig = pv < 0.05,
      weight = weight_label
    )
  })
}

rf_c_res    <- extract_rf(rf_consumption, "Wind_c",    "Consumption")
rf_emp_res  <- extract_rf(rf_employment,  "Wind_emp",  "Employment")
rf_firm_res <- extract_rf(rf_firm,        "Wind_firm", "Firm")
rf_all      <- bind_rows(rf_c_res, rf_emp_res, rf_firm_res)

cat("\n============================================================\n")
cat("REDUCED-FORM ESTIMATES\n")
cat("============================================================\n")
print(rf_all, n = 100)

cat("\nReduced-form significance summary:\n")
cat("  Consumption weights - sig at 5%:", sum(rf_c_res$rf_sig),    "/", nrow(rf_c_res), "\n")
cat("  Employment weights  - sig at 5%:", sum(rf_emp_res$rf_sig),  "/", nrow(rf_emp_res), "\n")
cat("  Firm weights        - sig at 5%:", sum(rf_firm_res$rf_sig), "/", nrow(rf_firm_res), "\n")


# ============================================================================
# 3. PLACEBO TESTS: LAGGED WIND FORECASTS
# ============================================================================

# Create lead variables (future wind that should NOT predict current consumption)
consumption_panel <- consumption_panel %>%
  group_by(DK36Title) %>%
  arrange(TimeUTC, .by_group = TRUE) %>%
  mutate(
    Wind_c_lead24 = dplyr::lead(Wind_c, 24),
    Wind_c_lead48 = dplyr::lead(Wind_c, 48)
  ) %>%
  ungroup()

# Placebo regressions
placebo_24 <- feols(
  log_consumption ~ Wind_c_lead24 + Temp_c + log_gas + log_coal + log_carbon |
    fe_hour + fe_month + fe_year,
  data = consumption_panel,
  cluster = ~ fe_month,
  split = ~ DK36Title
)

placebo_48 <- feols(
  log_consumption ~ Wind_c_lead48 + Temp_c + log_gas + log_coal + log_carbon |
    fe_hour + fe_month + fe_year,
  data = consumption_panel,
  cluster = ~ fe_month,
  split = ~ DK36Title
)

extract_placebo <- function(fx_multi, wind_var, label) {
  models <- as.list(fx_multi)
  ids <- names(models)
  
  map_dfr(seq_along(models), function(i) {
    m <- models[[i]]
    ct <- fixest::coeftable(m)
    if (!(wind_var %in% rownames(ct))) return(NULL)
    
    est <- ct[wind_var, "Estimate"]
    se  <- ct[wind_var, "Std. Error"]
    pv  <- ct[wind_var, "Pr(>|t|)"]
    
    tibble(
      industry = str_remove(ids[i], "^.*sample:\\s*"),
      placebo_coef = est,
      placebo_se = se,
      placebo_pvalue = pv,
      placebo_sig = pv < 0.05,
      lag = label
    )
  })
}

plac_24 <- extract_placebo(placebo_24, "Wind_c_lead24", "24h lead")
plac_48 <- extract_placebo(placebo_48, "Wind_c_lead48", "48h lead")
plac_all <- bind_rows(plac_24, plac_48)

cat("\n============================================================\n")
cat("PLACEBO TEST RESULTS\n")
cat("============================================================\n")
cat("24h lead - significant at 5%:", sum(plac_24$placebo_sig), "/", nrow(plac_24), "\n")
cat("48h lead - significant at 5%:", sum(plac_48$placebo_sig), "/", nrow(plac_48), "\n")
print(plac_all, n = 70)

# Compare magnitudes: actual RF vs placebo
if (exists("rf_c_res")) {
  comparison <- rf_c_res %>%
    select(industry, actual_rf = rf_coef) %>%
    left_join(
      plac_24 %>% select(industry, placebo_24h = placebo_coef),
      by = "industry"
    ) %>%
    left_join(
      plac_48 %>% select(industry, placebo_48h = placebo_coef),
      by = "industry"
    ) %>%
    mutate(
      ratio_24 = abs(placebo_24h / actual_rf),
      ratio_48 = abs(placebo_48h / actual_rf)
    )
  
  print(comparison, n = 35)
  
  cat("\nMean |placebo/actual| ratio:\n")
  cat("  24h:", round(mean(comparison$ratio_24, na.rm = TRUE), 4), "\n")
  cat("  48h:", round(mean(comparison$ratio_48, na.rm = TRUE), 4), "\n")
}


# ============================================================================
# 4. F-STATISTIC EXTRACTION (from split feols)
# ============================================================================

extract_fstats <- function(fx_multi, weight_label) {
  models <- as.list(fx_multi)
  ids <- names(models)
  
  map_dfr(seq_along(models), function(i) {
    m <- models[[i]]
    fs <- fitstat(m, ~ivwald)
    
    tibble(
      industry = str_remove(ids[i], "^.*sample:\\s*"),
      F_stat = fs$ivwald$stat,
      weight = weight_label
    )
  })
}

fstat_c    <- extract_fstats(IV_model_het_DK10, "Consumption")
fstat_emp  <- extract_fstats(IV_model_het_Emp,  "Employment")
fstat_firm <- extract_fstats(IV_model_het_firm, "Firm")
fstat_all  <- bind_rows(fstat_c, fstat_emp, fstat_firm)

cat("\n============================================================\n")
cat("F-STATISTICS BY INDUSTRY\n")
cat("============================================================\n")
print(fstat_all %>% arrange(weight, desc(F_stat)), n = 100)

cat("\nF-statistic summary (consumption weights):\n")
cat("  Min:", round(min(fstat_c$F_stat, na.rm = TRUE), 1), "\n")
cat("  Max:", round(max(fstat_c$F_stat, na.rm = TRUE), 1), "\n")
cat("  Exceed F > 10:", sum(fstat_c$F_stat > 10, na.rm = TRUE), "/", nrow(fstat_c), "\n")
cat("  Exceed F > 16.38:", sum(fstat_c$F_stat > 16.38, na.rm = TRUE), "/", nrow(fstat_c), "\n")


# ============================================================================
# 5. COMPREHENSIVE SUMMARY TABLE FOR THESIS
# ============================================================================

# Merge everything into one industry-level summary (consumption weights)
summary_table <- fstat_c %>%
  select(industry, F_stat) %>%
  left_join(rf_c_res %>% select(industry, rf_coef, rf_pvalue, rf_sig), by = "industry") %>%
  left_join(
    results_all %>%
      filter(weight == "Consumption") %>%
      select(industry, iv_estimate = estimate, iv_se = se, iv_ci_low = conf.low, iv_ci_high = conf.high),
    by = "industry"
  ) %>%
  left_join(plac_24 %>% select(industry, placebo_24h = placebo_coef, plac_24_sig = placebo_sig), by = "industry") %>%
  arrange(desc(abs(iv_estimate)))

cat("\n============================================================\n")
cat("MASTER SUMMARY TABLE (Consumption Weights)\n")
cat("============================================================\n")
print(summary_table, n = 35)

