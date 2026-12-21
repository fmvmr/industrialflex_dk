# --- Project setup ------------------------------------------------------------
# Open industrialflex_dk.Rproj (or start R in the repo root). Scripts use the
# data/ folder as working directory; see README.md.
setwd(here::here("data"))
# ------------------------------------------------------------------------------
###############################################################################
# CORRECTED SENSITIVITY ANALYSIS — CLUSTER-ROBUST

library(dplyr)
library(tidyr)
library(purrr)
library(tibble)
library(stringr)
library(fixest)
library(sensemakr)
library(ggplot2)
library(writexl)

# ── Create output directory ───────────────────────────────────────────────####
dir.create("tables", showWarnings = FALSE)

# ============================================================================
# CORRECTED SENSITIVITY ANALYSIS — using cluster-robust t-statistics
# ============================================================================
# sensemakr::robustness_value() accepts t-stat and df directly,
# bypassing the lm object entirely.

library(sensemakr)
library(fixest)
library(dplyr)
library(purrr)
library(tibble)

# Step 1: Run reduced-form feols with cluster-robust SE for each industry × weight

# NOTE (reproducibility check, Dec 2026): the tables committed in data/tables/
# were produced with cluster_var = "fe_week" (e.g. Consulting services t = 12.83).
# With the current default "fe_month" the same table gives t = 8.48, and some
# industries change category. This specification (week FE, month clusters) also
# differs from Part Five of Final Script.R (month FE, week clusters). Decide which
# one is intended and regenerate the tables before using them.
run_corrected_sensitivity <- function(data, industry_col, wind_var, temp_var,
                                      weight_label, cluster_var = "fe_month") {

  industries <- sort(unique(data[[industry_col]]))

  fml <- as.formula(paste0(
    "log_consumption ~ ", wind_var, " + ", temp_var,
    " + log_gas + log_coal + log_carbon | fe_hour + fe_week + fe_dow"
  ))
  
  cluster_fml <- as.formula(paste0("~", cluster_var))
  
  map(industries, function(ind) {
    sub <- data %>% filter(.data[[industry_col]] == ind)
    
    # Reduced-form feols with cluster-robust SE
    rf <- tryCatch(
      feols(fml, data = sub, cluster = cluster_fml),
      error = function(e) NULL
    )
    if (is.null(rf)) return(NULL)
    
    ct <- coeftable(rf)
    if (!(wind_var %in% rownames(ct))) return(NULL)
    
    # Extract cluster-robust statistics
    t_cluster  <- ct[wind_var, "t value"]
    se_cluster <- ct[wind_var, "Std. Error"]
    est        <- ct[wind_var, "Estimate"]
    
    # Degrees of freedom (use cluster-adjusted df)
    n_obs    <- nobs(rf)
    n_clust  <- length(unique(sub[[cluster_var]]))
    k        <- length(coef(rf))
    dof      <- n_clust - 1  # cluster-adjusted df
    
    # Partial R² of instrument with outcome (this is invariant to SE choice)
    # Compute from t-stat and dof using the OLS regression (not cluster)
    # partial_R2 = t² / (t² + dof) — but we need the OLS t for partial R2
    # Actually, partial R2 is a property of the data, not the SEs.
    # We compute it from the OLS model
    rf_ols <- tryCatch(
      lm(as.formula(paste0(
        "log_consumption ~ ", wind_var, " + ", temp_var,
        " + log_gas + log_coal + log_carbon + factor(fe_hour) + factor(fe_week) + factor(fe_dow)"
      )), data = sub),
      error = function(e) NULL
    )
    
    if (is.null(rf_ols)) return(NULL)
    
    ols_ct <- summary(rf_ols)$coefficients
    t_ols  <- ols_ct[wind_var, "t value"]
    dof_ols <- rf_ols$df.residual
    partial_r2 <- t_ols^2 / (t_ols^2 + dof_ols)
    
    # Compute RV using cluster-robust t-statistic
    # RV_q1: minimum confounding to reduce estimate to zero (depends on partial R2 only)
    rv_q1 <- robustness_value(t_statistic = t_ols, dof = dof_ols, q = 1)
    
    # RV_q1_alpha: minimum confounding to make estimate insignificant
    # This is where the cluster-robust t matters
    rv_q1_alpha <- robustness_value(t_statistic = t_cluster, dof = dof, q = 1, alpha = 0.05)
    
    # Benchmark bounds using sensemakr on the OLS model
    # (benchmark partial R2s are data properties, not affected by clustering)
    sens_ols <- tryCatch(
      sensemakr(model = rf_ols, treatment = wind_var,
                benchmark_covariates = temp_var, kd = 1:5, alpha = 0.05),
      error = function(e) NULL
    )
    
    # Critical kd: use cluster-robust t to determine when significance is lost
    critical_kd <- NA
    if (!is.null(sens_ols) && !is.null(sens_ols$bounds) && nrow(sens_ols$bounds) > 0) {
      bounds_df <- as.data.frame(sens_ols$bounds)
      bounds_df$kd <- as.numeric(stringr::str_extract(bounds_df$bound_label, "^[0-9]+"))
      
      # The adjusted estimate from sensemakr doesn't change with clustering.
      # But we need to compare the adjusted estimate against the cluster-robust SE.
      # Adjusted t = adjusted_estimate / cluster_SE
      bounds_df$adjusted_t_cluster <- bounds_df$adjusted_estimate / se_cluster
      
      t_crit <- qt(0.975, df = dof)
      sig_lost <- bounds_df %>%
        filter(abs(adjusted_t_cluster) < t_crit) %>%
        slice_min(kd, n = 1)
      
      critical_kd <- if (nrow(sig_lost) > 0) sig_lost$kd[1] else ">5"
    }
    
    tibble(
      Industry       = ind,
      Weight         = weight_label,
      t_OLS          = round(t_ols, 2),
      t_cluster      = round(t_cluster, 2),
      inflation      = round(abs(t_ols / t_cluster), 2),
      Partial_R2     = round(partial_r2, 6),
      RV_q1          = round(rv_q1, 4),
      RV_q1_alpha    = round(rv_q1_alpha, 4),
      Critical_kd    = as.character(critical_kd),
      N_obs          = n_obs,
      N_clusters     = n_clust
    )
  }) %>% bind_rows()
}

# Run for all three weighting schemes
cat("Running corrected sensitivity (consumption weights)...\n")
sens_corrected_c <- run_corrected_sensitivity(
  consumption_panel, "DK36_en", "Wind_c", "Temp_c", "Consumption"
)

cat("Running corrected sensitivity (employment weights)...\n")
sens_corrected_emp <- run_corrected_sensitivity(
  consumption_panel, "DK36_en", "Wind_emp", "Temp_emp", "Employment"
)

cat("Running corrected sensitivity (firm count weights)...\n")
sens_corrected_firm <- run_corrected_sensitivity(
  consumption_panel, "DK36_en", "Wind_firm", "Temp_firm", "Firm count"
)

# Combine and classify
sens_corrected_all <- bind_rows(sens_corrected_c, sens_corrected_emp, sens_corrected_firm) %>%
  mutate(
    Robustness_Tier = case_when(
      RV_q1_alpha >= 0.10 ~ "High",
      RV_q1_alpha >= 0.03 ~ "Moderate",
      TRUE                ~ "Fragile"
    )
  )

# Report
cat("\n============================================================\n")
cat("CORRECTED SENSITIVITY RESULTS (Consumption Weights)\n")
cat("============================================================\n")
print(
  sens_corrected_c %>%
    mutate(Tier = case_when(
      RV_q1_alpha >= 0.10 ~ "High",
      RV_q1_alpha >= 0.03 ~ "Moderate",
      TRUE ~ "Fragile"
    )) %>%
    arrange(desc(RV_q1_alpha)) %>%
    select(Industry, t_OLS, t_cluster, inflation, RV_q1, RV_q1_alpha, Critical_kd, Tier),
  n = 35
)

# Compare old vs new tiers
cat("\n============================================================\n")
cat("TIER RECLASSIFICATION\n")
cat("============================================================\n")

# sens_consumption (the old, uncorrected results) is not created by any current
# script, so this comparison only runs if it is in the session (same guard as Table 4).
# Renamed comparison -> tier_comparison so it does not overwrite Final Script's
# `comparison` table.
if (exists("sens_consumption")) {
  tier_comparison <- sens_consumption %>%
    select(Industry, RV_old = RV_q1_alpha, Tier_old = Robustness_Tier) %>%
    left_join(
      sens_corrected_c %>%
        mutate(Tier_new = case_when(
          RV_q1_alpha >= 0.10 ~ "High",
          RV_q1_alpha >= 0.03 ~ "Moderate",
          TRUE ~ "Fragile"
        )) %>%
        select(Industry, RV_new = RV_q1_alpha, Tier_new),
      by = "Industry"
    ) %>%
    mutate(Changed = Tier_old != Tier_new)

  print(tier_comparison %>% arrange(desc(RV_new)), n = 35)

  cat("\nReclassified industries:", sum(tier_comparison$Changed, na.rm = TRUE),
      "/", nrow(tier_comparison), "\n")
  cat("Summary (corrected, consumption weights):\n")
  cat("  High:", sum(tier_comparison$Tier_new == "High", na.rm = TRUE), "\n")
  cat("  Moderate:", sum(tier_comparison$Tier_new == "Moderate", na.rm = TRUE), "\n")
  cat("  Fragile:", sum(tier_comparison$Tier_new == "Fragile", na.rm = TRUE), "\n")
} else {
  cat("NOTE: sens_consumption not found. Skipping old-vs-new tier comparison.\n")
}


# Clean reporting table combining all three layers
reporting_table <- sens_corrected_c %>%
  mutate(
    # Layer 1: Cluster-robust significance
    RF_significant = abs(t_cluster) > qt(0.975, df = N_clusters - 1),
    RF_category = case_when(
      abs(t_cluster) >= 3.0 ~ "Strong",
      abs(t_cluster) >= 2.0 ~ "Moderate", 
      abs(t_cluster) >= 1.5 ~ "Borderline",
      TRUE                  ~ "Insignificant"
    ),
    # Layer 2: RV_q1 (OLS, valid as partial R2 measure)
    RV_q1_tier = case_when(
      RV_q1 >= 0.05 ~ "Robust",
      RV_q1 >= 0.01 ~ "Moderate",
      TRUE          ~ "Fragile"
    ),
    # Layer 3: kd already computed
    survives_benchmark = Critical_kd != "1" & Critical_kd != "NA"
  ) %>%
  select(Industry, t_cluster, RF_category, RV_q1, RV_q1_tier, 
         Critical_kd, survives_benchmark) %>%
  arrange(desc(abs(t_cluster)))

cat("\n============================================================\n")
cat("CORRECTED SENSITIVITY REPORTING TABLE\n")
cat("============================================================\n")
print(reporting_table, n = 35)

cat("\nReduced-form significance (cluster-robust):\n")
cat("  Strong (|t| >= 3):", sum(reporting_table$RF_category == "Strong"), "\n")
cat("  Moderate (2 <= |t| < 3):", sum(reporting_table$RF_category == "Moderate"), "\n")
cat("  Borderline (1.5 <= |t| < 2):", sum(reporting_table$RF_category == "Borderline"), "\n")
cat("  Insignificant (|t| < 1.5):", sum(reporting_table$RF_category == "Insignificant"), "\n")

cat("\nSurvives kd = 1 benchmark:", sum(reporting_table$survives_benchmark), "/", 
    nrow(reporting_table), "\n")

# ============================================================================
# 1. CORRECTED SENSITIVITY FUNCTION
# ============================================================================
# (Include here if not already run — otherwise skip to Section 2)

run_corrected_sensitivity <- function(data, industry_col, wind_var, temp_var,
                                      weight_label, cluster_var = "fe_month") {
  
  industries <- sort(unique(data[[industry_col]]))
  
  fml <- as.formula(paste0(
    "log_consumption ~ ", wind_var, " + ", temp_var,
    " + log_gas + log_coal + log_carbon | fe_hour + fe_month + fe_dow"
  ))
  
  cluster_fml <- as.formula(paste0("~", cluster_var))
  
  map(industries, function(ind) {
    sub <- data %>% filter(.data[[industry_col]] == ind)
    
    rf <- tryCatch(
      feols(fml, data = sub, cluster = cluster_fml),
      error = function(e) NULL
    )
    if (is.null(rf)) return(NULL)
    
    ct <- coeftable(rf)
    if (!(wind_var %in% rownames(ct))) return(NULL)
    
    t_cluster  <- ct[wind_var, "t value"]
    se_cluster <- ct[wind_var, "Std. Error"]
    est        <- ct[wind_var, "Estimate"]
    
    n_obs   <- nobs(rf)
    n_clust <- length(unique(sub[[cluster_var]]))
    dof     <- n_clust - 1
    
    rf_ols <- tryCatch(
      lm(as.formula(paste0(
        "log_consumption ~ ", wind_var, " + ", temp_var,
        " + log_gas + log_coal + log_carbon + factor(fe_hour) + factor(fe_month) + factor(fe_dow)"
      )), data = sub),
      error = function(e) NULL
    )
    if (is.null(rf_ols)) return(NULL)
    
    ols_ct  <- summary(rf_ols)$coefficients
    t_ols   <- ols_ct[wind_var, "t value"]
    dof_ols <- rf_ols$df.residual
    partial_r2 <- t_ols^2 / (t_ols^2 + dof_ols)
    
    rv_q1       <- robustness_value(t_statistic = t_ols, dof = dof_ols, q = 1)
    rv_q1_alpha <- robustness_value(t_statistic = t_cluster, dof = dof, q = 1, alpha = 0.05)
    
    sens_ols <- tryCatch(
      sensemakr(model = rf_ols, treatment = wind_var,
                benchmark_covariates = temp_var, kd = 1:5, alpha = 0.05),
      error = function(e) NULL
    )
    
    critical_kd <- NA
    if (!is.null(sens_ols) && !is.null(sens_ols$bounds) && nrow(sens_ols$bounds) > 0) {
      bounds_df <- as.data.frame(sens_ols$bounds)
      bounds_df$kd <- as.numeric(str_extract(bounds_df$bound_label, "^[0-9]+"))
      bounds_df$adjusted_t_cluster <- bounds_df$adjusted_estimate / se_cluster
      t_crit <- qt(0.975, df = dof)
      sig_lost <- bounds_df %>%
        filter(abs(adjusted_t_cluster) < t_crit) %>%
        slice_min(kd, n = 1)
      critical_kd <- if (nrow(sig_lost) > 0) sig_lost$kd[1] else ">5"
    }
    
    tibble(
      Industry    = ind,
      Weight      = weight_label,
      t_OLS       = round(t_ols, 2),
      t_cluster   = round(t_cluster, 2),
      inflation   = round(abs(t_ols / t_cluster), 2),
      Partial_R2  = round(partial_r2, 6),
      RV_q1       = round(rv_q1, 4),
      RV_q1_alpha = round(rv_q1_alpha, 4),
      Critical_kd = as.character(critical_kd),
      N_obs       = n_obs,
      N_clusters  = n_clust
    )
  }) %>% bind_rows()
}


# ============================================================================
# 2. RUN CORRECTED SENSITIVITY (if not already in environment)
# ============================================================================

if (!exists("sens_corrected_c")) {
  cat("Running corrected sensitivity (consumption weights)...\n")
  sens_corrected_c <- run_corrected_sensitivity(
    consumption_panel, "DK36_en", "Wind_c", "Temp_c", "Consumption"
  )
}

if (!exists("sens_corrected_emp")) {
  cat("Running corrected sensitivity (employment weights)...\n")
  sens_corrected_emp <- run_corrected_sensitivity(
    consumption_panel, "DK36_en", "Wind_emp", "Temp_emp", "Employment"
  )
}

if (!exists("sens_corrected_firm")) {
  cat("Running corrected sensitivity (firm count weights)...\n")
  sens_corrected_firm <- run_corrected_sensitivity(
    consumption_panel, "DK36_en", "Wind_firm", "Temp_firm", "Firm count"
  )
}

sens_corrected_all <- bind_rows(sens_corrected_c, sens_corrected_emp, sens_corrected_firm)


# ============================================================================
# TABLE 1: MAIN REPORTING TABLE (Consumption Weights — Thesis Body)
# Three-layer classification for Section 4.5.3
# ============================================================================

table1_main <- sens_corrected_c %>%
  mutate(
    RF_category = case_when(
      abs(t_cluster) >= 3.0 ~ "Strong",
      abs(t_cluster) >= 2.0 ~ "Moderate",
      abs(t_cluster) >= 1.5 ~ "Borderline",
      TRUE                  ~ "Insignificant"
    ),
    RV_q1_tier = case_when(
      RV_q1 >= 0.05 ~ "Robust",
      RV_q1 >= 0.01 ~ "Moderate",
      TRUE          ~ "Fragile"
    ),
    Survives_kd1 = Critical_kd != "1" & !is.na(Critical_kd)
  ) %>%
  arrange(desc(abs(t_cluster))) %>%
  select(
    Industry,
    `Cluster t` = t_cluster,
    `RF Category` = RF_category,
    `Partial R²` = Partial_R2,
    `RV (q=1)` = RV_q1,
    `RV Tier` = RV_q1_tier,
    `Critical kd` = Critical_kd,
    `Survives kd=1` = Survives_kd1
  )

cat("\n============================================================\n")
cat("TABLE 1: SENSITIVITY REPORTING (Consumption Weights)\n")
cat("============================================================\n")
print(table1_main, n = 35)

# Summary counts
cat("\nReduced-form significance (cluster-robust):\n")
cat("  Strong (|t| >= 3):", sum(table1_main$`RF Category` == "Strong"), "\n")
cat("  Moderate (2 <= |t| < 3):", sum(table1_main$`RF Category` == "Moderate"), "\n")
cat("  Borderline (1.5 <= |t| < 2):", sum(table1_main$`RF Category` == "Borderline"), "\n")
cat("  Insignificant (|t| < 1.5):", sum(table1_main$`RF Category` == "Insignificant"), "\n")
cat("\nSurvives kd=1 benchmark:", sum(table1_main$`Survives kd=1`), "/", nrow(table1_main), "\n")


# ============================================================================
# TABLE 2: OLS vs CLUSTER T-STATISTIC INFLATION (Appendix)
# Documents the correction and its magnitude
# ============================================================================

table2_inflation <- sens_corrected_c %>%
  arrange(desc(inflation)) %>%
  select(
    Industry,
    `OLS t-stat` = t_OLS,
    `Cluster t-stat` = t_cluster,
    `Inflation ratio` = inflation,
    `N observations` = N_obs,
    `N clusters` = N_clusters
  )

cat("\n============================================================\n")
cat("TABLE 2: T-STATISTIC INFLATION (OLS vs Cluster-Robust)\n")
cat("============================================================\n")
print(table2_inflation, n = 35)

cat("\nInflation summary:\n")
cat("  Mean:", round(mean(table2_inflation$`Inflation ratio`), 2), "\n")
cat("  Min: ", round(min(table2_inflation$`Inflation ratio`), 2), "\n")
cat("  Max: ", round(max(table2_inflation$`Inflation ratio`), 2), "\n")


# ============================================================================
# TABLE 3: CROSS-WEIGHT COMPARISON (Appendix)
# Shows sensitivity results across all three weighting schemes
# ============================================================================

table3_crossweight <- sens_corrected_all %>%
  mutate(
    RF_category = case_when(
      abs(t_cluster) >= 3.0 ~ "Strong",
      abs(t_cluster) >= 2.0 ~ "Moderate",
      abs(t_cluster) >= 1.5 ~ "Borderline",
      TRUE                  ~ "Insignificant"
    )
  ) %>%
  select(Industry, Weight, t_cluster, RV_q1, Critical_kd, RF_category) %>%
  arrange(Industry, Weight)

# Wide format: one row per industry, columns for each weight
table3_wide <- sens_corrected_all %>%
  select(Industry, Weight, t_cluster, RV_q1, Critical_kd) %>%
  pivot_wider(
    names_from = Weight,
    values_from = c(t_cluster, RV_q1, Critical_kd),
    names_sep = "_"
  ) %>%
  mutate(
    # Cross-weight consistency: do all three agree on RF category?
    cat_c = case_when(
      abs(t_cluster_Consumption) >= 3 ~ "Strong",
      abs(t_cluster_Consumption) >= 2 ~ "Moderate",
      abs(t_cluster_Consumption) >= 1.5 ~ "Borderline",
      TRUE ~ "Insignificant"
    ),
    cat_e = case_when(
      abs(t_cluster_Employment) >= 3 ~ "Strong",
      abs(t_cluster_Employment) >= 2 ~ "Moderate",
      abs(t_cluster_Employment) >= 1.5 ~ "Borderline",
      TRUE ~ "Insignificant"
    ),
    cat_f = case_when(
      abs(`t_cluster_Firm count`) >= 3 ~ "Strong",
      abs(`t_cluster_Firm count`) >= 2 ~ "Moderate",
      abs(`t_cluster_Firm count`) >= 1.5 ~ "Borderline",
      TRUE ~ "Insignificant"
    ),
    Category_consistent = (cat_c == cat_e) & (cat_e == cat_f)
  ) %>%
  select(
    Industry,
    `t (Cons)` = t_cluster_Consumption,
    `t (Emp)` = t_cluster_Employment,
    `t (Firm)` = `t_cluster_Firm count`,
    `RV (Cons)` = RV_q1_Consumption,
    `RV (Emp)` = RV_q1_Employment,
    `RV (Firm)` = `RV_q1_Firm count`,
    `kd (Cons)` = Critical_kd_Consumption,
    `kd (Emp)` = Critical_kd_Employment,
    `kd (Firm)` = `Critical_kd_Firm count`,
    `Category consistent` = Category_consistent
  ) %>%
  arrange(desc(abs(`t (Cons)`)))

cat("\n============================================================\n")
cat("TABLE 3: CROSS-WEIGHT SENSITIVITY COMPARISON\n")
cat("============================================================\n")
print(table3_wide, n = 35)

cat("\nCross-weight category consistency:",
    sum(table3_wide$`Category consistent`), "/", nrow(table3_wide), "\n")


# ============================================================================
# TABLE 4: TIER RECLASSIFICATION (Appendix)
# Compares uncorrected (OLS) vs corrected (cluster) tiers
# ============================================================================

# Need the uncorrected tiers from the earlier sensemakr run
if (exists("sens_consumption")) {
  table4_reclass <- sens_consumption %>%
    select(Industry, RV_old = RV_q1_alpha, Tier_old = Robustness_Tier) %>%
    left_join(
      sens_corrected_c %>%
        mutate(
          Tier_new = case_when(
            abs(t_cluster) >= 3.0 ~ "Strong RF",
            abs(t_cluster) >= 2.0 ~ "Moderate RF",
            abs(t_cluster) >= 1.5 ~ "Borderline RF",
            TRUE ~ "Insignificant RF"
          )
        ) %>%
        select(Industry, t_cluster, RV_new = RV_q1, Tier_new),
      by = "Industry"
    ) %>%
    mutate(
      Reclassified = case_when(
        Tier_old == "High"     & Tier_new != "Strong RF" ~ TRUE,
        Tier_old == "Moderate" & Tier_new == "Insignificant RF" ~ TRUE,
        Tier_old == "Fragile"  & Tier_new %in% c("Strong RF", "Moderate RF") ~ TRUE,
        TRUE ~ FALSE
      )
    ) %>%
    arrange(desc(abs(t_cluster)))
  
  cat("\n============================================================\n")
  cat("TABLE 4: TIER RECLASSIFICATION (OLS → Cluster-Robust)\n")
  cat("============================================================\n")
  print(table4_reclass, n = 35)
  
  cat("\nReclassified:", sum(table4_reclass$Reclassified), "/",
      nrow(table4_reclass), "\n")
} else {
  cat("NOTE: sens_consumption not found. Skipping reclassification table.\n")
  table4_reclass <- NULL
}


# ============================================================================
# TABLE 5: IDENTIFICATION STRENGTH SUMMARY (Thesis Body)
# Compact summary for Section 4.5.3 narrative
# ============================================================================

table5_summary <- sens_corrected_c %>%
  mutate(
    Group = case_when(
      abs(t_cluster) >= 3.0 ~ "Strong identification",
      abs(t_cluster) >= 1.5 ~ "Borderline identification",
      TRUE                  ~ "Weak identification"
    ),
    Group = factor(Group, levels = c("Strong identification",
                                     "Borderline identification",
                                     "Weak identification"))
  ) %>%
  group_by(Group) %>%
  summarise(
    N_industries     = n(),
    Industries       = paste(Industry, collapse = "; "),
    Mean_t_cluster   = round(mean(abs(t_cluster)), 2),
    Mean_partial_R2  = round(mean(Partial_R2), 6),
    Mean_RV_q1       = round(mean(RV_q1), 4),
    N_survive_kd1    = sum(Critical_kd != "1" & !is.na(Critical_kd)),
    .groups = "drop"
  )

cat("\n============================================================\n")
cat("TABLE 5: IDENTIFICATION STRENGTH SUMMARY\n")
cat("============================================================\n")
print(table5_summary %>% select(-Industries), n = 5)
cat("\nStrong identification industries:\n")
cat(table5_summary$Industries[table5_summary$Group == "Strong identification"], "\n")


# ============================================================================
# FIGURE 1: SENSITIVITY SCATTER — t_cluster vs Partial R²
# ============================================================================

fig1_data <- sens_corrected_c %>%
  mutate(
    RF_category = case_when(
      abs(t_cluster) >= 3.0 ~ "Strong",
      abs(t_cluster) >= 2.0 ~ "Moderate",
      abs(t_cluster) >= 1.5 ~ "Borderline",
      TRUE                  ~ "Insignificant"
    ),
    RF_category = factor(RF_category,
                         levels = c("Strong", "Moderate", "Borderline", "Insignificant"))
  )

fig1 <- ggplot(fig1_data, aes(x = Partial_R2, y = abs(t_cluster))) +
  geom_hline(yintercept = c(1.5, 2, 3), linetype = "dashed",
             colour = c("grey70", "grey50", "grey30"), linewidth = 0.4) +
  geom_point(aes(colour = RF_category, shape = RF_category), size = 3, alpha = 0.8) +
  geom_text(aes(label = Industry), size = 2.2, vjust = -0.9,
            check_overlap = TRUE, colour = "grey30") +
  scale_colour_manual(
    values = c("Strong" = "#2E86AB", "Moderate" = "#F6AE2D",
               "Borderline" = "#F26157", "Insignificant" = "grey60")
  ) +
  scale_shape_manual(values = c(16, 17, 15, 1)) +
  annotate("text", x = max(fig1_data$Partial_R2) * 0.9, y = 3.2,
           label = "|t| = 3", size = 2.5, colour = "grey30") +
  annotate("text", x = max(fig1_data$Partial_R2) * 0.9, y = 2.2,
           label = "|t| = 2", size = 2.5, colour = "grey50") +
  annotate("text", x = max(fig1_data$Partial_R2) * 0.9, y = 1.7,
           label = "|t| = 1.5", size = 2.5, colour = "grey70") +
  labs(
    x = expression("Partial" ~ R^2 ~ "of wind instrument (OLS)"),
    y = "|t-statistic| (cluster-robust)",
    colour = "RF Category",
    shape = "RF Category",
    title = "Sensitivity Analysis: Instrument Strength vs Cluster-Robust Significance",
    subtitle = "Industries above |t| = 3 have statistically robust reduced forms"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")

print(fig1)
ggsave("tables/fig_sensitivity_scatter.pdf", fig1, width = 10, height = 7)
ggsave("tables/fig_sensitivity_scatter.png", fig1, width = 10, height = 7, dpi = 300)


# ============================================================================
# FIGURE 2: OLS vs CLUSTER T-STATISTIC COMPARISON
# ============================================================================

fig2_data <- sens_corrected_c %>%
  arrange(desc(abs(t_cluster))) %>%
  mutate(Industry = factor(Industry, levels = rev(Industry)))

fig2 <- ggplot(fig2_data, aes(y = Industry)) +
  geom_segment(aes(x = t_cluster, xend = t_OLS, yend = Industry),
               colour = "grey70", linewidth = 0.5) +
  geom_point(aes(x = t_OLS), colour = "#F26157", size = 2.5, shape = 17) +
  geom_point(aes(x = t_cluster), colour = "#2E86AB", size = 2.5, shape = 16) +
  geom_vline(xintercept = c(-3, -2, 0, 2, 3),
             linetype = c("dashed", "dotted", "solid", "dotted", "dashed"),
             colour = "grey50", linewidth = 0.3) +
  labs(
    x = "t-statistic",
    y = NULL,
    title = "Reduced-Form t-Statistics: OLS vs Cluster-Robust",
    subtitle = "Blue circles = cluster-robust; Red triangles = OLS (inflated)"
  ) +
  theme_minimal(base_size = 10) +
  theme(axis.text.y = element_text(size = 7))

print(fig2)
ggsave("tables/fig_t_inflation.pdf", fig2, width = 10, height = 8)
ggsave("tables/fig_t_inflation.png", fig2, width = 10, height = 8, dpi = 300)


# ============================================================================
# FIGURE 3: CROSS-WEIGHT t-STATISTICS
# ============================================================================

fig3_data <- sens_corrected_all %>%
  mutate(
    Industry = factor(Industry, levels = rev(levels(
      factor(sens_corrected_c$Industry[order(abs(sens_corrected_c$t_cluster))])
    )))
  )

fig3 <- ggplot(fig3_data, aes(x = t_cluster, y = Industry, colour = Weight)) +
  geom_vline(xintercept = c(-3, -2, 0, 2, 3),
             linetype = c("dashed", "dotted", "solid", "dotted", "dashed"),
             colour = "grey50", linewidth = 0.3) +
  geom_point(size = 2, alpha = 0.8, position = position_dodge(width = 0.5)) +
  scale_colour_manual(values = c("Consumption" = "#2E86AB",
                                 "Employment" = "#F6AE2D",
                                 "Firm count" = "#A23B72")) +
  labs(
    x = "Cluster-robust t-statistic (reduced form)",
    y = NULL,
    colour = "Weighting scheme",
    title = "Cross-Weight Sensitivity: Cluster-Robust Reduced-Form t-Statistics",
    subtitle = "Dashed lines at |t| = 3; dotted lines at |t| = 2"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    axis.text.y = element_text(size = 7),
    legend.position = "bottom"
  )

print(fig3)
ggsave("tables/fig_crossweight_sensitivity.pdf", fig3, width = 10, height = 8)
ggsave("tables/fig_crossweight_sensitivity.png", fig3, width = 10, height = 8, dpi = 300)


# ============================================================================
# EXPORT ALL TABLES
# ============================================================================

# CSV exports (for manual Word/LaTeX import)
write.csv(table1_main, "tables/table_sensitivity_main.csv", row.names = FALSE)
write.csv(table2_inflation, "tables/table_t_inflation.csv", row.names = FALSE)
write.csv(table3_wide, "tables/table_crossweight_sensitivity.csv", row.names = FALSE)
if (!is.null(table4_reclass)) {
  write.csv(table4_reclass, "tables/table_tier_reclassification.csv", row.names = FALSE)
}
write.csv(table5_summary %>% select(-Industries),
          "tables/table_identification_summary.csv", row.names = FALSE)

# Single Excel workbook with all tables as separate sheets
write_xlsx(
  list(
    "Main Sensitivity" = as.data.frame(table1_main),
    "T-stat Inflation" = as.data.frame(table2_inflation),
    "Cross-Weight"     = as.data.frame(table3_wide),
    "Reclassification" = if (!is.null(table4_reclass)) as.data.frame(table4_reclass) else data.frame(Note = "Not available"),
    "Summary"          = as.data.frame(table5_summary %>% select(-Industries))
  ),
  path = "tables/sensitivity_analysis_tables.xlsx"
)








# NOTE: an older ecological-inference / first-stage / placebo section used to follow
# here. It referred to objects that no longer exist and overwrote Final Script objects,
# so it was moved to archive/redundant_scripts/Sensitivity Tables Export - legacy EI and placebo.R.
# The current versions of those analyses are in Final Script.R (Parts Six and Seven).
