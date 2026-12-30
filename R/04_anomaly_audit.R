#!/usr/bin/env Rscript
# ==============================================================================
# 04_anomaly_audit.R
# Statistical Anomaly Detection & Filing Quality Audit:
#   Uses robust non-parametric statistics (Median/MAD z-scores, quantile ratios,
#   operational consistency checks, and NZ XRB statutory tier thresholds) to
#   flag probable filing/magnitude errors without exposing PII or exact dollars.
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tidyr)
  library(stringr)
  library(jsonlite)
})

INTERIM_DIR   <- file.path("data", "interim")
PROCESSED_DIR <- file.path("data", "processed")
dir.create(PROCESSED_DIR, recursive = TRUE, showWarnings = FALSE)

deid_num_path <- file.path(INTERIM_DIR, "charities_deid_numeric_interim.rds")
if (!file.exists(deid_num_path)) {
  stop("Interim de-identified numeric dataset not found. Run R/03_deidentify_privacy.R first.")
}

message("[04_anomaly_audit] Running robust statistical anomaly detection...")
df <- readRDS(deid_num_path)

# Helper: safe MAD robust z-score (fallback to IQR/1.349 if MAD == 0)
robust_z <- function(x) {
  med <- median(x, na.rm = TRUE)
  m <- mad(x, constant = 1.4826, na.rm = TRUE)
  if (is.na(m) || m <= 1e-9) {
    m <- IQR(x, na.rm = TRUE) / 1.349
  }
  if (is.na(m) || m <= 1e-9) return(rep(NA_real_, length(x)))
  (x - med) / m
}

# 1. Compute robust metrics & anomaly flags -----------------------------------
scored <- df |>
  mutate(
    log10_income = ifelse(!is.na(total_gross_income) & total_gross_income > 0, log10(total_gross_income), NA_real_),
    log10_income_p1 = ifelse(!is.na(total_gross_income) & total_gross_income >= 0, log10(total_gross_income + 1), NA_real_),
    log10_assets_p1 = ifelse(!is.na(total_assets) & total_assets >= 0, log10(total_assets + 1), NA_real_),
    log10_expend_p1 = ifelse(!is.na(total_expenditure) & total_expenditure >= 0, log10(total_expenditure + 1), NA_real_),
    yoy_ratio = ifelse(
      !is.na(total_gross_income) & !is.na(total_gross_income_last_year) &
        total_gross_income >= 5000 & total_gross_income_last_year >= 5000,
      total_gross_income / total_gross_income_last_year,
      NA_real_
    ),
    log10_yoy_ratio = ifelse(!is.na(yoy_ratio) & yoy_ratio > 0, log10(yoy_ratio), NA_real_),
    exp_to_inc_ratio = ifelse(
      !is.na(total_expenditure) & !is.na(total_gross_income) &
        total_gross_income >= 25000 & total_expenditure >= 0,
      total_expenditure / total_gross_income,
      NA_real_
    )
  ) |>
  group_by(reporting_tier) |>
  mutate(
    tier_pos_n = sum(!is.na(log10_income)),
    income_mad_z = ifelse(tier_pos_n >= 20, robust_z(log10_income), NA_real_)
  ) |>
  ungroup()

# Empirical quantiles for ratio checks
yoy_p99 <- suppressWarnings(quantile(scored$yoy_ratio, probs = 0.99, na.rm = TRUE, names = FALSE))
yoy_p01 <- suppressWarnings(quantile(scored$yoy_ratio, probs = 0.01, na.rm = TRUE, names = FALSE))
exp_inc_p99 <- suppressWarnings(quantile(scored$exp_to_inc_ratio, probs = 0.99, na.rm = TRUE, names = FALSE))
if (!is.finite(yoy_p99)) yoy_p99 <- 5
if (!is.finite(yoy_p01)) yoy_p01 <- 0.2
if (!is.finite(exp_inc_p99)) exp_inc_p99 <- 3

scored <- scored |>
  mutate(
    # Rule 1: Robust MAD revenue outlier within declared Reporting Tier (|z| > 3.0)
    flag_mad_revenue_outlier = !is.na(income_mad_z) & abs(income_mad_z) > 3.0,

    # Rule 2: NZ XRB Statutory Reporting-Tier Expenditure Threshold Breach
    # (Tier 4 > $140k, Tier 3 > $5M, Tier 2 > $33M)
    flag_tier_threshold_breach = !is.na(total_expenditure) & (
      (reporting_tier == "Tier4" & total_expenditure > 140000) |
      (reporting_tier == "Tier3" & total_expenditure > 5000000) |
      (reporting_tier == "Tier2" & total_expenditure > 33000000)
    ),

    # Rule 3: High reported revenue (>= $250k) with zero paid staff AND zero/missing assets
    flag_high_rev_zero_ops = !is.na(total_gross_income) & total_gross_income >= 250000 &
      coalesce(total_paid_staff, 0) == 0 &
      (is.na(total_assets) | total_assets <= 0),

    # Rule 4: Extreme Expenditure-to-Income Ratio (>= P99 on income >= $25k)
    flag_extreme_exp_ratio = !is.na(exp_to_inc_ratio) & exp_to_inc_ratio >= exp_inc_p99,

    # Rule 5: Extreme YoY Revenue Jump (>= 5x) or Collapse (<= 0.2x) on >= $5k comparatives
    flag_extreme_yoy_jump = !is.na(yoy_ratio) & (yoy_ratio >= 5.0 | yoy_ratio <= 0.2),

    anomaly_flag_count = as.integer(flag_mad_revenue_outlier) +
      as.integer(flag_tier_threshold_breach) +
      as.integer(flag_high_rev_zero_ops) +
      as.integer(flag_extreme_exp_ratio) +
      as.integer(flag_extreme_yoy_jump),

    any_anomaly = anomaly_flag_count > 0L,
    anomaly_severity = case_when(
      anomaly_flag_count == 0L ~ "Clean (No Flags)",
      anomaly_flag_count == 1L ~ "Single Flag (Review)",
      TRUE                     ~ "Multi-Flag (High Priority)"
    ),
    primary_anomaly_type = case_when(
      flag_tier_threshold_breach ~ "XRB Tier Threshold Breach",
      flag_high_rev_zero_ops     ~ "High Revenue / Zero Staff & Assets",
      flag_extreme_yoy_jump      ~ "Extreme YoY Jump/Drop (>=5x)",
      flag_mad_revenue_outlier   ~ "MAD Tier Revenue Outlier (|z|>3)",
      flag_extreme_exp_ratio     ~ "Extreme Expenditure/Income (>=P99)",
      TRUE                       ~ "None"
    )
  )

# 2. Build privacy-safe aggregate summaries (k >= 5 compliant) ----------------
rule_summary <- tibble(
  rule_code = c(
    "flag_mad_revenue_outlier",
    "flag_tier_threshold_breach",
    "flag_extreme_exp_ratio",
    "flag_high_rev_zero_ops",
    "flag_extreme_yoy_jump"
  ),
  rule_label = c(
    "Robust MAD Tier Revenue Outlier (|z| > 3.0)",
    "XRB Statutory Tier Cap Breach (T4>$140k, T3>$5M, T2>$33M)",
    "Extreme Expenditure-to-Income Ratio (>= P99)",
    "High Revenue (>= $250k) with Zero Staff & Assets",
    "Extreme YoY Revenue Swing (>= 5x or <= 0.2x)"
  ),
  flagged_n = c(
    sum(scored$flag_mad_revenue_outlier, na.rm = TRUE),
    sum(scored$flag_tier_threshold_breach, na.rm = TRUE),
    sum(scored$flag_extreme_exp_ratio, na.rm = TRUE),
    sum(scored$flag_high_rev_zero_ops, na.rm = TRUE),
    sum(scored$flag_extreme_yoy_jump, na.rm = TRUE)
  ),
  evaluated_n = c(
    sum(!is.na(scored$income_mad_z)),
    nrow(scored),
    sum(!is.na(scored$exp_to_inc_ratio)),
    nrow(scored),
    sum(!is.na(scored$yoy_ratio))
  )
) |>
  mutate(
    flagged_pct_of_evaluated = round(100 * flagged_n / pmax(evaluated_n, 1), 2),
    flagged_pct_of_total = round(100 * flagged_n / nrow(scored), 2)
  ) |>
  arrange(desc(flagged_n))

# Helper: apply primary (1 <= n < 5) + complementary secondary suppression to a vector
apply_1d_suppression <- function(counts, k = 5L) {
  prim <- counts > 0L & counts < k
  sec <- rep(FALSE, length(counts))
  if (sum(prim) == 1L && sum(counts > 0L) >= 2L) {
    cand <- which(!prim & counts > 0L)
    sec[cand[which.min(counts[cand])]] <- TRUE
  }
  prim | sec
}

# Regional anomaly rates (primary + complementary secondary k >= 5 suppression on BOTH totals & flagged counts)
anomaly_by_region <- scored |>
  group_by(nz_region) |>
  summarise(
    raw_total_charities = n(),
    raw_flagged_charities = sum(any_anomaly),
    .groups = "drop"
  ) |>
  arrange(desc(raw_total_charities)) |>
  mutate(
    total_suppressed = apply_1d_suppression(raw_total_charities, k = 5L),
    flagged_suppressed = apply_1d_suppression(raw_flagged_charities, k = 5L) | total_suppressed,
    is_suppressed = flagged_suppressed,
    total_charities_published = ifelse(total_suppressed, NA_integer_, raw_total_charities),
    flagged_charities_published = ifelse(flagged_suppressed, NA_integer_, raw_flagged_charities),
    anomaly_rate_pct = ifelse(flagged_suppressed, NA_real_, round(100 * raw_flagged_charities / raw_total_charities, 2))
  ) |>
  select(nz_region, total_charities_published, is_suppressed, flagged_charities_published, anomaly_rate_pct)

# Reporting tier anomaly rates (primary + complementary secondary k >= 5 suppression
# so a single suppressed tier cannot be recovered by subtracting from grand total)
anomaly_by_tier <- scored |>
  group_by(reporting_tier) |>
  summarise(
    raw_total_charities = n(),
    raw_flagged_charities = sum(any_anomaly),
    .groups = "drop"
  ) |>
  arrange(desc(raw_total_charities)) |>
  mutate(
    total_suppressed = apply_1d_suppression(raw_total_charities, k = 5L),
    flagged_suppressed = apply_1d_suppression(raw_flagged_charities, k = 5L) | total_suppressed,
    is_suppressed = flagged_suppressed,
    total_charities_published = ifelse(total_suppressed, NA_integer_, raw_total_charities),
    flagged_charities_published = ifelse(flagged_suppressed, NA_integer_, raw_flagged_charities),
    anomaly_rate_pct = ifelse(flagged_suppressed, NA_real_, round(100 * raw_flagged_charities / raw_total_charities, 2))
  ) |>
  select(reporting_tier, total_charities_published, is_suppressed, flagged_charities_published, anomaly_rate_pct)

# Privacy-safe anonymised scatter table (no exact dollars; log10 binned to 0.1)
anomaly_scatter_safe <- scored |>
  filter(!is.na(log10_income_p1)) |>
  transmute(
    charity_pseudo_id,
    nz_region,
    reporting_tier,
    revenue_band,
    paid_staff_band,
    log10_income_binned = round(log10_income_p1, 1),
    log10_assets_binned = round(coalesce(log10_assets_p1, 0), 1),
    log10_expend_binned = round(coalesce(log10_expend_p1, 0), 1),
    income_mad_z_rounded = round(income_mad_z, 1),
    anomaly_flag_count,
    anomaly_severity,
    primary_anomaly_type
  )

# Write safe processed outputs
write_csv(rule_summary, file.path(PROCESSED_DIR, "anomaly_flags_summary.csv"))
write_csv(anomaly_by_region, file.path(PROCESSED_DIR, "anomaly_by_region.csv"))
write_csv(anomaly_by_tier, file.path(PROCESSED_DIR, "anomaly_by_tier.csv"))
write_csv(anomaly_scatter_safe, file.path(PROCESSED_DIR, "anomaly_scatter_anonymised.csv"))

# Attach non-identifying anomaly flags to BOTH charities_anonymised.csv & sample_preview_anonymised.csv
anom_join_tbl <- scored |>
  select(charity_pseudo_id, anomaly_flag_count, anomaly_severity, primary_anomaly_type)

for (fname in c("charities_anonymised.csv", "sample_preview_anonymised.csv")) {
  fpath <- file.path(PROCESSED_DIR, fname)
  if (file.exists(fpath)) {
    tmp_df <- read_csv(fpath, show_col_types = FALSE) |>
      select(-any_of(c("anomaly_flag_count", "anomaly_severity", "primary_anomaly_type"))) |>
      left_join(anom_join_tbl, by = "charity_pseudo_id")
    write_csv(tmp_df, fpath)
  }
}

anomaly_metrics <- list(
  generated_at_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  total_evaluated = nrow(scored),
  total_flagged_any = sum(scored$any_anomaly),
  total_flagged_pct = round(100 * mean(scored$any_anomaly), 2),
  single_flag_n = sum(scored$anomaly_flag_count == 1L),
  multi_flag_n = sum(scored$anomaly_flag_count >= 2L),
  yoy_evaluable_n = sum(!is.na(scored$yoy_ratio)),
  yoy_p99_threshold = round(yoy_p99, 2),
  exp_inc_p99_threshold = round(exp_inc_p99, 2),
  rules = rule_summary
)

write_json(
  anomaly_metrics,
  file.path(PROCESSED_DIR, "anomaly_audit_metrics.json"),
  auto_unbox = TRUE,
  pretty = TRUE
)

message(sprintf(
  "[04_anomaly_audit] Complete! %d/%d charities (%.2f%%) flagged (%d single-flag, %d multi-flag).",
  anomaly_metrics$total_flagged_any,
  anomaly_metrics$total_evaluated,
  anomaly_metrics$total_flagged_pct,
  anomaly_metrics$single_flag_n,
  anomaly_metrics$multi_flag_n
))
