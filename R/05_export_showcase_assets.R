#!/usr/bin/env Rscript
# ==============================================================================
# 05_export_showcase_assets.R
# Generate Apple HIG-inspired minimalist, high-DPI (300 DPI) showcase PNG charts
# into assets/showcase/. Pure white canvas, neutral typography hierarchy, and
# purposeful semantic accent colors only (zero decorative clutter).
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tidyr)
  library(stringr)
  library(ggplot2)
  library(scales)
  library(jsonlite)
  library(patchwork)
  library(ragg)
})

PROCESSED_DIR <- file.path("data", "processed")
SHOWCASE_DIR  <- file.path("assets", "showcase")
dir.create(SHOWCASE_DIR, recursive = TRUE, showWarnings = FALSE)

cleaning_metrics <- fromJSON(file.path(PROCESSED_DIR, "cleaning_audit_metrics.json"))
privacy_metrics  <- fromJSON(file.path(PROCESSED_DIR, "privacy_governance_summary.json"))
anomaly_metrics  <- fromJSON(file.path(PROCESSED_DIR, "anomaly_audit_metrics.json"))

supp_by_region   <- read_csv(file.path(PROCESSED_DIR, "privacy_suppression_by_region.csv"), show_col_types = FALSE)
anomaly_rules    <- read_csv(file.path(PROCESSED_DIR, "anomaly_flags_summary.csv"), show_col_types = FALSE)
anomaly_scatter  <- read_csv(file.path(PROCESSED_DIR, "anomaly_scatter_anonymised.csv"), show_col_types = FALSE)

# Apple HIG Light Mode Palette (neutral ink + semantic signals only)
INK_PRIMARY   <- "#1D1D1F"
INK_SECONDARY <- "#6E6E73"
INK_TERTIARY  <- "#86868B"
NEUTRAL_LIGHT <- "#D2D2D7"
GRID_HAIRLINE <- "#EBEBF0"
SIG_BLUE      <- "#0071E3"
SIG_ORANGE    <- "#D96B00"
SIG_RED       <- "#D70015"
SIG_GREEN     <- "#1D7F3C"
BG_WHITE      <- "#FFFFFF"

theme_apple <- function(base_size = 11) {
  theme_minimal(base_size = base_size, base_family = "Helvetica Neue") +
    theme(
      plot.background       = element_rect(fill = BG_WHITE, color = NA),
      panel.background      = element_rect(fill = BG_WHITE, color = NA),
      panel.grid.minor      = element_blank(),
      panel.grid.major.y    = element_blank(),
      panel.grid.major.x    = element_line(color = GRID_HAIRLINE, linewidth = 0.45),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      plot.title            = element_text(face = "bold", color = INK_PRIMARY, size = base_size + 2, margin = margin(b = 3)),
      plot.subtitle         = element_text(color = INK_SECONDARY, size = base_size - 1, margin = margin(b = 12)),
      plot.caption          = element_text(color = INK_TERTIARY, size = base_size - 2.5, hjust = 0, margin = margin(t = 12)),
      axis.title            = element_text(color = INK_SECONDARY, face = "plain", size = base_size - 1.2, margin = margin(t = 6)),
      axis.text             = element_text(color = INK_PRIMARY, size = base_size - 1.2),
      axis.text.x           = element_text(color = INK_SECONDARY),
      legend.position       = "top",
      legend.justification  = "left",
      legend.title          = element_blank(),
      legend.text           = element_text(color = INK_SECONDARY, size = base_size - 1.6),
      legend.key.size       = unit(0.36, "cm"),
      legend.spacing.x      = unit(0.25, "cm"),
      plot.margin           = margin(14, 18, 12, 14)
    )
}

# ==============================================================================
# Chart 1: Stats NZ k = 5 Privacy Suppression Impact by Region
# ==============================================================================
message("[05_export_showcase_assets] Generating Chart 1 (Apple HIG style)...")

top_regions <- supp_by_region |>
  filter(!region_counts_suppressed & nz_region != "Unspecified / Overseas") |>
  slice_head(n = 12) |>
  mutate(nz_region = factor(nz_region, levels = rev(nz_region)))

p1_cells <- top_regions |>
  select(
    nz_region,
    `Published (k >= 5)` = published_cells,
    `Primary (n < 5)`    = primary_suppressed_cells,
    `Secondary`          = secondary_suppressed_cells
  ) |>
  pivot_longer(-nz_region, names_to = "status", values_to = "cells") |>
  mutate(status = factor(status, levels = c("Secondary", "Primary (n < 5)", "Published (k >= 5)"))) |>
  ggplot(aes(x = cells, y = nz_region, fill = status)) +
  geom_col(width = 0.64) +
  scale_fill_manual(
    values = c(
      "Published (k >= 5)" = INK_PRIMARY,
      "Primary (n < 5)"    = NEUTRAL_LIGHT,
      "Secondary"          = SIG_ORANGE
    ),
    guide = guide_legend(reverse = TRUE, nrow = 1)
  ) +
  labs(
    title = "Cross-Tabulated Cells",
    x = "Region × Sector × Revenue cells",
    y = NULL
  ) +
  theme_apple(10.5) +
  theme(plot.margin = margin(10, 24, 10, 12))

p1_recs <- top_regions |>
  select(
    nz_region,
    `Published`            = published_records,
    `Protected (n < 5)`    = suppressed_records
  ) |>
  pivot_longer(-nz_region, names_to = "rec_status", values_to = "n_recs") |>
  mutate(rec_status = factor(rec_status, levels = c("Protected (n < 5)", "Published"))) |>
  ggplot(aes(x = n_recs, y = nz_region, fill = rec_status)) +
  geom_col(width = 0.64) +
  geom_text(
    data = top_regions,
    aes(x = total_records, y = nz_region, label = sprintf("  %.0f%%", pct_records_suppressed)),
    inherit.aes = FALSE,
    hjust = 0, size = 3.0, color = INK_SECONDARY, fontface = "bold"
  ) +
  scale_fill_manual(
    values = c(
      "Published"         = SIG_BLUE,
      "Protected (n < 5)" = NEUTRAL_LIGHT
    ),
    guide = guide_legend(reverse = TRUE, nrow = 1)
  ) +
  scale_x_continuous(labels = comma, expand = expansion(mult = c(0, 0.22))) +
  labs(
    title = "Charities Published vs. Protected",
    x = "Charities (label shows % protected)",
    y = NULL
  ) +
  theme_apple(10.5) +
  theme(
    axis.text.y = element_blank(),
    plot.margin = margin(10, 14, 10, 18)
  )

chart1 <- (p1_cells | p1_recs) +
  plot_layout(widths = c(1.06, 1.0)) +
  plot_annotation(
    title = "Small-cell protection across New Zealand regions",
    subtitle = sprintf(
      "%s of %s cells suppressed (%s primary + %s secondary)  ·  %s charities protected  ·  %.1f%% ($%.2fB) revenue published",
      comma(privacy_metrics$total_suppressed_cells),
      comma(privacy_metrics$total_cells),
      comma(privacy_metrics$primary_suppressed_cells),
      comma(privacy_metrics$secondary_suppressed_cells),
      comma(privacy_metrics$suppressed_charities),
      privacy_metrics$pct_income_retained_published,
      privacy_metrics$published_income_nzd / 1e9
    ),
    caption = "Source: NZ Charities Services OData API  ·  Stats NZ k >= 5 primary & complementary secondary suppression  ·  Top 12 regions shown.",
    theme = theme(
      plot.title      = element_text(family = "Helvetica Neue", face = "bold", size = 15, color = INK_PRIMARY, margin = margin(b = 4)),
      plot.subtitle   = element_text(family = "Helvetica Neue", size = 9.8, color = INK_SECONDARY, margin = margin(b = 10)),
      plot.caption    = element_text(family = "Helvetica Neue", size = 8.4, color = INK_TERTIARY, hjust = 0, margin = margin(t = 10)),
      plot.background = element_rect(fill = BG_WHITE, color = NA),
      plot.margin     = margin(16, 18, 14, 16)
    )
  )

agg_png(file.path(SHOWCASE_DIR, "01_privacy_suppression_impact.png"), width = 12.2, height = 6.2, units = "in", res = 300)
print(chart1)
dev.off()

# ==============================================================================
# Chart 2: Statistical Anomaly & XRB Reporting-Tier Quality Audit
# ==============================================================================
message("[05_export_showcase_assets] Generating Chart 2 (Apple HIG style)...")

rule_plot_df <- anomaly_rules |>
  mutate(
    short_label = case_when(
      rule_code == "flag_mad_revenue_outlier"   ~ "MAD Tier Revenue Outlier\n|z_MAD| > 3.0",
      rule_code == "flag_tier_threshold_breach" ~ "XRB Tier Expenditure Cap\nT4 > $140k · T3 > $5M · T2 > $33M",
      rule_code == "flag_extreme_exp_ratio"     ~ "Extreme Exp / Income Ratio\n>= P99 on >= $25k income",
      rule_code == "flag_high_rev_zero_ops"     ~ "High Revenue, Zero Ops\n>= $250k · 0 staff · $0 assets",
      rule_code == "flag_extreme_yoy_jump"      ~ "Extreme YoY Revenue Swing\n>= 5x or <= 0.2x",
      TRUE ~ rule_label
    ),
    short_label = factor(short_label, levels = rev(short_label))
  )

p2_rules <- ggplot(rule_plot_df, aes(x = flagged_n, y = short_label)) +
  geom_segment(aes(x = 0, xend = flagged_n, y = short_label, yend = short_label), color = NEUTRAL_LIGHT, linewidth = 1.4) +
  geom_point(size = 4.6, color = SIG_RED) +
  geom_text(
    aes(x = flagged_n + 9, label = sprintf("%d  (%.2f%%)", flagged_n, flagged_pct_of_evaluated)),
    hjust = 0, size = 3.1, fontface = "bold", color = INK_PRIMARY
  ) +
  scale_x_continuous(limits = c(0, 285), breaks = seq(0, 250, 50)) +
  labs(
    title = "Flagged Filings by Rule",
    subtitle = "Share of evaluated filings per rule",
    x = "Flagged charities",
    y = NULL
  ) +
  theme_apple(10.5) +
  theme(plot.margin = margin(10, 18, 10, 12))

scatter_df <- anomaly_scatter |>
  filter(log10_income_binned > 0 | log10_expend_binned > 0) |>
  mutate(
    sev_short = case_when(
      anomaly_severity == "Clean (No Flags)"           ~ "Clean",
      anomaly_severity == "Single Flag (Review)"       ~ "Single flag",
      TRUE                                             ~ "Multi-flag (priority)"
    ),
    sev_short = factor(sev_short, levels = c("Clean", "Single flag", "Multi-flag (priority)"))
  )

p2_scatter <- ggplot(scatter_df, aes(x = log10_income_binned, y = log10_expend_binned)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = NEUTRAL_LIGHT, linewidth = 0.65) +
  geom_hline(yintercept = log10(140000), linetype = "dotted", color = SIG_BLUE, linewidth = 0.65) +
  annotate("text", x = 0.25, y = log10(140000) + 0.34, label = "Tier 4 cap ($140k)", hjust = 0, size = 2.8, color = SIG_BLUE, fontface = "bold") +
  geom_point(
    data = filter(scatter_df, sev_short == "Clean"),
    aes(color = sev_short),
    alpha = 0.22, size = 1.25, position = position_jitter(width = 0.04, height = 0.04, seed = 42)
  ) +
  geom_point(
    data = filter(scatter_df, sev_short == "Single flag"),
    aes(color = sev_short),
    alpha = 0.72, size = 1.9, position = position_jitter(width = 0.04, height = 0.04, seed = 42)
  ) +
  geom_point(
    data = filter(scatter_df, sev_short == "Multi-flag (priority)"),
    aes(color = sev_short),
    alpha = 0.95, size = 2.8
  ) +
  scale_color_manual(
    values = c(
      "Clean"                 = "#C7C7CC",
      "Single flag"           = SIG_ORANGE,
      "Multi-flag (priority)" = SIG_RED
    ),
    guide = guide_legend(nrow = 1, override.aes = list(alpha = 1, size = 2.6))
  ) +
  scale_x_continuous(breaks = c(0, 2, 4, 6, 8), labels = c("$0", "$100", "$10k", "$1M", "$100M")) +
  scale_y_continuous(breaks = c(0, 2, 4, 6, 8), labels = c("$0", "$100", "$10k", "$1M", "$100M")) +
  labs(
    title = "Revenue vs. Expenditure Distribution",
    subtitle = "Rounded to 0.1 log10 bins (no exact dollars)",
    x = "Binned gross income (NZD)",
    y = "Binned expenditure (NZD)"
  ) +
  theme_apple(10.5) +
  theme(
    panel.grid.major.y = element_line(color = GRID_HAIRLINE, linewidth = 0.45),
    plot.margin = margin(10, 18, 10, 14)
  )

chart2 <- (p2_rules | p2_scatter) +
  plot_layout(widths = c(1.06, 1.14)) +
  plot_annotation(
    title = "Statistical anomaly and XRB tier screening",
    subtitle = sprintf(
      "%d of 6,000 filings flagged (%.2f%%)  ·  %d single-flag review  ·  %d multi-flag priority",
      anomaly_metrics$total_flagged_any,
      anomaly_metrics$total_flagged_pct,
      anomaly_metrics$single_flag_n,
      anomaly_metrics$multi_flag_n
    ),
    caption = "Source: Anonymised NZ Charities Services 2025–26 annual returns  ·  Flags denote statistical audit candidates, not confirmed errors.",
    theme = theme(
      plot.title      = element_text(family = "Helvetica Neue", face = "bold", size = 15, color = INK_PRIMARY, margin = margin(b = 4)),
      plot.subtitle   = element_text(family = "Helvetica Neue", size = 9.8, color = INK_SECONDARY, margin = margin(b = 10)),
      plot.caption    = element_text(family = "Helvetica Neue", size = 8.4, color = INK_TERTIARY, hjust = 0, margin = margin(t = 10)),
      plot.background = element_rect(fill = BG_WHITE, color = NA),
      plot.margin     = margin(16, 18, 14, 16)
    )
  )

agg_png(file.path(SHOWCASE_DIR, "02_anomaly_detection_audit.png"), width = 12.2, height = 6.2, units = "in", res = 300)
print(chart2)
dev.off()

# ==============================================================================
# Chart 3: Missingness Mechanism Diagnostics (MAR vs. MCAR vs. Schema Drift)
# ==============================================================================
message("[05_export_showcase_assets] Generating Chart 3 (Apple HIG style)...")

miss_df <- as_tibble(cleaning_metrics$missingness_summary) |>
  mutate(
    var_label = case_when(
      variable == "govt_grants_contracts"           ~ "Govt Grants (Legacy Field)",
      variable == "total_operating_expenditure_num" ~ "Operating Expenditure (Legacy String)",
      variable == "org_legal_structure"             ~ "Legal Structure (Register Join)",
      variable == "total_gross_income_last_year"    ~ "Prior-Year Gross Income",
      variable == "total_assets"                    ~ "Total Assets (Balance Sheet)",
      variable == "main_sector_name"                ~ "Main Sector Classification",
      variable == "postcode_clean"                  ~ "Validated 4-Digit NZ Postcode",
      variable == "total_gross_income"              ~ "Total Gross Income",
      variable == "total_expenditure"               ~ "Total Expenditure",
      variable == "donations_koha"                  ~ "Donations / Koha",
      variable == "total_paid_staff"                ~ "Total Paid Staff",
      variable == "avg_volunteers_per_week"         ~ "Weekly Volunteers",
      TRUE ~ variable
    ),
    mech_group = case_when(
      str_detect(diagnostic_classification, "Structurally Absent") ~ "Deprecated schema (100% absent)",
      str_detect(diagnostic_classification, "MAR")                 ~ "MAR (tier-dependent, p < 0.05)",
      str_detect(diagnostic_classification, "MCAR")                ~ "MCAR-consistent (p >= 0.05)",
      TRUE                                                         ~ "Complete (0%)"
    ),
    var_label = factor(var_label, levels = rev(var_label))
  )

p3_miss <- ggplot(miss_df, aes(x = missing_pct, y = var_label, fill = mech_group)) +
  geom_col(width = 0.62) +
  geom_text(
    aes(label = sprintf("  %.1f%%", missing_pct)),
    hjust = 0, size = 3.1, fontface = "bold", color = INK_PRIMARY
  ) +
  scale_fill_manual(
    values = c(
      "Deprecated schema (100% absent)" = NEUTRAL_LIGHT,
      "MAR (tier-dependent, p < 0.05)"  = SIG_BLUE,
      "MCAR-consistent (p >= 0.05)"     = SIG_ORANGE,
      "Complete (0%)"                   = SIG_GREEN
    )
  ) +
  scale_x_continuous(limits = c(0, 112), breaks = seq(0, 100, 25), labels = function(x) paste0(x, "%")) +
  labs(
    title = "Missingness mechanisms across core financial and registry fields",
    subtitle = sprintf(
      "%s raw cities -> %d NZ regions  ·  %s postcodes repaired  ·  %s dirty cells cleaned  ·  %s exact duplicates removed",
      comma(cleaning_metrics$raw_distinct_city_strings),
      cleaning_metrics$clean_distinct_regions,
      comma(cleaning_metrics$postcodes_repaired_leading_zero),
      comma(cleaning_metrics$dirty_text_cells_cleaned),
      comma(cleaning_metrics$orgs_exact_duplicates_removed)
    ),
    x = "Missing rate (% of 6,000 charities)",
    y = NULL,
    caption = "Chi-squared (vs. XRB Reporting Tier) & Wilcoxon rank-sum (vs. Gross Income). Tier 4 cash-basis filers omit balance sheets (structural MAR)."
  ) +
  theme_apple(11) +
  theme(
    plot.title    = element_text(size = 14.5),
    plot.subtitle = element_text(size = 9.6),
    plot.margin   = margin(16, 18, 14, 16)
  ) +
  guides(fill = guide_legend(nrow = 1))

agg_png(file.path(SHOWCASE_DIR, "03_cleaning_missingness_audit.png"), width = 12.0, height = 6.2, units = "in", res = 300)
print(p3_miss)
dev.off()

message("[05_export_showcase_assets] Exported 3 Apple HIG minimalist charts to ", SHOWCASE_DIR)
