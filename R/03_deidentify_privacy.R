#!/usr/bin/env Rscript
# ==============================================================================
# 03_deidentify_privacy.R
# Privacy & De-identification Pipeline (Stats NZ confidentiality aligned):
#   1. Strictly allow-lists non-PII attributes (drops names, emails, phones,
#      street/postal addresses, certifying officers, NZBN, and raw CC IDs).
#   2. Replaces CharityRegistrationNumber with salted SHA-256 pseudonymised ID
#      using HASH_SALT from environment (fails loudly if missing or placeholder).
#   3. Bands headcounts, volunteers, gross revenue, and donations into
#      statistical ranges.
#   4. Applies Stats NZ-style k-anonymity (n < 5) primary suppression AND
#      iterative complementary secondary suppression on Region x MainSector x
#      RevenueBand summary tables so no small community charity can be
#      re-identified directly or by subtraction from marginals.
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tidyr)
  library(stringr)
  library(digest)
  library(jsonlite)
})

# Load .env if present and HASH_SALT not already injected via environment
if (!nzchar(Sys.getenv("HASH_SALT", unset = "")) && file.exists(".env")) {
  if (requireNamespace("dotenv", quietly = TRUE)) {
    dotenv::load_dot_env(".env")
  }
}

# Fail loudly if HASH_SALT is missing, placeholder, or weak
hash_salt <- trimws(Sys.getenv("HASH_SALT", unset = ""))
if (!nzchar(hash_salt)) {
  stop(
    "FATAL: HASH_SALT environment variable is missing!\n",
    "Copy .env.example to .env and set a strong 32-byte random hex secret (e.g., `openssl rand -hex 32`),\n",
    "or pass HASH_SALT in the environment before running R/03_deidentify_privacy.R."
  )
}
if (grepl("replace_with|changeme|example|default|test_salt_123", hash_salt, ignore.case = TRUE) || nchar(hash_salt) < 16) {
  stop(
    "FATAL: HASH_SALT is too short (<16 chars) or still uses a placeholder value. ",
    "Generate a real random secret with `openssl rand -hex 32`."
  )
}

INTERIM_DIR   <- file.path("data", "interim")
PROCESSED_DIR <- file.path("data", "processed")
dir.create(PROCESSED_DIR, recursive = TRUE, showWarnings = FALSE)

interim_path <- file.path(INTERIM_DIR, "charities_cleaned_interim.rds")
if (!file.exists(interim_path)) {
  stop("Interim cleaned data not found. Run R/02_clean_standardise.R first.")
}

message("[03_deidentify_privacy] Loading cleaned interim dataset...")
cleaned <- readRDS(interim_path)

# 1. Salted SHA-256 pseudonymisation ------------------------------------------
pseudonymise_cc <- function(cc_vec, salt) {
  vapply(
    cc_vec,
    function(cc) {
      # Prefix with non-CC token (`NZCH_`) + 24 hex chars of salted SHA-256
      h <- digest::digest(paste0(salt, "|NZ_CHARITIES|", cc), algo = "sha256", serialize = FALSE)
      paste0("NZCH_", substr(h, 1, 24))
    },
    character(1),
    USE.NAMES = FALSE
  )
}

# 2. Statistical banding functions --------------------------------------------
band_headcount <- function(x) {
  case_when(
    is.na(x) | x < 0 ~ "Unknown",
    x == 0           ~ "0",
    x <= 4           ~ "1-4",
    x <= 19          ~ "5-19",
    x <= 99          ~ "20-99",
    TRUE             ~ "100+"
  )
}

band_revenue <- function(x) {
  case_when(
    is.na(x)         ~ "Unknown",
    x <= 0           ~ "$0 / Nil",
    x < 10000        ~ "$1-$9,999",
    x < 50000        ~ "$10,000-$49,999",
    x < 250000       ~ "$50,000-$249,999",
    x < 1000000      ~ "$250,000-$999,999",
    x < 5000000      ~ "$1M-$4.99M",
    TRUE             ~ "$5M+"
  )
}

band_donations <- function(x) {
  case_when(
    is.na(x)         ~ "Unknown",
    x <= 0           ~ "$0 / Nil",
    x < 10000        ~ "$1-$9,999",
    x < 50000        ~ "$10,000-$49,999",
    x < 250000       ~ "$50,000-$249,999",
    TRUE             ~ "$250,000+"
  )
}

# Collapse very rare sectors into "Other / Unspecified" for cleaner governance bands
sector_counts <- cleaned |> count(main_sector_clean, sort = TRUE)
top_sectors <- sector_counts |> filter(n >= 50) |> pull(main_sector_clean)

# Build internal de-identified working frame (keeps numeric totals briefly ONLY
# in memory for computing suppressed aggregate tables; never exported raw)
deid_internal <- cleaned |>
  mutate(
    charity_pseudo_id = pseudonymise_cc(charity_registration_number, hash_salt),
    main_sector_grouped = ifelse(main_sector_clean %in% top_sectors, main_sector_clean, "Other / Unspecified"),
    paid_staff_band = band_headcount(total_paid_staff),
    volunteer_band = band_headcount(avg_volunteers_per_week),
    revenue_band = band_revenue(total_gross_income),
    donations_band = band_donations(donations_koha),
    assets_band = band_revenue(total_assets)
  )

# Track exact PII columns removed for governance audit
pii_columns_removed <- intersect(
  names(cleaned),
  c(
    "charity_registration_number", "id", "annual_return_id", "nzbn_number",
    "name", "other_names", "name_norm",
    "postal_address_line1", "postal_address_line2", "postal_address_suburb", "postal_address_city", "postal_address_postcode",
    "street_address_line1", "street_address_line2", "street_address_suburb", "street_address_city", "street_address_postcode",
    "postcode_clean", "raw_city_combined",
    "telephone", "fax", "charity_email_address", "website",
    "certifying_officer_name", "approvedby_first_name", "approvedby_last_name", "approvedby_position"
  )
)

# 3. Stats NZ-style k-anonymity (n < 5) primary + secondary suppression -------
# Cell definition: Region x MainSector x RevenueBand
message("[03_deidentify_privacy] Applying Stats NZ primary + complementary secondary suppression (k = 5)...")
K_THRESHOLD <- 5L

cell_summary <- deid_internal |>
  group_by(nz_region, main_sector = main_sector_grouped, revenue_band) |>
  summarise(
    raw_count = n(),
    raw_total_gross_income = sum(total_gross_income, na.rm = TRUE),
    raw_total_donations = sum(donations_koha, na.rm = TRUE),
    raw_total_expenditure = sum(total_expenditure, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    primary_suppressed = raw_count < K_THRESHOLD,
    secondary_suppressed = FALSE
  )

# Iterative complementary secondary suppression:
# Prevent recovery by subtraction across (nz_region, main_sector),
# (nz_region, revenue_band), and (main_sector, revenue_band) slices.
suppress_singletons_in_group <- function(df, group_cols) {
  df <- df |> mutate(.row_id = row_number())
  changed <- FALSE
  grp_summary <- df |>
    mutate(.any_supp = primary_suppressed | secondary_suppressed) |>
    group_by(across(all_of(group_cols))) |>
    summarise(
      n_cells = n(),
      n_supp = sum(.any_supp),
      .groups = "drop"
    ) |>
    filter(n_supp == 1L & n_cells >= 2L)

  if (nrow(grp_summary) > 0) {
    # For each vulnerable group, suppress the smallest currently unsuppressed cell
    candidates <- df |>
      semi_join(grp_summary, by = group_cols) |>
      filter(!(primary_suppressed | secondary_suppressed)) |>
      group_by(across(all_of(group_cols))) |>
      slice_min(order_by = raw_count, n = 1L, with_ties = FALSE) |>
      ungroup() |>
      pull(.row_id)

    if (length(candidates) > 0) {
      df$secondary_suppressed[candidates] <- TRUE
      changed <- TRUE
    }
  }
  list(df = df |> select(-.row_id), changed = changed)
}

for (iter in seq_len(15)) {
  any_changed <- FALSE
  for (gcols in list(c("nz_region", "main_sector"), c("nz_region", "revenue_band"), c("main_sector", "revenue_band"))) {
    res <- suppress_singletons_in_group(cell_summary, gcols)
    cell_summary <- res$df
    if (res$changed) any_changed <- TRUE
  }
  if (!any_changed) break
}

cell_summary <- cell_summary |>
  mutate(
    is_suppressed = primary_suppressed | secondary_suppressed,
    suppression_reason = case_when(
      primary_suppressed   ~ "Primary (n < 5)",
      secondary_suppressed ~ "Secondary (complementary)",
      TRUE                 ~ "Published (k >= 5)"
    ),
    charity_count_published = ifelse(is_suppressed, NA_integer_, raw_count),
    charity_count_display   = ifelse(is_suppressed, "Suppressed", as.character(raw_count)),
    total_gross_income_published = ifelse(is_suppressed, NA_real_, round(raw_total_gross_income, 2)),
    total_donations_published    = ifelse(is_suppressed, NA_real_, round(raw_total_donations, 2)),
    total_expenditure_published  = ifelse(is_suppressed, NA_real_, round(raw_total_expenditure, 2))
  )

# Conservation of non-suppressed totals check (pre-export)
grand_total_charities <- sum(cell_summary$raw_count)
suppressed_charities  <- sum(cell_summary$raw_count[cell_summary$is_suppressed])
published_charities   <- sum(cell_summary$charity_count_published, na.rm = TRUE)

grand_total_income    <- round(sum(cell_summary$raw_total_gross_income), 2)
suppressed_income     <- round(sum(cell_summary$raw_total_gross_income[cell_summary$is_suppressed]), 2)
published_income      <- round(sum(cell_summary$total_gross_income_published, na.rm = TRUE), 2)

stopifnot(published_charities + suppressed_charities == grand_total_charities)
stopifnot(abs((published_income + suppressed_income) - grand_total_income) < 1.0)

# Strictly publish ONLY safe columns (never expose raw_count or raw_total_* for suppressed cells!)
published_cell_summary <- cell_summary |>
  select(
    nz_region,
    main_sector,
    revenue_band,
    suppression_reason,
    is_suppressed,
    charity_count_published,
    charity_count_display,
    total_gross_income_published,
    total_donations_published,
    total_expenditure_published
  ) |>
  arrange(nz_region, main_sector, revenue_band)

# Attach cell-level k-anonymity status to microdata; coarsen suppressed microdata
# quasi-identifiers so microdata itself cannot defeat the summary suppression!
suppressed_keys <- cell_summary |>
  filter(is_suppressed) |>
  select(nz_region, main_sector, revenue_band, suppression_reason)

# Strictly allow-listed public microdata (NO PII, NO exact dollar amounts, NO raw CC IDs)
charities_anonymised <- deid_internal |>
  left_join(
    suppressed_keys |> mutate(cell_suppressed_flag = TRUE),
    by = c("nz_region", "main_sector_grouped" = "main_sector", "revenue_band")
  ) |>
  mutate(
    cell_suppressed_flag = coalesce(cell_suppressed_flag, FALSE),
    # Generalise quasi-identifier in public microdata when cell was suppressed
    main_sector_public = ifelse(cell_suppressed_flag, "Suppressed (k < 5 cell)", main_sector_grouped)
  ) |>
  select(
    charity_pseudo_id,
    return_year,
    registration_status = registration_status_clean,
    legal_structure = legal_structure_clean,
    reporting_tier = reporting_tier_clean,
    nz_region,
    main_sector = main_sector_public,
    revenue_band,
    donations_band,
    assets_band,
    paid_staff_band,
    volunteer_band,
    cell_suppressed_flag
  )

# Save internal linkage table (gitignored data/interim/) for Step 4 anomaly scoring
saveRDS(
  deid_internal |>
    select(
      charity_pseudo_id, return_year, nz_region, main_sector = main_sector_grouped,
      registration_status = registration_status_clean,
      legal_structure = legal_structure_clean,
      reporting_tier = reporting_tier_clean,
      revenue_band, donations_band, paid_staff_band, volunteer_band,
      total_gross_income, total_expenditure, total_assets, total_liabilities,
      total_equity, net_surplus_deficit, donations_koha, govt_grants_contracts,
      total_gross_income_last_year, total_expenditure_last_year,
      total_paid_staff, avg_volunteers_per_week, avg_volunteer_hours_per_week
    ),
  file.path(INTERIM_DIR, "charities_deid_numeric_interim.rds")
)

# 4. Write public-safe outputs in data/processed/ -----------------------------
write_csv(charities_anonymised, file.path(PROCESSED_DIR, "charities_anonymised.csv"))
write_csv(published_cell_summary, file.path(PROCESSED_DIR, "summary_region_sector_revenue_suppressed.csv"))

# Small stratified public preview (50 rows from non-suppressed cells)
set.seed(2026)
preview_sample <- charities_anonymised |>
  filter(!cell_suppressed_flag) |>
  slice_sample(n = min(50L, sum(!charities_anonymised$cell_suppressed_flag)))
write_csv(preview_sample, file.path(PROCESSED_DIR, "sample_preview_anonymised.csv"))

# Regional suppression breakdown (strictly k >= 5 compliant across all count columns,
# including primary + complementary secondary suppression on regional totals)
region_suppression_stats <- cell_summary |>
  group_by(nz_region) |>
  summarise(
    total_cells = n(),
    primary_suppressed_cells = sum(primary_suppressed),
    secondary_suppressed_cells = sum(secondary_suppressed),
    published_cells = sum(!is_suppressed),
    raw_total_records = sum(raw_count),
    raw_suppressed_records = sum(raw_count[is_suppressed]),
    raw_published_records = sum(charity_count_published, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    region_total_primary_supp = raw_total_records < K_THRESHOLD,
    region_total_secondary_supp = FALSE
  )

# Complementary secondary suppression on regional totals if exactly 1 region has n < 5
if (sum(region_suppression_stats$region_total_primary_supp) == 1L && nrow(region_suppression_stats) >= 2L) {
  sec_idx <- which(!region_suppression_stats$region_total_primary_supp)
  smallest_idx <- sec_idx[which.min(region_suppression_stats$raw_total_records[sec_idx])]
  region_suppression_stats$region_total_secondary_supp[smallest_idx] <- TRUE
}

region_suppression_stats <- region_suppression_stats |>
  mutate(
    region_counts_suppressed = region_total_primary_supp | region_total_secondary_supp,
    total_records = ifelse(region_counts_suppressed, NA_integer_, raw_total_records),
    suppressed_records = ifelse(region_counts_suppressed | (raw_suppressed_records > 0L & raw_suppressed_records < K_THRESHOLD), NA_integer_, raw_suppressed_records),
    published_records = ifelse(region_counts_suppressed | (raw_published_records > 0L & raw_published_records < K_THRESHOLD), NA_integer_, raw_published_records),
    pct_cells_suppressed = round(100 * (primary_suppressed_cells + secondary_suppressed_cells) / total_cells, 1),
    pct_records_suppressed = ifelse(region_counts_suppressed, NA_real_, round(100 * raw_suppressed_records / raw_total_records, 1))
  ) |>
  arrange(desc(raw_total_records)) |>
  select(
    nz_region,
    total_cells,
    primary_suppressed_cells,
    secondary_suppressed_cells,
    published_cells,
    region_counts_suppressed,
    total_records,
    suppressed_records,
    published_records,
    pct_cells_suppressed,
    pct_records_suppressed
  )

write_csv(region_suppression_stats, file.path(PROCESSED_DIR, "privacy_suppression_by_region.csv"))

# Save governance summary JSON (note: NEVER log or save HASH_SALT!)
privacy_summary <- list(
  generated_at_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  pseudonymisation_algorithm = "Salted SHA-256 (env HASH_SALT, truncated 24-hex with NZCH_ prefix)",
  k_anonymity_threshold = K_THRESHOLD,
  pii_columns_dropped_count = length(pii_columns_removed),
  pii_columns_dropped = pii_columns_removed,
  total_charities = grand_total_charities,
  total_cells = nrow(cell_summary),
  primary_suppressed_cells = sum(cell_summary$primary_suppressed),
  secondary_suppressed_cells = sum(cell_summary$secondary_suppressed),
  total_suppressed_cells = sum(cell_summary$is_suppressed),
  published_cells = sum(!cell_summary$is_suppressed),
  pct_cells_suppressed = round(100 * mean(cell_summary$is_suppressed), 1),
  published_charities = published_charities,
  suppressed_charities = suppressed_charities,
  pct_charities_suppressed = round(100 * suppressed_charities / grand_total_charities, 1),
  grand_total_income_nzd = grand_total_income,
  published_income_nzd = published_income,
  suppressed_income_nzd = suppressed_income,
  pct_income_retained_published = round(100 * published_income / max(grand_total_income, 1), 1),
  conservation_check_passed = (published_charities + suppressed_charities == grand_total_charities)
)

write_json(
  privacy_summary,
  file.path(PROCESSED_DIR, "privacy_governance_summary.json"),
  auto_unbox = TRUE,
  pretty = TRUE
)

message(sprintf(
  "[03_deidentify_privacy] Complete! %d PII cols dropped | %d/%d cells suppressed (%d primary + %d secondary) | %.1f%% of sector revenue preserved.",
  length(pii_columns_removed),
  privacy_summary$total_suppressed_cells,
  privacy_summary$total_cells,
  privacy_summary$primary_suppressed_cells,
  privacy_summary$secondary_suppressed_cells,
  privacy_summary$pct_income_retained_published
))
