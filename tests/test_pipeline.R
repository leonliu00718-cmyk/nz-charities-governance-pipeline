#!/usr/bin/env Rscript
# ==============================================================================
# tests/test_pipeline.R
# Automated Data Validation, Conservation, HTML Integrity & Privacy Leak Suite
# Uses `assertr`, `validate`, and `testthat` to gate all public outputs.
# ==============================================================================

suppressPackageStartupMessages({
  library(testthat)
  library(assertr)
  library(validate)
  library(dplyr)
  library(readr)
  library(stringr)
  library(jsonlite)
})

PROCESSED_DIR <- file.path("data", "processed")
REPORT_HTML   <- file.path("docs", "index.html")

cat("======================================================================\n")
cat("  NZ Charities Governance Pipeline — Automated Validation & PII Tests \n")
cat("======================================================================\n\n")

# PII Regex Patterns
RE_EMAIL_STRICT <- "[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\\.[A-Za-z]{2,}"
RE_RAW_CC       <- "\\bCC[0-9]{4,6}\\b"
RE_NZ_PHONE     <- "(?:\\+64[\\s-]?|\\b64[\\s-]|\\(0|\\b0)(?:2[0-9]|[34679])\\)?[\\s-]?[0-9]{3}[\\s-]?[0-9]{3,4}\\b"

strip_html_code_blocks <- function(html_txt) {
  txt <- gsub("(?is)<style[^>]*>.*?</style>", " ", html_txt, perl = TRUE)
  txt <- gsub("(?is)<script[^>]*>.*?</script>", " ", txt, perl = TRUE)
  txt <- gsub("(?is)data:image/[a-zA-Z0-9.+-]+;base64,[A-Za-z0-9+/=]+", " ", txt, perl = TRUE)
  txt <- gsub("(?s)<[^>]+>", " ", txt, perl = TRUE)
  txt
}

test_that("1. Zero PII regex leaks in data/processed/ files", {
  proc_files <- list.files(PROCESSED_DIR, pattern = "\\.(csv|json)$", full.names = TRUE)
  expect_gt(length(proc_files), 0)

  for (f in proc_files) {
    content <- paste(readLines(f, warn = FALSE), collapse = "\n")
    expect_false(grepl("@", content, fixed = TRUE), info = paste("Unexpected '@' in:", f))
    expect_false(grepl(RE_EMAIL_STRICT, content, perl = TRUE), info = paste("Email leak in:", f))
    expect_false(grepl(RE_RAW_CC, content, perl = TRUE), info = paste("Raw CC ID in:", f))
    expect_false(grepl(RE_NZ_PHONE, content, perl = TRUE), info = paste("NZ phone pattern in:", f))
  }
})

test_that("1b. Zero PII regex leaks and clean HTML structure in docs/index.html", {
  expect_true(file.exists(REPORT_HTML), info = "docs/index.html must exist")
  raw_html <- paste(readLines(REPORT_HTML, warn = FALSE), collapse = "\n")
  no_style_script <- gsub("(?is)<style[^>]*>.*?</style>|<script[^>]*>.*?</script>|data:image/[a-zA-Z0-9.+-]+;base64,[A-Za-z0-9+/=]+", " ", raw_html, perl = TRUE)
  visible_txt <- gsub("(?s)<[^>]+>", " ", no_style_script, perl = TRUE)

  # Zero PII leaks
  expect_false(grepl(RE_EMAIL_STRICT, visible_txt, perl = TRUE), info = "Email leak in docs/index.html")
  expect_false(grepl(RE_RAW_CC, visible_txt, perl = TRUE), info = "Raw CC ID in docs/index.html")
  expect_false(grepl(RE_NZ_PHONE, visible_txt, perl = TRUE), info = "NZ phone pattern in docs/index.html")

  # HTML integrity: zero escaped layout tags, zero unrendered inline R, zero duplicate title block
  expect_false(grepl("&lt;(div|section|nav|header|h[1-3]|p\\s+class|details|footer)", no_style_script, perl = TRUE),
               info = "Escaped HTML layout tags found in docs/index.html!")
  expect_false(grepl("`r\\s+", visible_txt, perl = TRUE), info = "Unrendered inline R found in docs/index.html")
  expect_false(grepl("id=\"title-block-header\"", no_style_script, fixed = TRUE),
               info = "Duplicate Quarto title-block-header found in docs/index.html")
  expect_false(grepl(">NA<|NA%", no_style_script, perl = TRUE),
               info = "Raw NA cell found in docs/index.html tables")

  # Verify all internal #anchor nav links resolve to actual id attributes
  href_matches <- str_match_all(no_style_script, "href=\"#([A-Za-z0-9_-]+)\"")[[1]]
  id_matches   <- str_match_all(no_style_script, "id=\"([A-Za-z0-9_-]+)\"")[[1]]
  expect_gt(nrow(href_matches), 0)
  missing_anchors <- setdiff(unique(href_matches[, 2]), unique(id_matches[, 2]))
  expect_length(missing_anchors, 0)
})

test_that("2. Primary key uniqueness, schema parity (assertr + validate), and conservation of totals", {
  pub_df     <- read_csv(file.path(PROCESSED_DIR, "charities_anonymised.csv"), show_col_types = FALSE)
  preview_df <- read_csv(file.path(PROCESSED_DIR, "sample_preview_anonymised.csv"), show_col_types = FALSE)
  supp_cells <- read_csv(file.path(PROCESSED_DIR, "summary_region_sector_revenue_suppressed.csv"), show_col_types = FALSE)
  priv_m     <- fromJSON(file.path(PROCESSED_DIR, "privacy_governance_summary.json"))

  # Schema parity between full public export and sample preview
  expect_identical(names(preview_df), names(pub_df))

  # assertr checks on public anonymised microdata
  expect_no_error({
    pub_df |>
      assertr::assert(assertr::not_na, charity_pseudo_id, nz_region, main_sector, revenue_band) |>
      assertr::assert(assertr::is_uniq, charity_pseudo_id) |>
      assertr::verify(all(str_detect(charity_pseudo_id, "^NZCH_[0-9a-f]{24}$")))
  })

  forbidden_cols <- c(
    "charity_registration_number", "name", "other_names",
    "charity_email_address", "telephone", "fax", "website",
    "postal_address_line1", "street_address_line1",
    "certifying_officer_name", "approvedby_first_name", "approvedby_last_name"
  )
  expect_length(intersect(names(pub_df), forbidden_cols), 0)

  rules_micro <- validate::validator(
    pk_unique       = is_unique(charity_pseudo_id),
    valid_pseudo_id = grepl("^NZCH_[0-9a-f]{24}$", charity_pseudo_id),
    valid_year      = is.na(return_year) | (return_year >= 2005 & return_year <= 2030),
    valid_anom_cnt  = is.na(anomaly_flag_count) | (anomaly_flag_count >= 0 & anomaly_flag_count <= 5)
  )
  res_micro <- validate::summary(validate::confront(pub_df, rules_micro))
  expect_true(all(res_micro$fails == 0))

  # Conservation of non-suppressed totals
  published_count_sum  <- sum(supp_cells$charity_count_published, na.rm = TRUE)
  published_income_sum <- round(sum(supp_cells$total_gross_income_published, na.rm = TRUE), 2)

  expect_equal(nrow(pub_df), priv_m$total_charities)
  expect_equal(published_count_sum, priv_m$published_charities)
  expect_equal(published_count_sum + priv_m$suppressed_charities, priv_m$total_charities)
  expect_equal(published_income_sum, priv_m$published_income_nzd, tolerance = 1.0)
  expect_equal(published_income_sum + priv_m$suppressed_income_nzd, priv_m$grand_total_income_nzd, tolerance = 1.0)
  expect_true(isTRUE(priv_m$conservation_check_passed))
})

test_that("3. Zero cells with 1 <= n < 5 and zero single-suppression subtraction leaks across ALL summary tables", {
  supp_cells <- read_csv(file.path(PROCESSED_DIR, "summary_region_sector_revenue_suppressed.csv"), show_col_types = FALSE)
  supp_reg   <- read_csv(file.path(PROCESSED_DIR, "privacy_suppression_by_region.csv"), show_col_types = FALSE)
  anom_reg   <- read_csv(file.path(PROCESSED_DIR, "anomaly_by_region.csv"), show_col_types = FALSE)
  anom_tier  <- read_csv(file.path(PROCESSED_DIR, "anomaly_by_tier.csv"), show_col_types = FALSE)

  # 3a. Primary 3D summary table: zero published cells with 1 <= n < 5
  rules_supp <- validate::validator(
    no_small_cells          = is.na(charity_count_published) | charity_count_published >= 5,
    suppressed_count_is_na  = if (is_suppressed == TRUE) is.na(charity_count_published),
    suppressed_label_exact  = if (is_suppressed == TRUE) charity_count_display == "Suppressed",
    published_count_present = if (is_suppressed == FALSE) !is.na(charity_count_published) & charity_count_published >= 5,
    suppressed_income_na    = if (is_suppressed == TRUE) is.na(total_gross_income_published),
    published_income_ok     = if (is_suppressed == FALSE) !is.na(total_gross_income_published)
  )
  res_supp <- validate::summary(validate::confront(supp_cells, rules_supp))
  expect_true(all(res_supp$fails == 0))

  # Zero recoverable single-suppression margins in 3D cross-tab
  for (gcols in list(c("nz_region", "main_sector"), c("nz_region", "revenue_band"), c("main_sector", "revenue_band"))) {
    vuln <- supp_cells |>
      group_by(across(all_of(gcols))) |>
      summarise(n_cells = n(), n_supp = sum(is_suppressed), .groups = "drop") |>
      filter(n_supp == 1L & n_cells >= 2L)
    expect_equal(nrow(vuln), 0L, info = paste("Recoverable single-suppression margin in:", paste(gcols, collapse = " x ")))
  }

  # 3b. Regional suppression table: zero published counts 1 <= n < 5 & no single-suppressed total
  for (col in c("total_records", "suppressed_records", "published_records")) {
    vals <- supp_reg[[col]]
    expect_equal(sum(!is.na(vals) & vals > 0 & vals < 5), 0L, info = paste("Small count in privacy_suppression_by_region:", col))
  }
  expect_true(sum(supp_reg$region_counts_suppressed) != 1L, info = "Single-suppressed regional total leak in privacy_suppression_by_region")

  # 3c. Anomaly regional & tier tables: zero published counts 1 <= n < 5 & no single-suppression subtraction leak
  for (tbl_info in list(
    list(df = anom_reg,  name = "anomaly_by_region.csv"),
    list(df = anom_tier, name = "anomaly_by_tier.csv")
  )) {
    d <- tbl_info$df
    expect_equal(sum(!is.na(d$total_charities_published) & d$total_charities_published > 0 & d$total_charities_published < 5), 0L,
                 info = paste("Small total count in", tbl_info$name))
    expect_equal(sum(!is.na(d$flagged_charities_published) & d$flagged_charities_published > 0 & d$flagged_charities_published < 5), 0L,
                 info = paste("Small flagged count in", tbl_info$name))
    expect_true(sum(is.na(d$total_charities_published)) != 1L,
                info = paste("Single-suppressed total subtraction leak in", tbl_info$name))
    expect_true(sum(d$is_suppressed) != 1L,
                info = paste("Single-suppressed flagged subtraction leak in", tbl_info$name))
  }
})

cat("\n[tests/test_pipeline.R] All validation, HTML integrity, conservation, and zero-PII-leak checks completed.\n")
