#!/usr/bin/env Rscript
# ==============================================================================
# 01_fetch_data.R
# Acquire real open data from New Zealand Charities Services
# (Ngā Ratonga Kaupapa Atawhai) OData API into strictly read-only data/raw/.
#
# Key safeguards:
#   - Inspects live OData $metadata before requesting columns.
#   - Bypasses the upstream ServiceTradingIncome Int32/Double server bug via $select.
#   - Never overwrites existing raw files; marks downloaded files read-only (0444).
#   - Emits data/raw/manifest.json with exact URLs, timestamps, HTTP statuses,
#     row counts, and SHA-256 integrity hashes.
# ==============================================================================

suppressPackageStartupMessages({
  library(httr2)
  library(jsonlite)
  library(xml2)
  library(dplyr)
  library(readr)
  library(purrr)
  library(digest)
})

if (file.exists(".env") && requireNamespace("dotenv", quietly = TRUE)) {
  try(dotenv::load_dot_env(".env"), silent = TRUE)
}

ODATA_BASE <- "https://www.odata.charities.govt.nz"
RAW_DIR <- file.path("data", "raw")
dir.create(RAW_DIR, recursive = TRUE, showWarnings = FALSE)

MAX_RECORDS <- suppressWarnings(as.integer(Sys.getenv("MAX_RECORDS", unset = "6000")))
if (is.na(MAX_RECORDS) || MAX_RECORDS < 500) MAX_RECORDS <- 6000L
PAGE_SIZE <- 1000L

returns_path <- file.path(RAW_DIR, "charities_latest_returns_raw.csv")
orgs_path    <- file.path(RAW_DIR, "charities_organisations_raw.csv")
meta_path    <- file.path(RAW_DIR, "odata_metadata.xml")
manifest_path <- file.path(RAW_DIR, "manifest.json")

# Strictly enforce read-only raw zone: never overwrite existing raw snapshots
if (file.exists(returns_path) && file.exists(orgs_path) && file.exists(manifest_path)) {
  message("[01_fetch_data] Raw snapshot already exists and is strictly read-only.")
  message("[01_fetch_data] Skipping download to preserve raw immutability: ", RAW_DIR)
  quit(save = "no", status = 0)
}

# Helper: safe OData GET with retry
odata_get <- function(url, timeout_sec = 45) {
  req <- request(url) |>
    req_headers(
      Accept = "application/json;odata=verbose, application/json, application/xml",
      `User-Agent` = "nz-charities-governance-pipeline/1.0 (reproducible R audit)"
    ) |>
    req_timeout(timeout_sec) |>
    req_retry(max_tries = 3, backoff = ~ 2 ^ .x)
  req_perform(req)
}

# 1. Inspect live $metadata schema first ---------------------------------------
message("[01_fetch_data] Inspecting live OData $metadata schema...")
meta_url <- paste0(ODATA_BASE, "/$metadata")
meta_resp <- odata_get(meta_url, timeout_sec = 45)
meta_status <- resp_status(meta_resp)
meta_xml_raw <- resp_body_string(meta_resp)

if (!file.exists(meta_path)) {
  writeLines(meta_xml_raw, meta_path, useBytes = TRUE)
  Sys.chmod(meta_path, mode = "0444")
}

meta_doc <- read_xml(meta_xml_raw)
extract_entity_props <- function(doc, entity_name) {
  nodes <- xml_find_all(
    doc,
    sprintf("//*[local-name()='EntityType' and @Name='%s']/*[local-name()='Property']", entity_name)
  )
  xml_attr(nodes, "Name")
}

returns_schema_props <- extract_entity_props(meta_doc, "GrpOrgLatestReturns")
orgs_schema_props    <- extract_entity_props(meta_doc, "vOrganisations")

if (length(returns_schema_props) == 0 || length(orgs_schema_props) == 0) {
  stop("Failed to parse entity schemas from live OData $metadata.")
}

message(sprintf(
  "[01_fetch_data] Live schema verified: GrpOrgLatestReturns (%d cols), vOrganisations (%d cols).",
  length(returns_schema_props), length(orgs_schema_props)
))

# Columns to request (explicitly omitting ServiceTradingIncome due to upstream Int32/Double bug)
returns_select <- c(
  "Id", "AnnualReturnId", "CharityRegistrationNumber", "NZBNNumber",
  "Name", "OtherNames", "RegistrationStatus", "DateRegistered", "DeregistrationDate",
  "MainSectorName", "MainActivityName", "MainBeneficiaryName", "AreasOfOperation",
  "EntityStructure",
  "PostalAddressLine1", "PostalAddressLine2", "PostalAddressSuburb",
  "PostalAddressCity", "PostalAddressPostcode", "PostalAddressCountry",
  "StreetAddressLine1", "StreetAddressLine2", "StreetAddressSuburb",
  "StreetAddressCity", "StreetAddressPostcode", "StreetAddressCountry",
  "Telephone", "Fax", "CharityEmailAddress", "Website",
  "CertifyingOfficerName", "Approvedby_FirstName", "Approvedby_LastName", "Approvedby_Position",
  "YearEnded", "ReportingTier", "FinancialPositionDate",
  "TotalGrossIncome", "TotalExpenditure", "TotalOperatingExpenditure",
  "TotalAssets", "TotalLiabilities", "TotalEquity", "NetSurplusDeficitForTheYear",
  "DonationsKoha", "GovtGrantsContracts", "AllOtherGrantsAndSponsorship",
  "CashAndBankBalances", "AllCurrentAssets", "AllNonCurrentAssets",
  "NumberOfFulltimeEmployees", "NumberOfParttimeEmployees",
  "AvgNoVolunteersPerWeek", "AvgAllVolunteerHoursPerWeek", "AvgAllPaidHoursPerWeek",
  "Total_Gross_Income_LastYear", "Total_Expenditure_LastYear", "DonationsKoha_LastYear",
  "ModifiedOn"
)

orgs_select <- c(
  "OrganisationId", "CharityRegistrationNumber", "NZBNNumber",
  "Name", "OtherNames", "RegistrationStatus", "DateRegistered", "DeregistrationDate",
  "LegalStructure", "OtherLegalStructure", "EntityStructure",
  "MainSectorName", "MainActivityName", "MainBeneficiaryName", "AreasOfOperation",
  "PostalAddressLine1", "PostalAddressLine2", "PostalAddressSuburb",
  "PostalAddressCity", "PostalAddressPostcode",
  "StreetAddressLine1", "StreetAddressLine2", "StreetAddressSuburb",
  "StreetAddressCity", "StreetAddressPostcode",
  "Telephone1", "Telephone2", "CharityEmailAddress", "WebSiteURL",
  "KaupapaMaoriCharity", "PasifikaCharity", "EthnicCharity",
  "PercentageSpentOverseas", "ModifiedOn"
)

# Validate every selected column against live $metadata before fetching
missing_ret <- setdiff(returns_select, returns_schema_props)
missing_org <- setdiff(orgs_select, orgs_schema_props)
if (length(missing_ret) > 0) {
  stop("Requested GrpOrgLatestReturns columns missing in live schema: ", paste(missing_ret, collapse = ", "))
}
if (length(missing_org) > 0) {
  stop("Requested vOrganisations columns missing in live schema: ", paste(missing_org, collapse = ", "))
}

# Helper: flatten OData v2 JSON rows cleanly into character/numeric tibble
parse_odata_page <- function(resp, expected_cols) {
  parsed <- fromJSON(resp_body_string(resp), simplifyVector = FALSE)
  rows <- parsed$d
  if (is.null(rows) || length(rows) == 0) {
    return(tibble())
  }
  # Handle OData v2 `d.results` wrapper if present
  if (!is.null(rows$results)) rows <- rows$results
  if (length(rows) == 0) return(tibble())

  df_list <- lapply(rows, function(item) {
    vals <- lapply(expected_cols, function(col) {
      v <- item[[col]]
      if (is.null(v) || length(v) == 0) NA_character_ else as.character(v[[1]])
    })
    names(vals) <- expected_cols
    as_tibble(vals)
  })
  bind_rows(df_list)
}

fetch_paginated_entity <- function(entity, select_cols, orderby_clause, filter_clause = NULL, max_records = 6000L, page_size = 1000L) {
  n_pages <- ceiling(max_records / page_size)
  all_pages <- list()
  page_logs <- list()

  for (p in seq_len(n_pages)) {
    skip_n <- (p - 1L) * page_size
    top_n  <- min(page_size, max_records - skip_n)
    params <- c(
      paste0("$top=", top_n),
      paste0("$skip=", skip_n),
      paste0("$orderby=", URLencode(orderby_clause, reserved = TRUE)),
      paste0("$select=", paste(select_cols, collapse = ",")),
      "$format=json"
    )
    if (!is.null(filter_clause) && nzchar(filter_clause)) {
      params <- c(paste0("$filter=", URLencode(filter_clause, reserved = TRUE)), params)
    }
    url <- paste0(ODATA_BASE, "/", entity, "?", paste(params, collapse = "&"))
    message(sprintf("[01_fetch_data] Fetching %s page %d/%d ($skip=%d, $top=%d)...", entity, p, n_pages, skip_n, top_n))

    t0 <- Sys.time()
    resp <- odata_get(url, timeout_sec = 60)
    status_code <- resp_status(resp)
    page_df <- parse_odata_page(resp, select_cols)
    elapsed <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2)

    page_logs[[p]] <- list(
      page = p,
      skip = skip_n,
      top = top_n,
      url = url,
      http_status = status_code,
      rows_returned = nrow(page_df),
      elapsed_sec = elapsed
    )

    if (nrow(page_df) == 0) break
    all_pages[[p]] <- page_df
    if (nrow(page_df) < top_n) break
  }

  combined <- bind_rows(all_pages)
  list(data = combined, logs = page_logs)
}

# 2. Fetch latest annual returns (nationwide + strong Auckland coverage) ------
# Ordering by AnnualReturnId desc captures the most recent annual returns filed
# across New Zealand while keeping pagination fast and deterministic.
returns_res <- fetch_paginated_entity(
  entity = "GrpOrgLatestReturns",
  select_cols = returns_select,
  orderby_clause = "AnnualReturnId desc",
  max_records = MAX_RECORDS,
  page_size = PAGE_SIZE
)

# 3. Fetch complementary vOrganisations slice (Auckland + nationwide) ---------
# Fetch Auckland-prioritised slice + recent nationwide registrations to enrich
# LegalStructure, Kaupapa Māori / Pasifika flags, and demonstrate record linkage.
auckland_target <- min(2500L, as.integer(MAX_RECORDS * 0.45))
nationwide_target <- MAX_RECORDS - auckland_target

orgs_akl <- fetch_paginated_entity(
  entity = "vOrganisations",
  select_cols = orgs_select,
  orderby_clause = "OrganisationId desc",
  filter_clause = "substringof('Auckland', PostalAddressCity) or substringof('Auckland', StreetAddressCity)",
  max_records = auckland_target,
  page_size = PAGE_SIZE
)

orgs_nat <- fetch_paginated_entity(
  entity = "vOrganisations",
  select_cols = orgs_select,
  orderby_clause = "OrganisationId desc",
  max_records = nationwide_target,
  page_size = PAGE_SIZE
)

orgs_combined <- bind_rows(orgs_akl$data, orgs_nat$data)
# Keep intentional raw overlap between Auckland and nationwide fetches so
# Step 2 (02_clean_standardise.R) explicitly audits and deduplicates raw records.

# 4. Write immutable read-only CSVs -------------------------------------------
write_readonly_csv <- function(df, path) {
  if (file.exists(path)) {
    stop("Refusing to overwrite existing read-only raw file: ", path)
  }
  write_csv(df, path, na = "")
  Sys.chmod(path, mode = "0444")
  digest::digest(file = path, algo = "sha256")
}

returns_sha256 <- write_readonly_csv(returns_res$data, returns_path)
orgs_sha256    <- write_readonly_csv(orgs_combined, orgs_path)

# 5. Write data/raw/manifest.json ---------------------------------------------
manifest <- list(
  pipeline_step = "01_fetch_data.R",
  fetched_at_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  source_system = "New Zealand Charities Services (Ngā Ratonga Kaupapa Atawhai) OData API",
  service_root = ODATA_BASE,
  schema_inspection = list(
    metadata_url = meta_url,
    http_status = meta_status,
    grp_org_latest_returns_total_columns = length(returns_schema_props),
    v_organisations_total_columns = length(orgs_schema_props),
    upstream_quirk_note = paste(
      "Live OData inspection confirmed that querying GrpOrgLatestReturns or AnnualReturn",
      "without $select fails server-side due to an upstream Int32/Double cast error on",
      "'ServiceTradingIncome'. This pipeline inspects $metadata first and uses explicit $select."
    )
  ),
  datasets = list(
    list(
      name = "charities_latest_returns_raw",
      entity = "GrpOrgLatestReturns",
      file = returns_path,
      read_only_mode = "0444",
      row_count = nrow(returns_res$data),
      col_count = ncol(returns_res$data),
      sha256 = returns_sha256,
      http_statuses = unique(vapply(returns_res$logs, `[[`, integer(1), "http_status")),
      pages = returns_res$logs
    ),
    list(
      name = "charities_organisations_raw",
      entity = "vOrganisations",
      file = orgs_path,
      read_only_mode = "0444",
      row_count = nrow(orgs_combined),
      col_count = ncol(orgs_combined),
      sha256 = orgs_sha256,
      http_statuses = unique(c(
        vapply(orgs_akl$logs, `[[`, integer(1), "http_status"),
        vapply(orgs_nat$logs, `[[`, integer(1), "http_status")
      )),
      pages = c(orgs_akl$logs, orgs_nat$logs)
    )
  )
)

write_json(manifest, manifest_path, auto_unbox = TRUE, pretty = TRUE)
Sys.chmod(manifest_path, mode = "0444")

message(sprintf(
  "[01_fetch_data] Complete! Saved %d latest returns and %d organisation rows (read-only) + manifest.json.",
  nrow(returns_res$data), nrow(orgs_combined)
))
