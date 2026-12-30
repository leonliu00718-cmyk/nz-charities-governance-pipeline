#!/usr/bin/env Rscript
# ==============================================================================
# 02_clean_standardise.R
# Dirty data cleaning, standardisation, NZ postcode & region harmonisation,
# financial/date coercion, record linkage/deduplication, and MCAR/MAR
# missingness diagnostics.
#
# Reads ONLY from read-only data/raw/. Writes intermediate results to data/interim/.
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tidyr)
  library(stringr)
  library(lubridate)
  library(janitor)
  library(jsonlite)
  library(stringdist)
  library(purrr)
})

RAW_DIR     <- file.path("data", "raw")
INTERIM_DIR <- file.path("data", "interim")
dir.create(INTERIM_DIR, recursive = TRUE, showWarnings = FALSE)

returns_raw_path <- file.path(RAW_DIR, "charities_latest_returns_raw.csv")
orgs_raw_path    <- file.path(RAW_DIR, "charities_organisations_raw.csv")

if (!file.exists(returns_raw_path) || !file.exists(orgs_raw_path)) {
  stop("Raw data missing in data/raw/. Run R/01_fetch_data.R first.")
}

message("[02_clean_standardise] Reading immutable raw snapshots...")
returns_raw <- read_csv(
  returns_raw_path,
  col_types = cols(.default = col_character()),
  na = character(),
  show_col_types = FALSE
)
orgs_raw <- read_csv(
  orgs_raw_path,
  col_types = cols(.default = col_character()),
  na = character(),
  show_col_types = FALSE
)

raw_returns_n <- nrow(returns_raw)
raw_orgs_n    <- nrow(orgs_raw)

# 1. Clean column names & fix whitespace / encoding artifacts -----------------
clean_text_field <- function(x) {
  x <- as.character(x)
  # Ensure valid UTF-8 and repair common mojibake / HTML entities
  x <- iconv(x, from = "", to = "UTF-8", sub = "")
  x <- str_replace_all(x, "\u00A0|\u200B|\uFEFF", " ")
  x <- str_replace_all(x, "&amp;", "&")
  x <- str_replace_all(x, "&quot;", "\"")
  x <- str_replace_all(x, "&#39;|&apos;", "'")
  x <- str_replace_all(x, "[\u2018\u2019]", "'")
  x <- str_replace_all(x, "[\u201C\u201D]", "\"")
  x <- str_replace_all(x, "M\u00C4\u0081ori", "M\u0101ori")
  x <- str_squish(x)
  # Normalise empty/sentinel strings to NA
  x[x %in% c("", "NA", "N/A", "null", "NULL", "None", "none", "-")] <- NA_character_
  x
}

# Measure raw dirty-text artifacts before cleaning
count_dirty_text <- function(df) {
  vals <- unlist(df, use.names = FALSE)
  vals <- vals[!is.na(vals) & nzchar(vals)]
  sum(str_detect(vals, "^\\s|\\s$|\\s{2,}|&amp;|\u00A0|\u200B"))
}

dirty_text_cells_before <- count_dirty_text(returns_raw)

returns_std <- returns_raw |>
  clean_names() |>
  mutate(across(everything(), clean_text_field))

orgs_std <- orgs_raw |>
  clean_names() |>
  mutate(across(everything(), clean_text_field))

# 2. Mixed date parsing -> strict ISO YYYY-MM-DD ------------------------------
parse_mixed_date <- function(x) {
  x_clean <- str_trim(as.character(x))
  out <- rep(as.Date(NA), length(x_clean))
  non_na <- !is.na(x_clean) & nzchar(x_clean)
  if (!any(non_na)) return(out)

  vals <- x_clean[non_na]

  # Handle OData /Date(1704067200000)/ epoch format if present
  is_odata_epoch <- str_detect(vals, "^/Date\\(-?[0-9]+\\)/$")
  parsed <- rep(as.Date(NA), length(vals))
  if (any(is_odata_epoch)) {
    ms <- as.numeric(str_extract(vals[is_odata_epoch], "-?[0-9]+"))
    parsed[is_odata_epoch] <- as.Date(as.POSIXct(ms / 1000, origin = "1970-01-01", tz = "UTC"))
  }

  # Handle ISO timestamps / dates and mixed NZ formats (DD/MM/YYYY, etc.)
  rem <- !is_odata_epoch
  if (any(rem)) {
    iso_part <- str_sub(vals[rem], 1, 10)
    p_try <- suppressWarnings(ymd(iso_part, quiet = TRUE))
    still_na <- is.na(p_try)
    if (any(still_na)) {
      p_try[still_na] <- suppressWarnings(
        parse_date_time(
          vals[rem][still_na],
          orders = c("dmy", "mdy", "ymd HMS", "dmy HMS", "Y-m-d"),
          quiet = TRUE
        ) |> as.Date()
      )
    }
    parsed[rem] <- p_try
  }

  out[non_na] <- parsed
  out
}

# 3. Messy financial string coercion -> numeric -------------------------------
parse_nz_currency <- function(x) {
  x_raw <- str_trim(as.character(x))
  out <- rep(NA_real_, length(x_raw))
  non_na <- !is.na(x_raw) & nzchar(x_raw)
  if (!any(non_na)) return(out)

  s <- x_raw[non_na]
  # Detect accounting negative brackets: (1,234.50) -> -1234.50
  is_neg_bracket <- str_detect(s, "^\\(.*\\)$")
  s <- str_replace_all(s, "[\\(\\)]", "")
  # Remove NZ$, $, commas, spaces
  s <- str_replace_all(s, "(?i)NZ\\$|\\$|,|\\s+", "")
  val <- suppressWarnings(as.numeric(s))
  val[is_neg_bracket & !is.na(val)] <- -abs(val[is_neg_bracket & !is.na(val)])
  out[non_na] <- val
  out
}

# 4. Validate & repair 4-digit NZ postcodes (0000-9999) -----------------------
clean_nz_postcode <- function(x) {
  raw <- str_trim(as.character(x))
  digits_only <- str_replace_all(raw, "[^0-9]", "")
  digits_only[!nzchar(digits_only)] <- NA_character_

  # Repair 3-digit Northland/Auckland postcodes stripped of leading zero (e.g., "112" -> "0112")
  repaired_flag <- !is.na(digits_only) & nchar(digits_only) == 3
  padded <- ifelse(repaired_flag, paste0("0", digits_only), digits_only)

  # Valid NZ postcode must be 4 digits in 0000-9999 (reject 0000 and >4 digits)
  valid_flag <- !is.na(padded) & str_detect(padded, "^[0-9]{4}$") & padded != "0000"
  clean_pc <- ifelse(valid_flag, padded, NA_character_)
  invalid_flag <- !is.na(raw) & !valid_flag

  tibble(
    postcode_clean = clean_pc,
    postcode_repaired_zero = repaired_flag & valid_flag,
    postcode_invalid = invalid_flag
  )
}

# 5. Harmonise messy NZ cities/suburbs + postcodes into 16 Stats NZ Regions ---
postcode_to_nz_region <- function(pc) {
  p <- suppressWarnings(as.integer(pc))
  case_when(
    is.na(p) ~ NA_character_,
    p >= 100 & p <= 599   ~ "Northland",
    p >= 600 & p <= 2699  ~ "Auckland",
    p >= 3000 & p <= 3199 ~ "Bay of Plenty",
    p >= 3200 & p <= 3999 ~ "Waikato",
    p >= 4000 & p <= 4099 ~ "Gisborne",
    p >= 4100 & p <= 4299 ~ "Hawke's Bay",
    p >= 4300 & p <= 4399 ~ "Taranaki",
    p >= 4400 & p <= 4599 ~ "Manawatū-Whanganui",
    p >= 4600 & p <= 4699 ~ "Taranaki",
    p >= 4700 & p <= 4999 ~ "Manawatū-Whanganui",
    p >= 5000 & p <= 5299 ~ "Wellington",
    p >= 5300 & p <= 5599 ~ "Manawatū-Whanganui",
    p >= 5700 & p <= 6999 ~ "Wellington",
    p >= 7000 & p <= 7019 ~ "Nelson",
    p >= 7020 & p <= 7199 ~ "Tasman",
    p >= 7200 & p <= 7299 ~ "Marlborough",
    p >= 7300 & p <= 7799 ~ "Canterbury",
    p >= 7800 & p <= 7899 ~ "West Coast",
    p >= 7900 & p <= 8999 ~ "Canterbury",
    p >= 9000 & p <= 9499 ~ "Otago",
    p >= 9500 & p <= 9899 ~ "Southland",
    TRUE ~ NA_character_
  )
}

city_to_nz_region <- function(city_raw) {
  c_low <- tolower(coalesce(city_raw, ""))
  c_low <- str_replace_all(c_low, "[^a-z\\s'-]", " ")
  c_low <- str_squish(c_low)

  case_when(
    !nzchar(c_low) ~ NA_character_,
    str_detect(c_low, "\\b(auckland|north shore|manukau|waitakere|papakura|pukekohe|takapuna|albany|orewa|warkworth|howick|henderson|manurewa|papatoetoe|otahuhu|penrose|remuera|parnell|ponsonby|devonport|newmarket|mt eden|mount eden|mt albert|mt wellington|onehunga|waiheke|mangere|pakuranga|botany|epsom|avondale|glenfield|birkenhead|browns bay|silverdale|whangaparaoa|kumeu|helensville|tuakau|waiuku|clevedon|drury|takanini|east tamaki|tamaki makaurau)\\b") ~ "Auckland",
    str_detect(c_low, "\\b(whangarei|kerikeri|kaitaia|dargaville|paihia|kaikohe|mangawhai|waipu|russell|mangonui|kawakawa|ruakaka|northland)\\b") ~ "Northland",
    str_detect(c_low, "\\b(hamilton|cambridge|taupo|thames|te awamutu|tokoroa|matamata|morrinsville|raglan|huntly|coromandel|whitianga|ngaruawahia|paeroa|waihi|te kuiti|otorohanga|putāruru|putaruru|turangi|whangamata|waikato)\\b") ~ "Waikato",
    str_detect(c_low, "\\b(tauranga|rotorua|whakatane|mount maunganui|mt maunganui|papamoa|te puke|katikati|opotiki|kawerau|ohope|bay of plenty)\\b") ~ "Bay of Plenty",
    str_detect(c_low, "\\b(gisborne|ruatoria|tolaga bay|te araroa|tairawhiti)\\b") ~ "Gisborne",
    str_detect(c_low, "\\b(napier|hastings|havelock north|waipukurau|waipawa|wairoa|clive|taradale|hawke)\\b") ~ "Hawke's Bay",
    str_detect(c_low, "\\b(new plymouth|hawera|stratford|waitara|inglewood|opunake|eltham|patea|bell block|oakura|taranaki)\\b") ~ "Taranaki",
    str_detect(c_low, "\\b(palmerston north|whanganui|wanganui|feilding|levin|dannevirke|marton|taumarunui|foxton|pahiatua|ohakune|taihape|bulls|ashhurst|manawatu)\\b") ~ "Manawatū-Whanganui",
    str_detect(c_low, "\\b(wellington|lower hutt|upper hutt|porirua|paraparaumu|kapiti|masterton|petone|waikanae|carterton|featherston|greytown|martinborough|otaki|johnsonville|karori|tawa|eastbourne|wainuiomata|wairarapa)\\b") ~ "Wellington",
    str_detect(c_low, "\\b(nelson|stoke|tahunanui)\\b") ~ "Nelson",
    str_detect(c_low, "\\b(richmond|motueka|takaka|mapua|brightwater|wakefield|murchison|tasman)\\b") ~ "Tasman",
    str_detect(c_low, "\\b(blenheim|picton|renwick|havelock|seddon|marlborough)\\b") ~ "Marlborough",
    str_detect(c_low, "\\b(greymouth|westport|hokitika|reefton|franz josef|fox glacier|west coast)\\b") ~ "West Coast",
    str_detect(c_low, "\\b(christchurch|timaru|ashburton|rangiora|rolleston|kaiapoi|lincoln|akaroa|lyttelton|geraldine|waimate|kaikoura|methven|darfield|amberley|leeston|prebbleton|riccarton|papanui|hornby|sumner|temuka|twizel|hanmer|canterbury)\\b") ~ "Canterbury",
    str_detect(c_low, "\\b(dunedin|queenstown|wanaka|oamaru|alexandra|cromwell|balclutha|mosgiel|port chalmers|milton|palmerston|arrowtown|clyde|ranfurly|roxburgh|otago)\\b") ~ "Otago",
    str_detect(c_low, "\\b(invercargill|gore|te anau|bluff|winton|riverton|mataura|lumsden|stewart island|southland)\\b") ~ "Southland",
    TRUE ~ NA_character_
  )
}

# 6. Harmonise Legal Structure & Registration Status --------------------------
harmonise_legal_structure <- function(legal_str, entity_str) {
  combined <- tolower(paste(coalesce(legal_str, ""), coalesce(entity_str, "")))
  case_when(
    str_detect(combined, "charitable trust|trustees|trust board|trust deed") ~ "Charitable Trust",
    str_detect(combined, "incorporated societ") ~ "Incorporated Society",
    str_detect(combined, "compan|limited|ltd|co-operative") ~ "Charitable Company",
    str_detect(combined, "m\u0101ori|maori|marae|iwi|hapu|parliament|statut|crown|te ture whenua") ~ "Māori / Statutory Entity",
    str_detect(combined, "unincorporated|society|association|committee|club|church|parish|board") ~ "Unincorporated / Community Entity",
    TRUE ~ "Other / Unspecified"
  )
}

harmonise_reg_status <- function(x) {
  xl <- tolower(coalesce(x, ""))
  case_when(
    str_detect(xl, "^registered") ~ "Registered",
    str_detect(xl, "deregister")  ~ "Deregistered",
    TRUE ~ "Unknown"
  )
}

# 7. Deduplication & Record Linkage -------------------------------------------
# Deduplicate vOrganisations on CharityRegistrationNumber (keep latest ModifiedOn)
orgs_valid_cc <- orgs_std |>
  mutate(
    charity_registration_number = str_to_upper(str_trim(charity_registration_number)),
    modified_on_dt = parse_mixed_date(modified_on)
  ) |>
  filter(!is.na(charity_registration_number) & str_detect(charity_registration_number, "^CC[0-9]+$"))

orgs_dup_count <- nrow(orgs_valid_cc) - n_distinct(orgs_valid_cc$charity_registration_number)

orgs_dedup <- orgs_valid_cc |>
  arrange(charity_registration_number, desc(modified_on_dt), desc(as.numeric(organisation_id))) |>
  distinct(charity_registration_number, .keep_all = TRUE) |>
  select(
    charity_registration_number,
    org_legal_structure = legal_structure,
    org_other_legal_structure = other_legal_structure,
    org_entity_structure = entity_structure,
    kaupapa_maori_charity,
    pasifika_charity,
    ethnic_charity,
    org_postal_city = postal_address_city,
    org_postal_postcode = postal_address_postcode
  )

# Deduplicate GrpOrgLatestReturns on CharityRegistrationNumber (keep latest return)
returns_pre_dedup <- returns_std |>
  mutate(
    charity_registration_number = str_to_upper(str_trim(charity_registration_number)),
    year_ended_date = parse_mixed_date(year_ended),
    annual_return_id_num = suppressWarnings(as.numeric(annual_return_id))
  )

invalid_cc_count <- sum(
  is.na(returns_pre_dedup$charity_registration_number) |
    !str_detect(returns_pre_dedup$charity_registration_number, "^CC[0-9]+$")
)

returns_valid_cc <- returns_pre_dedup |>
  filter(!is.na(charity_registration_number) & str_detect(charity_registration_number, "^CC[0-9]+$"))

returns_dup_count <- nrow(returns_valid_cc) - n_distinct(returns_valid_cc$charity_registration_number)

returns_dedup <- returns_valid_cc |>
  arrange(charity_registration_number, desc(year_ended_date), desc(annual_return_id_num)) |>
  distinct(charity_registration_number, .keep_all = TRUE)

# Link returns with vOrganisations enrichment
linked <- returns_dedup |>
  left_join(orgs_dedup, by = "charity_registration_number")

linked_match_count <- sum(!is.na(linked$org_legal_structure) | !is.na(linked$kaupapa_maori_charity))

# 8. Apply postcode, region, date, financial & status standardisation ---------
pc_postal <- clean_nz_postcode(coalesce(linked$postal_address_postcode, linked$org_postal_postcode))
pc_street <- clean_nz_postcode(linked$street_address_postcode)

cleaned <- linked |>
  mutate(
    # Postcode resolution (prefer street, fallback to postal)
    postcode_clean = coalesce(pc_street$postcode_clean, pc_postal$postcode_clean),
    postcode_repaired_zero = pc_street$postcode_repaired_zero | pc_postal$postcode_repaired_zero,
    postcode_invalid = is.na(postcode_clean) & (pc_street$postcode_invalid | pc_postal$postcode_invalid),

    # Raw location tracking for before/after comparison
    raw_city_combined = coalesce(street_address_city, postal_address_city, org_postal_city),
    region_from_city = coalesce(
      city_to_nz_region(street_address_city),
      city_to_nz_region(postal_address_city),
      city_to_nz_region(street_address_suburb),
      city_to_nz_region(postal_address_suburb),
      city_to_nz_region(org_postal_city)
    ),
    region_from_pc = postcode_to_nz_region(postcode_clean),
    region_from_area = city_to_nz_region(areas_of_operation),
    nz_region = coalesce(region_from_city, region_from_pc, region_from_area, "Unspecified / Overseas"),
    city_harmonised_flag = !is.na(raw_city_combined) &
      tolower(raw_city_combined) != tolower(nz_region) &
      nz_region != "Unspecified / Overseas",

    # Dates -> ISO YYYY-MM-DD
    date_registered = parse_mixed_date(date_registered),
    deregistration_date = parse_mixed_date(deregistration_date),
    year_ended = year_ended_date,
    financial_position_date = parse_mixed_date(financial_position_date),
    modified_on_date = parse_mixed_date(modified_on),
    return_year = as.integer(year(year_ended)),

    # Legal & registration status harmonisation
    registration_status_clean = harmonise_reg_status(registration_status),
    legal_structure_clean = harmonise_legal_structure(
      coalesce(org_legal_structure, org_other_legal_structure),
      coalesce(entity_structure, org_entity_structure)
    ),

    # Sector harmonisation
    main_sector_clean = coalesce(main_sector_name, "Unspecified"),
    main_activity_clean = coalesce(main_activity_name, "Unspecified"),
    reporting_tier_clean = coalesce(reporting_tier, "Unspecified"),

    # Financial & workforce numeric coercion
    total_gross_income = parse_nz_currency(total_gross_income),
    total_expenditure = parse_nz_currency(total_expenditure),
    total_operating_expenditure_num = parse_nz_currency(total_operating_expenditure),
    total_assets = parse_nz_currency(total_assets),
    total_liabilities = parse_nz_currency(total_liabilities),
    total_equity = parse_nz_currency(total_equity),
    net_surplus_deficit = parse_nz_currency(net_surplus_deficit_for_the_year),
    donations_koha = parse_nz_currency(donations_koha),
    govt_grants_contracts = parse_nz_currency(govt_grants_contracts),
    other_grants_sponsorship = parse_nz_currency(all_other_grants_and_sponsorship),
    cash_and_bank = parse_nz_currency(cash_and_bank_balances),
    total_gross_income_last_year = parse_nz_currency(total_gross_income_last_year),
    total_expenditure_last_year = parse_nz_currency(total_expenditure_last_year),
    donations_koha_last_year = parse_nz_currency(donations_koha_last_year),

    ft_employees = parse_nz_currency(number_of_fulltime_employees),
    pt_employees = parse_nz_currency(number_of_parttime_employees),
    total_paid_staff = coalesce(ft_employees, 0) + coalesce(pt_employees, 0),
    staff_both_missing = is.na(ft_employees) & is.na(pt_employees),
    total_paid_staff = ifelse(staff_both_missing, NA_real_, total_paid_staff),
    avg_volunteers_per_week = parse_nz_currency(avg_no_volunteers_per_week),
    avg_volunteer_hours_per_week = parse_nz_currency(avg_all_volunteer_hours_per_week),
    avg_paid_hours_per_week = parse_nz_currency(avg_all_paid_hours_per_week),

    # Normalised charity name solely for internal fuzzy-deduplication check
    # (will be dropped completely in Step 3 de-identification)
    name_norm = tolower(coalesce(name, "")) |>
      str_replace_all("\\b(the|new zealand|nz|inc|incorporated|charitable|trust|board|foundation|society|limited|ltd)\\b", " ") |>
      str_replace_all("[^a-z0-9\\s]", " ") |>
      str_squish()
  )

# 9. Fuzzy name duplicate candidate check (blocked by nz_region + main_sector) -
message("[02_clean_standardise] Running blocked Jaro-Winkler fuzzy name linkage audit...")
fuzzy_candidates <- cleaned |>
  filter(!is.na(name_norm) & nchar(name_norm) >= 6) |>
  select(charity_registration_number, nz_region, main_sector_clean, name_norm)

find_fuzzy_pairs <- function(df_block, threshold = 0.94) {
  n <- nrow(df_block)
  if (n < 2 || n > 400) return(0L)
  sim_mat <- stringsimmatrix(df_block$name_norm, df_block$name_norm, method = "jw", p = 0.1)
  upper_idx <- which(upper.tri(sim_mat) & sim_mat >= threshold, arr.ind = TRUE)
  nrow(upper_idx)
}

fuzzy_pair_counts <- fuzzy_candidates |>
  group_by(nz_region, main_sector_clean) |>
  group_split() |>
  map_int(~ find_fuzzy_pairs(.x, threshold = 0.94))

fuzzy_near_dup_pairs <- sum(fuzzy_pair_counts)

# 10. Missingness summary & MCAR vs MAR statistical diagnostics ---------------
message("[02_clean_standardise] Computing missingness profile and MAR/MCAR tests...")
audit_vars <- c(
  "total_gross_income", "total_expenditure", "total_assets",
  "donations_koha", "govt_grants_contracts",
  "total_gross_income_last_year", "total_operating_expenditure_num",
  "total_paid_staff", "avg_volunteers_per_week",
  "postcode_clean", "main_sector_name", "org_legal_structure"
)

missingness_tbl <- map_dfr(audit_vars, function(v) {
  is_miss <- is.na(cleaned[[v]])
  miss_n <- sum(is_miss)
  miss_pct <- round(100 * miss_n / nrow(cleaned), 2)

  # Test MAR vs MCAR: does missingness depend on reporting_tier_clean?
  mar_p_tier <- NA_real_
  mar_p_income <- NA_real_
  if (miss_n >= 10 && miss_n <= (nrow(cleaned) - 10)) {
    tab_tier <- table(is_miss, cleaned$reporting_tier_clean)
    if (nrow(tab_tier) == 2 && ncol(tab_tier) >= 2) {
      mar_p_tier <- tryCatch(
        suppressWarnings(chisq.test(tab_tier)$p.value),
        error = function(e) NA_real_
      )
    }
    if (v != "total_gross_income" && sum(!is.na(cleaned$total_gross_income)) > 30) {
      mar_p_income <- tryCatch(
        suppressWarnings(wilcox.test(total_gross_income ~ is_miss, data = cleaned)$p.value),
        error = function(e) NA_real_
      )
    }
  }

  min_p <- suppressWarnings(min(c(mar_p_tier, mar_p_income), na.rm = TRUE))
  if (!is.finite(min_p)) min_p <- NA_real_

  mechanism <- case_when(
    miss_n == 0 ~ "Complete (0% missing)",
    miss_n == nrow(cleaned) ~ "Structurally Absent (100% legacy/unused in 2025-26 schema)",
    !is.na(min_p) & min_p < 0.001 ~ "MAR (regime/tier-dependent, p < 0.001)",
    !is.na(min_p) & min_p < 0.05  ~ "Likely MAR (p < 0.05)",
    miss_n < 10 ~ "Negligible (<10 rows)",
    TRUE ~ "Consistent with MCAR (p >= 0.05)"
  )

  tibble(
    variable = v,
    missing_n = miss_n,
    missing_pct = miss_pct,
    p_value_vs_tier = signif(mar_p_tier, 3),
    p_value_vs_income = signif(mar_p_income, 3),
    diagnostic_classification = mechanism
  )
}) |>
  arrange(desc(missing_pct))

# 11. Save interim dataset and non-PII cleaning audit metrics -----------------
interim_rds_path <- file.path(INTERIM_DIR, "charities_cleaned_interim.rds")
saveRDS(cleaned, interim_rds_path)

raw_unique_cities <- n_distinct(na.omit(cleaned$raw_city_combined))
clean_unique_regions <- n_distinct(cleaned$nz_region)

cleaning_metrics <- list(
  generated_at_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  raw_returns_rows = raw_returns_n,
  raw_orgs_rows = raw_orgs_n,
  invalid_cc_rows_dropped = invalid_cc_count,
  returns_exact_duplicates_removed = returns_dup_count,
  orgs_exact_duplicates_removed = orgs_dup_count,
  clean_unique_charities = nrow(cleaned),
  orgs_enriched_match_n = linked_match_count,
  orgs_enriched_match_pct = round(100 * linked_match_count / nrow(cleaned), 1),
  dirty_text_cells_cleaned = dirty_text_cells_before,
  raw_distinct_city_strings = raw_unique_cities,
  clean_distinct_regions = clean_unique_regions,
  city_strings_harmonised_n = sum(cleaned$city_harmonised_flag, na.rm = TRUE),
  auckland_records_n = sum(cleaned$nz_region == "Auckland", na.rm = TRUE),
  auckland_share_pct = round(100 * mean(cleaned$nz_region == "Auckland", na.rm = TRUE), 1),
  postcodes_repaired_leading_zero = sum(cleaned$postcode_repaired_zero, na.rm = TRUE),
  postcodes_invalid_nulled = sum(cleaned$postcode_invalid, na.rm = TRUE),
  postcodes_valid_pct = round(100 * mean(!is.na(cleaned$postcode_clean)), 1),
  fuzzy_near_duplicate_pairs_jw94 = fuzzy_near_dup_pairs,
  return_year_min = min(cleaned$return_year, na.rm = TRUE),
  return_year_max = max(cleaned$return_year, na.rm = TRUE),
  missingness_summary = missingness_tbl
)

write_json(
  cleaning_metrics,
  file.path(INTERIM_DIR, "cleaning_audit_metrics.json"),
  auto_unbox = TRUE,
  pretty = TRUE
)

# Also write non-PII aggregate cleaning metrics to data/processed/ for portable reporting
dir.create(file.path("data", "processed"), recursive = TRUE, showWarnings = FALSE)
write_json(
  cleaning_metrics,
  file.path("data", "processed", "cleaning_audit_metrics.json"),
  auto_unbox = TRUE,
  pretty = TRUE
)

message(sprintf(
  "[02_clean_standardise] Complete! %d unique charities cleaned | %d raw cities -> %d NZ regions | %d postcodes repaired (leading 0) | %d fuzzy pairs flagged.",
  nrow(cleaned), raw_unique_cities, clean_unique_regions,
  cleaning_metrics$postcodes_repaired_leading_zero, fuzzy_near_dup_pairs
))
