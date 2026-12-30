# New Zealand Charities Data Governance, Privacy & Anomaly Pipeline

[![Live Audit Report](https://img.shields.io/badge/Live_Audit_Report-GitHub_Pages-0E7C7B?style=for-the-badge&logo=quarto)](https://leonliu00718-cmyk.github.io/nz-charities-governance-pipeline/)
[![R 4.4+](https://img.shields.io/badge/R-Reproducible_renv-0F2942?style=for-the-badge&logo=r)](renv.lock)
[![Privacy k>=5](https://img.shields.io/badge/Stats_NZ_Confidentiality-k%20%E2%89%A5%205%20Verified-D97706?style=for-the-badge)](data/processed/privacy_governance_summary.json)
[![QA Tests](https://img.shields.io/badge/Automated_QA-81%2F81_Passing-16A34A?style=for-the-badge)](tests/test_pipeline.R)

An end-to-end, reproducible **R + Quarto** data cleaning, privacy de-identification, and statistical anomaly detection pipeline built on live open data from **New Zealand Charities Services (Ngā Ratonga Kaupapa Atawhai)**.

> **Live Interactive Audit Report:** https://leonliu00718-cmyk.github.io/nz-charities-governance-pipeline/

---

## Live Run Highlights (2025–2026 NZ Charities Slice)

| Governance Dimension | Live Verified Metric |
| :--- | :--- |
| **Charities Audited** | **6,000** unique recent annual returns (**1,480** in Auckland, **24.7%**) covering **\$14.95B NZD** gross income |
| **Location & Postcode Repair** | **449** messy raw city strings → **17** harmonised Stats NZ regional buckets; **202** 3-digit postcodes repaired with leading zeros (**99.8%** valid) |
| **Cleaning & Linkage** | **2,620** whitespace/encoding artifacts cleaned; **977** exact org duplicates deduplicated; **87** Jaro-Winkler ($\ge 0.94$) fuzzy near-duplicate pairs flagged |
| **Privacy De-identification** | **27** direct & indirect PII columns dropped (strict allow-list) + salted **SHA-256** pseudonymisation (`NZCH_...`) |
| **Stats NZ $k = 5$ Confidentiality** | **754 / 1,108** `Region × Sector × RevenueBand` cells suppressed (**738** primary $n < 5$ + **16** complementary secondary), protecting **1,569** small charities while retaining **64.5%** (**\$9.64B**) of published revenue |
| **Statistical Anomaly Audit** | **329 / 6,000** (**5.48%**) filings flagged (**304** single-flag review, **25** multi-flag high priority), including **192** robust MAD tier outliers and **80** NZ XRB statutory tier expenditure cap breaches |
| **Automated QA & Leak Gates** | **81 / 81** `testthat` / `assertr` / `validate` checks passing — **0** PII regex leaks, **0** published counts with $1 \le n < 5$, **0** HTML escape bugs, **100%** total conservation |

---

## Pipeline Architecture

```mermaid
flowchart LR
    A["Live OData API<br/>Charities Services NZ<br/>($metadata + $select)"] --> B["data/raw/<br/>Read-Only (0444)<br/>manifest.json<br/>(gitignored)"]
    B --> C["02_clean_standardise.R<br/>UTF-8, NZ Postcodes,<br/>16 Regions, Linkage,<br/>MAR/MCAR Diagnostics"]
    C --> D["03_deidentify_privacy.R<br/>Drop 27 PII Cols,<br/>Salted SHA-256 (HASH_SALT),<br/>Banding & k>=5 Suppression"]
    D --> E["04_anomaly_audit.R<br/>Robust MAD z-Scores,<br/>XRB Tier Caps,<br/>Quantile & YoY Ratios"]
    E --> F["05_export_showcase_assets.R<br/>300-DPI PNG Charts<br/>assets/showcase/"]
    F --> G["Quarto Report<br/>charity_data_audit.qmd<br/>-> docs/index.html"]
    G --> H["tests/test_pipeline.R<br/>Zero PII Leaks,<br/>Conservation & k>=5 Gate"]
    H --> I["GitHub Pages<br/>main /docs"]
```

---

## Visual Audit Highlights

### 1. Stats NZ $k = 5$ Primary & Complementary Secondary Suppression
![Stats NZ Confidentiality Impact](assets/showcase/01_privacy_suppression_impact.png)

### 2. Robust Statistical Anomaly & NZ XRB Tier Audit
![Statistical Anomaly Detection Audit](assets/showcase/02_anomaly_detection_audit.png)

### 3. Dirty Data Standardisation & MAR vs. MCAR Missingness Diagnostics
![Cleaning and Missingness Diagnostics](assets/showcase/03_cleaning_missingness_audit.png)

---

## Privacy & Data Governance Design

Even when analysing publicly registered charities, responsible Aotearoa New Zealand data stewardship (aligned with the **Privacy Act 2020** and **Stats NZ confidentiality standards**) requires defence-in-depth:

1. **Strictly Read-Only Raw Zone (`data/raw/`):** Raw OData pulls are excluded in `.gitignore`, never overwritten if present, locked with `0444` file permissions, and logged with SHA-256 integrity checksums in `data/raw/manifest.json`.
2. **Upstream Schema Validation:** `R/01_fetch_data.R` inspects live OData `$metadata` before fetching, automatically bypassing a known Charities Services server-side `Int32`/`Double` casting defect on `ServiceTradingIncome` via explicit `$select` projections.
3. **Allow-Listed Public Outputs (`data/processed/`):** Direct and indirect PII (`Name`, `CharityEmailAddress`, `Telephone`, `Fax`, street/postal lines, `CertifyingOfficerName`, `Approvedby_*`, `NZBNNumber`, and raw register numbers) are stripped prior to export.
4. **Secret-Salted SHA-256 Pseudonymisation:** Register IDs are hashed with `HASH_SALT` loaded from environment variables (`.env` is strictly gitignored). `R/03_deidentify_privacy.R` fails loudly if `HASH_SALT` is missing, weak, or left as a placeholder.
5. **Primary + Complementary Secondary Suppression ($k = 5$):** Any `Region × MainSector × RevenueBand` cell with $1 \le n < 5$ receives primary suppression (`NA` / `"Suppressed"`). An iterative solver then suppresses the next-smallest cell in any marginal slice containing exactly one suppressed cell so small community charities cannot be re-identified by subtraction.
6. **Automated Zero-Leak CI Gate (`tests/test_pipeline.R`):** Scans every CSV/JSON in `data/processed/` and visible rendered text in `docs/index.html` for email addresses, NZ phone patterns, and raw register numbers, while mathematically verifying primary-key uniqueness, non-suppressed total conservation, and zero small-cell disclosures.

---

## Public Data Dictionary (`data/processed/`)

### `charities_anonymised.csv` & `sample_preview_anonymised.csv`
| Column | Type | Description |
| :--- | :--- | :--- |
| `charity_pseudo_id` | string | Salted SHA-256 pseudonymised primary key (`NZCH_<24-hex>`) |
| `return_year` | integer | Financial year ended (`YYYY`) |
| `registration_status` | string | Harmonised status (`Registered`, `Deregistered`, `Unknown`) |
| `legal_structure` | string | Harmonised NZ charity structure (Charitable Trust, Incorporated Society, etc.) |
| `reporting_tier` | string | Declared NZ XRB reporting tier (`Tier1`–`Tier4`) |
| `nz_region` | string | Harmonised Stats NZ region (16 official regions + `Unspecified / Overseas`) |
| `main_sector` | string | Grouped sector; generalised to `Suppressed (k < 5 cell)` when cell is suppressed |
| `revenue_band` | string | Banded annual gross income (`$0 / Nil` through `$5M+`) |
| `donations_band` | string | Banded donations/koha (`$0 / Nil` through `$250,000+`) |
| `assets_band` | string | Banded total assets |
| `paid_staff_band` | string | Banded paid staff headcount (`0`, `1-4`, `5-19`, `20-99`, `100+`, `Unknown`) |
| `volunteer_band` | string | Banded weekly volunteers (`0`, `1-4`, `5-19`, `20-99`, `100+`, `Unknown`) |
| `cell_suppressed_flag` | logical | `TRUE` if the record's `Region × Sector × RevenueBand` cell was suppressed |
| `anomaly_flag_count` | integer | Count of triggered statistical/XRB anomaly rules (`0`–`5`) |
| `anomaly_severity` | string | `Clean (No Flags)`, `Single Flag (Review)`, or `Multi-Flag (High Priority)` |
| `primary_anomaly_type` | string | Highest-priority triggered audit rule label |

### `summary_region_sector_revenue_suppressed.csv`
| Column | Type | Description |
| :--- | :--- | :--- |
| `nz_region`, `main_sector`, `revenue_band` | string | Cross-tabulation dimensions |
| `suppression_reason` | string | `Published (k >= 5)`, `Primary (n < 5)`, or `Secondary (complementary)` |
| `is_suppressed` | logical | Confidentiality suppression indicator |
| `charity_count_published` | integer | Exact count when $k \ge 5$; `NA` when suppressed |
| `charity_count_display` | string | Display-safe count or `"Suppressed"` |
| `total_gross_income_published` | numeric | Aggregated NZD gross income (`NA` when suppressed) |
| `total_donations_published` | numeric | Aggregated NZD donations/koha (`NA` when suppressed) |
| `total_expenditure_published` | numeric | Aggregated NZD expenditure (`NA` when suppressed) |

---

## Repository Structure

```text
.
├── R/
│   ├── 01_fetch_data.R              # Live OData $metadata check + paginated read-only fetch
│   ├── 02_clean_standardise.R       # Standardisation, NZ regions/postcodes, linkage & MAR/MCAR
│   ├── 03_deidentify_privacy.R      # PII stripping, salted SHA-256, banding & k=5 suppression
│   ├── 04_anomaly_audit.R           # Robust MAD, XRB tier caps, quantile & YoY anomaly rules
│   └── 05_export_showcase_assets.R  # High-DPI 300-DPI PNG showcase charts
├── reports/
│   └── charity_data_audit.qmd       # Source Quarto audit report (embed-resources: true)
├── docs/
│   ├── index.html                   # Self-contained GitHub Pages landing report
│   └── outreach_snippets.md         # LinkedIn & NZ NFP skilled-volunteer outreach kit
├── assets/showcase/                 # High-DPI PNG visuals for README & LinkedIn Featured
├── data/
│   ├── raw/                         # Strictly read-only & gitignored (+ manifest.json)
│   ├── interim/                     # Intermediate cleaned files (gitignored)
│   └── processed/                   # Public-safe anonymised outputs + sample preview
├── tests/
│   └── test_pipeline.R              # Automated assertr + validate + testthat QA & PII gate
├── .github/workflows/
│   └── render-report.yml            # CI workflow to run pipeline, render report & run tests
├── .env.example                     # Secret template (copy to gitignored .env)
└── renv.lock                        # Reproducible R package lockfile
```

---

## Quickstart (Reproduce Locally)

```bash
# 1. Restore exact R package versions
Rscript -e "renv::restore()"

# 2. Configure your local secret salt (NEVER commit .env)
cp .env.example .env
# Edit .env and set HASH_SALT to output of: openssl rand -hex 32

# 3. Run the end-to-end pipeline
Rscript R/01_fetch_data.R
Rscript R/02_clean_standardise.R
Rscript R/03_deidentify_privacy.R
Rscript R/04_anomaly_audit.R
Rscript R/05_export_showcase_assets.R

# 4. Render self-contained HTML report to docs/index.html
(cd reports && quarto render charity_data_audit.qmd --output index.html)
mv reports/index.html docs/index.html

# 5. Run automated data quality & zero-PII-leak tests
Rscript tests/test_pipeline.R
```

---

## Deploy to GitHub Pages (3 Steps)

1. Push this repository to GitHub (`leonliu00718-cmyk/nz-charities-governance-pipeline`).
2. In your GitHub repository, go to **Settings → Pages → Build and deployment**.
3. Set **Source** to **Deploy from a branch**, choose **Branch: `main`** and folder **`/docs`**, and click **Save**. Your self-contained interactive report will be live within ~60 seconds at `https://leonliu00718-cmyk.github.io/nz-charities-governance-pipeline/`.

*(Optional: Add a repository secret named `HASH_SALT` under **Settings → Secrets and variables → Actions** to enable one-click refreshes via `.github/workflows/render-report.yml`.)*
