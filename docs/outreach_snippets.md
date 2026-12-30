# LinkedIn & Skilled-Volunteer Outreach Kit

All metrics below are populated directly from the verified reproducible pipeline run (`6,000` live 2025–2026 NZ Charities Services filings, `81/81` automated QA, HTML integrity & zero-PII-leak tests passing).

> **Before sending:** Replace `[Recipient Name]`, `[Organisation Name]`, and `[Your Name]` with your actual details.

---

## 1. LinkedIn Connection Note (280 characters — fits 300-char limit)

```text
Kia ora [Name] — I’m an Auckland-based data analyst volunteering my R/analytics skills with NZ NFPs. I recently built an open, Stats NZ k>=5 compliant audit of 6,000 NZ charity filings (privacy de-identification + anomaly detection). Would love to connect and follow [Org]’s mahi!
```

*(Exact template length: 280 characters; trim a few words if `[Name]` / `[Org]` are long.)*

---

## 2. Skilled-Volunteer Outreach Message (For NZ NFP Evaluation / Data / Impact Leads)

**Subject / Opening (InMail or Follow-up Message):**

```text
Kia ora [Recipient Name],

Thanks for connecting! I really admire the work [Organisation Name] is doing in [brief specific programme/impact area].

I’m looking to contribute a few hours a week as a pro-bono data & evaluation volunteer for an Aotearoa NFP team — especially around turning messy programme spreadsheets, CRM exports, or funder returns into clean, reproducible reporting.

To show how I work (and how seriously I take client privacy), I built a public showcase using live NZ Charities Services open data (6,000 recent 2025–26 filings, $14.95B NZD audited):
https://leonliu00718-cmyk.github.io/nz-charities-governance-pipeline/

A quick note on my workflow:
- Strictly read-only on raw exports (never mutating source files).
- Automated cleaning, postcode/region standardisation, and MAR/MCAR missingness diagnostics in R.
- Privacy-by-design: direct PII stripped, salted SHA-256 pseudonymised IDs, and Stats NZ-style k>=5 primary + secondary cell suppression verified by automated zero-leak tests.
- Reproducible Quarto HTML reports that non-technical boards and funders can read in 30 seconds.

If [Organisation Name] has a messy dataset, evaluation report, or manual monthly reporting task you'd love automated — even a small scoping project — I’d be happy to chat for 15 minutes over Zoom or coffee in Auckland. No pressure at all!

Ngā mihi nui,
[Your Name]
```

---

## 3. LinkedIn Post Draft (Portfolio Launch & Skilled-Volunteer Availability)

```text
What happens when you run a privacy-first data governance audit on 6,000 live New Zealand charity filings?

I built an end-to-end, reproducible R + Quarto pipeline using open data from Ngā Ratonga Kaupapa Atawhai (NZ Charities Services) to tackle the exact problems Not-for-Profit data teams face every week: messy addresses, silent schema drift, small-cell privacy risk, and filing magnitude errors.

Key findings from 6,000 recent 2025–26 annual returns ($14.95B NZD gross income; 1,480 Auckland charities):

1. Real-world dirty data hides in plain sight
• 449 messy raw city/suburb strings harmonised into 16 official Stats NZ regions (+ Unspecified/Overseas)
• 202 truncated 3-digit NZ postcodes repaired with stripped leading zeros (bringing valid 4-digit coverage to 99.8%)
• 2,620 whitespace/encoding artifacts cleaned, 977 exact org duplicates removed during register linkage, and 87 fuzzy near-duplicate name pairs flagged
• Formal MAR vs. MCAR testing separated structural Tier-4 cash-basis balance-sheet omissions (41.0% missing, p < 0.001) from random sector gaps (5.7%)

2. Privacy-by-design aligned with Stats NZ confidentiality (k >= 5)
• 27 direct & indirect PII columns dropped via a strict allow-list, with register numbers replaced by salted SHA-256 pseudonymised IDs
• 754 of 1,108 Region × Sector × RevenueBand cells suppressed (738 primary n < 5 + 16 complementary secondary suppressions to block subtraction attacks)
• Protected 1,569 smaller community charities while preserving 64.5% ($9.64B NZD) of published sector revenue

3. Robust anomaly & NZ XRB tier screening
• Flagged 329 filings (5.48%) across 5 non-parametric & statutory rules — including 192 robust MAD tier revenue outliers and 80 filings exceeding NZ XRB reporting-tier expenditure caps (Tier 4 > $140k, Tier 3 > $5M, Tier 2 > $33M)
• Gated the entire build with 81 automated QA, HTML integrity & zero-PII-leak checks (assertr + validate + testthat)

Live interactive report (hosted on GitHub Pages):
https://leonliu00718-cmyk.github.io/nz-charities-governance-pipeline/

GitHub repo (reproducible via renv + Quarto):
https://github.com/leonliu00718-cmyk/nz-charities-governance-pipeline

I’m currently open to skilled-volunteer / pro-bono analytics collaborations with Aotearoa NZ charities and community evaluation teams — if your team is wrestling with messy data or manual impact reporting, feel free to DM me!

#NewZealand #Aotearoa #DataGovernance #RStats #Quarto #PrivacyByDesign #DataAnalytics #NotForProfit #SkilledVolunteering #OpenData
```
