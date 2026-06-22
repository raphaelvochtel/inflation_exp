# US Baseline Results (FRBNY SCE, 2013–2019)

## Setup

- **Data:** FRBNY SCE, blocks 1–2 only (June 2013 – December 2019); block 3 (2020+) excluded.
- **CPI:** US national CPI (BLS, seasonally adjusted via X-13ARIMA-SEATS), not regional.
- **AH sample construction:** identical to EA — winsorization (−40/+60 pp annual), qoq conversion, exact-wave joins for E_{t-3}/E_{t-6}/E_{t-9}, swing filter (|Δ₃E| ≤ 20), cap at 18 AH obs per individual.
- **Bin variance filter:** observations kept only if Q9_var is non-NA at the t-3 lag (Q9_var_tm3); Q9_var is the density variance (annual %²) pre-computed by FRBNY from the Q9 probabilistic bin question — the SCE analog of the ECB CES C1150/C1152 bin variance.

## Sample

| | |
|---|---|
| AH estimation sample | 14,923 obs, 6,557 individuals |
| Mean AH obs per individual | ≈ 2.3 |
| Mean Q9_var_tm3 | 10.61 (annual %²) |

The low obs-per-individual ratio reflects the SCE's ~12-month panel tenure: most respondents rotate out after a year, leaving only 2–4 useable AH observations per person.

## Population estimate (AH-IV, E_{t-9} instrument)

| Parameter | Estimate |
|---|---|
| c₁ | 0.5609 |
| c₂ | 0.0663 |
| γ (attention) | 0.1058 |
| ρ_π (persistence) | 0.6272 |
| First-stage F-stat | 108.4 |

Strong instrument (F > 100). γ ≈ 10.6% — US households update roughly a tenth of the expectation gap per quarter, comparable to EA population estimates.

## Why group estimation is not feasible with this sample

Beyond the CP-weighting cell problem, there is a more fundamental issue: with only ~2.3 AH observations per individual on average, splitting into groups (e.g. 5 income quintiles) leaves ~1,300 individuals with ~3,000 AH observations per group — too few to estimate c₁ and c₂ precisely via within-individual IV, and too little power to detect realistic cross-group differences in γ through Wald tests. The short SCE panel tenure is the binding constraint; the ECB CES panel runs up to 6 years, giving the EA sample far more within-individual variation to work with.
