# CLAUDE.md — inflation_exp

## Rules

- **Stay in the project directory.** Never operate outside `/Users/raphaelvochtel/Documents/inflation_exp/`.
- **Do not download anything from the internet** without explicitly asking the user first.
- **Do not delete files.**
- **Be thrifty with file reads.** The user is on a limited budget. Read what is necessary to answer the question — stop when the marginal value of reading another file is low. Do not explore the whole codebase speculatively at the start of each conversation.
- **Session logs:** At the end of each session, create a log file at `claude_logs/session_YYYY-MM-DD.md` summarising the key things discussed or changed. At the start of each new session, briefly skim the most recent log file to restore context. **The directory is `claude_logs/`, not `logs/`.**

---

## What this project is

An academic economics paper studying **heterogeneity in household inflation attention** across sociodemographic groups (gender, age, income quintile, education) using the ECB Consumer Expectations Survey (CES).

The core question: does attention to inflation — how strongly households update their expectations in response to new inflation data — differ systematically across demographic groups?

**The gap this fills:** Existing approaches to estimating inflation attention either (a) use aggregate time series to estimate the Kalman gain (e.g. Pfäuti 2023/2025), or (b) approximate attention via Google search volume. Neither allows disaggregation by sociodemographic group. The CES panel structure does, because many respondents remain in the survey for extended periods, enabling individual-level forecast error regressions.

The paper estimates attention (γ, the Kalman gain) for each group using a steady-state Kalman filter framework and, where data permit, tests for threshold effects (Hansen 1996) within groups.

**Remaining work:**
1. Investigate whether the Bracha & Tang methodology can be applied to the CES data.
2. Check whether attention estimates are consistent with self-reported inflation salience in the CES.
3. Write up the full paper in LaTeX.

**Purpose:** Masters thesis writing sample for PhD program applications (targeting ~autumn 2025). Secondary goal: low-tier journal publication if results are strong enough.

**Author:** Masters student in economics at University of Bonn, specializing in macroeconomics.

---

## Data

- **Source:** ECB Consumer Expectations Survey (CES), monthly, 2020–2025
- **Countries:** DE, ES, FR, IT (chosen for full 6-year coverage and large sample sizes)
- **Files:** `input_data/ECB CES/`
  - `ecb.CES_data_{year}_monthly.en.csv` — monthly module (2020–2025)
  - `ecb.CES_data_background.en.csv` — background module (gender, education, financial literacy quiz)
  - `cpi_data.csv` — Eurostat HICP, seasonally adjusted

### Key variable names (ECB CES codes)
| Variable | Code | Description |
|---|---|---|
| `a0010` | respondent ID | |
| `a0020` | country (DE/ES/FR/IT) | |
| `a0030` | wave index (months since Jan 2020 + 1) | |
| `wgt` | survey weight | |
| `exp_infl_1y_pf` | `c1120` | 12-month ahead expected inflation (point forecast) |
| `infl_past_pf` | `c1020` | perceived past inflation |
| `exp_infl_3y_pf` | `c1220` | 3-year ahead expected inflation |
| `exp_infl_5y_pf` | `e2020` | 5-year ahead expected inflation (from wave 32) |
| `quint_var` | `b7040_quintile` | income quintile |
| `gender_var` | `a1020_prec` | gender |
| `educ_var` | `b2100_prec` | education level |
| `quiz_score` | derived from b5020–b5050 | financial literacy score (4 questions) |

### Constructed variables (in `00_setup.R`)
- `exp_infl` — 12m ahead yoy expectation converted to quarterly (qoq) rate via `bring_to_qoq()`
- `lag_exp_infl` — lagged quarterly expectation (3 waves back, only if exactly 3 months apart)
- `FE_tm1` — forecast error: `infl_tm1 - lag_exp_infl`
- `infl_t`, `infl_tm1` — current and lagged qoq HICP inflation (seasonally adjusted)
- `sd_infl_tm1` — std dev of inflation over past 3 quarters
- All `_dm` suffix variables are individual-demeaned (within fixed effects)
- Winsorizing: `exp_infl_1y_pf` is winsorized at 2nd/98th percentile within country-wave

---

## Model

Households update inflation expectations via a steady-state Kalman filter. The key parameter is **attention** γ — the weight placed on forecast errors vs. prior beliefs.

Four model specifications are estimated:

| Label | Description |
|---|---|
| `0t` | Baseline: constant attention, one regime |
| `0t-wrch` | Within-regime-change: attention varies linearly with inflation level |
| `1t` | One threshold: attention jumps at π̄ (two regimes) |
| `1t-wrch` | One threshold + within-regime linear change |
| `2t` | Two thresholds (three regimes) |
| `2t-wrch` | Two thresholds + within-regime linear change |

Attention is derived as γ = β₂/β₁ (or with inflation interaction for wrch variants). Threshold is found by grid search over π̄ ∈ [−15%, 15%] (annual) minimizing SSR. Minimum 20% of observations required in each regime (both in survey data and in CPI time series).

Threshold confidence intervals use Hansen (1996) LR statistic with critical value 7.35 (95%).

Threshold test: Wild-Cluster-Bootstrap (B=500), null = no threshold, alternative = one threshold.

---

## Code structure

```
code/
  00_setup.R              # data loading, cleaning, variable construction — RUN FIRST
  01_country.R            # country-level analysis (DE, ES, FR, IT)
  02_gender.R             # heterogeneity by gender
  03_age.R                # heterogeneity by age
  04_quint.R              # heterogeneity by income quintile
  05_educ.R               # heterogeneity by education
  Inflation_Attention_Index.R  # rolling-window attention index (planned add-on: visualizes attention over time since γ is not directly observable)
  hf_Weighted_Percentile.R     # weighted percentile helper
  hf_Interpolated_Percentile.R # interpolated percentile helper
  hf_find_thresholds.R         # core threshold-search functions (find_1t, find_2t)
  hf_bring_to_qoq.R            # converts yoy rate to qoq
  hf_make_tex_table.R          # outputs LaTeX result tables
```

All scripts assume `00_setup.R` has been sourced first. The object `core` (raw CES data) is preserved across re-runs with `rm(list=ls()[!(ls() %in% c("core"))])`.

### Key parameters (set in `00_setup.R`)
- `countries` — c("DE", "ES", "FR", "IT")
- `pi_bars` — threshold grid: seq(-15, 15, by=0.1) annual rates
- `minimum_share_in_reg` — 0.2
- `crit_LR_95` — 7.35
- `B` — bootstrap repetitions (currently `NA` = bootstrap disabled to avoid auto-running; set to 500 to run). Takes ~5h for the country split alone. Bootstrap code is fully working in all split scripts.

---

## Output

Preliminary results already exist in `output/` — check these before assuming something is broken or unfinished.

All output written to `output/`, organized by split:
- `output/countries/` — country-level results
- `output/gender/`, `output/age/`, etc. — heterogeneity results
- `output/group_diffs/` — preliminary group-difference result tables (attention estimates compared across demographic groups)

Each folder contains: graphics (`.pdf`/`.png`), result tables (`.xlsx`), threshold estimates (`pi_bar_hats_1t.csv`, `pi_bar_hats_2t.csv`), bootstrap F-statistics.

---

## LaTeX paper

```
latex/contents/
  01_introduction.tex     # mostly empty skeleton
  02_model.tex            # most complete section
  03_data_and_estimation.tex
  04_country_results.tex
  05_group_results.tex
  06_discussion.tex
  07_conclusion.tex
  08_references.tex
  09_appendix.tex
latex/latex_output/main.*  # compiled output
```

---

## Key references

- **Pfäuti (2023)** — *The Inflation Attention Threshold and Inflation Surges* (arXiv:2308.09480) — primary methodological predecessor
- **Pfäuti (2025)** — *Inflation — Who Cares?*, JMCB — attention estimation framework
- **Hansen (1996)** — threshold regression methodology, bootstrap test, LR confidence intervals
- **Coibion & Gorodnichenko (2015)** — information rigidity framework, AER
