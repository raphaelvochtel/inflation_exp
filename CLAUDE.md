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
- **Countries:** almost all EA countries (6 starting in 2020, the rest starting in 2022)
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
| `age_var` | ... | age |
| `educ_var` | `b2100_prec` | education level |

### Constructed variables (in `00_setup.R`)
- `exp_infl` — 12m ahead yoy expectation converted to quarterly (qoq) rate via `bring_to_qoq()`
- `lag_exp_infl` — lagged quarterly expectation (3 waves back, only if exactly 3 months apart)
- `FE_tm1` — forecast error: `infl_tm1 - lag_exp_infl`
- `infl_t`, `infl_tm1` — current and lagged qoq HICP inflation (seasonally adjusted)
- All `_dm` suffix variables are individual-demeaned (within fixed effects)

---

## Model

Households update inflation expectations via a steady-state Kalman filter. The key parameter is **attention** γ — the weight placed on forecast errors vs. prior beliefs.

two model specifications are estimated:

| Label | Description |
|---|---|
| `const attention` | Baseline: constant attention
| `linear attention` | attention can vary linearly with inflation itself

Attention is derived as γ = β₂/β₁ (or with inflation interaction for the 2nd model).

---

## Code structure

**Active code (EA analysis only):**
```
code/
  00_master.R             # master script — sources setup and runs all analyses
  00_setup_EA.R           # data loading, cleaning, variable construction — RUN FIRST
  hf_Conduct_Analysis.R   # core estimation functions (conduct_analysis, conduct_ordinal_analysis)
  hf_Weighted_Percentile.R     # weighted percentile helper
  hf_Interpolated_Percentile.R # interpolated percentile helper
  hf_Bring_to_QoQ.R            # converts yoy rate to qoq
  hf_Make_Tex_Table.R          # outputs LaTeX result tables
```

**Ignore these — not part of the active analysis:**
- `code/threshold_code/` — old threshold regression code, superseded
- `code/old_code/` — legacy scripts, superseded
- `code/00_setup_US.R` — US analysis abandoned: US SCE respondents are asked at most 9 times, not enough longitudinal variation for individual-level attention estimation

All scripts assume `00_setup_EA.R` has been sourced first. The object `core` (raw CES data) is preserved across re-runs with `rm(list=ls()[!(ls() %in% c("core"))])`.

---

## Output

Preliminary results already exist in `output/` — check these before assuming something is broken or unfinished.

All output written to `output/group_diffs` — preliminary group-difference result tables (attention estimates compared across demographic groups)

---

## LaTeX paper

```
latex/contents/
  01_introduction.tex     # mostly empty skeleton
  02_model.tex
  03_data.tex
  04_estimation.tex
  05_results.tex
  06_discussion.tex
  07_conclusion.tex
  08_references.tex
  09_appendix.tex
latex/latex_output/main.*  # compiled output
```

model, data and estimation almost finished
