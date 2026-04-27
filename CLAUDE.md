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

The paper estimates attention (γ, the Kalman gain) for each group using a steady-state Kalman filter framework. A bias-corrected estimator (γ_true) accounts for measurement error from survey rounding behaviour. Self-reported inflation attention from yearly CES modules is used as a cross-validation check.

**Remaining work:**
1. Investigate whether the Bracha & Tang methodology can be applied to the CES data.
2. Write up results, discussion, and conclusion sections in LaTeX.

**Purpose:** Masters thesis writing sample for PhD program applications (targeting ~autumn 2025). Secondary goal: low-tier journal publication if results are strong enough.

**Author:** Masters student in economics at University of Bonn, specializing in macroeconomics.

---

## Data

- **Source:** ECB Consumer Expectations Survey (CES), monthly, 2020–2025
- **Countries:** almost all EA countries (6 starting in 2020, the rest starting in 2022)
- **Files:** `input_data/ECB CES/`
  - `ecb.CES_data_{year}_monthly.en.csv` — monthly module (2020–2025)
  - `ecb.CES_data_background.en.csv` — background module (gender, education, financial literacy quiz)
  - `ecb.CES_modules_topical_cb.en.csv` — topical CB survey module; contains self-assessed inflation attention (`x8110` / `self_assessed_att`), available in waves 44, 56, 68
  - `cpi_data.csv` — Eurostat HICP, seasonally adjusted

### Key variable names (ECB CES codes)
| Variable | Code | Description |
|---|---|---|
| `a0010` | respondent ID | |
| `a0020` | country (DE/ES/FR/IT etc.) | |
| `a0030` | wave index (months since Jan 2020 + 1) | |
| `wgt` | survey weight | |
| `exp_infl_1y_pf` | `c1120` | 12-month ahead expected inflation (point forecast) |
| `exp_infl_3y_pf` | `c1220` | 3-year ahead expected inflation |
| `exp_infl_5y_pf` | `e2020` | 5-year ahead expected inflation (from wave 32) |
| `quint_var` | `b7040_quintile` | income quintile |
| `gender_var` | `a1020_prec` | gender |
| `age_var` | `a1010_age_prec` | age group |
| `educ_var` | `b2100_prec` | education level |
| `quiz_score` | derived from `b5020`–`b5050` | financial literacy (4 questions) |
| `self_assessed_att` | `x8110` | self-reported inflation attention (ordered 1–5, waves 44/56/68) |

### Constructed variables (in `EA_analysis.R`)
- `exp_infl` — 12m ahead yoy expectation converted to quarterly (qoq) rate via `bring_to_qoq()`
- `lag_exp_infl` — lagged quarterly expectation (3 waves back, only if exactly 3 months apart)
- `FE_tm1` — forecast error: `infl_tm1 - lag_exp_infl`
- `infl_t`, `infl_tm1` — current and lagged qoq HICP inflation (seasonally adjusted)
- `sd_infl_tm1` — rolling 3-month SD of lagged inflation (signal volatility)
- `infl_tm1_X_lag_exp_infl`, `infl_tm1_X_FE_tm1`, `sd_infl_tm1_X_FE_tm1` — interaction terms for linear-attention and SD-attention models
- All `_dm` suffix variables are individual-demeaned (within fixed effects)
- `round_to_0_5` … `round_to_20` — rounding propensity indicators for measurement error correction
- `sigma_tilde_pi_sq`, `sigma_tilde_fe_sq`, `cov_tilde_pi_tilde_fe`, `Delta` — moment identification variables for bias correction

---

## Model

Households update inflation expectations via a steady-state Kalman filter. The key parameter is **attention** γ — the weight placed on forecast errors vs. prior beliefs.

Three model specifications are estimated:

| Label | Description |
|---|---|
| `const attention` | Baseline: constant attention γ; estimated and bias-corrected (`gamma_true`) |
| `linear attention` | attention varies linearly with inflation `infl_tm1` |
| `self-reported attention` | ordered logit on self-assessed attention; group AMEs reported |

Revealed attention γ is derived as the ratio of regression coefficients. `gamma_true` is the bias-corrected version using group-specific rounding propensities to account for measurement error in survey responses.

A fixed-effects comparison table (`fe_comp`) documents cross-section, group-FE, and individual-FE specifications to validate the within-individual identification strategy.

---

## Code structure

**Active code:**
```
code/
  00_master.R             # master script — sets global params, loads libraries, sources all files
  EA_analysis.R           # data loading, cleaning, variable construction, and all analyses — RUN VIA MASTER
  hf_Conduct_Analysis.R   # core estimation functions: conduct_rev_att, conduct_rev_att_fe_comp, conduct_self_rep_att
  hf_Bring_to_QoQ.R       # converts yoy rate to qoq
  hf_Make_Tex_Table.R     # outputs LaTeX result tables
```

**Global parameters (set in `00_master.R`):**
- `winsor_lower = -40`, `winsor_upper = 60` — winsorization bounds for `exp_infl_1y_pf`
- `swing_threshold = 20` — max expectation swing between waves within individual
- `min_obs_fe = 12` — minimum complete observations per individual for FE estimation

**Ignore these — not part of the active analysis:**
- `code/threshold_code/` — old threshold regression code, superseded
- `code/old_code/` — legacy scripts, superseded

All analyses run by sourcing `00_master.R`. The object `core` (raw CES monthly data) is preserved across re-runs.

---

## Output

All output written directly to `output/`:
- `revealed_attention.tex` — main revealed attention results table
- `fe_comparison.tex` — cross-section vs. group-FE vs. individual-FE comparison
- `self_reported_attention.tex` — ordered logit results for self-assessed attention
- `descriptive_stat_for_estimation.tex` — observable moments and rounding propensities for bias correction
- `panel_depth.png` — histogram of respondent panel depth

Check these before assuming something is broken or unfinished.

---

## LaTeX paper

```
latex/contents/
  01_introduction.tex     # well-developed; covers literature, research question, paper outline
  02_model.tex            # nearly finished
  03_data.tex             # nearly finished
  04_estimation.tex       # nearly finished; includes bias correction and measurement error
  05_results.tex          # skeleton referencing output tables; needs writing
  06_discussion.tex       # minimal; external validity notes
  07_conclusion.tex       # empty
  08_references.tex       # bibliography (biblatex / literature.bib)
  09_appendix.tex         # proofs, survey question wording, threshold model results (old)
  99_old_contents.tex     # archived old content — do not use
latex/latex_output/main.*  # compiled output
```
