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

The paper estimates attention (γ, the Kalman gain) for each group using a steady-state Kalman filter framework. Identification relies purely on within-individual variation — individual fixed effects absorb persistent biases. A bias-corrected estimator (γ_true) further accounts for upward bias from survey rounding behaviour (measurement error). Self-reported inflation attention from yearly CES topical modules is used as a cross-validation check.

**Remaining work:**
- Write the conclusion section (`07_conclusion.tex`).
- Flesh out the discussion section (`06_discussion.tex`) beyond the current external validity notes — needs interpretation of results, comparison to related work, mechanisms, and policy implications. Currently contains a `literature XXXX` placeholder.

**Purpose:** writing sample for PhD program applications (targeting ~autumn 2026). Secondary goal: low-tier journal publication if results are strong enough.

**Author:** Masters student in economics at University of Bonn, specializing in macroeconomics.

---

## Data

- **Source:** ECB Consumer Expectations Survey (CES), monthly, 2020–2026
- **Countries:** Almost all EA countries (6 starting in 2020, the rest starting in 2022)
- **Files:** `input_data/ECB CES/`
  - `ecb.CES_data_{year}_monthly.en.csv` — monthly module, one file per year (2020–2026); loaded and row-bound in `EA_analysis.R`
  - `ecb.CES_data_background.en.csv` — background module; contains gender, education level, and financial literacy quiz answers
  - `ecb.CES_modules_topical_cb.en.csv` — topical Central Bank survey module; contains self-assessed inflation attention (`x8110` / `self_assessed_att`), available only in waves 44, 56, and 68
  - `prc_hicp_minr_page_linear_2_0.csv` — Eurostat HICP (monthly, all EA countries); seasonally adjusted in R using the `seasonal` package (X-13ARIMA-SEATS) before use

### Key variable names (ECB CES codes)
| Variable | Code | Description |
|---|---|---|
| `a0010` | respondent ID | persistent across waves |
| `a0020` | country (DE/ES/FR/IT etc.) | |
| `a0030` | wave index (months since Jan 2020 + 1) | |
| `wgt` | survey weight | not used in FE estimation |
| `exp_infl_1y_pf` | `c1120` | 12-month ahead expected inflation (point forecast); primary outcome |
| `exp_infl_3y_pf` | `c1220` | 3-year ahead expected inflation |
| `exp_infl_5y_pf` | `e2020` | 5-year ahead expected inflation (from wave 32) |
| `quint_var` | `b7040_quintile` | income quintile (1–5) |
| `gender_var` | `a1020_prec` | gender (factor) |
| `age_var` | `a1010_age_prec` | age group (collapsed to 3 groups, see below) |
| `educ_var` | `b2100_prec` | education level (collapsed to 2 groups, see below) |
| `quiz_score` | derived from `b5020`–`b5050` | financial literacy score (0–4 correct answers) |
| `self_assessed_att` | `x8110` | self-reported inflation attention (ordered 1–5, waves 44/56/68) |

### Group consolidation
The original CES categories are collapsed to reduce the number of bins in the ceteris-paribus weighting scheme (more bins → more dropped due to insufficient overlap):
- **Age:** original 4 categories; 71+ (code 4) is collapsed into 50+ (code 3) → **3 groups: 18–34, 35–49, 50+**
- **Education:** higher secondary (code 2) collapsed into secondary (code 1); higher education recoded from 3 → 2 → **2 groups: secondary, higher**

For time-varying characteristics (age, income quintile), each respondent is assigned to the group they belonged to *most frequently* across their observed waves.

### Constructed variables (in `EA_analysis.R`)
- `exp_infl` — 12m ahead yoy expectation converted to qoq rate via `bring_to_qoq()`; this is the main dependent variable
- `lag_exp_infl` — lagged quarterly expectation, taken 3 waves back **only if** the prior observation was exactly 3 months earlier (ensuring correct temporal alignment)
- `FE_tm1` — forecast error at t−1: `infl_tm1 - lag_exp_infl`; the key regressor for attention estimation
- `infl_t`, `infl_tm1` — current and once-lagged qoq HICP inflation (seasonally adjusted)
- `sd_infl_tm1` — rolling 3-month SD of lagged inflation, used as a signal-volatility measure
- `infl_tm1_X_lag_exp_infl`, `infl_tm1_X_FE_tm1`, `sd_infl_tm1_X_FE_tm1` — interaction terms (used internally in `conduct_rev_att`)
- All `_dm` suffix variables are individual-demeaned (manual within transformation for FE estimation)
- `wb_wgt` — within-bin ceteris paribus weight (see Estimation section below); assigned per individual per split; NA for individuals in bins with insufficient overlap
- `round_to_0_5` … `round_to_20` — binary indicators for whether a respondent's answer is a multiple of the given grid; used to estimate individual rounding propensities
- `sigma_tilde_pi_sq`, `sigma_tilde_fe_sq`, `cov_tilde_pi_tilde_fe`, `Delta` — individual-level moment identification variables for the bias correction (computed from demeaned variables)
- Corrected (exclusive) rounding propensities `corr_0_5`, `corr_1`, … `corr_20` are computed in the main split loop by differencing the nested rounding indicators (e.g. `corr_1 = round_to_1 - round_to_2 - round_to_5 + round_to_10`)

---

## Model

Households update inflation expectations via a steady-state Kalman filter. The key parameter is **attention** γ (the Kalman gain) — the weight placed on forecast errors relative to prior beliefs. γ = 0 means full inattention; γ = 1 means full updating.

**Specifications estimated:**

| Label | Description |
|---|---|
| `attention` (baseline) | Constant attention γ per group; estimated via individual-FE OLS; also produces bias-corrected `gamma_true` |
| `self-reported attention` | Ordered logit on self-assessed attention (waves 44/56/68); group AMEs relative to reference group reported |

Revealed attention γ is identified as the ratio β₂/β₁ from the regression of current expectation on lagged expectation and lagged forecast error. `gamma_true` corrects for the upward measurement error bias using group-specific exclusive rounding propensities (following Binder 2017) to back out the true signal and forecast error variances.

**Ceteris paribus weighting:** For each split (e.g. gender), individuals are placed in bins defined by the Cartesian product of the *other* three group characteristics. Within each bin, weights are assigned so that all groups contribute equal total weight — analogous to Coarsened Exact Matching (Iacus et al. 2012). Bins with extreme weights (Tukey outer fence: ±3 IQR) are dropped; the list of dropped bins per split is reported in `output/dropped_bins.tex`.

**FE comparison table (`fe_comparison.tex`):** Cross-section, group-FE, and individual-FE specifications are compared on the same estimation sample to demonstrate that cross-sectional estimates are severely downward biased due to persistent individual inflation biases, and that group-FE does not resolve this.

---

## Code structure

**Active code:**
```
code/
  00_master.R             # master script — sets global params, loads libraries, sources all files
  EA_analysis.R           # data loading, cleaning, variable construction, and all analyses — RUN VIA MASTER
  hf_Conduct_Analysis.R   # core estimation and plotting functions (see below)
  hf_Bring_to_QoQ.R       # converts yoy rate to qoq via geometric scaling
  hf_Make_Tex_Table.R     # all LaTeX table-writing functions (see below)
```

**Functions in `hf_Conduct_Analysis.R`:**
- `plot_panel_depth(core, df, output_path)` — histogram of respondent panel depth (obs per individual)
- `conduct_rev_att(split, split_labels, data, struct_params)` — estimates baseline and bias-corrected γ per group with within-bin weights; returns a named result matrix
- `conduct_rev_att_fe_comp(split, split_labels, data)` — estimates γ under cross-section, group-FE, and individual-FE specifications for comparison
- `conduct_self_rep_att(split, split_labels, data)` — ordered logit on self-assessed attention with within-bin weights; returns betas, SEs, and AMEs
- `att_by_compl_obs_group(data, output_path)` — sensitivity check: re-estimates γ separately for bins of individuals grouped by their number of complete observations (6–8, 9–11, …, 21+)
- `plot_obs_per_wave(df, output_path)` — bar plot of observation count per survey wave

**Functions in `hf_Make_Tex_Table.R`:**
- `make_rev_att_tex_table` — main revealed attention results table
- `make_moment_ident_tex_table` — observable moments and bias correction intermediates
- `make_self_rep_att_tex_table` — ordered logit self-reported attention results
- `make_rev_att_fe_comp_tex_table` — cross-section vs. group-FE vs. individual-FE comparison
- `make_dropped_bins_tex_table` — lists bins dropped due to insufficient overlap, per split

**Global parameters (set in `00_master.R`):**
- `winsor_lower = -40`, `winsor_upper = 60` — annual winsorization bounds for `exp_infl_1y_pf`
- `swing_threshold = 20` — max allowable expectation swing between consecutive waves within an individual (outlier filter)
- `min_obs_fe = 15` — minimum complete observations per individual required to enter FE estimation sample

**Ignore these — not part of the active analysis:**
- `code/threshold_code/` — old threshold regression code, superseded
- `code/old_code/` — legacy scripts, superseded
- `code/dynare_model/` — Dynare model files, not used in the paper

All analyses run by sourcing `00_master.R`.

---

## Output

All output written directly to `output/`:
- `revealed_attention.tex` — main revealed attention table: γ and γ_true per group per split, with equality and linear trend test p-values
- `fe_comparison.tex` — cross-section vs. group-FE vs. individual-FE comparison across all splits
- `self_reported_attention.tex` — ordered logit results: β and AMEs for self-assessed attention
- `descriptive_stat_for_estimation.tex` — observable moments (variances, covariances), exclusive rounding propensities, and identified structural parameters per group
- `dropped_bins.tex` — for each split, lists which covariate bins were dropped due to insufficient within-bin overlap (Tukey outer fence criterion)
- `panel_depth.png` — histogram of how many observations each respondent contributes
- `obs_per_wave.png` — bar chart of usable observations per survey wave
- `att_by_compl_obs_group.png` — γ estimates by complete-observation group (robustness check)
- `min_obs_sensitivity.png` — γ estimates as a function of the `min_obs_fe` threshold (robustness check)

Always check these files before assuming something is broken or unfinished.

---

## LaTeX paper

```
latex/contents/
  01_introduction.tex     # well-developed; covers literature, research question, paper outline
  02_model.tex            # nearly finished; Kalman filter framework, derivation of estimating equation
  03_data.tex             # nearly finished; CES description, sample construction, descriptive stats
  04_estimation.tex       # nearly finished; ceteris-paribus weighting, FE misspecification bias, measurement error correction
  05_results.tex          # written; covers revealed attention and self-reported attention results
  06_discussion.tex       # partial; external validity concerns are written; interpretation, mechanisms, policy implications still TODO; contains "literature XXXX" placeholder
  07_conclusion.tex       # empty — needs writing
  08_references.tex       # bibliography (biblatex / literature.bib)
  09_appendix.tex         # proofs, survey question wording, dropped bins table
  99_old_contents.tex     # archived old content — do not use
latex/main.tex            # root file that inputs all sections
latex/main.pdf            # compiled output
latex/settings.tex        # preamble / package settings
```
