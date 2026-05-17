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

**The gap this fills:** Existing approaches to estimating inflation attention either (a) use aggregate time series to estimate the Kalman gain (e.g. Pfäuti 2023/2025), or (b) approximate attention via Google search volume. Neither allows disaggregation by sociodemographic group. The CES panel structure does, because many respondents remain in the survey for extended periods.

The paper estimates attention (γ, the Kalman gain) for each group using a steady-state Kalman filter framework, identified via the **Anderson-Hsiao (AH) IV estimator**. First-differencing removes individual fixed effects; the lagged level E_{t-6} instruments for the endogenous first-differenced lag E_{t-3} to remove Nickell bias. A bias-corrected estimator (γ*) further corrects for downward bias from instrument contamination (E_{t-6} enters the endogenous regressor with sign −1). Self-reported inflation attention from yearly CES topical modules is used as a cross-validation check.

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
| `wgt` | survey weight | not used in estimation |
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
- **Age:** 71+ (code 4) collapsed into 50+ (code 3) → **3 groups: 18–34, 35–49, 50+**
- **Education:** higher secondary (code 2) collapsed into secondary (code 1); higher education recoded 3→2 → **2 groups: secondary, higher**

For time-varying characteristics (age, income quintile), each respondent is assigned to the group they belonged to *most frequently* across their observed waves.

### Constructed variables (in `EA_analysis.R`)

**AH first-difference variables** (in `df_fd` / `df_ah`):
- `E_t` — 12m ahead yoy expectation converted to qoq via `bring_to_qoq(exp_infl_1y_pf)`, after winsorization
- `E_tm3`, `E_tm6` — `E_t` from exactly 3 and 6 months ago; obtained via join on exact wave numbers (not `dplyr::lag`) so gap individuals with valid t/t-3/t-6 triplets are not discarded
- `infl_tm1`, `infl_tm4` — qoq HICP at t-1 and t-4 (i.e., 3 months before t-1)
- `d_E_t = E_t - E_tm3` — LHS of AH FD equation
- `d_E_tm3 = E_tm3 - E_tm6` — endogenous regressor (instrumented by `E_tm6`)
- `d_infl_tm1 = infl_tm1 - infl_tm4` — exogenous regressor
- `exp_infl_5y_pf_tm3` — 5y expectation from 3 months ago; used to form `d_exp5y` in the 5y robustness check
- `wb_wgt` — within-bin ceteris paribus weight; NA for individuals in bins with insufficient overlap

**Rounding variables** (in `indiv_rounding`, from `df_udf`):
- `round_to_0_5` … `round_to_20` — binary indicators for grid multiples
- `hat_sigma_xi_sq` — individual-level rounding variance estimate, used for bias correction

---

## Model

Households update inflation expectations via a steady-state Kalman filter. The key parameter is **attention** γ (the Kalman gain). γ = 0 means full inattention; γ = 1 means full updating.

**Estimating equation (rearranged FD):**

$$\Delta_3 E_{i,t} = (\beta_1 - \beta_2)\,\Delta_3 E_{i,t-3} + \beta_2\,\Delta_3\pi_{t-1} + \Delta_3 u_{i,t}$$

with $c_1 = \beta_1 - \beta_2$, $c_2 = \beta_2$, so $\gamma = c_2/(c_1 + c_2)$.

$\Delta_3 E_{i,t-3}$ is endogenous (Nickell bias); $E_{i,t-6}$ instruments it (Anderson-Hsiao 1982). $\Delta_3\pi_{t-1}$ is exogenous because $\pi_{t-1}$ is already an explicit regressor. Estimation uses separate per-group IV regressions; cross-group covariances for Wald tests are zero by mutual exclusivity of groups combined with individual-level clustering.

**Bias correction (γ*):** E_{t-6} contains measurement error ξ_{t-6} which also enters d_E_{t-3} = E_{t-3} - E_{t-6} with sign −1, shrinking the first-stage denominator by σ²_ξ and biasing ĉ₁ upward (γ downward). Correction:

$$c_1^{\text{corr}} = \hat c_1^{IV} \cdot \frac{m_g}{m_g + \hat\sigma^2_{\xi,g}}$$

where $m_g = \widehat{\text{Cov}}_g(E_{t-6}, \Delta_3 E_{t-3})$ is computed from the data and $\hat\sigma^2_{\xi,g}$ from group-specific rounding propensities. SE propagates uncertainty from the 2SLS VCV, from $m_g$ (HC1 cluster-robust), and from $\hat\sigma^2_{\xi,g}$.

**Specifications estimated:**

| Label | Description |
|---|---|
| `attention` (baseline) | AH IV per group with CP weights; also produces bias-corrected γ* |
| `fe_comparison` | CS (levels OLS, common intercept) / GFE (levels OLS, group intercept) / AH IV |
| `5y robustness` | AH IV augmented with Δ₃exp5y as exogenous anchor |
| `self-reported attention` | Ordered logit on self-assessed attention (waves 44/56/68); group AMEs |

**Ceteris paribus weighting:** For each split (e.g. gender), individuals are placed in bins defined by the Cartesian product of the *other* three group characteristics. Within each bin, weights are assigned so that all groups contribute equal total weight. Bins with extreme weights (Tukey outer fence: ±3 IQR) are dropped; reported in `output/dropped_bins.tex`.

---

## Code structure

**Active code:**
```
code/
  00_master.R             # master script — sets global params, loads libraries, sources hf files
  EA_analysis.R           # data loading, AH dataset construction, sample filter, all analyses
  hf_Conduct_Analysis.R   # estimation and plotting functions (see below)
  hf_Make_Tex_Table.R     # all LaTeX table-writing functions
```

Note: `bring_to_qoq()` is defined directly in `EA_analysis.R` (not in a separate sourced file).

**Functions in `hf_Conduct_Analysis.R`:**
- `plot_panel_depth(core, df, output_path)` — histogram of respondent panel depth; `df` should be `df_fd` (all individuals with ≥1 AH obs) to show who is theoretically useable
- `att_by_compl_obs_group(data, output_path)` — AH γ estimates by raw-wave bin (9-11, 12-14, …, 24); data should be pre-capped at 18 AH obs
- `plot_obs_per_wave(df, output_path)` — bar chart of estimation-sample obs per wave by country
- `plot_attrition_by_split(df_comb, output_path, min_raw=7)` — attrition curves by group; solid = all individuals, dashed = those with ≥7 raw obs
- `conduct_rev_att(split, split_labels, data, struct_params)` — separate per-group AH IV; bias correction when `struct_params` provided; returns named result matrix
- `conduct_rev_att_fe_comp(split, split_labels, data)` — CS / GFE / AH IV comparison (all separate per group except CS which needs a common intercept and stays joint)
- `conduct_rev_att_fe_comp_cfe(split, split_labels, data)` — same + country FE in CS and GFE columns; AH unchanged (FD absorbs country FE)
- `conduct_self_rep_att(split, split_labels, data)` — ordered logit on self-assessed attention; group AMEs
- `conduct_rev_att_5y(split, split_labels, data)` — AH IV with Δ₃exp5y as additional exogenous anchor; separate per group

**Global parameters (set in `00_master.R`):**
- `winsor_lower = -40`, `winsor_upper = 60` — annual winsorization bounds for `exp_infl_1y_pf`
- `swing_threshold = 20` — max allowable |Δ₃E| within individual; individuals exceeding this are dropped entirely
- `input_data_path`, `base_output_path` — set in `00_master.R`

**AH sample filter (applied in `EA_analysis.R`):**
- `n_raw ≥ 9` (non-NA, winsorized, demog-complete observations from `ah_lookup`)
- `n_ah ≥ 3` (actual AH first-difference observations in `df_fd`; handles gap cases)
- No upper bound; individuals with >18 AH obs are capped at their **first 18 AH observations** (≈ first 24 raw waves) via `slice_head(n = 18)`
- Result: `df_ah`; the pre-filter full AH sample (all with ≥1 AH obs) is `df_fd_demog`

**Key intermediate objects:**
- `df_fd` — all valid AH first-difference observations before sample filter; built from `ah_lookup` via exact-wave joins
- `df_fd_demog` — `df_fd` plus demographics, `self_assessed_att`, `exp_infl_5y_pf`, `exp_infl_5y_pf_tm3`; used as "full pre-filter AH sample" for robustness checks
- `df_ah` — estimation sample: `df_fd_demog` filtered and capped
- `indiv_rounding` — individual-level rounding propensities and `hat_sigma_xi_sq`; used to build `struct_params` for the bias correction in each split

**Ignore these — not part of the active analysis:**
- `code/threshold_code/` — old threshold regression code
- `code/old_code/` — legacy scripts including the old within-pipeline (`old_code/within_pipeline/`)
- `code/dynare_model/` — Dynare model files, not used in the paper

All analyses run by sourcing `00_master.R` then `EA_analysis.R`.

---

## Output

All output written to `output/` (the path set as `base_output_path` in `00_master.R`):
- `revealed_attention.tex` — main AH IV table: γ and γ* per group per split, equality and trend test p-values
- `fe_comparison.tex` — CS / GFE / AH IV comparison across all splits
- `fe_comparison_cfe.tex` — same with country FE in CS and GFE columns
- `self_reported_attention.tex` — ordered logit results: β and AMEs for self-assessed attention
- `intercept_5y_robustness.tex` — AH IV + Δ₃exp5y anchor; fe-sample and full-sample variants
- `dropped_bins.tex` — bins dropped per split due to insufficient CP-weight overlap
- `panel_depth.png` — histogram of individual tenure (raw waves in core); blue = at least one AH obs
- `obs_per_wave.png` — estimation-sample obs per wave by country
- `att_by_compl_obs_group.png` — γ by raw-wave group (9-11, …, 24); robustness check
- `attrition_gender.png`, `attrition_age.png`, `attrition_quint.png`, `attrition_educ.png` — attrition curves by demographic split

Always check these files before assuming something is broken or unfinished.

---

## LaTeX paper

```
latex/contents/
  01_introduction.tex     # well-developed; covers literature, research question, paper outline
  02_model.tex            # nearly finished; Kalman filter framework, derivation of estimating equation
  03_data.tex             # nearly finished; CES description, sample construction, descriptive stats
  04_estimation.tex       # nearly finished; ceteris-paribus weighting, FE misspecification bias, AH IV, bias correction
  05_results.tex          # written; covers revealed attention and self-reported attention results
  06_discussion.tex       # partial; external validity written; interpretation, mechanisms, policy implications TODO; "literature XXXX" placeholder
  07_conclusion.tex       # empty — needs writing
  08_references.tex       # bibliography (biblatex / literature.bib)
  09_appendix.tex         # proofs, survey question wording, dropped bins table
  99_old_contents.tex     # archived old content — do not use
latex/main.tex            # root file that inputs all sections
latex/main.pdf            # compiled output
latex/settings.tex        # preamble / package settings
latex/notes_for_later/    # technical notes (anderson_hsiao.md, nickell_bias.md)
```
