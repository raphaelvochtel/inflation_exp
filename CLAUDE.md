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

**The two core questions:**
1. **Does attention differ across groups?** How strongly do different types of households update their inflation expectations in response to new inflation data?
2. **Why does attention differ?** The rational-inattention microfoundation (Pfäuti 2023, Lemma 1) decomposes group differences in attention into two channels: (a) perceived inflation uncertainty σ²_π — groups with more volatile inflation environments find attention more valuable; (b) structural information costs λ̃ — groups for whom processing inflation information is costly will pay less attention even in volatile environments.

**The key formula** (Pfäuti 2023 Lemma 1, inverted):

$$\gamma^* = \max\!\left\{0,\;1 - \frac{\tilde\lambda}{2\rho_\pi^2\sigma_\pi^2}\right\}$$

so that $\tilde\lambda^g = (1-\gamma^g)\cdot 2(\rho_\pi^g)^2\cdot\sigma_\pi^{2,g}$.

Estimating $\hat\gamma^g$ and $\hat\rho_\pi^g$ from the AH-IV regression (see Model section) identifies all three structural quantities once $\sigma_\pi^{2,g}$ is pinned down. The paper identifies $\sigma_\pi^{2,g}$ directly from respondents' **probabilistic bin distributions** (C1150/C1152 questions): in steady state, the agent's predictive variance for next-period inflation equals the prior variance $\sigma_\pi^2$, so the bin variance is a direct proxy (see `latex/notes_for_later/identifying_sigma_pi_from_bins.md`).

**The gap this fills:** Existing approaches to estimating inflation attention either (a) use aggregate time series to estimate the Kalman gain (e.g. Pfäuti 2023/2025), or (b) approximate attention via Google search volume. Neither allows disaggregation by sociodemographic group or provides a structural decomposition into uncertainty vs. cost channels. The CES panel structure enables group-level estimation via the AH estimator, and the probabilistic bin questions enable group-level σ²_π measurement — together they allow the full decomposition.

**Remaining work:**
- Write the conclusion section (`07_conclusion.tex`).
- Flesh out the discussion section (`06_discussion.tex`) — needs interpretation of the σ²_π vs. λ̃ decomposition by group, comparison to related work, mechanisms, policy implications. Currently contains a `literature XXXX` placeholder.
- `05_results.tex` needs rewriting to describe the new two-table structure (iv9 = main, iv6 = comparison) and the σ²_π / λ̃ decomposition.
- Fill in the missing bias-formula equation in `04_estimation.tex` (lines 40–42 are a commented placeholder; the equation is $\text{plim}(\hat{c}_1^{AH}) = c_1 \cdot (m_g + \sigma_\xi^2)/m_g$).
- **Robustness check (not a replacement):** compute a group-level rounding-based uncertainty proxy (motivated by Binder 2017 and the "(Mis)measuring Uncertainty: Bunching in Probabilistic Expectations" critique of bin-based variance) alongside the bin-variance σ²_π^g, and check whether the two agree on the *ranking* of σ²_π across groups. The old individual-level rounding-propensity machinery (`indiv_rounding`, `hat_sigma_xi_sq` in `code/old_code/before_me_revolution/EA_analysis.R` lines 22-76) computed a measurement-error variance from digit preference in `c1120`, originally used for AH-IV bias correction (σ²_ξ), not as a σ²_π proxy — reusing it here is a reinterpretation, not a straight port, and should be flagged as such in the text. Rejected as an outright replacement: the "homogeneous loading" identification argument (that a common rounding→σ²_π mapping cancels in group log-differences) assumes away exactly the kind of group-correlated measurement heterogeneity (numeracy/education driving both bin-bunching and rounding) that motivates moving away from bins in the first place.

**Purpose:** writing sample for PhD program applications (targeting ~autumn 2026). Secondary goal: low-tier journal publication if results are strong enough.

**Author:** Masters student in economics at University of Bonn, specializing in macroeconomics.

---

## Data

- **Source:** ECB Consumer Expectations Survey (CES), monthly, 2020–2026
- **Countries:** Almost all EA countries (6 starting in 2020, the rest starting in 2022)
- **Files:** `input_data/ECB CES/`
  - `ecb.CES_data_{year}_monthly.en.csv` — monthly module, one file per year (2020–2026); loaded and row-bound in `EA_analysis.R`
  - `ecb.CES_data_background.en.csv` — background module; contains gender, education level, and financial literacy quiz answers
  - `prc_hicp_minr_page_linear_2_0.csv` — Eurostat HICP (monthly, the 11 CES countries); seasonally adjusted in R using the `seasonal` package (X-13ARIMA-SEATS) before use. DOI: https://doi.org/10.2908/PRC_HICP_MINR. **Customised dataset bookmark (for refreshing the vintage, user downloads manually):** https://ec.europa.eu/eurostat/databrowser/bookmark/b49f357e-dd11-4208-8e37-3533b38f236d?lang=en&createdAt=2026-10-23T08:41:13Z
  - Vintage 2026-10-23: CES waves 4–81 (Apr 2020–Sep 2026), HICP through 2026-09. Previous HICP vintage kept as `prc_hicp_minr_page_linear_2_0_old.csv`.

### Key variable names (ECB CES codes)
| Variable | Code | Description |
|---|---|---|
| `a0010` | respondent ID | persistent across waves |
| `a0020` | country (DE/ES/FR/IT etc.) | |
| `a0030` | wave index (months since Jan 2020 + 1) | |
| `wgt` | survey weight | not used in estimation |
| `exp_infl_1y_pf` | `c1120` | 12-month ahead expected inflation (point forecast); primary outcome |
| `exp_infl_3y_pf` | `c1220` | 3-year ahead expected inflation |
| `quint_var` | `b7040_quintile` | income quintile (1–5) |
| `gender_var` | `a1020_prec` | gender (factor) |
| `age_var` | `a1010_age_prec` | age group (collapsed to 3 groups, see below) |
| `educ_var` | `b2100_prec` | education level (collapsed to 2 groups, see below) |
| `quiz_score` | derived from `b5020`–`b5050` | financial literacy score (0–4 correct answers) |
| `c1150_1`–`c1150_8` | C1150_1–8 | probabilistic bin distribution, 8 bins (waves 1–30) |
| `c1152_1`–`c1152_10` | C1152_1–10 | probabilistic bin distribution, 10 bins (waves 31+) |

### Group consolidation
- **Age:** 71+ (code 4) collapsed into 50+ (code 3) → **3 groups: 18–34, 35–49, 50+**
- **Education:** higher secondary (code 2) collapsed into secondary (code 1); higher education recoded 3→2 → **2 groups: secondary, higher**

For time-varying characteristics (age, income quintile), each respondent is assigned to the group they belonged to *most frequently* across their observed waves.

### Constructed variables (in `EA_analysis.R`)

**AH first-difference variables** (in `df_fd` / `df_ah`):
- `E_t` — 12m ahead yoy expectation converted to qoq via `bring_to_qoq(exp_infl_1y_pf)`, after winsorization
- `E_tm3`, `E_tm6`, `E_tm9` — `E_t` from exactly 3, 6, and 9 months ago; obtained via join on exact wave numbers (not `dplyr::lag`) so gap individuals are not discarded
- `infl_tm1`, `infl_tm4` — qoq HICP at t-1 and t-4 (i.e., 3 months before t-1)
- `d_E_t = E_t - E_tm3` — LHS of AH FD equation
- `d_E_tm3 = E_tm3 - E_tm6` — endogenous regressor; instrumented by `E_tm9` (ME-free) or `E_tm6` (ME-contaminated)
- `d_infl_tm1 = infl_tm1 - infl_tm4` — exogenous regressor
- `wb_wgt` — within-bin ceteris paribus weight; NA for individuals in bins with insufficient overlap

**Sigma_pi^2 variables** (in `sigma_pi_sq_ind`):
- `sigma_pi_sq_i` — individual-level prior variance estimate: median over the individual's raw observations (i,t) in the AH-IV sample (waves t, t-3, t-6, t-9 of every retained AH obs) of the wave-level predictive variance `sigma_pi_sq_qoq` in `sigma_raw`. Wave-level variance = law-of-total-variance mixture of the bin probabilities (C1150 for waves ≤30, C1152 from wave 31, both used as is, no collapsing) with bracket locations/spreads replaced by pooled per-wave point-forecast moments (mean/variance; median/(IQR/1.349)² for the open brackets; cells with n < `n_min_bin` = 50 fall back to the midpoint with w²/12). All on the qoq scale (`bring_to_qoq` applied to the forecasts first). Helpers `bin_spec`, `assign_bracket`, `bin_cell_moments`, `bin_variance_mixture` in `hf_Conduct_Analysis.R`; see `latex/notes_for_later/predictive_uncertainty_pipeline.md`.

---

## Model

Households update inflation expectations via a steady-state Kalman filter. The key parameter is **attention** γ (the Kalman gain). γ = 0 means full inattention; γ = 1 means full updating.

**Estimating equation (rearranged FD):**

$$\Delta_3 E_{i,t} = (\beta_1 - \beta_2)\,\Delta_3 E_{i,t-3} + \beta_2\,\Delta_3\pi_{t-1} + \Delta_3 u_{i,t}$$

with $c_1 = \beta_1 - \beta_2$, $c_2 = \beta_2$, so:

$$\gamma = \frac{c_2}{c_1+c_2}, \qquad \rho_\pi = c_1+c_2$$

$\Delta_3 E_{i,t-3}$ is endogenous (Nickell bias); the primary instrument is $E_{i,t-9}$ (Anderson-Hsiao 1982, ME-free). E_{t-6} is also used as a second, ME-contaminated instrument for comparison (ξ_{t-6} enters d_E_{t-3} = E_{t-3}−E_{t-6} with sign −1, biasing ĉ₁ downward, γ upward). Estimation uses separate per-group IV regressions; cross-group covariances for Wald tests are zero by mutual exclusivity of groups combined with individual-level clustering.

**Structural decomposition:**

From the rational-inattention LQG optimum:

$$\tilde\lambda^g = (1-\gamma^g)\cdot 2(\rho_\pi^g)^2\cdot\sigma_\pi^{2,g} = 2\hat{c}_1^g(\hat{c}_1^g+\hat{c}_2^g)\cdot\hat\sigma_\pi^{2,g}$$

$\sigma_\pi^{2,g}$ is identified from unweighted group means of individual median predictive variances derived from the bin questions (C1150/C1152; see Sigma_pi^2 variables above; CP weights are no longer used). This separates two channels why groups differ in γ: groups with higher σ²_π face more volatile inflation (attention is more valuable, so lower λ̃ is needed to rationalize the same γ), while groups with higher λ̃ have genuinely higher information costs.

**Specifications estimated:**

Two IFE-IV regressions per group, on the same CP-reweighted sample:

| Table | Instrument | Residual bias |
|---|---|---|
| `revealed_attention_iv9.tex` | E_{t-9} | none (primary result) |
| `revealed_attention_iv6.tex` | E_{t-6} | ME contamination (ĉ₁ downward, γ upward) |

Both tables report: γ̂, ρ̂_π, σ̂²_π, λ̃̂, n, individuals — each with a Wald equality p-value across groups within each split.

**Ceteris paribus weighting:** For each split (e.g. gender), individuals are placed in bins defined by the Cartesian product of the *other* three group characteristics. Within each bin, weights are assigned so that all groups contribute equal total weight. Individuals in bins without full support across all groups are dropped (wb_wgt = NA).

---

## Code structure

**Active code:**
```
code/
  00_master.R             # package loading, global params, sources hf files
  EA_analysis.R           # data loading, AH dataset, sigma_pi_sq, all analyses
  hf_Conduct_Analysis.R   # estimation and plotting functions
  hf_Make_Tex_Table.R     # LaTeX table function
```

**Functions in `hf_Conduct_Analysis.R`:**
- `wald_test(H_fun, beta, V)` — utility; chi-squared Wald test via numDeriv::jacobian; also used directly in EA_analysis.R for lambda tests
- `plot_panel_depth(core, df, output_path)` — histogram of respondent panel depth; `df` should be `df_fd`
- `plot_obs_per_wave(df, split_var, var_labels, legend_title, split_name, output_path)` — bar chart of estimation-sample obs per wave, one file per split
- `plot_attrition_by_split(df_comb, split_var, var_labels, legend_title, split_name, output_path, ah_ids)` — attrition curves; solid = all individuals, dashed = AH estimation sample
- `conduct_rev_att(split, split_labels, data)` — runs IFE-IV with E_tm6 and E_tm9 per group on CP-reweighted sample; returns gamma, rho, SEs, Wald p-values, and raw betas/VCVs for downstream lambda computation

**Function in `hf_Make_Tex_Table.R`:**
- `make_revealed_attention_tex_table(results, instrument, caption, label, file, digits_coef)` — produces one .tex table; `instrument` = "iv9" or "iv6"; called twice in EA_analysis.R

**Global parameters (set in `00_master.R`):**
- `winsor_lower = -40`, `winsor_upper = 60` — annual winsorization bounds for `exp_infl_1y_pf`
- `swing_threshold = 20` — max allowable |Δ₃E| within individual; individuals exceeding this are dropped entirely
- `input_data_path`, `base_output_path` — set in `00_master.R`

**AH sample filter (applied in `EA_analysis.R`):**
- No minimum n_ah; all individuals appearing in `df_fd` are included
- No upper bound; individuals with >18 AH obs are capped at their **first 18 AH observations** (≈ first 24 raw waves) via `slice_head(n = 18)`
- Result: `df_ah`

**Key intermediate objects:**
- `df_fd` — all valid AH first-difference observations; built from `ah_lookup` via exact-wave joins
- `df_ah` — estimation sample: `df_fd` plus demographics, capped at 18 AH obs per individual
- `sigma_pi_sq_ind` — one row per individual: `sigma_pi_sq_i` (median predictive variance over the individual's AH-sample raw waves, qoq scale), `n_bin_obs`; `sigma_raw` — one row per raw observation with `sigma_pi_sq_qoq`, `mu_pi_ann`, `sd_pi_ann`; `sigma_ind_window(ids, lo, hi)` — same individual median restricted to a wave window
- `results` — accumulated results dataframe; one row per group; columns for both iv6 and iv9 quantities

**Ignore — not part of the active analysis:**
- `code/old_code/` — archived code; `before_decomp_revolution/` contains the pre-rewrite versions
- `code/dynare_model/` — Dynare model files, not used in the paper

All analyses run by sourcing `00_master.R` then `EA_analysis.R`.

---

## Output

All output written to `output/`:
- `revealed_attention_iv9.tex` — **main table**: γ̂, ρ̂_π, σ̂²_π, λ̃̂ with equality p-values; IFE-IV E_{t-9} (ME-free); all splits
- `revealed_attention_iv6.tex` — comparison table: same structure, IFE-IV E_{t-6} (ME-biased)
- `panel_depth.png` — histogram of individual tenure; blue = at least one AH obs
- `obs_per_wave_{split}.png` — estimation-sample obs per wave, one file per split (gender/age/quint/educ)
- `attrition_gender.png`, `attrition_age.png`, `attrition_quint.png`, `attrition_educ.png` — attrition curves by split

Always check output files before assuming something is broken or unfinished.

---

## LaTeX paper

```
latex/contents/
  01_introduction.tex     # well-developed; covers literature, research question, paper outline
  02_model.tex            # nearly finished; Kalman filter framework, estimating equation, decomposition formula
  03_data.tex             # nearly finished; CES description, sample construction, descriptive stats
  04_estimation.tex       # nearly finished; ceteris-paribus weighting, AH IV, bin-variance identification; missing: bias-formula equation at lines 40–42
  05_results.tex          # needs rewriting for new table structure (iv9 main table + decomposition)
  06_discussion.tex       # partial; external validity written; σ²_π vs λ̃ decomposition discussion TODO; "literature XXXX" placeholder
  07_conclusion.tex       # empty — needs writing
  08_references.tex       # bibliography (biblatex / literature.bib)
  09_appendix.tex         # proofs, survey question wording
  99_old_contents.tex     # archived old content — do not use
latex/main.tex            # root file
latex/main.pdf            # compiled output
latex/settings.tex        # preamble / package settings
latex/notes_for_later/    # technical notes including identifying_sigma_pi_from_bins.md (key reference for the decomposition implementation)
```
