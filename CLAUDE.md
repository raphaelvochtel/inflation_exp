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
- `04_estimation.tex`: stacked model and group-difference test are written (2026-10-26, not compiled); the λ̃ SE formula in the second subsection still uses the old notation without group superscripts.
- Fill in the missing bias-formula equation in `04_estimation.tex` (lines 40–42 are a commented placeholder; the equation is $\text{plim}(\hat{c}_1^{AH}) = c_1 \cdot (m_g + \sigma_\xi^2)/m_g$).
- **Robustness check (not a replacement):** compute a group-level rounding-based uncertainty proxy (motivated by Binder 2017 and the "(Mis)measuring Uncertainty: Bunching in Probabilistic Expectations" critique of bin-based variance) alongside the bin-variance σ²_π^g, and check whether the two agree on the *ranking* of σ²_π across groups. The old individual-level rounding-propensity machinery (`indiv_rounding`, `hat_sigma_xi_sq` in `code/old_code/before_me_revolution/EA_analysis.R` lines 22-76, now only in git history; the logic is ported into `compute_rounding_sigma.R`) computed a measurement-error variance from digit preference in `c1120`, originally used for AH-IV bias correction (σ²_ξ), not as a σ²_π proxy — reusing it here is a reinterpretation, not a straight port, and should be flagged as such in the text. Rejected as an outright replacement: the "homogeneous loading" identification argument (that a common rounding→σ²_π mapping cancels in group log-differences) assumes away exactly the kind of group-correlated measurement heterogeneity (numeracy/education driving both bin-bunching and rounding) that motivates moving away from bins in the first place.
- **Robustness: selection into high survey tenure (to do, robustness section).** Goal: show that the obvious selection of long-tenure respondents is harmless for the research question, i.e. that the *changes in updating behaviour (γ, ρ) over progressing tenure are homogeneous across groups*. Open: whether citing Gautier & Montornès (2025, BdF WP 1007) is enough. As cited in `06_discussion.tex` they document a tenure effect on the *level* of stated expectations (lower relative to own first answer); whether they show it homogeneous across demographic groups, and whether they say anything about updating/responsiveness, is unchecked (their PDF is not in the project). A homogeneous level effect would not by itself imply homogeneous γ changes; own check would be group gaps in γ̂ in early- vs late-tenure subsamples (tenure interaction) plus the existing group-specific log-tenure control.
- **Possibly drop the γ-difference plots** (`gamma_differences_<kind>.png`, `plot_gamma_differences_joint()`; user, 2026-10-26: might drop them).
- **Cut the notes under the results tables to one or two bare-minimum sentences** (`note_common` / `note_iv9` etc. in `03_assemble.R` and the extra sentence in `write_joint_tables()`; user, 2026-10-26: the current text is unnecessary).
- **Stale appendix inputs (commented out in `09_appendix.tex` on 2026-10-26, because the files are not produced by the current pipeline; `main.tex` does not compile with them active).** (a) Windows γ-difference plot (`gamma_differences_windows_combined.png`, label `fig:decomp_attention_differences_across_time`): `03_assemble.R` writes only *tables* for the windows (rebuild decision: EA and US windows cover different calendar periods); `plot_gamma_differences_joint()` should accept the window estimates directly (untested). The commented caption still describes the old left/right panels and the old EA window periods and needs adapting. (b) Rounding-propensities table (`rounding_propensities.tex`, label `tab:rounding_propensities`): `rounding_props_by_group()` already fills `res_EA/res_US$robust$rounding$props`, but no table writer was ported (old `make_rounding_prop_tex_table` in git history: `git show 624d3e3:code/old_code/before_restructure_2026-10/hf_Make_Tex_Table.R`; it needs an EA | US layout). To do: add both to `03_assemble.R`, re-run, uncomment the blocks. Until then `06_discussion.tex` cites both labels (shows "??"; its sample-split numbers are also from the old pipeline).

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
| `age_var` | `a1010_age_prec` | age group (4 groups, see below) |
| `educ_var` | `b2100_prec` | education level (3 groups, see below) |
| `quiz_score` | derived from `b5020`–`b5050` | financial literacy score (0–4 correct answers) |
| `c1150_1`–`c1150_8` | C1150_1–8 | probabilistic bin distribution, 8 bins (waves 1–30) |
| `c1152_1`–`c1152_10` | C1152_1–10 | probabilistic bin distribution, 10 bins (waves 31+) |

### Groups (EA)
No collapsing is applied (the earlier 3-age / 2-education consolidation was dropped together with the within-bin weighting; verified against `EA_analysis.R` and `output/EA/desc_stats.tex` on 2026-10-23):
- **Gender:** 2 groups (1 = male, 2 = female)
- **Age:** **4 groups: 18–34, 35–49, 50–70, 71+**
- **Income:** 5 quintiles
- **Education:** **3 groups: lower secondary, higher secondary, higher**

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

$\Delta_3 E_{i,t-3}$ is endogenous (Nickell bias); the primary instrument is $E_{i,t-9}$ (Anderson-Hsiao 1982, ME-free). E_{t-6} is also used as a second, ME-contaminated instrument for comparison (ξ_{t-6} enters d_E_{t-3} = E_{t-3}−E_{t-6} with sign −1, biasing ĉ₁ downward, γ upward). Estimation: the population (and the country/region cells) are single IV regressions (`estimate_cell()`); **the two groups of every binary split are estimated jointly in ONE stacked, fully interacted IV regression without intercepts** (`estimate_stacked()`, since 2026-10-26: `d_E_t ~ 0 + P_g1 + P_g2 | E_g1 + E_g2 ~ 0 + Z_g1 + Z_g2`, every term times the group dummy, controls interacted too; same point estimates and within-group covariance blocks as two separate regressions, verified to ~1e-14 / 1e-7, plus the cross-group covariance; F = `fitstat(m, "ivwald")` stat of the group's own instrument, identical to the separate-regression F). SEs clustered two-way by individual and by the column `cl_wave` (since 2026-10-26; **EA: country-wave cell** (639 cells, 69 waves x 11 countries; user decision 2026-10-26, assumes independence across countries within a wave; plain wave clustering gives SEs 1.5x (γ) to 1.9x (ĉ₁, ρ) larger and is the more conservative alternative, to be shown as sensitivity); **US: wave** (140 waves, national CPI); the group estimates are correlated through common wave shocks, EA ~0.9 under wave clustering). γ, ρ, λ̃ SEs by the delta method from the clustered cov(ĉ₁, ĉ₂), for λ̃ the delta method also adds the variance of σ̂² (SE from the bootstrap below), with zero covariance between σ̂² and (ĉ₁, ĉ₂) assumed (changed 2026-10-26; before: σ̂² treated as a constant). **SEs of the σ̂² group means (since 2026-10-26, trial, `sigma_pigeonhole()`):** two-way pigeonhole bootstrap (respondents × EA country-wave cells / US waves, `B_sigma` = 1000 draws, point estimate unchanged = mean of individual medians; the same bootstrap gives the SE of group differences, `se_d_sigma` and `p_sigma` in `$tests`); EA population SE 0.007 (naive) → 0.014, group SEs 1.4–1.7x naive, US population 0.016 → 0.026; country/region table and rounding stand-in keep the naive SE; revert with `sigma_se <- "naive"` in the master. The first-stage F in the tables is the cluster-robust Wald F (`fitstat(m, "ivwald")`; the classical "ivf" was 1,652 EA / 205 US for the population, the cluster-robust one is 73.7 (EA, country-wave clustering; 19.1 with plain wave clustering) / 45.7 (US); EA group cells 36.4–84.8, US 14.7–35.4: weak-instrument concern for iv9 only in a few US cells). **Group-difference tests (since 2026-10-26, `estimate_spec()$tests`):** p-values (two-sided, normal) only for the four variables of interest γ, ρ, σ², λ̃ (user decision; no tests for ĉ₁, ĉ₂, only the differences `d_c1`, `d_c2`). SE of the difference by the delta method on the joint 6 x 6 covariance matrix blockdiag(4 x 4 clustered vcov of (ĉ₁¹, ĉ₂¹, ĉ₁², ĉ₂²) from the stacked fit, 2 x 2 covariance of the two σ̂² group means from the pigeonhole bootstrap draws (naive: diagonal)); zero covariance between σ̂² and the IV coefficients assumed. The zero-cross-covariance shortcut would be wrong (group estimates are positively correlated through common shocks, EA gender ĉ₁ 0.81 / ĉ₂ 0.85 under country-wave clustering; independence SE of d_γ 2.3x too large, conservative) and is not used.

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

Both tables report: γ̂, ρ̂_π, σ̂²_π, λ̃̂, n, individuals (population tables: no p-values). The split tables (gender, age, income, education) have, since 2026-10-26, a "$p$-value" column after the two EA group columns and after the two US group columns (test of equal group estimates, only in the rows γ, ρ, σ², λ̃; `make_joint_tex_table(..., pvals = )`, `write_joint_tables(..., tests_ea, tests_us)`), and an extra last column "Direction agreement" (since 2026-10-26): Y if EA and US rank the two groups in the same direction (sign of group 1 - group 2, unrounded point estimates), only in the rows γ, ρ, σ², λ̃.

**Ceteris paribus weighting:** For each split (e.g. gender), individuals are placed in bins defined by the Cartesian product of the *other* three group characteristics. Within each bin, weights are assigned so that all groups contribute equal total weight. Individuals in bins without full support across all groups are dropped (wb_wgt = NA).

---

## Code structure

Rebuilt on 2026-10-25 (one joint pipeline). The previous pipeline, the older archives (`code/old_code/`, `code/threshold_code/`) and the rebuild plan `code/PLAN.md` (decisions, result-object schema, helper inventory) were removed from the working tree afterwards; they live in git history (commit 624d3e3, e.g. `git show 624d3e3:code/PLAN.md`).

```
code/
  00_master.R        # session set-up, packages, helper sourcing, paths, global parameters, ADJUSTABLE time windows (tw_ea, tw_us); sources 01_EA.R and 02_US.R
  01_EA.R            # ECB CES: data -> AH sample -> sigma_pi^2 -> diagnostics + descriptive stats -> estimation -> robustness -> `res_EA`
  02_US.R            # FRBNY SCE: same flow -> `res_US`
  03_assemble.R      # joint EA | US tables (5 per spec: population, gender, age, income, education; last row = sample period), gamma-difference plots (high - low, EA above US), joint desc stats, built from res_EA and res_US
  helper_functions/  # one function (or constants block) per file: build_ah_sample.R, compute_sigma_ind.R, estimate_spec.R, ...
```
Run everything with `source("code/00_master.R")` (switches `run_EA`, `run_US`, `save_results` at the top of the master; ~6 min). Raw data `core` / `core_us` are cached in the session across master runs. Results stay in the session as `res_EA` / `res_US` (no saving unless `save_results <- TRUE`). **All outputs go directly into `output/`** (`out_dir`): `EA_*` / `US_*` diagnostic plots (panel depth, obs per wave, attrition; no bin-variance plots) from the survey scripts (their descriptive stats stay in `res_*$desc`; the only desc table is the joint `desc_stats.tex`); `tab_<kind>_<population|gender|age|quint|educ>.tex`, `tab_unit.tex`, `gamma_differences_<kind>.png`, joint `desc_stats.tex` (sample: AH-sample respondents, respondent-waves entering the regressions with a valid bin answer, not the raw surveys) from the assemble step (kinds: main = iv9, iv6 = same-sample E_tm6, tenure, rounding, window_<name>; no plots for windows). **Tables / plots of `output/EA|US` from before 2026-10-25 are stale.**

**Main specification:** iv9 (E_{t-9}) with **binary splits** — gender male/female, age <50 / 50+, income below/above the median (stochastic assignment: EA = middle quintile, US = median-straddling bracket, seed `inc_seed`), education no college / college. Group codes 1/2, labels in `binary_labels`.

**Robustness (all on the same sample):** "false" iv6 (E_{t-6} on the iv9 sample, ME diagnostic), country (EA: DE, IT, FR, ES, rest) / region (US) population estimates, tenure control, rounding-based σ² stand-in, time windows (defined in the master as calendar months of the dependent observation; `NA` = open end). No full 4/5/3-group set, no regional CPI, no seed check in the pipeline (state in one sentence that results are robust to the income seed once tested).

**Result objects** (`res_EA`, `res_US`): `meta`, `main` (`$est` long data frame by spec ∈ {iv9, iv6} × split ∈ {population, gender, age, quint, educ} × group with c1, c2, SEs, cov(c1,c2), γ, ρ, F, σ², λ̃, n; `$tests` group-1 minus group-2 differences and p-values), `desc`, `sigma`, `robust` (`unit`, `tenure`, `rounding`, `windows`). Full schema: section 4 of `git show 624d3e3:code/PLAN.md`.

**Global parameters (`00_master.R`):** `lob = -40`, `upb = 60` (annual winsorization bounds of the point forecast), `swt = 20` (individuals with any |Δ₃E| above it, qoq, are dropped entirely), `n_min_bin = 50`, `max_raw_ea = 24` / `max_raw_us = 12` (cap on raw observations = survey rows per respondent: only the first 24 / 12 rows of a respondent exist for the analysis; applied where `tenure` is created in `01_EA.R` / `02_US.R`, so the swing filter, group assignment, σ² and rounding stand-in all see the capped panel; replaced on 2026-10-25 the earlier cap of 18 AH observations, which did not bound raw observations), `inc_seed = 42`.

**AH sample (`build_ah_sample()`):** exact-wave lags t-3, t-6, t-9 (no `dplyr::lag`), swing filter, observation requires E_{t-9}; no minimum number of observations per individual; raw-observation cap (first 24 EA / 12 US survey rows per respondent) applied upstream, so at most 15 (EA) / 3 (US) AH observations per individual when waves are consecutive. Estimating equation, γ, ρ, λ̃ and σ² definitions as in the Model section; SEs clustered by individual and country-wave (EA) / wave (US).

**Ignore — not part of the active analysis:**
- the previous pipeline (4-group tables, `hf_*.R`, test scripts), `code/old_code/` and `code/threshold_code/` are no longer in the working tree (git history, commit 624d3e3)
- `code/dynare_model/` — Dynare model files, not used in the paper


---

## US extension (FRBNY Survey of Consumer Expectations) — in progress

**Note (2026-10-25): the US code now lives in `code/02_US.R` + `code/helper_functions/` (iv9 main, binary splits, national CPI only). The material below on the 4-group / quintile tables, regional CPI, seed check and test scripts describes the previous pipeline (git history, commit 624d3e3: `code/US/US_analysis.R`); the data facts (variable mapping, panel structure, demographics, σ²_π, region assignment) still apply.** Parallel to the EA pipeline, same sample requirements (winsorization bounds, swing filter, exact-wave lags t-3/t-6/t-9, cap at 18 AH obs). Status (2026-10-23): **the whole EA procedure is ported** — σ²_π from bins, descriptive stats, population + per-group AH-IV (iv9 main, iv6), λ̃, tables, γ-difference plots, and the robustness checks (region instead of country, tenure, rounding stand-in, time windows). **All four splits are built, including income (see below).** `US_analysis.R` was assembled from the EA sections with guarded replacements, so EA and US stay line-by-line comparable; US-specific lines: loading/background/CPI, `bin_spec_us`, groups, region robustness, window cut.

- **Data** (`input_data/FED SCE/`): four non-overlapping xlsx files (Jun 2013–Oct 2025, 186,660 obs, 24,592 respondents), read with `readxl` (header row = row 2, `skip = 1`; ~25 s).
- **CPI = national since 2026-10-24** (`us_cpi <- "national"`, the default; FRED CPIAUCSL in `cpi_data_US.csv`, already seasonally adjusted by BLS, the same series for every household; Oct 2025 is missing at the source, so 3-month changes ending Oct 2025 / Jan 2026 are NA, nothing the SCE sample uses). Reason for the switch (diagnostic in `US_test.R`, identical samples): the regional series cut ĉ₂ by 40–50% and lowered its t-stat (iv9 population 1.6 vs. 2.6) while shrinking its SE by only ~15%; ĉ₁ and ρ̂ do not depend on the CPI choice. This is a post-hoc choice made after seeing results: disclose it, and keep the regional version as a robustness check (set `us_cpi <- "regional"` before sourcing `US_analysis.R` to reproduce the runs up to 2026-10-23). **Regional version** (BLS CPI-U all items by Census region, `cpi_data_{Northeast,Midwest,South,West}.csv`, not seasonally adjusted, 1996-01 to 2026-09). Seasonally adjusted in R with X-13 (`seas()`, default settings) on the data from 1996-01 on, exactly as the HICP in EA; then qoq-style `infl_t` / `infl_tm1` as in EA. Oct 2025 is missing at the source in all four series: `seas(..., na.action = na.x13)` estimates the factors with it treated as missing, and the adjusted value is set back to NA (affects only 3-month changes ending Oct 2025 and Jan 2026, nothing the SCE sample uses). The regional-vs-national diagnostic is in `code/US/US_test.R` (needs `us_cpi <- "regional"`).
- **Region assignment (`a0020`, household level):** the `_REGION_CAT` a respondent reports in all of their waves. **Respondents reporting more than one region (movers: 165 of 24,592 = 0.67%) or none (2) are dropped from the US sample altogether** (user decision, 2026-10-23; before the drop, 120 of the AH individuals / 287 AH obs were movers, and only 0.36% of AH obs had a reported region at t or t-3 that differed from the modal one, with corr 0.9997 between the two versions of `d_infl_tm1`). Resulting AH sample: **31,078 obs / 12,469 individuals** (AH obs per individual: 1: 2,103 / 2: 2,903 / 3: 6,777 / 4: 603 / 5+: 83). 15.9% of the variance of `d_infl_tm1` is cross-regional within a wave. Regional X-13 3-month inflation vs. national: corr 0.86 (Northeast) to 0.98 (South), mean abs diff 0.15–0.25 pp (printed by `US_analysis.R`, regional CPI only). With the national default the region is only used for the region robustness; the mover drop is kept so the sample is unchanged (re-including movers would be a separate decision).
- **Variable mapping:** `a0010` = `userid`; `a0030` = months since Jun 2013 + 1 (wave 1 = Jun 2013); `exp_infl_1y_pf` = `Q8v2part2` (signed: deflation answers are negative); `tenure` = row number within respondent (the SCE's own `tenure` column is not used).
- **Panel structure:** respondents are rotated out after 12 months, but 774 of 24,592 (3.1%) have 13–16 rows (the SCE kept some entry cohorts an extra month: entry Oct–Dec 2019, Jul–Aug 2021, Apr–May 2022, Mar–Oct 2024; mostly uninterrupted participants, demographics like everyone else). Since 2026-10-25 only the first 12 rows of a respondent are used (`max_raw_us`), so an individual has at most 3 AH obs (t = months 10–12). The "attrition" curves show the rotating-panel design (drop at tenure 12), not only non-response.
- **Demographics are asked once, at entry** (Q32 age, Q33 gender, Q36 education) and sit in the respondent's first row only; they are carried over to all waves.
- **Groups (US):** gender 2 (Q33; coding 1 = female, 2 = male is *inferred* from the inflation-expectations gap, not from the codebook — recoded to the EA convention 1 = male, 2 = female); age 4 groups as in EA (exact age Q32 at entry; values < 18 or > 110 → NA); education 3 groups from the NY Fed's `_EDU_CAT` (labels "HS or less" / "some college" incl. associate / "college" = BA or more; reference group in the γ-difference plots = some college); income quintiles Q1–Q5 (Q1 = lowest) built from `Q47` (see next bullet).
- **Income quintiles (US):** household income `Q47` is reported in 11 brackets (<10k, 10–20k, …, 100–150k, 150–200k, 200k+), asked once at entry (24,350 of 24,592 respondents). `_HH_INC_CAT` (3 groups: <50k / 50–100k / >100k) is the NY Fed's collapse of these. Exact quintiles do not exist, so (user decision 2026-10-23, `assign_income_quintiles()` in `US_analysis.R`): each respondent is placed among the entrants of a **trailing 12-month window** (entry waves m-11..m; wave 1 also holds the stock of Jun 2013 panelists), the window's bracket distribution is cut at 20/40/60/80%, and respondents in the bracket straddling a cut are **randomly assigned to the adjacent quintiles** in the proportions that give each quintile 20% (seed `inc_seed`, default 42; set `inc_seed` before sourcing `US_analysis.R` to change it). Window members = all respondents with a bracket, not only the AH sample. The window removes the nominal drift of the fixed brackets. Realized shares Q1..Q5: 20.3 / 19.6 / 19.9 / 20.0 / 20.3%; 48% of respondents sit in a straddling bracket (randomly assigned); expected share ending up one quintile away from their true quintile ≈ 16% on average (max 22% across windows; never more than one quintile off because no bracket exceeds 20% of mass). This noise pulls adjacent quintiles together (conservative for the heterogeneity claim). Entrants: ~155/month (median), ~1,900 per 12-month window. Fractional weights were rejected (a person would appear in two groups, breaking the mutual-exclusivity assumption of the Wald tests). **Seed robustness check (10 seeds) is still to be run** — first attempt interrupted; scratch scripts were `seedrun.R` (sets `inc_seed`, redirects `base_output_path`, saves `results`).
- **σ²_π (US):** same bracket-mixture pipeline as EA (`bin_cell_moments`, `bin_variance_mixture`, now with a `spec` argument), applied to the SCE density question Q9 (`Q9_bin1`–`Q9_bin10`, probabilities in %, 99.3% of rows sum to 100). `bin_spec_us` = the same ten brackets as the CES C1152 question (>=12 | [8,12) | … | [-12,-8) | < -12) but with its **own bracket-assignment rule, lower edge closed for negative values too** ([-2,0), [-4,-2), …) — verified on the data (point forecasts of exactly -2 put their mass on the [-2,0) bin; 2.9% of forecasts sit on a negative edge). Orientation/brackets validated: mass concentrates on the diagonal of (point-forecast bracket × bin), cor(bin mean, NY Fed `Q9_mean`) = 0.95. Fallback to midpoint (n < 50 per wave-bracket cell) hits the deflation brackets almost always and [0,2) in 42% of waves. **Edge effect (also visible in EA):** in the first/last ~5 waves the AH-restricted raw observations thin out (190–300 per wave vs 700–900 mid-sample), most cells fall back to midpoints, and `bin_variance_ts_*.png` dips at the end; the individual medians behind σ̂²_π are robust to this.
- **Robustness (US analogues):** region instead of country (`revealed_attention_iv9_region.tex`, via `make_country_robustness_tex_table(unit = "region", note_tail = ...)`); tenure (unchanged); rounding stand-in on `Q8v2part2` (`core_us$exp_infl_1y_pf`); time windows split **before / after Dec 2019 / Jan 2020** (waves ≤ 79 / ≥ 80; this cut is my choice, not from the EA code — change `tw_windows` / `tw_full_windows` in `US_analysis.R`).
- **Results (run 2026-10-24, national CPI, iv9, population):** ĉ₁ 0.665 (0.176), ĉ₂ 0.059 (0.023), γ̂ 0.082 (0.036), ρ̂ 0.725 (0.175), σ̂²_π 1.19, λ̃̂ 1.15 (0.58); EA: γ̂ 0.060, ρ̂ 0.698, σ̂²_π 1.04, λ̃̂ 0.95. (Regional CPI, run 2026-10-23: ĉ₂ 0.031 (0.019), γ̂ 0.044 (0.030), ρ̂ 0.699, λ̃̂ 1.11.) Standard errors are ~6x (γ̂) and ~3.5x (ρ̂) larger than in EA (31k obs, ≤ 3 AH obs per individual, first-stage F 200 vs 1,431; for 18–34 and 71+ F = 36 and 14). **No Wald equality test rejects for γ, ρ, c1, c2 or λ̃ (all p > 0.29; γ: .88 / .91 / .94 / .75)**; only σ̂²_π differs significantly across groups (female 1.50 vs male 0.90; HS or less 2.20 vs college 0.83; age p = 0.02). The 18–34 group is essentially unidentified (ĉ₁ 0.082, SE 0.31; ρ̂ 0.14), which blows up the 18-34 panel of `gamma_differences.png` (channels about ±4); Q4 (ρ̂ 0.28, SE 0.26) is similar. With the national CPI the net γ bars (diamonds) are ≈ 0 in all comparisons except 18–34 (|net| ≤ 0.11, SE 0.08–0.24), but the sign agreement with EA iv9 is still only 3/10 for the ρ bars and 2/10 for the λ̃ bars (σ² bars 9/10): the ρ̂ gradient is driven by ĉ₁, which the CPI choice does not touch. Time windows: γ̂ 0.124 / ρ̂ 0.56 (Mar 2014–Dec 2019) vs γ̂ 0.059 / ρ̂ 0.87 (Jan 2020–Oct 2025).
- **Output:** `output/US/` has the same file set as `output/EA/` with `revealed_attention_iv9_region.tex` instead of `..._country.tex`: `panel_depth.png`, `obs_per_wave_*`, `attrition_*`, `bin_variance_ts_*`, `desc_stats.tex`, `revealed_attention_iv9/iv6/_region/_tenure/_rounding/_w1/_w2.tex`, `rounding_propensities.tex`, `gamma_differences*.png` (attrition x-axis cut at tenure 12, the rotation horizon, like EA is cut at 24; the "removed rows" warnings are expected). LaTeX labels of the US tables are identical to the EA ones (`tab:revealed_attention_iv9` etc.) — rename before including both in one document.
- **Test scripts (not part of the productive pipeline):** `code/EA_test.R` (run after `00_master.R`) and `code/US/US_test.R` (after `US_master.R`) estimate iv6 on a "true iv6" sample (requires only E_{t-6}; US: up to 6 AH obs per person instead of 3) and plot the γ-difference decomposition; variants: EA under the US panel design (first 12 months after entry) and US from Jan 2021 on; `skip_variants <- TRUE` runs only the CPI diagnostic (needs `us_cpi <- "regional"`). Output and results CSVs in `output/EA_test/`, `output/US_test/` (the US_test files from before 2026-10-24 use the regional CPI). A further section runs **binary splits** for both iv6 (true sample) and iv9: gender male/female, age < 50 / 50+, income below/above the median (stochastic assignment of the middle quintile in EA / of the median-straddling bracket in the US), education no college / college (`gamma_differences_binary_{iv6,iv9}.png`, `results_binary_*.csv`). Note that `revealed_attention_iv6.tex` in `output/EA|US/` uses the iv9-filtered sample, not the true-iv6 sample.

---

## Output

**Since 2026-10-25 all outputs are written directly into `output/`** (see Code structure); the files listed below (old subfolders `output/EA`, `output/US`) are from the previous pipeline and no longer exist in the working tree. `output/EA_test`, `output/US_test` hold the results of the test scripts (true-iv6 and binary-split runs).

EA output is written to `output/EA/`, US output to `output/US/` (`LaTeX` includes point to `../output/EA/...`):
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
