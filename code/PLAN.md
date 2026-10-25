# Pipeline restructure — plan (started 2026-10-25)

Single reference for the rebuild of the analysis pipeline. **Come back here for directions** while building. Update the
status checklist at the bottom as pieces are finished.

## 1. Decisions (from the user, 2026-10-25)

| Topic | Decision |
|---|---|
| Output folder | **everything** (diagnostic plots, descriptive stats, joint tables, plots) goes into **one folder**, `output/joint` (`out_dir` in the master); files of the survey scripts carry the prefix `EA_` / `US_` |
| Joint presentation | results of EA and US are presented **jointly**: tables with EA columns left, US columns right (no p-value columns), five tables per specification (population, gender, age, income, education), last row = sample period; population table: EA, US, and US restricted to the EA sample period |
| γ-difference plots | contrast always "high − low" (male − female, old − young, rich − poor, college − no college); EA bar directly above the US bar, tags EA/US at the first pair; not for the windows |
| Main specification | **iv9** (E_{t-9} instrument, measurement-error robust) with **binary splits** |
| Binary splits | gender: male/female · age: <50 / 50+ · income: below/above the median · education: no college / college |
| Income halves | stochastic assignment at the median: US = bracket straddling the median (trailing 12-month entrant window); EA = middle quintile (seeded draw per respondent, share chosen so each half has 50%) |
| Old code | all previous pipeline files moved to `code/old_code/before_restructure_2026-10/` (nothing deleted) |
| Pipeline | **one joint pipeline**: `00_master.R` → `01_EA.R` → `02_US.R` → (later) `03_assemble.R` |
| EA / US scripts | build data, diagnostic plots, descriptive stats, estimation, robustness. **No result tables.** Estimates only as objects in the session (`res_EA`, `res_US`); no `saveRDS` unless the switch `save_results <- TRUE` in the master |
| Robustness | (a) "false" iv6 = E_{t-6} on the **same** (iv9) sample, (b) country (EA) / region (US) estimates, (c) tenure control, (d) rounding stand-in for σ², (e) time windows — **window definitions adjustable in the master**. **No** full group set, **no** regional CPI for the US, **no** 10-seed income check (will be stated in one sentence in the paper) |
| US CPI | national CPI-U (FRED CPIAUCSL, seasonally adjusted by BLS) |
| Descriptive stats | binary groups only; written as `.tex` per survey **and** kept as a data frame in `res_*$desc` for the joint table |
| Diagnostic plots | panel depth, observations per wave, attrition (binary splits). **No** bin-variance plots |
| Helper functions | one function per file in `code/helper_functions/`; everything repetitive between EA and US lives there |

## 2. File structure

```
code/
  PLAN.md                  this file
  00_master.R              packages, fonts, parameters, paths, windows, sources helpers; sources 01_EA, 02_US
  01_EA.R                  EA (ECB CES): data → sample → σ² → diagnostics → desc stats → estimation → robustness
  02_US.R                  US (FRBNY SCE): same flow
  03_assemble.R            joint tables and γ-difference plots from res_EA, res_US (writes into output/joint)
  helper_functions/        one function (or one constants block) per file
  old_code/                archives; before_restructure_2026-10/ = previous pipeline
output/joint/              ALL outputs: EA_*/US_* diagnostic plots and desc stats (01_EA, 02_US), tab_*.tex, gamma_differences_*.png,
                           desc_stats.tex (03_assemble)
```
Note: `output/EA|US/` still contain tables/plots of the *old* pipeline (not regenerated, stale; the new pipeline writes only to `output/joint`).

## 3. Conventions

* Group codes in the estimation data are integers: gender 1 = male, 2 = female · age 1 = <50, 2 = 50+ ·
  quint (income) 1 = low, 2 = high · educ 1 = no college, 2 = college. Labels: `binary_labels` (named vectors).
* Variable names as in the old pipeline: `a0010` id, `a0030` wave (1 = first month of the survey origin), `E_t`, `E_tm3/6/9`,
  `d_E_t`, `d_E_tm3`, `d_infl_tm1`, `tenure`, `tenure_tm3`.
* Estimating equation: `d_E_t ~ 0 + d_infl_tm1 | d_E_tm3 ~ 0 + <instrument>`, clustered by individual (`a0010`).
  γ = c2/(c1+c2), ρ = c1+c2, λ̃ = 2·c1·(c1+c2)·σ² (σ² = group mean of individual median predictive variances, plug-in).
* Specs: `iv9` = E_tm9 (main), `iv6` = E_tm6 on the same sample ("false" iv6, ME-biased diagnostic).
* Windows are defined by the wave of the dependent observation `a0030` (σ² from the raw observations inside the window).
* No `rm(list = ls())` after the master has started; `core` / `core_us` (raw data) are cached across master runs.

## 4. Result objects (in the session)

`res_EA`, `res_US` — named lists:

```
meta    survey, origin, sample_label, n_obs, n_ind, binary_labels, splits, window definitions
main    $est   long data frame, one row per (spec, split, label): spec ∈ {iv9, iv6}; split ∈ {population, gender, age, quint, educ};
                columns: spec split label group c1 se_c1 c2 se_c2 cov_c1c2 gamma se_gamma rho se_rho f_stat n individuals
                         sigma se_sigma lambda se_lambda
        $tests one row per (spec, split): d_<x> = group1 − group2 and p_<x> for x ∈ gamma, rho, c1, c2, lambda, sigma
desc    descriptive statistics (population + binary groups) for the joint table
sigma   individual-level σ² (a0010, sigma_pi_sq_i)
robust  $unit      population-level estimates by country (EA) / region (US)              [est format + column `unit`]
        $tenure    list(est, tests)  — d_log_tenure control, iv9
        $rounding  list(est, tests, props) — σ² replaced by the rounding stand-in, iv9
        $windows   list(est, tests, windows) — iv9 per window (column `window`)
```
The covariance `cov_c1c2` is kept so that delta-method SEs / Wald tests can be rebuilt in the assemble step.

## 5. Helper functions (`code/helper_functions/`)

| File | Purpose | Used by |
|---|---|---|
| `bring_to_qoq.R` | annual % → quarterly % | both |
| `wave_to_label.R`, `date_to_wave.R` | wave index ↔ calendar labels (origin as argument) | both |
| `binary_groups.R` | constants: `binary_splits`, `binary_labels`, `cov_labels_map` | both |
| `bin_specs.R` | bracket systems `bin_spec_ea` (CES C1150/C1152), `bin_spec_us` (SCE Q9) | both |
| `assign_bracket.R`, `bin_cell_moments.R`, `bin_variance_mixture.R` | predictive variance from probability bins | both |
| `compute_sigma_ind.R`, `sigma_ind_window.R` | wave-level and individual σ², window version | both |
| `make_ah_lookup.R`, `build_ah_sample.R` | winsorized E_t lookup; AH first-difference sample (exact-wave lags, swing filter, cap) | both |
| `assign_income_halves_quintiles.R` | EA income halves from the CES quintiles | EA |
| `assign_income_halves_brackets.R` | US income halves from the SCE brackets | US |
| `make_binary_demog.R` | binary group codes from raw demographics + income half | both |
| `estimate_cell.R`, `diff_test.R`, `estimate_spec.R` | AH-IV per cell; two-group tests; population + splits × instruments | both |
| `estimate_by_unit.R`, `estimate_tenure.R`, `estimate_windows.R` | robustness wrappers around `estimate_spec` | both |
| `compute_rounding_sigma.R`, `rounding_props_by_group.R` | rounding-based σ² stand-in | both |
| `plot_panel_depth.R`, `plot_obs_per_wave.R`, `plot_attrition_by_split.R` | diagnostic plots | both |
| `compute_desc_stats.R`, `make_desc_stats_tex_table.R` | descriptive statistics + tex table | both |

## 6. Script flows

**00_master.R**: clear session (keeps `core`, `core_us`) → `setwd` → packages/fonts → source all helpers → paths → global parameters
(`lob`, `upb`, `swt`, `n_min_bin`, `max_ah_obs`, `inc_seed`, `save_results`) → time windows `tw_ea`, `tw_us` → `source` EA, US.

**01_EA.R / 02_US.R** (same order): 1 load + panel (`df_comb`) → 2 lookup, demographics, binary groups, AH sample → 3 σ² →
4 diagnostics + descriptive stats → 5 main estimation → 6 robustness → 7 collect `res_*`.

## 7. Assemble step (`03_assemble.R`, written 2026-10-25)

Needs only `res_EA`, `res_US`. Per specification `kind` ∈ {main (iv9), iv6 ("false", same sample), tenure, rounding} it writes
`tab_<kind>_<population|gender|age|quint|educ>.tex` (helpers `write_joint_tables`, `make_joint_tex_table`) and
`gamma_differences_<kind>.png` (`plot_gamma_differences_joint`); for each window `tab_window_<w>_*.tex` (no plots);
`tab_unit.tex` (country | region columns); `desc_stats.tex` (EA and US blocks). Table layout: header EA | US, group labels below, rows c1, c2,
first-stage F, n, individuals | γ, ρ | σ² | λ̃ | sample period; standard errors below the estimates. The population table has a third
column "US (EA period)" (US estimates on the part of the sample inside the EA sample period; computed in `02_US.R` as
`res_US$eaperiod`, period taken from `res_EA$meta$period`). Everything the joint tables need is in the result objects; no estimation happens here.

Possible extensions (not done): confidence intervals in the γ-difference plots, cross-survey difference tests (EA vs US per group).

## 8. Verification

Binary-split estimates of the new pipeline must reproduce the test-script results (`output/{EA,US}_test/results_binary_{iv9,iv6}.csv`
and `tests_binary_*.csv`); population iv9 must reproduce the old tables (EA γ̂ 0.060, ρ̂ 0.698; US γ̂ 0.082, ρ̂ 0.725).

## 9. Status

- [x] old pipeline moved to `old_code/before_restructure_2026-10/`
- [x] plan written
- [x] helper functions (incl. `windows_to_waves.R`: converts the adjustable calendar windows of the master into waves)
- [x] `00_master.R`
- [x] `01_EA.R`
- [x] `02_US.R`
- [x] run + verification (2026-10-25): full run clean (~6 min). iv9 binary-split estimates and tests reproduce the test-script
      results to machine precision (EA and US); "false" iv6, tenure, windows (population level) reproduce the old tables
      (EA γ̂ 0.060 / 0.290 iv9 / iv6; US 0.082 / 0.375); sample sizes identical (EA 538,499 obs / 49,025 ind.; US 31,078 / 12,469).
      The iv6 of the test scripts is the *true* iv6 (larger sample) and differs by design.
- [x] CLAUDE.md / session log updated
- [x] `03_assemble.R` written and run (31 tables, 4 plots; LaTeX compile test of population / split / unit / window / desc tables passed)
