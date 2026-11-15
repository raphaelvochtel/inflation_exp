# CLAUDE.md — inflation_exp

## Rules

- **Stay in the project directory.** Never operate outside `/Users/raphaelvochtel/Documents/inflation_exp/`.
- **Do not download anything from the internet** without explicitly asking the user first.
- **Do not delete files.**
- **Be thrifty with file reads.** The user is on a limited budget. Read what is necessary to answer the question — stop when the marginal value of reading another file is low. Do not explore the whole codebase speculatively at the start of each conversation.
- **Session logs:** At the end of each session, create a log file at `claude_logs/session_YYYY-MM-DD.md` summarising the key things discussed or changed. At the start of each new session, briefly skim the most recent log file to restore context. **The directory is `claude_logs/`, not `logs/`.**

---

## The paper in one page

**Purpose:** writing sample for PhD applications (autumn 2026); secondary goal: low-tier journal publication. Author: Masters student in economics (macro), University of Bonn.

**Questions.** (i) Does *revealed* inflation attention γ (the steady-state Kalman gain) differ across sociodemographic groups (gender, age, income, education)? (ii) Which structural determinants drive each group's attention? Two groups with the same γ can differ in *why* they are (in)attentive. To the user's knowledge this is the first paper that decomposes group-specific revealed attention into its rational-inattention determinants.

**Framework** (Pfäuti 2023, Lemma 1; `latex/contents/02_model.tex`): agents perceive inflation as AR(1) with persistence ρ_π and shock variance σ_ν², observe it only through a costly Gaussian signal, and use a steady-state Kalman filter with gain γ. Steady state (holds for any γ, no optimality needed): prior variance σ_π² = Σ_{t|t-1} = Σ_{t+1|t}, σ_ν² = σ_π²(1 − ρ_π²(1−γ)), signal noise σ_ε² = σ_π²(1−γ)/γ. Optimality (rational inattention, information cost λ̃ = λ/r relative to the stakes r): γ* = max{0, 1 − λ̃/(2ρ_π²σ_π²)} = max{0, 1 − λ̃/(ρ_π²(2σ_ν² + λ̃))}, with σ_π² = σ_ν² + λ̃/2. So λ̃ = 2ρ_π²(1−γ)σ_π² is backed out *residually*: it says how costly information must be for the observed (ρ_π, σ_π²) to be consistent with the observed γ, it cannot test optimality and absorbs any deviation from optimal attention. σ_ν² needs only the steady state, not optimality. Under optimality σ_π² is not exogenous (a higher λ̃ mechanically raises σ_π²), which is why the paper puts σ_ν² (the structural parameter) at the centre of the determinants story.

**Data:** ECB Consumer Expectations Survey (CES, euro area, 2020–2026, monthly) and NY Fed Survey of Consumer Expectations (SCE, US, 2013–2025); each respondent gives a 12-month-ahead inflation point forecast and a probabilistic bin distribution. The two surveys serve as mutual replication.

**Identification:** within-individual variation (individual fixed effect absorbs permanent biases): Anderson–Hsiao IV on the first-differenced updating equation with a measurement-error-robust instrument; σ_π² from the bin distributions; σ_ν² and λ̃ from the steady-state / optimality relations; two groups per split, estimated jointly, with tests of equal group estimates.

**Headline findings** (current tables, iv9 main specification; EA / US):
- Attention is low: γ̂ 0.059 (SE 0.024) / 0.081 (0.043); ρ̂ 0.661 / 0.696; σ̂²_π 1.034 / 1.181; σ̂²_ν 0.609 / 0.656; λ̃̂ 0.850 / 1.050. US sub-periods: γ̂ 0.123 (0.058) in 2013–2019, 0.107 (0.078) in 2020–2025. The non-robust instrument π_{i,t-4|t-6} (iv6) inflates γ̂ more than four-fold (EA 0.275, US 0.381; ρ̂ falls to 0.157 / 0.163).
- γ̂ is statistically indistinguishable across groups in all eight comparisons (smallest p 0.166, US education); only the slightly higher attention of women replicates in both surveys; for income and education the sign differs between EA and US. Homogeneity is not rejected, but standard errors do not rule out meaningful gaps (non-rejection is the *intended* headline: γ homogeneous, determinants heterogeneous).
- Women, younger, low-income and less-educated respondents have higher σ̂²_π (all eight gaps significant at 1%; EA gaps 23–54%) and the same signs for σ̂²_ν in all eight comparisons (significant only in the EA: gender .009, income .004, age .053, education .089; none in the US). ρ̂ and λ̃̂ differ nowhere significantly (smallest p 0.123 and 0.296), and EA and US rank the groups differently in several splits.
- EA point estimates: the higher shock variance of those groups does not raise attention mainly because it is offset by *lower* perceived persistence, not by higher information costs (exception: age, where higher costs of the young contribute). US: persistence offsets in the age and education splits, higher information costs of women and low-income respondents in the gender and income splits. The "offset by persistence" statement is EA-specific.
- Policy reading (intro, discussion, conclusion): level gaps in expectations (women, low income, low education) do not imply inattention or high information costs; the estimates cannot identify high-cost groups conclusively; the systematic difference is in uncertainty / shock variance, which may reflect different baskets or correctable misperceptions.

---

## Status and open items (2026-11-02)

**Written:** abstract (`latex/main.tex`; the older commented-out abstract below it is stale), introduction (incl. three results / policy paragraphs), model, estimation, data, results (population, decomposition figure, four splits, "taking stock"), discussion (instrument choice, steady state, rounding, tenure, countries, limitations, policy), conclusion (two summary paragraphs + the user's older policy paragraph), appendix (survey wording, diagnostics, derivations, robustness tables). A proofreading pass over all tex files (spelling, grammar, notation) was done on 2026-10-31. No `xxx` placeholders are left.

**Open — text**
- `06_discussion.tex` policy paragraph: the claim that low attention is costly through "amplified persistence of supply shocks" (`pfauti_inflation_2025-1`) looks reversed: the threshold paper's abstract says supply shocks are more inflationary when attention is *high*; only the lower-bound attention-trap claim (`pfauti_inflation_2025`, JMCB) is supported by the abstracts found. Check the full text and reword (2026-11-02).
- **Inflation robustness (core, food + energy) is run (2026-11-02) but not yet in the paper**: tables `tab_core_*` / `tab_foodenergy_*` exist; still to write: appendix tables, a short robustness paragraph (results, see "Robustness"), a sentence in the data / estimation section on the series, and a limitation / discussion remark that γ̂ is series-specific.
- Intro paragraph on determinants (last sentence): should say "EA estimates" (the persistence offset is EA-specific, see above). `05_results.tex` and the discussion say σ̂²_ν differs "significantly" between groups: true only in the EA. `05_results.tex` says persistence is "significantly higher in the post-Covid US" (0.570 vs 0.834): untested, SEs 0.19 / 0.30. Gender paragraph says both surveys show significantly higher shock variances for women: not true for the US.
- `03_estimation.tex`: the group-difference test is not described (two-sided normal p-values; delta method on the joint clustered covariance of the stacked fit; pigeonhole covariance of the two σ̂² group means; zero covariance between σ̂² and the IV coefficients). The sentence that results are "robust to perfectly correlated estimation uncertainty" is only established for λ̃, not for σ_ν². The star legend is explained only in the table notes.
- `07_conclusion.tex`: the policy paragraph (user's text) still assumes an attention gap ("campaigns aimed at … the less attentive group") and partly repeats the intro; check for consistency with the intro's policy paragraph.
- Literature search (user, 2026-10-30): evidence on inflation information costs / attention across gender, age, income, education, to interpret the λ̃ differences and name mechanisms; also feeds the "outside measures of information costs" extension in the limitations. Not started, no sources collected.
- `04_data.tex`: the label `eq:baseline_model_actual_estimation` sits inside an `align*` (unnumbered) and is unreferenced.

**Open — robustness / analysis**
- **Joint core + food/energy regression (exploratory, scratchpad only, 2026-11-02, population; not in the pipeline, no switch yet)**: both series as two exogenous regressors in the AH-IV equation on the main sample (script `joint_infl.R` in the Claude scratchpad, reuses sections 1-2 of `01_EA.R` / `02_US.R`). Regressors almost uncorrelated (r 0.16 EA, 0.14 US; SE inflation 1.01), joint SEs = single-regressor SEs (ratio 0.97-1.04), so no precision loss. EA: ĉ₂ core -0.008 (0.019), food+energy 0.0225 (0.0052); US: -0.030 (0.040), 0.0246 (0.0101). Divided by the basket weights (EA 0.713 / 0.287, US 0.799 / 0.201) the headline-equivalent responses are EA -0.011 (0.026) vs 0.078 (0.018), US -0.037 (0.049) vs 0.122 (0.050) (single headline ĉ₂: 0.039 / 0.056); proportional response to the headline is rejected: EA p 0.012, US p 0.045 (difference 0.090 and 0.159). Caveats: association, not mechanism (salience vs forecast relevance of energy, news / common factors, 2022 energy shock; core is low-variance, sd 0.5 vs 3.1); an exploratory single test per survey; US power low (minimum detectable difference 0.22). Group splits not run.
- Survey tenure: the log-tenure control is done (almost indistinguishable from baseline). Still open: early- vs late-tenure subsample check (are group gaps in γ̂ homogeneous over tenure?) and whether citing Gautier & Montornès (2025, BdF WP 1007) suffices (they document a tenure effect on the *level* of expectations; PDF not in the project). A selection check (respondents who reach the raw-observation cap) is in `claude_logs/session_2026-10-29.md`.
- Decomposition in the primitives (ρ_π, σ_ν², λ̃) instead of the current log decomposition in (σ_π², ρ_π, λ̃) (`gamma_differences_main.png`): γ* = 1 − λ̃/(ρ²(2σ_ν² + λ̃)); would avoid the non-exogeneity of σ_π². Not implemented, decision open.
- Caveats of σ̂²_ν: negative if ρ̂²(1−γ̂) > 1 (noisy cells, e.g. the youngest US group); inherits measurement error of σ̂²_π and ρ̂; its gaps largely inherit the σ̂²_π gaps because ρ̂ barely differs. Comparison paper for the σ_ν² result: Macaulay & Moberly (2026, JMCB); the old comparison note is in git history only (`git show 69f5549:latex/notes_for_later/reiche_intro_comparison.md`).

**Open — layout / cleanup**
- The two landscape main tables use `\afterpage{\begin{landscape}…}` in `05_results.tex` so the text flows around them; the appendix landscape blocks (iv6, rounding, tenure) still use plain `landscape` with `[H]` tables and could get the same treatment.
- Produced but not used in the paper: `tab_core_*`, `tab_foodenergy_*`, `gamma_differences_{core,foodenergy}.png` (new 2026-11-02, to be added), `gamma_differences_{iv6,rounding,tenure}.png`, `US_income_cutoffs.png` (the helper `plot_income_cutoffs.R` is no longer called by the pipeline).
- `latex/notes_for_later.md` holds arguments, derivations and prepared referee replies, plus open text items (the 13 old notes of the folder `latex/notes_for_later/` are in git history, commit `69f5549`); `claude_logs/` holds the day-by-day rationale for the decisions below.

---

## Estimation in detail

**Estimating equation.** Rearranged updating equation, generic model period (`03_estimation.tex`): π_{i,t+1|t} = α_i + c₁ π_{i,t|t-1} + c₂ π_{i,t} + u_{i,t}, c₁ = ρ_π(1−γ), c₂ = ρ_π γ, so ρ̂_π = ĉ₁ + ĉ₂ and γ̂ = ĉ₂/(ĉ₁+ĉ₂). First differences: Δπ_{i,t+1|t} = c₁ Δπ_{i,t|t-1} + c₂ Δπ_{i,t} + Δu_{i,t}. In the data the model period is a **quarter observed at monthly frequency** (`04_data.tex`): Δ_q x = change relative to three months earlier, Δ_qπ_{i,t+2|t} = c₁Δ_qπ_{i,t-1|t-3} + c₂Δ_qπ_{i,t-1} + Δ_q u_{i,t}; the 12-month-ahead forecast is scaled to a quarterly rate (`bring_to_qoq`); all estimates are on the quarterly scale. Realized inflation: seasonally adjusted (X-13) qoq HICP by country (EA), CPI-U national (US).

**Estimator and instruments.** Anderson–Hsiao IV (Nickell bias). Endogenous regressor Δ_qπ_{i,t-1|t-3} is instrumented by the **measurement-error-robust level lag π_{i,t-7|t-9}** (code name `E_tm9`, "iv9", main specification). The closer lag π_{i,t-4|t-6} (`E_tm6`, "iv6") is contaminated by iid measurement error: ĉ₁ biased down, γ̂ biased up, group-specifically (derivation in the appendix, generic notation). Exact-wave lags (t-3, t-6, t-9, joined on wave numbers, not `dplyr::lag`).

**Joint group estimation and SEs.** Population (and country) cells are single IV regressions (`estimate_cell()`); the two groups of every binary split are estimated jointly in one stacked, fully interacted IV regression without intercepts (`estimate_stacked()`; same point estimates as separate regressions plus the cross-group covariance). SEs clustered two-way by individual and by **EA country-wave cell** (639 cells; assumes independence across countries within a wave; plain wave clustering gives SEs 1.5x (γ) to 1.9x (ĉ₁, ρ) larger) / **US wave** (140 waves, national CPI). γ̂, ρ̂ SEs by the delta method from the clustered cov(ĉ₁, ĉ₂); first-stage F = cluster-robust Wald F of the group's own instrument (EA population 73.7; US 45.2 / 32.9 / 17.1 for full / 2013–2019 / 2020–2025; group cells: EA 36.4–84.8, US 17.0–34.8, so weak instruments are not a major concern).

**σ̂²_π (prior uncertainty).** Wave-level predictive variance of respondent i from the bin question (C1150 8 bins until June 2022, C1152 10 bins from July 2022; SCE Q9 ten bins, the same brackets as C1152) via the law of total variance: bracket locations / spreads replaced by pooled per-wave point-forecast moments (cells with n < 50 fall back to midpoint, w²/12; open brackets use median and IQR/1.349), computed on the qoq scale. Respondent value = median over the respondent's raw observations in the AH sample; group value = unweighted mean of respondent medians. SEs: two-way pigeonhole bootstrap (respondents × country-wave cells / US waves, B = 1000, seed 42; EA population SE 0.014 vs naive 0.007); also gives the covariance of the two group means. Code: `compute_sigma_ind.R`, `sigma_pigeonhole.R`, `bin_*` helpers. Known limitation: degenerate bin answers understate uncertainty (Binder 2026), addressed by the rounding robustness.

**σ̂²_ν and λ̃̂.** σ̂²_ν = σ̂²_π(1 − ĉ₁(ĉ₁+ĉ₂)); λ̃̂ = 2ĉ₁(ĉ₁+ĉ₂)σ̂²_π. SEs by the delta method from the clustered cov(ĉ₁, ĉ₂) plus the variance of σ̂²_π, with zero covariance between σ̂²_π and (ĉ₁, ĉ₂) assumed. Implied signal noise σ̂²_ε = σ̂²_π ĉ₁/ĉ₂ exists in the code (`eps`) but is not reported.

**Group-difference tests** (`estimate_spec()$tests`): p-values (two-sided, normal) for γ, ρ, σ²_π, σ²_ν, λ̃ only (user decision: none for ĉ₁, ĉ₂). SE of a difference by the delta method on the joint 6x6 covariance matrix blockdiag(4x4 clustered vcov of (ĉ₁¹, ĉ₂¹, ĉ₁², ĉ₂²) from the stacked fit, 2x2 pigeonhole covariance of the two σ̂² group means); zero σ²–IV covariance assumed. The zero-cross-covariance shortcut is wrong (group estimates are positively correlated through common wave shocks) and not used. **Stars** in all estimate tables: two-sided test of estimate / reported SE against the standard normal (* 10%, ** 5%, *** 1%; every σ̂² gets ***).

---

## Data and sample

**EA (CES).** `input_data/ECB CES/`: monthly module `ecb.CES_data_{2020..2026}_monthly.en.csv`, background module `ecb.CES_data_background.en.csv`, Eurostat HICP `prc_hicp_minr_page_linear_2_0.csv` (DOI 10.2908/PRC_HICP_MINR; customised bookmark https://ec.europa.eu/eurostat/databrowser/bookmark/90b59484-c8b6-40b0-b9a2-cd7c294e2ab2?lang=en&createdAt=2026-11-02T09:28:10Z, downloaded as `prc_hicp_minr__custom_23916193_linear_2_0.csv` and renamed; the user refreshes the vintage manually; the previous vintage, TOTAL only, is kept as `..._old.csv`). Vintage 2026-11-02: four items in column `coicop18` (TOTAL = headline, main specification; TOT_X_NRG_FOOD = overall index excluding energy, food, alcohol and tobacco = core; FOOD = food including alcohol and tobacco; NRG = energy) for the 11 countries, 1996-01 to 2026-09, no gaps, no observation flags from 2019-12 on; TOTAL is identical to the 2026-10-23 vintage (checked), so the main results did not change (all `output/` files of the main pipeline reproduced byte for byte). Waves 4–81 (Apr 2020–Sep 2026). Six countries from 2020 (DE, ES, FR, IT, BE, NL), IE, EL, AT, PT, FI added 2022. Key codes: `a0010` respondent id, `a0020` country, `a0030` wave (months since Jan 2020 + 1), `c1120` point forecast, `c1150_1-8` / `c1152_1-10` bins, `a1020_prec` gender, `a1010_age_prec` age group, `b7040_quintile` income quintile, `b2100_prec` education. Raw observations per respondent capped at the first 24 (CES maximum tenure).

**US (SCE).** `input_data/FED SCE/`: four xlsx files (Jun 2013–Oct 2025; 186,660 obs, 24,592 respondents; read with `readxl`, `skip = 1`). `a0010` = `userid`, `a0030` = months since Jun 2013 + 1, point forecast `Q8v2part2` (deflation answers negative), bins `Q9_bin1`–`Q9_bin10`; gender Q33, age Q32, education Q36, income Q47, all asked once at entry and carried over. Raw observations capped at the first 12 rows (rotation horizon; so at most 3 AH observations per respondent). Respondents who report more than one region (movers, 165) or none (2) are dropped. **CPI = national** (FRED CPIAUCSL, `cpi_data_US.csv`, already seasonally adjusted; Oct 2025 missing at source, irrelevant for the sample). This switch from regional CPI was made post hoc after seeing results (regional CPI cut ĉ₂ by 40–50%, ĉ₁ and ρ̂ unaffected): disclose it. The regional CPI files were removed from `input_data/` on 2026-11-02 (the code never read them). Core / food / energy (FRED CPILFESL, CPIUFDSL, CPIENGSL; `cpi_data_core_US.csv`, `cpi_data_food_US.csv`, `cpi_data_energy.csv`, same Oct 2025 gap) feed the inflation robustness only.

**Sample filters.** Forecast within [−40, 60] (annual), individuals with any |Δ_qE| above 20 (qoq) dropped entirely, bin answer needs at least 50% mass, observation needs E_{t-9} (so at least one observation with three quarterly lags; no minimum number per individual). Resulting estimation sample: EA 516,050 observations / 49,013 individuals; US 30,230 / 12,464.

**Groups** (always binary, group codes 1 / 2; each respondent gets the group observed most often for time-varying characteristics):
- Gender: male / female (CES `a1020_prec`, in which "other" is randomly reallocated by the ECB; SCE Q33, 1 = female recoded to the EA convention).
- Age: < 50 / 50+ (CES groups 18–34, 35–49 | 50–70, 71+; SCE exact age at entry).
- Income: **bottom two vs top two quintiles** (middle quintile excluded from the income split only). EA: exact CES quintiles (country-wave specific). US: brackets (11) of Q47; each respondent is placed within the bracket distribution of the entrants of a **forward 24-month window**, cut at the 40% / 60% quantiles, a bracket is assigned as a whole by the majority rule (low if at least half its mass lies below the 40% cut, high if at least half lies above the 60% cut, else dropped from the split); shares low / high / middle 39 / 40 / 21% (CES 42 / 39 / 19). Details and rejected alternatives: `claude_logs/session_2026-10-28.md`. Master switches `income_window`, `income_window_len`.
- Education: no college / college = ISCED 5–8 (CES education group 3; SCE Q36 4–8 = associate degree or more; Q36 1–3 no college; Q36 = 9 "other" is missing).
- No collapsing of groups, no random assignment anywhere.

---

## Robustness (all on the same sample)

"False" iv6 (contaminated instrument); country population estimates (EA: DE, IT, FR, ES, rest; plus the US national estimate for the EA sample period 2020–2025, `res_US$eaperiod`); log-tenure control (Δ_q log τ); rounding-based stand-in for σ²_π; US 2013–2019 group comparisons (`tab_us_groups_w1.tex`, appendix); US sub-period columns in the population table (`tw_us`, windows must contain every observation an estimate uses, so a window starting at `from` begins with dependent observations nine months later).

**Rounding stand-in** (`compute_rounding_sigma.R`, `rounding_sigma_obs()`; logic of Binder 2017, appendix `sec:robustness_rounding`): per respondent Σ_k p̃_k k²/12 with double-counting-corrected rounding propensities on the grid 0.5, 1, 2, 2.5, 5, 10, 20 (variance of the uniform rounding error of the coarsest grid an answer lies on). It is a robustness check, not a replacement of the bin-based σ²_π: its level is 8–9 times smaller (EA 0.113 vs 1.034; US 0.151 vs 1.181), dominated by rare coarse rounders; γ̂, ρ̂ are unaffected, σ_ν² and λ̃ scale proportionally, so only group differences are comparable. The assumption that a common rounding-to-σ² mapping cancels in group comparisons rules out group-correlated measurement heterogeneity (numeracy etc.) and is flagged in the paper. SEs of σ̂²_round by the same pigeonhole bootstrap (respondent value = mean over the respondent's answers, `sigma_value = "sigma_round_obs"`, `sigma_stat = "mean"`).

**Inflation series in the regressor** (always run, no switch since 2026-11-15; `estimate_alt_infl()` / `alt_infl_sample()`, baseline iv9 only, new 2026-11-02; no iv6 / tenure / rounding for them; the US population tables also have the two `tw_us` window columns, population row only, `window_sample()` on the alternative sample, stored in `res_US$bywindow[[w]]$infl`, added on request 2026-11-02): core (EA HICP excluding energy, food, alcohol and tobacco; US CPI-U less food and energy; note that US core contains alcohol and tobacco and US food excludes them) and food + energy (`mix_infl()`: `w_food` × food + (1 − `w_food`) × energy on the seasonally adjusted qoq rates; one constant weight per survey, `w_food` = c(EA = 0.673, US = 0.682) = food share of the food + energy block, from the latest published basket shares: EA HICP item weights 2025 (Eurostat prc_hicp_inw, per mille: FOOD 193.26, NRG 93.98 → 19.3% / 9.4%), US CPI-U relative importance December 2025 (BLS: food 13.698%, energy 6.383% → 13.7% / 6.4%); the relative weight is stable over 2020–2025 (EA 0.656–0.696, US 0.645–0.696; US pre-2020 tables are only in a BLS zip archive, not downloaded); user decision 2026-11-02: one weight per survey, not by year). Processed like the headline (X-13 per country for the EA, BLS-adjusted US). The AH sample is rebuilt with each series and the call stops unless it equals the main sample (it does: EA 516,050 / 49,013, US 30,230 / 12,464); instrument, clustering and σ̂²_π (with its pigeonhole SEs, same seed) are those of the main specification, so only ĉ₂ moves, and with it γ̂ (ĉ₁ ≈ 0.6 is unaffected by the regressor, hence ρ̂, σ̂²_ν, λ̃̂ barely move: EA ρ̂ 0.661 / 0.641 / 0.635, λ̃̂ 0.850 / 0.834 / 0.804 for headline / core / food+energy). **Results** (population γ̂, EA / US): headline 0.059 (0.024) / 0.081 (0.043); core 0.019 (0.031) / −0.021 (0.062), ĉ₂ 0.012 (0.019) / −0.013 (0.038), i.e. indistinguishable from zero and γ̂ uninformative (group estimates can be negative, e.g. EA 50+); food + energy 0.035 (0.011) / 0.036 (0.016), clearly positive and much more precise (the 3-month rate of energy has sd 7.6 vs 1.0 for the headline in the EA, 5.6 vs 0.7 in the US), EA and US agree. The level of γ̂ is series-specific (weight on *that* series), not comparable across series. **Group tests**: equal γ̂ not rejected at 5% in 15 of the 16 comparisons (core, food + energy; EA, US; four splits); the exception is core EA age p 0.045 (younger higher, but the 50+ γ̂ is negative); the next smallest is food + energy EA gender p 0.073 (women higher, same sign as the main spec). US food + energy: d_γ has the same sign as the main specification in all four splits (smallest p 0.22, education). σ̂²_π gaps identical by construction; σ̂²_ν gaps in the EA unchanged (food + energy p .007 / .046 / .002 / .072 for gender / age / income / education; core .006 / .055 / .004 / .086), none in the US; ρ̂ smallest p 0.073 (core EA gender); λ̃̂ never different (smallest p 0.30). Headline conclusion (γ homogeneous, determinants σ²_π and σ²_ν heterogeneous in the EA, ρ and λ̃ not) is robust to the series; the level of γ̂ is not.

**Dropped:** the EA time-window analysis (lags kept inside the window: the 2024-on window is not identified, F 6.0); the regional US CPI; the 4/5/3-group tables of the earlier pipeline.

---

## Code

Rebuilt on 2026-10-25 as one joint pipeline (older versions in git history, e.g. `git show 624d3e3:code/PLAN.md`). Run everything with `source("code/00_master.R")` with the project root as working directory (`inflation_exp.Rproj` in RStudio; the master has no `setwd` to a fixed path any more and finds the root itself when sourced by path) (~8 min from a fresh session, less with the cached raw data; only four switches at the top, `run_EA`, `run_US`, `run_assemble`, `save_results`, meant for looking at the raw R results of one survey without the formatted tables / plots or without running both surveys; the inflation robustness always runs, the σ̂²_ν table row is always shown, the σ̂²_ε row never (user decision 2026-11-15; the `show_sigma_*` and `run_alt_infl` switches were removed); raw data `core` / `core_us` are cached in the session). All outputs are written into `output/`.

```
code/
  00_master.R        # packages, helper sourcing, paths, global parameters, switches, US windows (tw_us); sources 01_EA.R, 02_US.R, 03_assemble.R
  01_EA.R            # CES: data -> AH sample -> sigma_pi^2 -> diagnostics, desc stats -> estimation (main, iv6, robustness) -> res_EA
  02_US.R            # SCE: same flow -> res_US (incl. bywindow, eaperiod)
  03_assemble.R      # joint EA | US tables, gamma-difference plots, desc stats
  helper_functions/  # one function (or constants block) per file
```

**Key helpers:** `build_ah_sample.R` (AH sample, filters), `build_ea_infl.R` / `build_us_infl.R` (SA 3-month inflation of one HICP item / one FRED series), `mix_infl.R` (food + energy composite), `alt_infl_sample.R` (sample with another inflation series, asserts the identical sample) / `estimate_alt_infl.R` (baseline spec on it), `compute_sigma_ind.R` + `bin_*` (σ²_π), `estimate_cell.R` / `estimate_stacked.R` / `estimate_spec.R` (estimation, σ_ν², λ̃, tests), `sigma_pigeonhole.R`, `estimate_by_unit.R`, `estimate_tenure.R`, `compute_rounding_sigma.R`, income helpers (`income_*`, `assign_income_halves_*`; names are legacy), `make_joint_tex_table.R` / `write_joint_tables.R` (tables), `plot_gamma_differences_joint.R`.

**Global parameters (`00_master.R`):** `lob = -40`, `upb = 60`, `swt = 20`, `n_min_bin = 50`, `max_raw_ea = 24`, `max_raw_us = 12`, `boot_seed = 42`, `B_sigma = 1000`, `sigma_se = "pigeonhole"` (`"naive"` reverts), `income_window = "forward"`, `income_window_len = 24`, `basket_shares` (food, energy in % of the all-items index per survey) and `w_food` = c(EA, US) (food weight in the food + energy composite, derived from `basket_shares`), `tw_us` (US calendar windows).

**Result objects** `res_EA`, `res_US`: `meta`, `main` (`$est`: long data frame by spec ∈ {iv9, iv6} × split ∈ {population, gender, age, quint, educ} × group with c1, c2, SEs, cov, γ, ρ, F, σ², λ̃, ν, ε, n; `$tests`: group 1 − group 2 differences, SEs, p-values), `desc`, `sigma`, `robust` (`unit`, `tenure`, `rounding`, `infl` = list(`core`, `foodenergy`), each `list(est, tests)` of iv9 only); US also `bywindow` and `eaperiod`. Full schema: `git show 624d3e3:code/PLAN.md`, section 4.

**Output files:** `tab_<kind>_population.tex`, `tab_<kind>_gender_age.tex`, `tab_<kind>_quint_educ.tex` for kind ∈ {main (iv9), iv6, rounding, tenure, core, foodenergy (iv9 with that inflation series; US population table with the two window columns)}; `tab_unit.tex` (country table); `tab_us_groups_w1.tex`; `desc_stats.tex` (AH-sample respondent-waves with a valid bin answer; μ_it, σ_it = sqrt of the wave-level predictive variance, annual scale); `rounding_propensities.tex`; `gamma_differences_{main,iv6,rounding,tenure}.png`; `EA_*` / `US_*` diagnostic plots (panel depth, obs per wave, attrition), `US_income_cutoffs.png`. Population tables have three US columns (full sample, 2013–2019, 2020–2025); split tables have EA | US blocks with a p-value column per split, rows γ̂, ρ̂, σ̂²_π, σ̂²_ν, λ̃̂ (p-values only in those rows), and a sample-period row. Generated tables are `table[tp]`; the two landscape split tables are `[H]` and scaled to the line width (`resize = "fill"`).

---

## LaTeX

```
latex/main.tex            # root: abstract, JEL, \input of the contents files
latex/settings.tex        # preamble (biblatex, floats, landscape via pdflscape, afterpage)
latex/literature.bib
latex/contents/
  01_introduction.tex  02_model.tex  03_estimation.tex  04_data.tex  05_results.tex
  06_discussion.tex    07_conclusion.tex  08_references.tex  09_appendix.tex
  99_old_contents.tex     # archived, do not use
```
Section order: introduction, model, **estimation, then data**, results, discussion, conclusion, references, appendix (survey wording, diagnostics, derivations incl. optimal attention and the measurement-error bias, robustness tables). The user compiles `latex/main.pdf` on their own; a scratch compile that leaves `main.pdf` untouched: from `latex/`, `latexmk -pdf -interaction=nonstopmode -outdir=<scratchpad>/build main.tex`.

**Conventions (checked 2026-10-31):**
- Generic model-period notation in `02_model` / `03_estimation` (Δ = change relative to the previous period; instruments π_{i,t-2|t-3} robust, π_{i,t-1|t-2} contaminated); monthly / quarterly notation (Δ_q; π_{i,t-7|t-9}, π_{i,t-4|t-6}) from `04_data` on, in the discussion and in the appendix robustness text; the appendix ME derivation is in the generic notation (it does not depend on the frequency).
- Hats only on estimates / estimators (γ̂, ρ̂_π, σ̂²_π, σ̂²_ν, λ̃̂, σ̂²_round); structural parameters and definitions unhatted. Individual-time indices: `i,t` for π, u, τ, ξ; `it` for the bin objects μ_it, σ_it. Groups: g₁, g₂.
- Known, deliberate notation clashes left as is: λ = updating frequency of sticky information in the intro vs information-cost price in the model; α_i (individual intercept) vs α (tenure coefficient) in the discussion.
- American spelling, "persistence" (not "persistency"), LaTeX quotes ``…''.
- Clustering wording in table notes and text: "clustered two-way by individual and country-wave" for both surveys (the US is a single country, so a US wave is a country-wave cell); never differentiate "country-wave (EA) or wave (US)" (user, repeatedly).
- Terms: "revealed inflation attention", "perceived shock variance σ_ν²", "prior uncertainty σ_π²", "information costs λ̃"; the Results section's decomposition is the log decomposition of γ* in (σ_π², ρ_π, λ̃).
- Citations via `\textcite` / `\parencite`; the sample-period labels and table notes are generated by the pipeline.

---

## Decisions on record

- Main specification iv9 with binary splits; all inference two-sided; p-values only for γ, ρ, σ²_π, σ²_ν, λ̃.
- EA clustering by country-wave (user decision 2026-10-26; wave-only clustering as the more conservative alternative, not shown); US by wave.
- σ̂²_π SEs by pigeonhole bootstrap (trial since 2026-10-26, kept); the country table keeps naive SEs of σ̂².
- Rounding-based σ² is a robustness check, not a replacement (2026-10-29).
- EA time-window analysis dropped (2026-10-29); the US windows stay as population-table columns.
- Income split for the US with the forward 24-month window and the majority rule (2026-10-28); education grouping from Q36 so that "college" matches ISCED 5–8 (2026-10-28).
- A one-sided variant of the significance stars was tried and dropped (2026-10-29).
- Inflation robustness (2026-11-02): baseline specification (iv9) only, core and food + energy, no other robustness check repeated for them (except the US window columns of the population table); food + energy weight = basket shares, one constant weight per survey (`w_food` EA 0.673, US 0.682; user), composite of the SA qoq rates; sample identical to the main one (asserted in code), σ̂²_π reused.
- The headline is *not* a failure of significance: attention is homogeneous, the determinants (σ_π², σ_ν²) are not, and EA and US should agree in direction where claims are made.
