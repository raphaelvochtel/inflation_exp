# Notes for later

Arguments, derivations and open points worth keeping for future reference and for possible replies to referees or supervisors. Condensed on 2026-11-15 from the old folder `latex/notes_for_later/` (13 files, full versions in git history: `git show 69f5549:latex/notes_for_later/<file>`). Literature searches, paper summaries and overviews were deliberately not carried over. Current numbers, decisions and the open-items list live in `CLAUDE.md`; this file only holds what is in neither the paper nor `CLAUDE.md`.

Items marked **(check)** come from the old notes (May–June 2026, old pipeline) and must be verified against the current output before they are used in a reply.

---

## 1. Prepared replies

### 1.1 "γ is only a reduced-form updating weight; the data cannot tell Kalman updating from other rules."
- What is estimated is the reduced form (ĉ₁, ĉ₂) of π_{i,t+1|t} = α_i + c₁ π_{i,t|t-1} + c₂ π_{i,t} + u_{i,t}. Any rule that is linear in the own past forecast and current inflation fits it (adaptive expectations is the case ρ = 1, so c₁ + c₂ = 1; habit or partial-adjustment rules give other sums).
- γ̂ = ĉ₂/(ĉ₁+ĉ₂) and ρ̂ = ĉ₁+ĉ₂ are the noisy-information reading (c₁ = ρ(1−γ), c₂ = ργ). "Revealed attention" is therefore conditional on that maintained model, just as the information costs λ̃ are conditional on optimality (the Discussion states the optimality caveat, but not this one: one sentence in Limitations).
- Unrun within-model validity check: compare ρ̂ (0.66 EA / 0.70 US) with the autocorrelation of realized quarterly inflation (same series, same sample period).

### 1.2 "Why Anderson–Hsiao and not Arellano–Bond, Blundell–Bond or a split-panel jackknife?" **(check)**
- **First differences alone** are not enough: the differenced own lagged forecast contains the same idiosyncratic shock as the differenced error, a mechanical negative covariance that pushes γ̂ toward zero or below.
- **Arellano–Bond** (all lagged levels as instruments, GMM) is efficient but the instrument matrix grows with T(T−1)/2 per individual; with tens of thousands of individuals `pgmm` was infeasible in May (it times out). Proliferation of instruments is a second argument.
- **Blundell–Bond (system GMM)** needs E[ΔE_{i,t} α_i] = 0, i.e. stationary individual biases. That is hard to defend for households during 2021–23, and lagged differences are weak instruments for the levels equation if persistence is near one.
- **Split-panel jackknife** (Dhaene–Jochmans) extrapolates the O(1/T) Nickell bias, but the two halves of a long panel span different inflation regimes, and the 1/T scaling does not hold for the ratio γ = c₂/(c₁+c₂) (the biases of ĉ₁ and ĉ₂ do not scale symmetrically).
- **Anderson–Hsiao** uses a small fixed set of lagged levels, is a plain 2SLS (`fixest::feols`), needs no stationarity condition and is feasible at this N. Its cost is lower efficiency. Its one weak point, contamination of a close lag by measurement error, is what the iv9 instrument fixes (the old note was written for the close lag, which is now "iv6").

### 1.3 "Why not a Coibion–Gorodnichenko forecast-error-on-revision regression as a check?" **(check)**
- It uses consensus forecasts, so individual variation is averaged out and no group-level gain exists.
- In a sample with a surge followed by a sharp reversal (2021–22 up, 2023–25 down) the covariance of revisions and forecast errors mixes overreaction with mean reversion of inflation, so it cannot separate "agents overreacted" from "the process mean-reverted". The May note claimed that the coefficient even changed sign in the CES sample. That was never re-run on the current sample; run it before asserting it.

### 1.4 "The sample is a single extraordinary regime; the steady state cannot hold."
- Already in the paper: the steady state is flagged as ill-suited for 2020–26, the US 2013–19 columns serve as the calmer period, and the EA window analysis was dropped because it is not identified (first-stage F ≈ 6.0 for the 2024-on window).
- **Interpretation under time-varying parameters.** γ̂ and ρ̂ come from a linear estimating equation, so they are weighted averages of the period-specific coefficients (weights from the within-individual variation of the regressor) and σ̂²_π is a simple average of bin variances. All three remain interpretable as sample-period averages.
- **λ̃ is different.** λ̃̂ = 2ρ̂²(1−γ̂)σ̂²_π is a nonlinear function of averages, and it is structurally meaningful only at the fixed point. The product of averages is not the average of products. The sign of the resulting bias is indeterminate (γ̂ and σ̂²_π move together over the surge but enter with opposite signs); the May argument for a definite sign was muddled, so do not claim one. At group level it is exact only if γ_i, ρ_i and σ²_i are uncorrelated within the group.
- **Group comparisons need the distortion to be symmetric across groups** (not in the paper). If groups re-learn the inflation process at different speeds after 2022 (for example college graduates faster), gaps in σ²_π and λ̃ confound information costs with transition dynamics. There is no clean test in the EA; the US 2013–19 comparison is the only partial check and has low power. Say this in Limitations.
- **The decomposition leans on the steady state more often than a pure γ estimate:** γ constant, bin variance equal to σ²_π only at the fixed point, σ²_ν from the steady-state relation (the last two are the novel uses).

### 1.5 "You report non-significant differences as findings" / multiple testing
- The headline is non-rejection, framed as "the standard errors do not rule out meaningful gaps". To back this with a power statement, compute the minimum detectable difference (≈ 2.8 × SE of the group difference at 80% power) from the SEs in `res_EA$main$tests` / `res_US$main$tests` and compare it to γ̂ ≈ 0.06–0.08.
- Multiple testing: eight γ-equality tests with smallest p = 0.166, so any correction only strengthens the non-rejection. For the σ²_π gaps (all eight p < 0.01) check the exact p-values against Bonferroni (0.05/8 = 0.00625) or Holm before claiming they survive a correction.

### 1.6 "Selection into the panel (attrition) differs by group."
- The current sample has no minimum number of observations per respondent (at least one observation with the three quarterly lags; the old 15-observation threshold is gone), so the old objection about selecting on 18+ months of participation no longer applies in that form.
- What remains: groups may differ in panel depth. Evidence in the paper: appendix figures on attrition and panel depth by group. The selection check (respondents reaching the raw-observation cap) is in `claude_logs/session_2026-10-29.md`. The old review marked the attrition point as "checked".

### 1.7 "Your γ̂ (0.06–0.08) is far below other estimates."
- The iv6 result is the direct demonstration: a measurement-error-contaminated instrument inflates γ̂ more than four-fold (EA 0.275, US 0.381) and cuts ρ̂ to about 0.16. Pooled OLS with individual intercepts biases γ̂ the other way (section 2 below).
- A level specification with the lagged own forecast (as in Reiche et al. 2025, long monthly panels, ĝ ≈ 0.65) has the same mechanism: classical measurement error in the lagged own forecast biases its coefficient down, and g = 1 − β₁/(ρλ) goes up. Magnitude not checked; frequency and specification also differ; Nickell bias should be small there (T ≈ 55). One sentence for the Instrument Choice paragraph.

---

## 2. Derivation worth keeping: why the pooled (cross-sectional) model is biased **(check)**

Written on paper in May 2026 in the quarterly notation, translated here to the generic one-period notation on 2026-11-15 and **not re-derived since**; verify before it goes into an appendix. The paper only argues this in words (03_estimation, intercept paragraph).

Pooled model with a common intercept: π_{i,t+1|t} = α + c₁ π_{i,t|t-1} + c₂ π_t + η_{i,t}, with η_{i,t} = (α_i − α) + u_{i,t}; α_i is orthogonal to aggregate inflation and to u. Let σ_α² = Var(α_i), and let a tilde denote the residual after partialling out the other regressor (Frisch–Waugh–Lovell).

1. π_t is the same for all i, so Cov(π_t, α_i) = 0. Only the own lagged forecast correlates with α_i. Iterating the updating equation, π_{i,t|t-1} = α_i/(1−c₁) + c₂ Σ_j c₁^j π_{t-1-j} + Σ_j c₁^j u_{i,t-1-j}, hence Cov(π_{i,t|t-1}, α_i) = σ_α²/(1−c₁) > 0.
2. **ĉ₁ is biased up:** B₁ = [σ_α²/(1−c₁)] / Var(π̃_{i,t|t-1}) > 0.
3. **ĉ₂ is biased down:** B₂ = a₁ [σ_α²/(1−c₁)] / Var(π̃_t) > 0 with a₁ = Cov(π_t, π_{i,t|t-1})/Var(π_{i,t|t-1}) > 0; ĉ₂ = c₂ − B₂, because partialling π_t out of π_{i,t|t-1} makes π̃_t negatively correlated with α_i.
4. **γ̂ is biased down, always:** plim γ̂ − γ = −(B₂c₁ + c₂B₁) / [(c₁+c₂+B₁−B₂)(c₁+c₂)] < 0. The two biases never offset because γ is a share: a higher ĉ₁ shrinks the share of ĉ₂, a lower ĉ₂ shrinks the numerator.
5. **ρ̂ = ĉ₁+ĉ₂ is biased up.** Using the equal-R² property of the two-regressor projection, B₂ > B₁ iff ã₁ := Cov(π_{i,t|t-1}, π_t)/Var(π_t) > 1. Under the model ã₁ = c₂ρ/(1−c₁ρ), which is below 1 whenever ρ < 1 (ã₁ < 1 ⇔ ρ(c₁+c₂) < 1 ⇔ ρ² < 1). So B₂ < B₁ and ρ̂ − ρ = B₁ − B₂ > 0.
6. The larger σ²(E)/σ²(π) in the survey does not push ã₁ above 1: ã₁ depends on the covariance of expectations with inflation, and the variance added by α_i and idiosyncratic noise is orthogonal to π.

---

## 3. Open text items not covered by `CLAUDE.md`

- **Limitations:** the two sentences from 1.1 (observational equivalence) and 1.4 (symmetric distortion across groups; λ̃ built from group means).
- **Income paragraph (05_results):** the argument that higher stakes r of low-income households lower λ̃ mechanically has a counterpart in the opposite direction (richer households with assets face higher stakes; Di Bartolomeo, Ferlaino & Serpieri 2026, Sapienza WP 280, in the bib as `bartolomeo_inflation_nodate`, uncited). Either reconcile ("both can hold: savers vs. liquidity-constrained") or leave the sentence conditional.
- **Tenure paragraph (06_discussion):** add Kim & Binder (2023, AEJ: Macroeconomics 15(2), 254–278) next to Gautier & Montornès; not in the bib.
- **Instrument Choice (06_discussion):** the one sentence from 1.7.
- **Bib housekeeping:** `bartolomeo_inflation_nodate` has no year; `macaulay_heterogeneity_2026` should carry JMCB 58(4); check the author list of `link_attention_2024` (CESifo WP 10858 lists Link, Peichl, Roth, Wohlfart).

---

## 4. Robustness ideas not run (candidates if a referee asks)

- Annual specification (12-month lags on the annual series, no conversion to quarterly rates) and non-seasonally-adjusted HICP: the paper's approximations are the timing assumption, the geometric rescaling of the 12-month forecast and X-13 adjustment.
- Group assignment by first-observed instead of most-frequent group for time-varying characteristics (income, age); report the share of respondents whose most-frequent group differs from the first-observed one.
- Minimum detectable group difference in γ (see 1.5).
- Early- vs. late-tenure subsample check of the group gaps (already an open item in `CLAUDE.md`).
- ρ̂ against the autocorrelation of realized quarterly inflation (see 1.1).

---

## 5. Where more detail lives (git history, commit `69f5549`)

- `latex/notes_for_later/biases_comprehensive.md`: longer Nickell / Anderson–Hsiao / measurement-error derivations (the appendix has the current measurement-error derivation).
- `latex/notes_for_later/steady_state_assumption.md`, sections 1–5: tutorial on the Kalman recursion and the Riccati fixed point.
- `latex/notes_for_later/PAPER_REVIEW_2026-05-08.md`: the old adversarial review of the May draft (mostly obsolete).
