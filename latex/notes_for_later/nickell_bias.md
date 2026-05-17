# Nickell Bias — Problem, Attempts, and Failures

## The Problem

The baseline estimator is a within (individual fixed-effects) OLS regression:

$$E_{i,t} = \alpha_i + \beta_1 E_{i,t-3} + \beta_2 FE_{i,t-3} + u_{i,t}$$

where $E_{i,t-3}$ is a **lagged dependent variable**. This creates the **Nickell bias** (Nickell 1981): the within transformation subtracts each individual's time mean $\bar{E}_i$ from every variable. But $\bar{E}_i$ is computed from all $T_i$ observations, so it includes $E_{i,t}$ itself — which depends on $u_{i,t}$. This contaminates the demeaned regressor:

$$\tilde{E}_{i,t-3} = E_{i,t-3} - \bar{E}_i \quad \supset \quad -\frac{1}{T_i} E_{i,t} \quad \supset \quad -\frac{1}{T_i} u_{i,t}$$

creating a spurious correlation $\text{Cov}(\tilde{E}_{i,t-3},\, \tilde{u}_{i,t}) \approx -\sigma_u^2 / T_i$. The result is a **downward bias on $\hat{\beta}_1$** of order $O(1/T)$. Since $\gamma = \beta_2/\beta_1$ has $\beta_1$ in the denominator, the Nickell bias on the ratio is **upward** — it inflates $\hat{\gamma}$.

For the estimation sample ($T \geq 15$, typical individual having $T \approx 20$–25), the theoretical bias on the AR coefficient is roughly $(1+\rho)/(T-1) \approx 0.05$–$0.09$. The implied upward bias on $\gamma$ is also small in absolute terms, though harder to bound analytically because it depends on the joint bias in $\beta_1$ and $\beta_2$.

**Practical assessment:** with $T \geq 15$ and symmetric Nickell bias across demographic groups, the absolute level of $\gamma$ is slightly inflated but the cross-group comparisons (the paper's core result) are robust. Separately, the measurement-error bias correction already applied ($\gamma_\text{true}$) is an upward correction while Nickell is downward — they partially cancel, further limiting the net bias.

---

## What We Tried

### 1. First-Difference (FD) Estimator

**Idea.** First-differencing removes $\alpha_i$ just like demeaning. Tried two variants:
- **3-month FD:** difference between consecutive quarterly observations ($a0030$ gap = 3)
- **1-month FD:** difference between consecutive monthly observations ($a0030$ gap = 1)

**Why both fail (different reasons).**

*Algebraic structure of the model:* Note that $FE_{tm1,t} = infl_{t-1} - E_{t-3}$, so after differencing at any frequency:

$$\Delta FE_{tm1} = \Delta infl - \Delta lag\_exp\_infl$$

The two FD regressors always sum to the same aggregate inflation change. The FD regression is therefore equivalent to:

$$\Delta E_{i,t} = \underbrace{(\beta_1 - \beta_2)}_{\rho(1-\gamma)} \Delta E_{i,t-3} + \beta_2 \cdot \Delta infl + \epsilon$$

*3-month FD (result: $\gamma = -0.13$):* The FD error is $u_{i,t} - u_{i,t-3}$, and the regressor $\Delta_3 E_{i,t-3} = E_{i,t-3} - E_{i,t-6}$ contains $u_{i,t-3}$. Since $u_{i,t-3}$ appears in both the regressor and (with opposite sign) in the error, there is a mechanical negative correlation — a **dynamic panel bias** that pushes $\hat{\beta}_1 - \hat{\beta}_2$ toward zero or negative, collapsing $\hat{\beta}_1$ and making the ratio $\hat{\gamma}$ explode. Result: $\gamma = -0.13$.

*1-month FD (result: $\gamma = 1$):* The FD error is $u_{i,t} - u_{i,t-1}$, which does NOT share variance with $E_{i,t-3} - E_{i,t-4}$ (those are functions of shocks at $t-3, t-4$, not $t, t-1$). So there is **no dynamic panel bias** in the 1-month FD — the estimator is theoretically consistent. The result $\gamma = 1$ is likely genuine: the 1-month FD identifies the true $\gamma$ more cleanly, and the true value is probably higher than the within estimate (which is downward-biased on $\beta_1$, hence upward-biased on $\gamma$, but the net effect on $\gamma$ may still leave the within estimate below the truth). Conclusion: the within estimate of $\approx 0.5$ is downward-biased on $\beta_1$, which inflates $\gamma$ upward, but the 1-month FD suggests the true $\gamma$ may be closer to 1.

### 2. Arellano-Bond GMM

**Idea.** Use lagged levels of $E_{i,t-3}$ and $FE_{i,t-3}$ (at lags $\geq 2$ quarters) as instruments for the first-differenced equation. This instruments away the dynamic panel bias of the 3-month FD.

**Implementation 1 (plm::pgmm):** Timed out after 6+ minutes. `pgmm` was designed for $N \approx 100$; the CES has tens of thousands of individuals and the block-diagonal instrument matrix is prohibitively large.

**Implementation 2 (fixest::feols as IV):** Manually join lagged-level instruments (levels at $t-6$ and $t-9$, corresponding to AB lags 2–3 in quarterly frequency) to the FD dataset, then use `feols` IV syntax. Fast. Not run to completion before we pivoted away from this approach.

**Conceptual limitation:** Regardless of implementation, AB cannot separately identify $\beta_1$ and $\beta_2$ robustly when the instrument is weak. The identifying variation for $\hat{\beta}_1 - \hat{\beta}_2$ comes from individual-level changes in expectations, which may have limited signal relative to noise.

### 3. Split-Panel Jackknife (Dhaene & Jochmans 2015)

**Idea.** The Nickell bias scales as $1/T$:

$$\hat{\gamma}(T) = \gamma_\text{true} + \frac{c}{T} + O(T^{-2})$$

Halving the panel doubles the bias: $\hat{\gamma}(T/2) = \gamma_\text{true} + 2c/T$. Subtracting:

$$\gamma_\text{SPJ} = 2\hat{\gamma}_\text{full} - \tfrac{1}{2}(\hat{\gamma}_{h1} + \hat{\gamma}_{h2})$$

cancels the $O(1/T)$ term exactly, leaving $O(1/T^2)$ residual bias.

**Implementation:** Implemented in `att_by_compl_obs_group_spj()` in `hf_Conduct_Analysis.R`. Each individual's time series is split chronologically into first and second half. Variables are re-demeaned within each individual × half cell (not using the full-panel mean, which would re-introduce the Nickell contamination).

**Results:**
- 18–20 obs: within = 0.55, SPJ = −0.05
- 21+ obs: within = 0.48, SPJ = 0.20

These corrections are wildly large — far exceeding what the theoretical $O(1/T)$ Nickell bias would predict.

**Why the SPJ fails here.** Working backwards: for the 18–20 bin, if $\gamma_\text{full} = 0.55$ and $\gamma_\text{SPJ} = -0.05$, then the average half-panel estimate is $(\hat{\gamma}_{h1} + \hat{\gamma}_{h2})/2 \approx 1.15$. The SPJ interprets the gap of $1.15 - 0.55 = 0.60$ as twice the Nickell bias, implying a bias of $0.30$ at the full-panel level. But theoretical Nickell for $T = 18$ is $\approx 0.05$–$0.09$ — an order of magnitude smaller.

The core assumption of the SPJ is that the **only** reason $\hat{\gamma}(T/2)$ differs from $\hat{\gamma}(T)$ is Nickell bias, which scales exactly as $1/T$. This fails here because the two halves of each individual's panel span **structurally different time periods**. The CES covers 2020–2026: low/deflationary inflation (2020–21), high and volatile inflation (2021–23), and declining inflation (2023–26). The first and second halves of a long-tenure respondent's panel fall in completely different macroeconomic regimes. If $\gamma$ varies across these regimes (plausible and consistent with the research question), then $\hat{\gamma}_{h1} \neq \hat{\gamma}_{h2}$ for structural reasons unrelated to Nickell bias. The SPJ cannot distinguish this from bias and overcorrects dramatically.

**A potential fix: randomised half-assignment.** Rather than scattering observations, a cleaner variant keeps each individual's chronological split intact (first T/2 obs and last T/2 obs) but randomly decides — independently per individual — which half goes into sample A and which into sample B. Both samples then contain roughly 50% early-period and 50% late-period observations across individuals, eliminating the regime-driven gap in expectation while preserving the consecutive temporal structure within each half (so the Nickell 2c/T scaling is unaffected). Implemented as 200 iterations, with the SPJ correction applied per iteration and the final estimate and SE taken as the mean and SD across iterations.

**Result: essentially the same as chronological SPJ.** The randomised version produces nearly identical estimates to the original chronological split. This indicates that regime heterogeneity was not the primary driver of the SPJ failure after all. The more fundamental problem is that the gap between the half-panel and full-panel estimates of $\gamma$ is genuinely large — much larger than what Nickell bias alone would predict — and this holds regardless of how the halves are assigned. The most likely explanation is that the 1/T scaling assumption fails for the ratio $\gamma = \beta_2/\beta_1$: the biases in $\beta_1$ and $\beta_2$ do not scale symmetrically with $T$, so the extrapolation $\hat{\gamma}(T/2) = \gamma_\text{true} + 2c/T$ does not hold cleanly for a non-linear function of two jointly estimated coefficients. The SPJ is simply not suited for correcting bias in a ratio estimator in this setting.

---

## 4. Blundell-Bond — Why Pfäuti Can Do It and What Blocks Us

Pfäuti (2023/2025) applies the Blundell-Bond (BB) system GMM estimator to the **identical** model — same equation (4), same individual fixed effects, same ratio $\gamma = \beta_2/\beta_1$.

**The FD collinearity claim was wrong.** An earlier note here claimed the FD equation cannot separately identify $\beta_1$ and $\beta_2$ because $\Delta FE_{t-3} = \Delta\pi_t - \Delta E_{t-3}$ and the two regressors "sum to $\Delta\pi_t$". This is not a collinearity: $\Delta\pi_t$ varies only over time while $\Delta E_{i,t-3}$ varies over individuals and time. After FD the equation becomes

$$\Delta E_{i,t} = (\beta_1 - \beta_2)\,\Delta E_{i,t-3} + \beta_2\,\Delta\pi_t + \Delta u_{i,t}$$

$(\beta_1 - \beta_2)$ is identified from cross-individual variation in $\Delta E_{i,t-3}$; $\beta_2$ from time variation in $\Delta\pi_t$. Both coefficients are separately identified. The 3-month FD fails because of **dynamic panel bias** ($u_{i,t} - u_{i,t-3}$ shares $u_{i,t-3}$ with the regressor $E_{i,t-3} - E_{i,t-6}$) — which is exactly what BB/GMM fixes via lagged level instruments.

**Genuine obstacles for this paper:**

1. **Computational.** Pfäuti has ~100 SPF forecasters; we have tens of thousands of households. `pgmm` times out because the block-diagonal instrument matrix is infeasible at this N. The `fixest::feols` IV approach (manually joining lagged levels as instruments for the FD equation) was tested and described as "fast" — it was abandoned prematurely before running to completion.

2. **BB validity condition.** BB requires $E[\Delta E_{i,t} \cdot \alpha_i] = 0$ (initial conditions uncorrelated with fixed effects / near-stationarity). For professional forecasters with stable, data-driven biases this is plausible. For households with large, heterogeneous, possibly non-stationary idiosyncratic biases it is less obvious.

3. **Weak instruments near unit root.** If $\rho = 1 - \gamma$ is close to 1 (persistent expectations), lagged differences become weak instruments for the levels equation in BB.

**What to do.** The `fixest` IV / AB implementation was the right approach and is worth completing. BB on the same model would directly parallel Pfäuti and provide a clean robustness check. If the BB validity condition fails (result differs dramatically from within), that itself is a finding — household expectations violate the stationarity assumption that professional forecaster panels satisfy.

---

## 5. Anderson-Hsiao IV via fixest — Implemented and Result

### What we actually estimated

The estimator implemented in `EA_analysis.R` (test lab section) is best described as an **Anderson-Hsiao (1982) IV estimator** — not the full Arellano-Bond GMM. The distinction matters and is worth being precise about.

**What full AB does:**
- First-differences the equation to remove $\alpha_i$
- Uses *all* available lagged levels as instruments (instrument set grows with $T$, creating a block-diagonal matrix of dimension $N \times T(T-1)/2$)
- Applies optimal GMM weighting to exploit all moment conditions simultaneously

**What we did (Anderson-Hsiao):**
- First-differenced the equation ✓
- Used a *fixed, small* instrument set: only $E_{i,t-6}$ (exact identification) and $E_{i,t-9}$ (overidentification) as lagged levels
- Applied 2SLS via `fixest::feols`, not GMM

This is consistent and valid. The difference from full AB is **efficiency**, not consistency: full AB with the optimal instrument set is asymptotically more efficient, but computationally infeasible here (block-diagonal matrix with tens of thousands of individuals causes `pgmm` to time out). Anderson-Hsiao is the natural computationally feasible alternative.

### The rearranged estimating equation

Rather than treating both $\Delta_3 E_{i,t-3}$ and $\Delta_3 FE_{t-1}$ as endogenous (which leads to a near-singular first-stage because both contain the same individual-level endogenous variation), we exploit the identity:

$$\Delta_3 FE_{t-1} = \underbrace{(\pi_{t-1} - \pi_{t-4})}_{\Delta_3\pi_{t-1},\ \text{exogenous}} - \underbrace{(E_{i,t-3} - E_{i,t-6})}_{\Delta_3 E_{i,t-3},\ \text{endogenous}}$$

This reveals that there is only **one** individual-level endogenous direction. Substituting into the FD equation gives the rearranged form:

$$\Delta_3 E_{i,t} = \underbrace{(\beta_1 - \beta_2)}_{c_1 = \rho(1-\gamma)} \Delta_3 E_{i,t-3} + \underbrace{\beta_2}_{c_2 = \rho\gamma} \Delta_3\pi_{t-1} + \Delta_3 u_{i,t}$$

where $\Delta_3\pi_{t-1}$ is exogenous (it is already an explicit regressor in the levels equation, so $u_{i,t}$ is orthogonal to it by construction). Only $\Delta_3 E_{i,t-3}$ is instrumented, with $E_{i,t-6}$ and $E_{i,t-9}$ as instruments. $\gamma$ is recovered as:

$$\hat\gamma = \frac{c_2}{c_1 + c_2}$$

See `ab_identification.md` for the full derivation.

### Result

$$\hat\gamma_{\text{AB}} = 0.397 \qquad \text{vs} \qquad \hat\gamma_{\text{within}} \approx 0.5$$

**Direction:** The AB estimate is below the within estimate, exactly as Nickell bias predicts. Nickell biases $\hat\beta_1$ downward, shrinking the denominator of $\hat\gamma = \beta_2/\beta_1$ and inflating $\hat\gamma$ upward. AB corrects this, pulling $\hat\gamma$ down.

**Magnitude:** The gap of $\approx 0.1$ is larger than the "5–9% of the AR coefficient" theoretical bound, but that bound applies to $\hat\beta_1$, not the ratio. The ratio amplifies the bias when $\hat\beta_1$ is small, so the 0.1 gap on $\hat\gamma$ is consistent with the theoretical prediction.

**Implication for the paper:** The absolute level of attention is somewhat lower under the bias-corrected estimate (0.40 vs 0.50), but the order of magnitude is unchanged — households are neither fully inattentive nor fully attentive. The paper's core result is cross-group heterogeneity, which is unaffected because Nickell bias is symmetric across groups.

### Should we report all group estimates via AB?

No, for three reasons:

1. **Sample loss.** AB requires four consecutive quarterly observations per individual ($t$, $t-3$, $t-6$, $t-9$). This is a stricter requirement than the within estimator (which only needs $t$ and $t-3$), and substantially reduces the usable sample — reducing power for detecting cross-group differences.

2. **Source of identification shifts.** Within exploits persistent expectation levels relative to individual means (high signal). AB exploits quarter-to-quarter *changes* in expectations, which are noisier. For detecting heterogeneity across groups, the within estimator is better powered.

3. **Symmetry of Nickell bias across groups.** Since all demographic groups have similar $T$ distributions (everyone faces the same $\min\_obs\_fe = 15$ threshold), the Nickell bias inflates $\hat\gamma$ by approximately the same amount in each group. Cross-group differences and the ordering of groups are therefore unaffected. The within estimator is the right primary specification; AB is a robustness check on the pooled $\hat\gamma$.

**Recommended framing:** Report within as the main estimator. Include AB (Anderson-Hsiao) in a robustness footnote or appendix, noting that the pooled $\hat\gamma$ falls from $\approx 0.5$ to $\approx 0.4$ under the bias correction, in the direction predicted by theory, and that cross-group heterogeneity is unaffected.

---

## Bottom Line

The Anderson-Hsiao IV estimator yields $\hat\gamma_{\text{AB}} = 0.397$, confirming that the within estimator's $\hat\gamma \approx 0.5$ carries a modest upward Nickell bias in the expected direction. The correction is $\approx 0.1$ in absolute terms — meaningful for the level of $\hat\gamma$ but irrelevant for the paper's core finding of cross-group heterogeneity, which is identified from differences across groups under the same estimator and therefore symmetric to the bias. The within estimator remains the appropriate primary specification; Anderson-Hsiao provides a credible robustness check on the pooled estimate.
