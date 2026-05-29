# E_{t-7} as Alternative AH Instrument: Theoretical Motivation and Empirical Findings

---

## 1. Motivation

The baseline AH IV uses $E_{i,t-6}$ to instrument $\Delta_3 E_{i,t-3} = E_{i,t-3} - E_{i,t-6}$. The contamination problem: the measurement error $\xi_{t-6}$ in the observed $E_{t-6}^{\text{obs}} = E^*_{t-6} + \xi_{t-6}$ appears with sign $-1$ in the endogenous regressor $d\_E\_{tm3}$. This contaminates both the instrument and the regressor simultaneously, biasing $\hat{c}_1^{IV}$ and hence $\hat{\gamma}$.

The natural question: **can we use $E_{i,t-7}$ as instrument instead?** $\xi_{t-7}$ does not appear in $E_{t-3} - E_{t-6}$, so the contamination channel is absent by construction.

---

## 2. Theoretical Properties of the E_{t-7} Instrument

### Validity

For $E_{t-7}$ to be a valid AH instrument it must be:

1. **Relevant**: $\text{Cov}(E_{t-7},\, \Delta_3 E_{t-3}) \neq 0$
2. **Exogenous**: $\text{Cov}(E_{t-7},\, \Delta_3 u_{i,t}) = 0$

Under an AR(1) process for $E^*$ with monthly persistence $\rho$:

$$\text{Cov}(E^*_{t-7},\, E^*_{t-3} - E^*_{t-6}) = \rho^4\,\text{Var}(E^*) - \rho\,\text{Var}(E^*) = \rho(\rho^3-1)\,\text{Var}(E^*) < 0$$

For comparison, the $E_{t-6}$ first-stage covariance (true, without contamination) is $(\rho^3-1)\,\text{Var}(E^*)$. The ratio is $\rho$, so $E_{t-7}$ is theoretically weaker by a factor of $\rho$ — small when monthly persistence is high.

Exogeneity: $\Delta_3 u_{i,t} = u_{i,t} - u_{i,t-3}$. Since $E_{t-7}$ predates both $u_t$ and $u_{t-3}$ under the structural model, $\text{Cov}(E_{t-7},\, \Delta_3 u_{i,t}) = 0$ holds under the same assumptions as for $E_{t-6}$.

### Why measurement error in E_{t-7} does not bias the IV estimate

$E^{\text{obs}}_{t-7} = E^*_{t-7} + \xi_{t-7}$. Since $\xi_{t-7}$ is independent of $\xi_{t-3}$ and $\xi_{t-6}$ (time-independence of measurement errors), and independent of $\Delta_3 E^*_t$:

$$\text{Cov}(E^{\text{obs}}_{t-7},\, \Delta_3 E^{\text{obs}}_t) = \text{Cov}(E^*_{t-7},\, \Delta_3 E^*_t)$$
$$\text{Cov}(E^{\text{obs}}_{t-7},\, \Delta_3 E^{\text{obs}}_{t-3}) = \text{Cov}(E^*_{t-7},\, \Delta_3 E^*_{t-3})$$

Measurement error in $E_{t-7}$ attenuates the first-stage coefficient (via $\text{Var}(E^{\text{obs}}_{t-7}) > \text{Var}(E^*_{t-7})$ in the denominator), but it attenuates the reduced form equally. The attenuation cancels in the IV ratio $c_1 = \text{Cov}(Z, \Delta_3 E_t)/\text{Cov}(Z, \Delta_3 E_{t-3})$, so $\hat{c}_1^{E_{t-7}}$ is consistent.

---

## 3. Empirical Results (ECB CES estimation sample)

All results use the common sample $\{i,t : E_{i,t-7} \neq \text{NA}\}$, with CP weighting.

### First-stage comparison

| Instrument | First-stage coefficient | First-stage F-stat |
|---|---|---|
| $E_{t-6}$ | $-0.294$ | $108{,}709$ |
| $E_{t-7}$ | $-0.061$ | $4{,}096$ |

The 4.8× difference in first-stage coefficients is the central empirical fact. The $E_{t-6}$ first stage is dominated by its **mechanical** appearance in $\Delta_3 E_{t-3} = E_{t-3} - E_{t-6}$ (coefficient $-1$), amplified by the measurement error contamination term $-\text{Var}(\xi_{t-6})$ in the numerator. $E_{t-7}$ has neither. Its first stage reflects pure AR dynamics only.

The $F = 4{,}096$ for $E_{t-7}$ is not "weak" by conventional thresholds, but the 4.8× gap in first-stage strength is entirely attributable to the mechanical/contamination component of $E_{t-6}$.

### Second-stage results

|  | $c_1$ | $c_2$ | $\hat{\gamma} = c_2/(c_1+c_2)$ |
|---|---|---|---|
| $E_{t-6}$ IV (unrestricted sample) | $\approx 0.105$ | $\approx 0.040$ | $0.276$ |
| $E_{t-6}$ IV, bias-corrected ($\gamma^*$) | $\approx 0.117$ | $\approx 0.040$ | $0.255$ |
| $E_{t-7}$ IV | $0.522$ | $0.040$ | $0.071$ |

**$c_2 \approx 0.040$ is identical across all three.** This is expected: $c_2$ is identified from exogenous variation in $\Delta_3\pi_{t-1}$, which is the same regardless of instrument. The entire discrepancy in $\hat{\gamma}$ originates from $c_1$.

$E_{t-6}$ IV gives $c_1 \approx 0.105$; $E_{t-7}$ IV gives $c_1 = 0.522$ — a **5× difference**. Since $E_{t-7}$ is unbiased for $c_1$, this is the best available estimate of the true structural coefficient.

**Implied persistence.** In the model $c_1 = \rho(1-\gamma)$ and $c_2 = \rho\gamma$, so quarterly inflation persistence $\rho = c_1 + c_2 = 0.562$, and monthly persistence $\rho^{1/3} \approx 0.826$. The expression $c_1^{1/3} \approx 0.805$ approximates the monthly persistence of $E^*$ itself (treating $E^*$ as a pure AR(1) with quarterly coefficient $c_1$); the two nearly coincide because $\gamma \approx 0.07$ is small, making $c_1 \approx \rho$.

### Sample composition check

Running $E_{t-6}$ IV on the same restricted sample (observations with $E_{t-7}$ non-missing) gives $\hat{\gamma} = 0.276$ — essentially identical to the full-sample result. The discrepancy between the two instruments is **not** a sample-selection artefact.

---

## 4. Why the Bias Correction Fails

The correction formula is:

$$\hat{c}_1^{\text{corr}} = \hat{c}_1^{IV} \cdot \frac{\hat{m}_g}{\hat{m}_g + \hat{\sigma}^2_{\xi,g}}$$

where $\hat{m}_g = \widehat{\text{Cov}}(E_{t-6}, \Delta_3 E_{t-3})$ and $\hat{\sigma}^2_{\xi,g}$ is estimated from rounding propensities.

To move $c_1$ from $0.105$ to the E_{t-7}-implied $0.522$, the correction factor $\hat{m}_g/(\hat{m}_g + \hat{\sigma}^2_{\xi,g})$ would need to equal $\approx 4.97$. In practice it equals $\approx 1.11$ (moving $c_1$ only to $0.117$). The correction is capturing roughly $2\%$ of the true bias.

**Root cause:** $\hat{\sigma}^2_{\xi,g}$ estimated from rounding propensities measures only the **grid-rounding component** of survey measurement error. It misses:
- Random response noise (inattention, recall error)
- Anchoring to salient reference values
- Reference period confusion (yoy vs.\ qoq, real vs.\ nominal)
- Question framing effects

The true measurement error variance $\sigma^2_\xi$ is apparently an order of magnitude larger than what rounding propensities identify. The $E_{t-7}$ comparison reveals this directly: it is the only estimate of $c_1$ that does not depend on a model of $\sigma^2_\xi$.

Formally: from $\hat{m}_g \approx -0.294 \times \text{Var}(E^{\text{obs}}_{t-6})$ and the ratio above,

$$\frac{\sigma^2_\xi}{\text{Var}(E^*)} \approx 1$$

i.e., the measurement error variance is roughly equal to the true variance of expectations. Survey responses are approximately 50\% noise. The rounding-based estimate is far below this.

---

## 5. Interpretation and Implications

### Which estimate to believe?

| Source | $\hat{\gamma}_{\text{pop}}$ | Condition for validity |
|---|---|---|
| $E_{t-6}$ IV (raw) | $0.276$ | $E_{t-6}$ exogenous, no ME bias |
| $E_{t-6}$ IV, $\gamma^*$ | $0.255$ | Rounding-based $\hat{\sigma}^2_\xi$ correct |
| $E_{t-7}$ IV | $0.071$ | $E_{t-7}$ exogenous, ME in $E_{t-7}$ time-independent |

If $E_{t-7}$ is a valid instrument — the theoretical case for which is at least as strong as for $E_{t-6}$ — then $\gamma_{\text{true}} \approx 0.07$, not $0.255$. This would imply households are far more inattentive than the main estimates suggest, and that the rounding correction dramatically under-corrects.

### What this means for the paper

1. The main results ($\gamma^* \approx 0.25$) may be substantially upward biased even after the bias correction, because the correction methodology (rounding-based $\hat{\sigma}^2_\xi$) is insufficient to capture the full measurement error.

2. The $E_{t-7}$ comparison is not a "robustness check that validates the main result." It is evidence of a potential fundamental limitation of the identification strategy.

3. The appropriate framing is likely: the $E_{t-7}$ IV provides an alternative estimate that, if taken at face value, implies $\gamma \approx 0.07$ — far below the bias-corrected $\gamma^*$. The gap between the two is informative about the magnitude of total survey measurement error relative to what rounding propensities alone can identify.

4. For publication/thesis: this is an honest and important finding that strengthens rather than weakens the paper, provided it is reported clearly. It motivates future work on better measurement error identification (e.g., using validation surveys, administrative data cross-checks, or field experiments).

---

## 6. Why $\hat{\gamma}(E_{t-9}) < \hat{\gamma}^{\text{pooled}}$: ME in Levels Models

The paper derived (Section 4) that pooled OLS gives $\hat{\gamma}^{\text{pooled}} < \gamma_{\text{true}}$ because heterogeneous persistent biases $\alpha_i$ in the common-intercept model bias $\hat{c}_1$ upward and $\hat{c}_2$ downward. But empirically $\hat{\gamma}(E_{t-9}) \approx 0.065 < \hat{\gamma}^{\text{pooled}}$, which contradicts that ordering. The resolution is that the paper's derivation assumed clean survey data.

**ME attenuation in levels models.** In pooled OLS and GFE, $E_{t-3}$ sits on the RHS as a regressor and is measured with error $\xi_{t-3}$. Since $\pi_{t-1}$ (actual inflation) is measured without error, the standard EIV attenuation applies only to $\hat{c}_1$:

$$\hat{c}_1^{\text{pooled}} \xrightarrow{p} c_1 \cdot \frac{\text{Var}(E^*_{t-3})}{\text{Var}(E^*_{t-3}) + \sigma^2_\xi}$$

With $\sigma^2_\xi \approx \text{Var}(E^*)$ (the 50\% noise finding), this attenuation factor is roughly $0.5$, pushing $\hat{c}_1$ far below its true value and $\hat{\gamma}$ far above. This ME-attenuation effect is **not** captured in the paper's pooled-bias derivation, which only modelled the $\alpha_i$-dispersion mechanism.

**The two forces and their net effect.**

| Mechanism | Effect on $\hat{c}_1$ | Effect on $\hat{\gamma}$ |
|---|---|---|
| $\alpha_i$ dispersion (FE-dispersion) | ↑ (upward bias) | ↓ |
| ME attenuation of $E_{t-3}$ | ↓ (attenuation) | ↑ |

With severe ME, the attenuation effect dominates, leaving $\hat{\gamma}^{\text{pooled}} > \gamma_{\text{true}}$. The ordering is then: $\gamma_{\text{true}} < \hat{\gamma}^{\text{pooled}} < \hat{\gamma}^{\text{GFE}} < \hat{\gamma}^{\text{AH}}(E_{t-6})$ — all estimators overstate true $\gamma$, with AH($E_{t-6}$) most severely (instrument ME), pooled least severely (partial cancellation of FE-dispersion and ME-attenuation).

**Getting ME-free estimates for pooled and GFE.** The ME attenuation can be removed by instrumenting $E_{t-3}$ with a lagged level in the levels model. The natural choice is $E_{t-6}$: since $\xi_{t-6}$ is independent of $\xi_{t-3}$ (time-independence of ME), it removes EIV attenuation. Importantly, the contamination problem that made $E_{t-6}$ problematic in the AH model is entirely absent here. In AH, $E_{t-6}$ appeared mechanically inside the endogenous regressor $\Delta_3 E_{t-3} = E_{t-3} - E_{t-6}$, so $\xi_{t-6}$ entered both the instrument and the regressor simultaneously. In the levels model, the endogenous variable is simply $E_{t-3}$ — $E_{t-6}$ does not appear inside it, so $\xi_{t-6}$ only enters the instrument and the exclusion restriction holds. $E_{t-6}$ also has a substantially stronger first stage than $E_{t-9}$ for the levels IV: $\text{Cov}(E^*_{t-6}, E^*_{t-3}) = \rho^3 \text{Var}(E^*)$ vs.\ $\rho^6 \text{Var}(E^*)$.

- **CS IV**: instrument $E_{t-3}$ with $E_{t-6}$, common group intercept.
- **GFE IV**: instrument $E_{t-3}$ with $E_{t-6}$, group fixed effects.
- **AH IV**: first-difference + $E_{t-9}$ instrument (E_{t-6} contaminated here due to its appearance in $\Delta_3 E_{t-3}$).

This does not remove the FE-dispersion bias in CS IV and GFE IV: any lagged level is correlated with $\alpha_i$, so $\alpha_i$ remains in the error term. That is intentional — the FE-dispersion bias is what the CS $\to$ GFE $\to$ AH progression is designed to reveal.

**The FE comparison table requires consistent ME treatment.** The CS / GFE / AH comparison is only interpretable as a comparison of fixed-effects specifications if ME is handled the same way across all three columns. Using OLS for CS and GFE but IV for AH conflates ME treatment with FE specification, making the gaps uninterpretable. The clean table uses IV throughout:

| Column | FE spec | Instrument | Residual bias |
|---|---|---|---|
| CS IV | common intercept | $E_{t-6}$ | FE-dispersion (all $\alpha_i$) |
| GFE IV | group intercepts | $E_{t-6}$ | within-group FE-dispersion |
| AH IV | individual FE via FD | $E_{t-9}$ | none |

The gaps between columns are then attributable solely to progressively tighter FE control, not to a mix of FE and ME treatment.

**Useful decomposition.** This setup allows isolating the two bias components:

$$\underbrace{\hat{\gamma}^{\text{CS OLS}} - \hat{\gamma}^{\text{CS IV}}}_{\text{ME attenuation bias in CS}} \qquad \underbrace{\hat{\gamma}^{\text{CS IV}} - \hat{\gamma}^{\text{AH}}(E_{t-9})}_{\text{FE-dispersion bias}}$$

Only AH IV with $E_{t-9}$ removes both simultaneously: first-differencing eliminates $\alpha_i$, and $E_{t-9}$ avoids the contamination that affects $E_{t-6}$ in the first-differenced model.

---

## 7. Open Questions

- Is $E_{t-7}$ truly exogenous, or does persistent individual heterogeneity in expectation formation create a correlation with $\Delta_3 u_{i,t}$? (Hard to test without external instruments.)
- Can the demographic-split results ($\gamma^*$ by gender, age, quintile, education) be replicated with $E_{t-7}$? If the $E_{t-7}$-implied $\gamma$ is uniformly low across groups, the ranking/heterogeneity results may still be informative even if the levels are biased.
- Could a different estimator of $\sigma^2_\xi$ (e.g.\ from wave-to-wave variance within individual) recover the true measurement error magnitude and reconcile the two estimates?
