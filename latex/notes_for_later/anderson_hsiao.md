# Anderson-Hsiao Identification: One Endogenous Direction, Not Two

## The original FD equation

After 3-month first-differencing the levels equation, the two RHS regressors are:

- $\Delta_3 E_{i,t-3} = E_{i,t-3} - E_{i,t-6}$ — FD of lagged expectation
- $\Delta_3 FE_{t-1} = (\pi_{t-1} - E_{i,t-3}) - (\pi_{t-4} - E_{i,t-6})$ — FD of forecast error

Both look endogenous because both contain $E_{i,t-3}$ and $E_{i,t-6}$, which correlate with the FD error $u_{i,t} - u_{i,t-3}$ through $u_{i,t-3}$.

---

## The key decomposition

Expand $\Delta_3 FE_{t-1}$:

$$\Delta_3 FE_{t-1} = (\pi_{t-1} - E_{i,t-3}) - (\pi_{t-4} - E_{i,t-6}) = \underbrace{(\pi_{t-1} - \pi_{t-4})}_{\Delta_3\pi,\ \text{exogenous}} - \underbrace{(E_{i,t-3} - E_{i,t-6})}_{\Delta_3 E_{i,t-3},\ \text{endogenous}}$$

So:

$$\boxed{\Delta_3 FE_{t-1} = \Delta_3\pi_{t-1} - \Delta_3 E_{i,t-3}}$$

The only individual-level endogenous variation in the entire FD equation comes from **one source**: $\Delta_3 E_{i,t-3}$. It enters once directly and once (with sign flip) inside $\Delta_3 FE_{t-1}$.

---

## The rearranged FD equation

Substituting the decomposition back into the FD equation:

$$\Delta_3 E_{i,t} = \beta_1 \Delta_3 E_{i,t-3} + \beta_2 \Delta_3 FE_{t-1} + \Delta_3 u_{i,t}$$

$$= \beta_1 \Delta_3 E_{i,t-3} + \beta_2 \bigl(\Delta_3\pi_{t-1} - \Delta_3 E_{i,t-3}\bigr) + \Delta_3 u_{i,t}$$

$$= \underbrace{(\beta_1 - \beta_2)}_{\rho(1-\gamma)} \Delta_3 E_{i,t-3} + \underbrace{\beta_2}_{\rho\gamma} \underbrace{\Delta_3\pi_{t-1}}_{\text{exogenous}} + \Delta_3 u_{i,t}$$

This has exactly **one endogenous regressor** ($\Delta_3 E_{i,t-3}$) and one exogenous regressor ($\Delta_3\pi_{t-1}$, country×time with no individual variation).

---

## Implications for instruments

Because there is only **one** individual-level endogenous direction, only one instrument is needed:

| Instrument set | Identification |
|---|---|
| $E_{i,t-6}$ only | Exact identification |
| $E_{i,t-6}$ and $E_{i,t-9}$ | Overidentified → Sargan–Hansen test available |

If instead both $\Delta_3 E_{i,t-3}$ and $\Delta_3 FE_{t-1}$ are treated as endogenous (2×2 system), the two first stages are nearly identical — they share the same endogenous content. This risks a near-singular first-stage matrix and inflated second-stage SEs.

---

## Measurement Error in the AH Estimator

There are two distinct channels through which measurement error affects the AH estimator. They work in opposite directions and it is important not to conflate them.

### Effect 1 — structural equation: attenuation bias, corrected by IV

Just as in the within estimator, $\xi_{i,t-3}$ appears in the endogenous FD regressor with sign $+1$:

$$\Delta_3 E_{i,t-3} = (E_{i,t-3}^* + \xi_{i,t-3}) - (E_{i,t-6}^* + \xi_{i,t-6})$$

and in the composite FD error with sign $-1$:

$$\text{FD error} = \Delta_3 u_{i,t} + \underbrace{\xi_{i,t} - \xi_{i,t-3}}_{\text{FD of ME on LHS}}$$

This creates a standard negative covariance between the regressor and the error — attenuation bias — that would bias $\hat c_1$ downward in OLS on the FD equation.

**The IV corrects this.** The instrument $E_{i,t-6}$ contains $\xi_{i,t-6}$, which is uncorrelated with $\xi_{i,t-3}$ (measurement errors are i.i.d. across time by assumption). So the instrument is uncorrelated with the structural equation's measurement error component, and 2SLS successfully instruments it away. This source of bias vanishes in the AH IV estimator.

### Effect 2 — first stage: instrument contamination, not corrected

The instrument $E_{i,t-6} = E_{i,t-6}^* + \xi_{i,t-6}$ contains $\xi_{i,t-6}$, and $\xi_{i,t-6}$ also appears (with opposite sign) in the endogenous regressor:

$$\text{Cov}(E_{i,t-6},\ \Delta_3 E_{i,t-3}) = \underbrace{\text{Cov}(E_{i,t-6}^*,\ \Delta_3 E_{i,t-3}^*)}_{\text{structural}} - \underbrace{\sigma_\xi^2}_{\text{contamination}}$$

since $\text{Cov}(\xi_{i,t-6},\ -\xi_{i,t-6}) = -\sigma_\xi^2$, while all other cross-time ME covariances are zero. This shrinks the first-stage denominator by $\sigma_\xi^2$, which **inflates $\hat c_1$ upward** and therefore **pushes $\hat\gamma = c_2/(c_1+c_2)$ downward**. The IV cannot correct this because it is the IV itself that introduces it.

### Net picture

| Source | Direction of bias on $\hat\gamma$ | Corrected by AH IV? |
|---|---|---|
| Nickell bias | upward | yes ✓ |
| Structural ME attenuation ($\xi_{i,t-3}$) | upward (same direction as within) | yes ✓ |
| Instrument contamination ($\xi_{i,t-6}$) | downward | no ✗ |

The AH IV overcorrects: it eliminates the upward biases (Nickell + structural ME) but introduces a new downward bias through the contaminated first stage. The within $\hat\gamma \approx 0.5$ is biased upward; the AH $\hat\gamma \approx 0.319$ is biased downward. The true $\gamma$ lies somewhere between them.

### Can the $\gamma^*$ correction be applied?

The $\gamma^*$ formula cannot be directly applied — it was derived for OLS attenuation in the within context. But the same ingredients suffice to correct the instrument contamination. The corrected $\hat c_1$ is:

$$\hat c_1^{\text{corrected}} \approx \hat c_1^{IV} \cdot \frac{\widehat{\text{Cov}}(E_{i,t-6},\ \Delta_3 E_{i,t-3})}{\widehat{\text{Cov}}(E_{i,t-6},\ \Delta_3 E_{i,t-3}) + \hat\sigma_\xi^2}$$

$\widehat{\text{Cov}}(E_{i,t-6},\ \Delta_3 E_{i,t-3})$ is directly observed (it is the first-stage moment), and $\hat\sigma_\xi^2$ is already identified group-by-group from the rounding propensities. The correction is therefore **in principle feasible with no new data requirements** — all ingredients already exist in the code.

### Is it worth implementing now?

Not yet. First check whether the AH estimate with $E_{i,t-6}$ (biased downward) gives substantively different **cross-group patterns** than the within estimator. If the group ordering and relative differences are similar, the case for switching the primary estimator weakens. If they differ substantially, that is when deriving and implementing the new correction formula is justified.

---

## Recovering $\gamma$ from the rearranged form

Estimate:

$$\Delta_3 E_{i,t} = \underbrace{c_1}_{\beta_1 - \beta_2} \Delta_3 E_{i,t-3} + \underbrace{c_2}_{\beta_2} \Delta_3\pi_{t-1} + \Delta_3 u_{i,t}$$

Then:

$$\gamma = \frac{\beta_2}{\beta_1} = \frac{c_2}{c_1 + c_2}$$

since $\beta_1 = c_1 + c_2$ and $\beta_2 = c_2$.

---

## Estimator Choice: Why Anderson-Hsiao

### Within (individual FE OLS) — the primary estimator, but biased

The within estimator is consistent under strict exogeneity but fails it here: $E_{i,t-3}$ is a lagged dependent variable, so the Nickell (1981) bias applies. It biases $\hat\beta_1$ downward and $\hat\gamma = \hat\beta_2/\hat\beta_1$ upward. Theoretical magnitude at $T \geq 15$: 5–9% on the AR coefficient, with a larger implied bias on the ratio. The within estimator is kept as the **primary** specification because (i) the bias is bounded, (ii) it is symmetric across demographic groups so the ordering of group differences is preserved, and (iii) the $\gamma^*$ correction already accounts for the upward measurement-error bias. But the absolute level of $\hat\gamma$ is inflated, which matters for relative cross-group comparisons.

### Full Arellano-Bond GMM — correct but infeasible

Full AB first-differences to remove $\alpha_i$ and uses **all available lagged levels** as instruments, with an optimal GMM weighting matrix. It is asymptotically efficient and directly analogous to Pfäuti (2023/2025), who applies it to the same estimating equation on SPF data. The obstacle here is computational: AB's block-diagonal instrument matrix has dimension $N \times T(T-1)/2$. With $N$ in the tens of thousands, `pgmm` times out. The instrument matrix is simply infeasible at this scale.

### Blundell-Bond system GMM — requires untenable assumption

BB augments AB with a levels equation, instrumenting it with lagged first differences. This improves efficiency and addresses weak-instrument problems near a unit root. Pfäuti uses BB on ~100 SPF forecasters, where the required **near-stationarity condition** — $E[\Delta E_{i,t} \cdot \alpha_i] = 0$, initial conditions uncorrelated with fixed effects — is plausible given that professional forecasters have stable, data-driven biases.

For CES households the assumption is much harder to defend. Individual inflation biases are large, heterogeneous, and plausibly non-stationary (attitudes toward inflation may shift over the high-inflation 2021–2023 episode). Additionally, if $\rho = 1 - \gamma$ is close to 1 (persistent expectations), lagged differences are weak instruments for the levels equation. Finally, the computational burden of the full instrument set remains.

### Anderson-Hsiao IV — chosen for this paper

AH first-differences to remove $\alpha_i$ and uses a **fixed, small set of lagged levels** as instruments, estimated via 2SLS. Specifically: $E_{i,t-6}$ for exact identification, implemented in `fixest::feols` which handles large $N$ efficiently.

**Why AH over the alternatives:**

| Property | Within | Full AB | Blundell-Bond | Anderson-Hsiao |
|---|---|---|---|---|
| Corrects Nickell bias | no | yes | yes | yes |
| Computationally feasible at this $N$ | yes | no | no | yes |
| Requires near-stationarity | no | no | yes | no |
| Corrects structural ME attenuation | no | yes | yes | yes |
| Free of instrument contamination | — | partial | partial | **no** (see below) |

**The remaining problem with AH:** The instrument $E_{i,t-6}$ shares measurement error $\xi_{i,t-6}$ with the endogenous regressor $\Delta_3 E_{i,t-3}$ (which subtracts $E_{i,t-6}$). This shrinks the first-stage denominator by $\sigma_\xi^2$, inflating $\hat c_1$ and pushing $\hat\gamma$ downward. The within estimate (~0.5) is biased upward; the AH estimate (~0.319) is biased downward. True $\gamma$ lies between them. A correction formula exists in principle using the already-identified $\hat\sigma_\xi^2$ from rounding propensities, but is not yet implemented.

**Recommended use:** AH as a robustness check on the pooled $\hat\gamma$, bracketing the true value from below. The within estimator (with $\gamma^*$ correction for measurement error) remains the primary specification for all group-level results.
