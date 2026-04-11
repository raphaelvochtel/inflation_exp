# Identifying $\sigma_\xi^2$ by Group — What Works and What Doesn't

## The identification gap

The appendix table reports the three *observable* entries of $\Sigma_{XX}$:

| Column | Formula | Unknowns involved |
|--------|---------|-------------------|
| $\sigma_\pi^2 + \sigma_\xi^2$ | col 1 | 2 unknowns |
| $\sigma_{FE}^2 + \sigma_\xi^2$ | col 2 | 2 unknowns |
| $c - \sigma_\xi^2$ | col 3 | 2 unknowns |

This is **3 equations, 4 unknowns** ($\sigma_\pi^2$, $\sigma_{FE}^2$, $c$, $\sigma_\xi^2$). The measurement error variance $\sigma_\xi^2$ is not separately identified from these three moments alone. A 4th moment is needed.

---

## Can we use the autocovariance of $\tilde\pi$ across periods?

Because $\xi_{i,t}$ is assumed i.i.d. across time, measurement error cancels in all cross-period covariances:

$$\text{Acov}_k(\tilde\pi) = \text{Acov}_k(\pi^*), \quad k \geq 1$$

So the observable lag-$k$ autocovariance identifies the true expectation's lag-$k$ autocovariance. Meanwhile:

$$\text{Var}(\tilde\pi) = \sigma_\pi^2 + \sigma_\xi^2$$

The gap between the variance and the lag-1 autocovariance is:

$$\text{Var}(\tilde\pi) - \text{Acov}_1(\tilde\pi) = \sigma_\pi^2(1 - \rho_1^*) + \sigma_\xi^2$$

where $\rho_1^*$ is the lag-1 autocorrelation of true expectations. This equals $\sigma_\xi^2$ **only if** $\rho_1^* = 1$ (i.e., expectations have a unit root). Under the model, they do not — so this approach *overestimates* $\sigma_\xi^2$.

To go further, we need to know the autocovariance structure of $\pi^*$.

---

## Does AR(1) for expectations work? No — it contradicts the model.

The natural temptation is to assume $\pi^*_{i,t|t-1}$ follows an AR(1), estimate the AR root from the ratio of observable autocovariances, and recover $\sigma_\pi^2$. But this contradicts the paper's own derivation.

The model assumes:
1. **Inflation** follows AR(1) with persistence $\rho_\pi$
2. **Households** apply a steady-state Kalman filter with gain $\gamma$

A standard result: applying a Kalman filter to an AR(1) state process produces **ARMA(1,1) filtered beliefs**, not AR(1). Rewriting the updating equation:

$$p_{t+1} = \underbrace{\rho_\pi(1-\gamma)}_{\phi} \cdot p_t + \rho_\pi\gamma(\pi_{i,t} - \pi_{i,LR}) + \rho_\pi\gamma\varepsilon_{i,t}$$

The $\varepsilon_{i,t}$ shock and the AR(1) inflation term together produce an MA(1) component in the innovation, making expectations **ARMA(1,1)** with AR root $\phi = \rho_\pi(1-\gamma)$. Assuming AR(1) for expectations is inconsistent with the model.

---

## Does the ARMA(1,1) structure help?

Partially. For the ARMA(1,1), the Yule-Walker recursion at lags $\geq 2$ simplifies to:

$$\text{Acov}_k(\tilde\pi) = \phi \cdot \text{Acov}_{k-1}(\tilde\pi), \quad k \geq 2$$

So the ratio:

$$\frac{\text{Acov}_2(\tilde\pi)}{\text{Acov}_1(\tilde\pi)} = \phi = \rho_\pi(1-\gamma)$$

is identified from observable autocovariances — and can be compared to $\hat\beta_1(1-\hat\gamma)$ as a **model validity check** (a useful thing to put in the appendix).

However, recovering $\sigma_\pi^2$ from the ARMA(1,1) also requires knowing its MA coefficient $\theta$, which depends on the signal-to-noise ratio $\sigma_\nu^2 / \sigma_\varepsilon^2$ inside the Kalman filter. That ratio is **not** identified from the regression estimates — only the Kalman gain $\gamma$ (a nonlinear function of $\sigma_\nu^2/\sigma_\varepsilon^2$ and $\rho_\pi$) is pinned down. So even exploiting the correct ARMA(1,1) structure, $\sigma_\xi^2$ remains unidentified from observable autocovariances alone.

---

## What actually works: rounding as a structural proxy

The rounding propensity already computed by group is the most internally consistent approach. Under the assumption that rounding is the dominant source of measurement error $\xi$:

- Rounding to nearest $r$ implies $\xi \sim \text{Uniform}[-r/2, r/2]$, so $\sigma_\xi^2 = r^2/12$
- "Rounds to 2" and "rounds to 5" are **not** nested with each other — their intersection is "rounds to 10" (multiples of lcm(2,5)=10). Inclusion-exclusion gives the correct mutually exclusive partition:

| Stratum | Condition | Probability | Variance |
|---------|-----------|-------------|----------|
| Rounds to 20 | multiple of 20 | $p_{20}$ | $400/12$ |
| Rounds to 10, not 20 | multiple of 10 but not 20 | $p_{10} - p_{20}$ | $100/12$ |
| Rounds to 5, not 10 | odd multiple of 5 | $p_5 - p_{10}$ | $25/12$ |
| Rounds to 2, not 10 | even, not multiple of 10 | $p_2 - p_{10}$ | $4/12$ |
| Rounds to 1, not 2 or 5 | integer, not multiple of 2 or 5 | $p_1 - p_2 - p_5 + p_{10}$ | $1/12$ |

Note: M(20) ⊂ M(10) ⊂ M(5) and M(20) ⊂ M(10) ⊂ M(2), so adding level 20 only splits the old "rounds to 10" stratum. The rows for levels 1, 2, 5 are unchanged. The resulting formula is:

$$\hat\sigma_{\xi,g}^2 \approx (p_1 - p_2 - p_5 + p_{10}) \cdot \frac{1}{12} + (p_2 - p_{10}) \cdot \frac{4}{12} + (p_5 - p_{10}) \cdot \frac{25}{12} + (p_{10} - p_{20}) \cdot \frac{100}{12} + p_{20} \cdot \frac{400}{12}$$

which simplifies to:

$$\hat\sigma_{\xi,g}^2 \approx \frac{1}{12}(p_1 + 3p_2 + 24p_5 + 72p_{10} + 300p_{20})$$

where $p_{r,g}$ is the share of group $g$ whose answer is a multiple of $r$.

This doesn't contradict the model, is directly observable by group, and is already computed.

---

## Bias correction is iterative

Even with $\hat\sigma_{\xi,g}^2$ in hand, the bias formula:

$$B^g = \frac{\beta_2^g + \lambda^g(\sigma_{\pi,g}^2 + c^g)}{\beta_1^g - \lambda^g(\sigma_{FE,g}^2 + c^g)} - \gamma^g$$

involves the **true** $\beta_1^g$, $\beta_2^g$ (not the OLS estimates). Bias correction therefore requires solving a fixed-point problem numerically — the OLS estimates are a natural starting point for iteration. Given the complexity, a **sensitivity analysis** showing a range of plausible biases across plausible values of $\sigma_{\xi,g}^2$ may be more useful than a point correction.

---

---

## Numerical results

**Unit note:** The rounding propensities are computed on raw yoy survey answers (percentage points per year). The `bring_to_qoq` function is approximately linear with slope 1/4, so a yoy rounding error $\xi_{yoy}$ becomes $\xi_{qoq} \approx \xi_{yoy}/4$ in qoq units, and $\text{Var}(\xi_{qoq}) \approx \text{Var}(\xi_{yoy})/16$. The formula therefore uses denominator 192 instead of 12:

$$\hat\sigma_{\xi,g}^2 = \frac{1}{192}(p_1 + 3p_2 + 24p_5 + 72p_{10} + 300p_{20})$$

Then: $\sigma_\pi^2 = \text{col1} - \hat\sigma_\xi^2$, $\quad \sigma_{FE}^2 = \text{col2} - \hat\sigma_\xi^2$, $\quad c = \text{col3} + \hat\sigma_\xi^2$.

### Gender

| Group | $\hat\sigma_\xi^2$ | $\sigma_\pi^2$ | $\sigma_{FE}^2$ | $c$ |
|-------|-------------------|----------------|-----------------|-----|
| male   | 0.140 | 0.890 | 1.720 | -0.800 |
| female | 0.174 | 1.496 | 2.376 | -1.406 |

### Age

| Group | $\hat\sigma_\xi^2$ | $\sigma_\pi^2$ | $\sigma_{FE}^2$ | $c$ |
|-------|-------------------|----------------|-----------------|-----|
| 18–34  | 0.194 | 1.256 | 2.176 | -1.196 |
| 35–49  | 0.163 | 1.297 | 2.117 | -1.207 |
| 50–70  | 0.131 | 1.009 | 1.889 | -0.919 |
| 71+    | 0.120 | 0.830 | 1.690 | -0.730 |

### Income Quintile

| Group | $\hat\sigma_\xi^2$ | $\sigma_\pi^2$ | $\sigma_{FE}^2$ | $c$ |
|-------|-------------------|----------------|-----------------|-----|
| Q1 | 0.188 | 1.722 | 2.592 | -1.642 |
| Q2 | 0.168 | 1.302 | 2.192 | -1.222 |
| Q3 | 0.157 | 1.173 | 2.013 | -1.083 |
| Q4 | 0.146 | 0.944 | 1.774 | -0.854 |
| Q5 | 0.125 | 0.775 | 1.645 | -0.695 |

### Education

| Group | $\hat\sigma_\xi^2$ | $\sigma_\pi^2$ | $\sigma_{FE}^2$ | $c$ |
|-------|-------------------|----------------|-----------------|-----|
| lower secondary  | 0.166 | 1.464 | 2.454 | -1.404 |
| higher secondary | 0.167 | 1.333 | 2.253 | -1.213 |
| higher education | 0.147 | 1.033 | 1.833 | -0.963 |

**Observations:**
- $\hat\sigma_\xi^2$ is small relative to col1 and col2 (roughly 10–20% of the observable variance), so the structural parameters are close to the observable counterparts. The bias analysis is not driven by huge measurement error.
- Groups with higher rounding propensities (young, low income, female) have higher $\hat\sigma_\xi^2$, consistent with more noisy survey responses. This means their individual biases $B^g$ will be larger, inflating their $\hat\gamma$ more.
- $c$ is negative for all groups, meaning true expectations covary negatively with true forecast errors — i.e., when lagged expectations are high, the forecast error (actual minus expected) tends to be low. This is mechanically expected since $c = \text{Cov}(\pi^*, \pi_{t-1}) - \sigma_\pi^2$ and expectations do not perfectly track actual inflation.

---

## Summary

| Approach | Identifies $\sigma_\xi^2$? | Consistent with model? |
|----------|--------------------------|------------------------|
| AR(1) for expectations | Yes (under the assumption) | **No** — model implies ARMA(1,1) |
| ARMA(1,1) autocovariances | Partially ($\phi$ yes, $\sigma_\pi^2$ no) | Yes |
| Rounding propensity as proxy | Yes (under rounding assumption) | Yes |

**Recommended approach:** Use rounding propensity for group-specific $\hat\sigma_{\xi,g}^2$. Use the $\text{Acov}_2/\text{Acov}_1$ check as a model validation exercise in the appendix.
