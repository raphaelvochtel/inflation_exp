# Nickell Bias, Anderson-Hsiao IV, and Measurement Error in Kalman Gain Estimation

---

## 1. The Problem: Individual Fixed Effects and Nickell Bias

### The levels equation

The household expectations model gives the estimating equation:

$$E_{i,t} = \alpha_i + \beta_1 E_{i,t-3} + \beta_2 FE_{i,t-3} + u_{i,t}$$

where $FE_{i,t-3} = \pi_{t-1} - E_{i,t-3}$ is the forecast error at $t-3$ (realised at $t-1$) and $\alpha_i$ is an individual fixed effect capturing persistent expectation bias (e.g. a systematically pessimistic household). The attention parameter of interest is $\gamma = \beta_2/\beta_1$.

### Why the within (FE) estimator is biased

The standard within estimator removes $\alpha_i$ by subtracting each individual's time mean. The demeaned regressor is:

$$\tilde{E}_{i,t-3} = E_{i,t-3} - \bar{E}_i, \qquad \bar{E}_i = \frac{1}{T_i}\sum_{s} E_{i,s}$$

The problem: $\bar{E}_i$ includes $E_{i,t}$ itself, which depends on $u_{i,t}$. So the demeaned regressor contains:

$$\tilde{E}_{i,t-3} \ni -\frac{1}{T_i}E_{i,t} \ni -\frac{1}{T_i}u_{i,t}$$

This creates a mechanical spurious negative correlation $\text{Cov}(\tilde{E}_{i,t-3},\, \tilde{u}_{i,t}) \approx -\sigma_u^2/T_i$. The result is the **Nickell (1981) bias**:

$$\text{plim}\,\hat\beta_1^{FE} \approx \beta_1 - \frac{\sigma_u^2/T_i}{\text{Var}(\tilde{E}_{i,t-3})} < \beta_1$$

$\hat\beta_1$ is biased **downward** by order $O(1/T)$. Since $\gamma = \beta_2/\beta_1$ has the biased $\hat\beta_1$ in the denominator, the ratio is inflated:

$$\hat\gamma^{FE} = \frac{\hat\beta_2}{\hat\beta_1} > \gamma$$

**Practical magnitude.** For the estimation sample ($T \geq 15$, typical $T \approx 20$–$25$), the theoretical Nickell bias on the AR coefficient is approximately $(1+\rho)/(T-1) \approx 0.05$–$0.09$. The bias on the ratio $\hat\gamma$ is harder to bound analytically because it depends on the joint bias in $\hat\beta_1$ and $\hat\beta_2$, but is of similar order. Critically, the bias is **symmetric across demographic groups** — all groups face the same $T$ distribution, so cross-group comparisons are unaffected; only the absolute level of $\hat\gamma$ is slightly inflated.

---

## 2. Why Anderson-Hsiao? Alternatives and Why They Fail

### First-differencing alone is not enough

First-differencing removes $\alpha_i$ just as within-demeaning does, but introduces a new problem. After 3-month FD, the endogenous regressor is $\Delta_3 E_{i,t-3} = E_{i,t-3} - E_{i,t-6}$. Via the levels equation at $t-3$, this contains $u_{i,t-3}$. The FD error is $\Delta_3 u_{i,t} = u_{i,t} - u_{i,t-3}$, and the same $-u_{i,t-3}$ appears here. This **dynamic panel bias** creates a mechanical negative covariance between the FD regressor and the FD error, collapsing $\hat\beta_1 - \hat\beta_2$ toward zero and producing $\hat\gamma \approx -0.13$ in the data without instruments.

### Full Arellano-Bond GMM

AB first-differences to remove $\alpha_i$ and uses **all available lagged levels** as instruments with an optimal GMM weighting matrix. It is asymptotically efficient and is what Pfäuti (2023/2025) applies to the same estimating equation on SPF panel data.

**Why it is infeasible here.** AB's block-diagonal instrument matrix has dimension $N \times T(T-1)/2$. With $N$ in the tens of thousands of CES households (vs. Pfäuti's ~100 SPF forecasters), `pgmm` times out. The instrument matrix is too large at this scale.

### Blundell-Bond system GMM

BB augments AB with a levels equation, instrumenting it with lagged first differences, which improves efficiency and addresses weak-instrument problems near a unit root. Pfäuti (2023/2025) uses BB on the SPF panel, where the required **near-stationarity condition** — $E[\Delta E_{i,t} \cdot \alpha_i] = 0$ — is plausible given stable, data-driven professional biases.

For CES households this condition is much harder to defend:
1. Individual inflation biases are large, heterogeneous, and potentially non-stationary (attitudes may shift over the 2021–2023 high-inflation episode).
2. If $\rho = 1 - \gamma$ is near 1 (persistent expectations), lagged differences are weak instruments for the levels equation.
3. The full instrument set remains computationally infeasible at this $N$.

### Split-Panel Jackknife (Dhaene-Jochmans)

The SPJ exploits the $O(1/T)$ scaling of Nickell bias to extrapolate: $\gamma_\text{SPJ} = 2\hat\gamma_\text{full} - \frac{1}{2}(\hat\gamma_{h1} + \hat\gamma_{h2})$. It fails here because the first and second halves of long-tenure respondents span structurally different macro regimes (low inflation 2020–21, high 2021–23, declining 2023–26). The SPJ cannot distinguish regime-driven differences from Nickell-driven bias and overcorrects dramatically. The more fundamental failure is that the $1/T$ scaling assumption does not hold for the ratio $\gamma = \beta_2/\beta_1$ — the biases in $\hat\beta_1$ and $\hat\beta_2$ do not scale symmetrically with $T$, so the linear extrapolation breaks down.

### Anderson-Hsiao IV — chosen estimator

AH first-differences to remove $\alpha_i$ and uses a **fixed, small set of lagged levels** as instruments, estimated via 2SLS. Specifically: $E_{i,t-6}$ for exact identification (or also $E_{i,t-9}$ for overidentification and a Sargan-Hansen test). Implemented in `fixest::feols`, which handles large $N$ efficiently.

| Property | Within FE | Full AB | Blundell-Bond | Anderson-Hsiao |
|---|---|---|---|---|
| Corrects Nickell bias | no | yes | yes | yes |
| Computationally feasible at this $N$ | yes | no | no | yes |
| Requires near-stationarity | no | no | yes | no |
| Corrects structural ME attenuation | no | yes | yes | yes |
| Instrument contamination bias | — | partial | partial | yes (see §4b) |

The residual problem with AH — instrument contamination by measurement error — is addressed in §4.

---

## 3. How AH Kills the Nickell Bias

### The rearranged first-difference equation

The raw 3-month FD of the levels equation is:

$$\Delta_3 E_{i,t} = \beta_1 \Delta_3 E_{i,t-3} + \beta_2 \Delta_3 FE_{t-1} + \Delta_3 u_{i,t}$$

Expanding $\Delta_3 FE_{t-1}$:

$$\Delta_3 FE_{t-1} = (\pi_{t-1} - E_{i,t-3}) - (\pi_{t-4} - E_{i,t-6}) = \underbrace{(\pi_{t-1} - \pi_{t-4})}_{\Delta_3\pi_{t-1},\ \text{exogenous}} - \underbrace{(E_{i,t-3} - E_{i,t-6})}_{\Delta_3 E_{i,t-3},\ \text{endogenous}}$$

Substituting back:

$$\Delta_3 E_{i,t} = \underbrace{(\beta_1 - \beta_2)}_{c_1\, =\, \rho(1-\gamma)} \Delta_3 E_{i,t-3} + \underbrace{\beta_2}_{c_2\, =\, \rho\gamma}\, \Delta_3\pi_{t-1} + \Delta_3 u_{i,t}$$

There is exactly **one** individual-level endogenous regressor: $\Delta_3 E_{i,t-3}$. The aggregate regressor $\Delta_3\pi_{t-1}$ varies only at the country-time level and is orthogonal to the idiosyncratic error $\Delta_3 u_{i,t}$ by construction ($\pi$ is not a function of any individual's $u$).

If instead both $\Delta_3 E_{i,t-3}$ and $\Delta_3 FE_{t-1}$ are treated as endogenous (a 2×2 system), the two first stages are nearly identical — they share the same individual-level endogenous content. This risks a near-singular first-stage matrix and inflated second-stage standard errors. The rearranged form avoids this entirely.

### The instrument: $E_{i,t-6}$

**Relevance.** $E_{i,t-6}$ must be correlated with $\Delta_3 E_{i,t-3} = E_{i,t-3} - E_{i,t-6}$. From the levels equation iterated back one step:

$$E_{i,t-3} = \alpha_i + \rho(1-\gamma)\,E_{i,t-6} + \rho\gamma\,\pi_{t-4} + u_{i,t-3}$$

Taking the covariance with $E_{i,t-6}$ and using $\text{Cov}(E_{i,t-6},\, u_{i,t-3}) = 0$ (sequential exogeneity):

$$\text{Cov}(E_{i,t-6},\, E_{i,t-3}) = \underbrace{\text{Cov}(E_{i,t-6},\, \alpha_i)}_{\substack{> 0:\text{ individuals with large}\\ \text{persistent biases hold}\\ \text{systematically high/low } E}} + \rho(1-\gamma)\,\text{Var}(E_{i,t-6}) + \rho\gamma\underbrace{\text{Cov}(E_{i,t-6},\, \pi_{t-4})}_{\substack{> 0:\text{ tracking accuracy —}\\ \text{expectations higher in}\\ \text{high-inflation periods}}}$$

Therefore the first-stage covariance is:

$$\text{Cov}(E_{i,t-6},\, \Delta_3 E_{i,t-3}) = \underbrace{\text{Cov}(E_{i,t-6},\, \alpha_i)}_{> 0} + \underbrace{[\rho(1-\gamma) - 1]}_{< 0}\,\text{Var}(E_{i,t-6}) + \rho\gamma\,\text{Cov}(E_{i,t-6},\, \pi_{t-4})$$

The second term is negative because $\rho(1-\gamma) \in (0,1)$, reflecting partial mean-reversion in expectations. The first and third terms are both positive. The net first-stage covariance is non-zero — confirmed empirically by a first-stage F-statistic well above 10.

**Exclusion.** We require $\text{Cov}(E_{i,t-6},\, \Delta_3 u_{i,t}) = 0$, i.e.:

$$\text{Cov}(E_{i,t-6},\, u_{i,t}) = 0 \qquad \text{and} \qquad \text{Cov}(E_{i,t-6},\, u_{i,t-3}) = 0$$

The first holds because $u_{i,t}$ is the idiosyncratic shock at period $t$, realised after $E_{i,t-6}$ was formed 6 periods earlier; by sequential exogeneity, past expectations do not respond to future shocks. The second holds because $u_{i,t-3}$ is the shock at $t-3$, realised 3 periods after $E_{i,t-6}$ was formed; the same sequential exogeneity argument applies.

**Why this kills the dynamic panel bias.** The dynamic panel bias arises because $\Delta_3 E_{i,t-3}$ contains $u_{i,t-3}$ (via the levels equation at $t-3$), which also appears with opposite sign in $\Delta_3 u_{i,t}$. The instrument $E_{i,t-6}$ is correlated with $\Delta_3 E_{i,t-3}$ through the structural persistence of expectations but is *uncorrelated* with $u_{i,t-3}$ by sequential exogeneity. The 2SLS therefore uses only the component of $\Delta_3 E_{i,t-3}$ driven by $E_{i,t-6}$ — variation that is free of $u_{i,t-3}$ — and uses only that variation to identify $c_1$. The contaminating covariance is purged.

### Recovering $\gamma$

Estimate the rearranged FD equation by 2SLS:

$$\hat c_1 = \widehat{\beta_1 - \beta_2}, \qquad \hat c_2 = \hat\beta_2$$

Since $c_1 + c_2 = \beta_1$ and $c_2 = \beta_2$:

$$\hat\gamma = \frac{\hat c_2}{\hat c_1 + \hat c_2}$$

**Instrument set.** Using $E_{i,t-6}$ alone gives exact identification. Adding $E_{i,t-9}$ (which requires an additional lag, reducing sample size) gives overidentification and enables a Sargan-Hansen test of the instrument validity.

---

## 4. Measurement Error

Survey-reported expectations are measured with error. Observed expectations equal true expectations plus i.i.d. rounding noise:

$$E_{i,t} = E_{i,t}^* + \xi_{i,t}, \qquad \xi_{i,t} \overset{iid}{\sim} (0,\, \sigma_\xi^2)$$

**Identification of $\sigma_\xi^2$.** Respondents who report round numbers (multiples of 0.5, 1, 2, 5, 10, 20 percentage points) reveal that their stated value is likely displaced from their true belief by the rounding grid. From the uniform rounding model, the individual-level variance is:

$$\hat\sigma_{\xi,i}^2 = \frac{p_1 + 3p_2 + 24p_5 + 72p_{10} + 300p_{20}}{192}$$

where $p_k$ is the fraction of respondent $i$'s stated expectations that are multiples of $k$. Group-level $\hat\sigma_{\xi,g}^2$ is the average over group members. This extends Binder (2017, *JME*), who used rounding propensities to measure belief uncertainty rather than to correct a regression bias.

There are two distinct channels through which $\xi$ distorts the AH estimator, working in **opposite directions**. Both emerge cleanly from substituting the measurement model into the true FD equation.

### The contaminated estimating equation

The true (latent) FD model is:

$$\Delta_3 E_{i,t}^* = c_1\,\Delta_3 E_{i,t-3}^* + c_2\,\Delta_3\pi_{t-1} + \Delta_3 u_{i,t}$$

Substitute $E_{i,t}^* = E_{i,t} - \xi_{i,t}$ throughout. The left-hand side becomes:

$$\Delta_3 E_{i,t}^* = \Delta_3 E_{i,t} - (\xi_{i,t} - \xi_{i,t-3})$$

The endogenous term on the right becomes:

$$c_1\,\Delta_3 E_{i,t-3}^* = c_1\bigl[\Delta_3 E_{i,t-3} - (\xi_{i,t-3} - \xi_{i,t-6})\bigr]$$

Rearranging so that only observed quantities appear on the left:

$$\Delta_3 E_{i,t} = c_1\,\Delta_3 E_{i,t-3} + c_2\,\Delta_3\pi_{t-1} + \underbrace{\Delta_3 u_{i,t} + (\xi_{i,t} - \xi_{i,t-3}) - c_1(\xi_{i,t-3} - \xi_{i,t-6})}_{\eta_{i,t}}$$

Collecting the $\xi$ terms in the composite error:

$$\boxed{\eta_{i,t} = \Delta_3 u_{i,t} + \xi_{i,t} - (1+c_1)\,\xi_{i,t-3} + c_1\,\xi_{i,t-6}}$$

This is the regression one is actually running. The structural parameter $c_1$ is the same as in the true model, but the error term now contains three vintage-specific ME terms with different signs. This creates two problems.

**Problem 1 — Regressor correlated with $\eta_{i,t}$.**

Under classical ME, $E^*$ and $\xi$ are independent, so only the ME component $\xi_{i,t-3} - \xi_{i,t-6}$ of $\Delta_3 E_{i,t-3}$ contributes to the covariance. Applying i.i.d. ME (only same-period cross-products survive):

$$\text{Cov}(\Delta_3 E_{i,t-3},\,\eta_{i,t}) = \text{Cov}(\xi_{i,t-3} - \xi_{i,t-6},\;\xi_{i,t} - (1+c_1)\xi_{i,t-3} + c_1\xi_{i,t-6})$$

$$= \underbrace{-(1+c_1)\sigma_\xi^2}_{\text{from } \xi_{i,t-3} \text{ pair}} + \underbrace{(-1)(c_1)\sigma_\xi^2}_{\text{from } -\xi_{i,t-6} \text{ pair}} = -(1+2c_1)\sigma_\xi^2 < 0$$

OLS on the observed FD equation is therefore biased: the negative covariance attenuates $\hat c_1$ downward and inflates $\hat\gamma$ upward. This is **Effect 1**.

**Problem 2 — Instrument correlated with $\eta_{i,t}$.**

The instrument $E_{i,t-6} = E_{i,t-6}^* + \xi_{i,t-6}$ must satisfy the exclusion restriction $\text{Cov}(E_{i,t-6}, \eta_{i,t}) = 0$. Expanding:

$$\text{Cov}(E_{i,t-6},\,\eta_{i,t}) = \text{Cov}(E_{i,t-6}^* + \xi_{i,t-6},\;\Delta_3 u_{i,t} + \xi_{i,t} - (1+c_1)\xi_{i,t-3} + c_1\xi_{i,t-6})$$

Using classical ME ($E^* \perp \xi$), sequential exogeneity ($E_{i,t-6} \perp u_{i,t}$), and i.i.d. ME ($\xi_{i,t-6} \perp \xi_{i,t},\xi_{i,t-3}$), everything cancels except the one same-period pair:

$$= \text{Cov}(\xi_{i,t-6},\;c_1\xi_{i,t-6}) = c_1\sigma_\xi^2 > 0$$

The exclusion restriction fails: $\xi_{i,t-6}$ contaminates the composite error through the $+c_1\xi_{i,t-6}$ term in $\eta_{i,t}$ (which came from $-c_1 \cdot (-\xi_{i,t-6})$ when we moved the regressor ME to the error side). The 2SLS is therefore biased even after instrumenting. This is **Effect 2**.

Sections 4a and 4b show how IV handles Problem 1 but not Problem 2, and derive the resulting bias in $\hat c_1^{IV}$. Section 4c derives the correction.

---

### 4a. How IV Neutralises Problem 1

The standard (just-identified) IV probability limit is:

$$\text{plim}\,\hat c_1^{IV} = c_1 + \frac{\text{Cov}(Z,\,\eta_{i,t})}{\text{Cov}(Z,\,\Delta_3 E_{i,t-3})}$$

OLS attenuation (Problem 1) arises from $\text{Cov}(X, \eta) \neq 0$, but IV requires only the exclusion restriction $\text{Cov}(Z, \eta) = 0$. The instrument $Z = E_{i,t-6}$ contains $\xi_{i,t-6}$, which by i.i.d. is uncorrelated with $\xi_{i,t-3}$ — the term responsible for the attenuation. Isolating only the Problem 1 terms in $\eta_{i,t}$ (i.e. treating $c_1 = 0$ in the $+c_1\xi_{i,t-6}$ term hypothetically):

$$\text{Cov}(E_{i,t-6},\;\xi_{i,t} - (1+c_1)\xi_{i,t-3}) = 0$$

So if $\eta_{i,t}$ contained only the attenuation-generating terms, the exclusion restriction would hold and 2SLS would consistently recover $c_1$. The AH IV thus fully neutralises the OLS attenuation bias — but this is not the end of the story.

### 4b. Problem 2 Persists: the 2SLS Estimator Remains Biased

The composite error also contains $+c_1\xi_{i,t-6}$. This term originates from moving the ME component of $\Delta_3 E_{i,t-3}^*$ — which subtracts $E_{i,t-6}^*$, hence subtracts $\xi_{i,t-6}$ — to the error side with reversed sign. Since $Z = E_{i,t-6}$ carries the same $\xi_{i,t-6}$, the exclusion restriction fails:

$$\text{Cov}(E_{i,t-6},\,\eta_{i,t}) = \text{Cov}(\xi_{i,t-6},\;c_1\xi_{i,t-6}) = c_1\sigma_\xi^2 > 0$$

Plugging into the IV probability limit:

$$\text{plim}\,\hat c_1^{IV} = c_1 + \frac{c_1\sigma_\xi^2}{m_g} = c_1 \cdot \frac{m_g + \sigma_\xi^2}{m_g} > c_1$$

where $m_g \equiv \text{Cov}(E_{i,t-6},\,\Delta_3 E_{i,t-3})$ is the observed first-stage covariance. The IV inflates $\hat c_1$ upward, which **pushes $\hat\gamma = c_2/(c_1+c_2)$ downward**.

An equivalent view through the first stage: $\xi_{i,t-6}$ appears in both $Z$ and $\Delta_3 E_{i,t-3}$ (with sign $-1$), shrinking the observed first-stage covariance below its structural value,

$$m_g = \text{Cov}^*(E_{i,t-6}^*,\,\Delta_3 E_{i,t-3}^*) - \sigma_\xi^2$$

The 2SLS denominator is therefore too small, inflating $\hat c_1^{IV}$ by the same factor. Both views are equivalent and yield the same bias formula.

**Net picture:**

| Source | Direction of bias on $\hat\gamma$ | Corrected by AH IV? |
|---|---|---|
| Nickell / dynamic panel bias | upward | yes ✓ |
| Structural ME attenuation ($\xi_{i,t-3}$ in regressor) | upward | yes ✓ |
| Instrument contamination ($\xi_{i,t-6}$ shrinks first stage) | downward | no ✗ |

The AH IV **overcorrects**: it eliminates the upward biases but introduces a new downward bias via the contaminated first stage. The within estimator $\hat\gamma \approx 0.5$ is biased upward; the AH estimator $\hat\gamma \approx 0.32$–$0.40$ is biased downward. The true $\gamma$ lies somewhere between them.

---

### 4c. Bias-Corrected Estimator for Instrument Contamination

Given the identified $\hat\sigma_{\xi,g}^2$ and the observed first-stage moment $m_g = \widehat{\text{Cov}}_g(E_{i,t-6},\, \Delta_3 E_{i,t-3})$, the contamination can be undone.

**Derivation.** The (just-identified) 2SLS numerator is $\text{Cov}(E_{i,t-6},\, \Delta_3 E_{i,t})$. ME on $\Delta_3 E_{i,t}$ consists of $\xi_{i,t} - \xi_{i,t-3}$, both uncorrelated with $\xi_{i,t-6}$, so the numerator is unaffected by measurement error. The contamination lives entirely in the denominator. Writing out the probability limit:

$$\text{plim}\,\hat c_1^{IV} = c_1 \cdot \frac{\text{Cov}^*(Z, X)}{m_g} = c_1 \cdot \frac{m_g + \sigma_{\xi,g}^2}{m_g}$$

Rearranging for the true $c_1$:

$$\boxed{\hat c_1^{\text{corr}} = \hat c_1^{IV} \cdot \frac{m_g}{m_g + \hat\sigma_{\xi,g}^2}}$$

The corrected estimate shrinks $\hat c_1^{IV}$ back down by the factor $m_g/(m_g + \hat\sigma_{\xi,g}^2) \in (0,1)$. The corrected attention estimate is then:

$$\hat\gamma^* = \frac{\hat c_2}{\hat c_1^{\text{corr}} + \hat c_2}$$

**Ingredients.** Both are already computed in the codebase:
- $m_g$ — the empirical first-stage covariance, available directly from the data
- $\hat\sigma_{\xi,g}^2$ — from group-level rounding propensities

**Standard error.** Via the delta method, propagating uncertainty from the 2SLS VCV matrix and from $m_g$ (computed under HC1 cluster-robust variance). Uncertainty in $\hat\sigma_{\xi,g}^2$ is not propagated analytically; a bootstrap over the full pipeline (rounding estimation → 2SLS → correction) provides full uncertainty quantification if needed.

---

### Appendix: Within-Estimator EIV Correction ($\gamma^*$)

This is a separate correction for the within (FE OLS) estimator, which faces a **two-regressor EIV** problem distinct from the instrument contamination above.

In the within estimator the two regressors are $\tilde\pi_{it-3} = \pi^*_{it-3} + \xi_{it-3}$ and $\widetilde{FE}_{it-3} = FE^*_{it-3} - \xi_{it-3}$ — they share the same error with **opposite signs**. The composite OLS error becomes:

$$\eta = (\beta_2 - \beta_1)\xi_{it-3} + \varepsilon$$

Since $\beta_2 < \beta_1$ (i.e. $\gamma < 1$), the sign of $\eta$ is negative in $\xi$, yielding:

$$\text{Cov}(\tilde\pi_{it-3},\, \eta) = +(\beta_2 - \beta_1)\sigma_\xi^2 < 0 \implies \hat\beta_1 \text{ biased down}$$
$$\text{Cov}(\widetilde{FE}_{it-3},\, \eta) = -(\beta_2 - \beta_1)\sigma_\xi^2 > 0 \implies \hat\beta_2 \text{ biased up}$$

Both biases push $\hat\gamma = \hat\beta_2/\hat\beta_1$ **upward** — the opposite direction from the instrument contamination bias.

The bias is a **linear map** from true to observed coefficients. Define:

$$a = \frac{\sigma_\xi^2(\sigma_{FE}^2 + c)}{\Delta}, \qquad b = \frac{\sigma_\xi^2(\sigma_\pi^2 + c)}{\Delta}, \qquad \Delta = \sigma_\pi^2 \sigma_{FE}^2 - c^2$$

where $c = \text{Cov}(\pi^*, FE^*)$ and all moments refer to the true (ME-free) variables. Then:

$$\begin{pmatrix}\hat\beta_1 \\ \hat\beta_2\end{pmatrix} \approx M\begin{pmatrix}\beta_1 \\ \beta_2\end{pmatrix}, \qquad M = \begin{pmatrix}1-a & a \\ b & 1-b\end{pmatrix}$$

Inverting $M$ and taking the ratio gives the closed-form corrected attention parameter:

$$\boxed{\gamma^* = \frac{(1-a)\hat\beta_2 - b\hat\beta_1}{(1-b)\hat\beta_1 - a\hat\beta_2}}$$

This requires no iteration and is implemented directly in the code. It is large when $\sigma_\xi^2$ is large relative to $\Delta$ or when $\gamma$ is far from 1. Groups with higher rounding propensities (Q1, female, young) receive larger corrections.

---

## 5. ME Bias Correction in the Kalman Gain Literature

Measurement error in Kalman-gain regressions has been noted but not systematically corrected in the empirical expectations literature.

**Multi-regressor EIV — non-standard direction.** The Kalman-gain regression has two regressors sharing the same error $\xi_{t-3}$ with opposite signs. The standard single-regressor attenuation result (bias toward zero) does not apply. Multi-regressor EIV bias is direction-ambiguous in general and depends on the full correlation structure (Pischke 2007; Abel). In the specific two-regressor case here, because $\gamma < 1$ implies $\beta_2 < \beta_1$, the composite error biases $\hat\beta_1$ downward and $\hat\beta_2$ upward — inflating $\hat\gamma$ from both sides. No paper found derives this two-regressor bias explicitly for the Kalman-gain regression.

**Rounding propensities as a bias-correction input.** Binder (2017, *JME*) uses rounding propensities to estimate the variance of individual beliefs (uncertainty about one's own beliefs), not to identify $\sigma_\xi^2$ for a regression bias correction. The two-step procedure used here — (i) compute $\hat\sigma_{\xi,g}^2$ from rounding propensities, (ii) invert the ME bias formula to recover $\gamma^*$ — does not appear in prior work.

**Literature map:**

| Paper | Contribution | Relevance |
|---|---|---|
| Kučinskas & Peters (2024, *REStat* 106(6)) | Show micro-level Kalman-filter regressions are "very sensitive to noise in expectations"; recommend IV as robust to ME | Primary motivation for the correction |
| Binder (2017, *JME*) | Uses rounding propensities to estimate individual belief uncertainty | Extended here: $\hat\sigma_\xi^2$ from rounding → regression bias correction |
| Pischke (2007, LSE EC524 notes) | Multi-regressor EIV bias formulas; direction ambiguous in general | Confirms upward bias is non-standard and non-obvious |
| Abel (n.d., Wharton WP) | General multi-regressor EIV attenuation formula | Theoretical foundation for the bias derivation |
| Kézdi & Willis (2008, 2011) | Document systematic rounding in HRS survey expectations | Problem documented; no correction proposed |
| Comerford (2024, *JMCB*) | Response bias in SCE inflation expectations | Problem documented; no regression correction |
| Bordalo, Gennaioli, Shleifer (2020, *AER*) | ME biases overreaction coefficient toward zero | Single-regressor case; not directly comparable |
| Pfäuti (2023/2025) | Applies same model to SPF via Blundell-Bond | No appendix discussion of two-regressor ME bias found (verify before claiming novelty) |

**Novelty claims.** (i) The closed-form two-regressor EIV correction for the Kalman-gain regression appears not to be in the literature. (ii) The two-step procedure — Binder (2017) rounding propensities → $\hat\sigma_\xi^2$ → invert the bias formula → $\gamma^*$ — does not appear in prior work. Both should be flagged as contributions, with the caveat that the Pfäuti appendix should be verified before asserting novelty.

---

---

## 6. 5y-Intercept Robustness: Why γ Drops and Why Heterogeneously

The 5y robustness specification adds Δ₃exp5y as an additional exogenous regressor:

$$\Delta_3 E_{i,t} = c_1\,\Delta_3 E_{i,t-3} + c_2\,\Delta_3\pi_{t-1} + \delta\,\Delta_3\text{exp5y}_{i,t} + \Delta_3 u_{i,t}$$

This is motivated by the Kalman framework: the intercept α_i captures the individual's long-run inflation anchor, and 5y expectations are a natural observable proxy for it. Including Δ₃exp5y controls for within-individual drift in the anchor instead of relying on first-differencing to remove it.

γ is systematically lower in this specification than in the baseline AH IV. Two channels explain the cross-group heterogeneity in the shift.

### Channel (i): How well exp5y proxies α_i

If 5y expectations closely track the individual fixed effect (persistent bias), including Δ₃exp5y removes the same misspecification that the within-FD removes. Groups where 5y is a better proxy for persistent individual biases face less residual omitted-variable bias from the imperfect intercept approximation, and their γ shifts less.

### Channel (ii): Covariance of Δ₃exp5y with the inflation regressor

This is the more mechanical channel. Suppose 5y expectations partly track the inflation cycle within-individual:

$$\Delta_3\text{exp5y}_{i,t} \approx \rho_g\,\Delta_3\pi_{t-1} + \text{noise}_{i,t}$$

where ρ_g is group-specific sensitivity. Substituting, the effective coefficient on Δ₃π_{t-1} in the regression becomes c₂ − δρ_g. The 5y regressor absorbs part of the identifying variation for c₂ (the numerator of γ = c₂/(c₁+c₂)), reducing the estimated γ.

**The relevant quantity is the covariance of Δ₃exp5y with Δ₃π, not the variance of Δ₃exp5y alone.** If Δ₃exp5y were orthogonal to both Δ₃π and Δ₃E_{i,t-3}, adding it as a control would only reduce residual variance without moving the point estimates. The downward bias in γ is driven entirely by Cov(Δ₃exp5y, Δ₃π) > 0.

Groups with higher ρ_g — where 5y expectations respond more to the inflation cycle within-individual — see a larger downward shift in γ because more of the c₂-identifying variation is absorbed. Groups with more anchored/stable 5y expectations (lower ρ_g) see a smaller shift.

**Secondary c₁ channel.** If Δ₃exp5y also correlates with E_{i,t-6} (the instrument), including it as a control weakens the first stage by partialing out some structural variation in the instrument. This could partly offset the c₂ channel by reducing c₁ (pushing γ up), but is second-order relative to the c₂ channel unless 5y and 1y expectations at t-6 are highly collinear.

---

## References

- Abel, A. (n.d.). "Classical Measurement Error with Several Regressors." Wharton working paper.
- Anderson, T.W. & Hsiao, C. (1982). "Formulation and Estimation of Dynamic Models Using Panel Data." *Journal of Econometrics*, 18(1), 47–82.
- Binder, C. (2017). "Measuring Uncertainty Based on Rounding: New Method and Application to Inflation Expectations." *Journal of Monetary Economics*, 90, 1–12.
- Blundell, R. & Bond, S. (1998). "Initial Conditions and Moment Restrictions in Dynamic Panel Data Models." *Journal of Econometrics*, 87(1), 115–143.
- Bordalo, P., Gennaioli, N., & Shleifer, A. (2020). "Overreaction in Macroeconomic Expectations." *AER*, 110(9), 2748–2782.
- Comerford, D. (2024). "Response Bias in Survey Measures of Expectations." *JMCB*, 56(4), 933–953.
- Dhaene, G. & Jochmans, K. (2015). "Split-Panel Jackknife Estimation of Fixed-Effect Models." *Review of Economic Studies*, 82(3), 991–1030.
- Kézdi, G. & Willis, R. (2008, 2011). Work on rounding and measurement error in HRS expectations data.
- Kučinskas, S. & Peters, F. (2024). "Measuring Under- and Overreaction in Expectation Formation." *REStat*, 106(6), 1620–1637.
- Nickell, S. (1981). "Biases in Dynamic Models with Fixed Effects." *Econometrica*, 49(6), 1417–1426.
- Pfäuti, O. (2023/2025). Working paper applying Blundell-Bond GMM to the Kalman-gain regression on SPF data.
- Pischke, J.-S. (2007). Measurement Error Lecture Notes. LSE EC524.
