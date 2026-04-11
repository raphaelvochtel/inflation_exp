# EIV Bias Correction for the Attention Estimator

## Setup

The estimating equation (const model, within-individual demeaned) is:

$$\Delta\tilde\pi_{it} = \beta_1 \cdot \tilde\pi_{it-3} + \beta_2 \cdot \widetilde{FE}_{it-3} + \varepsilon_{it}$$

where $\tilde\pi_{it-3}$ is the lagged **observed** expectation and $\widetilde{FE}_{it-3} = \pi_{t-1} - \tilde\pi_{it-3}$ is the **observed** forecast error. The attention parameter is $\gamma = \beta_2/\beta_1$.

Observed expectations equal true expectations plus i.i.d. measurement error:

$$\tilde\pi_{it} = \pi^*_{it} + \xi_{it}, \quad \xi_{it} \overset{iid}{\sim} (0, \sigma_\xi^2)$$

So the two regressors are contaminated with **opposite signs**:

$$x_1 \equiv \tilde\pi_{it-3} = \pi^*_{it-3} + \xi_{it-3} \qquad (\text{measurement error: } +\xi)$$

$$x_2 \equiv \widetilde{FE}_{it-3} = FE^*_{it-3} - \xi_{it-3} \qquad (\text{measurement error: } -\xi)$$

---

## The OLS error

Substituting into the true model $\Delta\tilde\pi = \beta_1 x_1^* + \beta_2 x_2^* + \varepsilon$:

$$\Delta\tilde\pi = \beta_1(x_1 - \xi) + \beta_2(x_2 + \xi) + \varepsilon = \beta_1 x_1 + \beta_2 x_2 + \underbrace{(\beta_2 - \beta_1)\xi + \varepsilon}_{\eta}$$

The composite error $\eta$ is correlated with both regressors:

$$\text{Cov}(x_1,\, \eta) = +(\beta_2 - \beta_1)\sigma_\xi^2$$
$$\text{Cov}(x_2,\, \eta) = -(\beta_2 - \beta_1)\sigma_\xi^2$$

---

## Plim of OLS coefficients

Let $\tilde\Sigma$ be the $2\times 2$ population covariance matrix of $(x_1, x_2)$:

$$\tilde\Sigma = \begin{pmatrix} \sigma_\pi^2 + \sigma_\xi^2 & c - \sigma_\xi^2 \\ c - \sigma_\xi^2 & \sigma_{FE}^2 + \sigma_\xi^2 \end{pmatrix} \equiv \begin{pmatrix} \tilde\sigma_\pi^2 & \tilde c \\ \tilde c & \tilde\sigma_{FE}^2 \end{pmatrix}$$

with determinant $\Delta = \tilde\sigma_\pi^2 \tilde\sigma_{FE}^2 - \tilde c^2$.

The OLS bias is:

$$\text{plim}\,\hat\beta - \begin{pmatrix}\beta_1\\\beta_2\end{pmatrix} = \tilde\Sigma^{-1} \begin{pmatrix}\text{Cov}(x_1,\eta)\\\text{Cov}(x_2,\eta)\end{pmatrix} = \frac{(\beta_2-\beta_1)\sigma_\xi^2}{\Delta}\begin{pmatrix}\tilde\sigma_{FE}^2 + \tilde c \\ -(\tilde c + \tilde\sigma_\pi^2)\end{pmatrix}$$

Note that $\tilde\sigma_{FE}^2 + \tilde c = \sigma_{FE}^2 + c$ and $\tilde c + \tilde\sigma_\pi^2 = c + \sigma_\pi^2$ (the $\sigma_\xi^2$ terms cancel), so the bias depends only on the **true** second moments. Defining $\lambda = \sigma_\xi^2/\Delta$:

$$\text{plim}\,\hat\beta_1 = \beta_1 + (\beta_2 - \beta_1)\lambda(\sigma_{FE}^2 + c)$$

$$\text{plim}\,\hat\beta_2 = \beta_2 - (\beta_2 - \beta_1)\lambda(\sigma_\pi^2 + c)$$

---

## Key observation: the bias is linear in $(\beta_1, \beta_2)$

Introducing $a = \lambda(\sigma_{FE}^2 + c)$ and $b = \lambda(\sigma_\pi^2 + c)$:

$$\begin{pmatrix}\hat\beta_1 \\ \hat\beta_2\end{pmatrix} \approx M \begin{pmatrix}\beta_1 \\ \beta_2\end{pmatrix}, \qquad M = \begin{pmatrix}1-a & a \\ b & 1-b\end{pmatrix}$$

This is a **linear** map from true to observed coefficients. Although the bias formula expressed in terms of $\gamma = \beta_2/\beta_1$ alone looks like a fixed-point equation, in terms of $(\beta_1, \beta_2)$ the problem is simply a $2\times 2$ linear system — invertible as long as $\det(M) = 1-a-b \neq 0$.

---

## Closed-form correction

Inverting $M$:

$$M^{-1} = \frac{1}{1-a-b}\begin{pmatrix}1-b & -a \\ -b & 1-a\end{pmatrix}$$

The corrected coefficients are:

$$\hat\beta_1^* = \frac{(1-b)\hat\beta_1 - a\hat\beta_2}{1-a-b}, \qquad \hat\beta_2^* = \frac{-b\hat\beta_1 + (1-a)\hat\beta_2}{1-a-b}$$

Taking the ratio (the $1-a-b$ denominators cancel):

$$\boxed{\gamma^* = \frac{\hat\beta_2^*(1-a) - b\hat\beta_1^*}{\hat\beta_1^*(1-b) - a\hat\beta_2^*} = \frac{(1-a)\hat\beta_2 - b\hat\beta_1}{(1-b)\hat\beta_1 - a\hat\beta_2}}$$

This requires **no iteration** — the fixed-point appearance in `identifying_sigma_xi.md` arose from expressing the bias in terms of $\gamma$ alone, which obscures the linearity.

---

## Mapping to estimated quantities

From the `desc_stats_table` / `summary_table` computed in `00_setup_EA.R`:

| Symbol | Variable | Formula |
|--------|----------|---------|
| $\sigma_\xi^2$ | `hat_sigma_xi_sq` | $(p_1 + 3p_2 + 24p_5 + 72p_{10} + 300p_{20})/192$ |
| $\sigma_\pi^2$ | `hat_sigma_pi_sq` | `sigma_tilde_pi_sq` $-$ `hat_sigma_xi_sq` |
| $\sigma_{FE}^2$ | `hat_sigma_fe_sq` | `sigma_tilde_fe_sq` $-$ `hat_sigma_xi_sq` |
| $c$ | `hat_c` | `cov_tilde_pi_tilde_fe` $+$ `hat_sigma_xi_sq` |
| $\Delta$ | `Delta` | `sigma_tilde_pi_sq` $\times$ `sigma_tilde_fe_sq` $-$ `cov_tilde_pi_tilde_fe`$^2$ |

Then for each group $g$:

$$a_g = \frac{\hat\sigma_{\xi,g}^2 \cdot (\hat\sigma_{FE,g}^2 + \hat c_g)}{\Delta_g}, \qquad b_g = \frac{\hat\sigma_{\xi,g}^2 \cdot (\hat\sigma_{\pi,g}^2 + \hat c_g)}{\Delta_g}$$

---

## Standard error

The SE of $\gamma^*$ is computed via the delta method, treating $(a_g, b_g)$ as fixed constants (i.e., ignoring estimation uncertainty in $\hat\sigma_\xi^2$). For group $i$ with `lag_pos` = $2i-1$ and `FE_pos` = $2i$ in the stacked beta vector, the formula string passed to `msm::deltamethod` is:

```
~ (x{FE} * (1 - a) - b * x{lag}) / (x{lag} * (1 - b) - a * x{FE})
```

This gives the SE component from OLS sampling variation only. The additional uncertainty from $\hat\sigma_\xi^2$ (which propagates through $a$ and $b$) is **not** captured and would require a joint bootstrap or analytical error propagation through the rounding-propensity estimator.

---

## When is the correction large?

The correction is large when:
1. $\sigma_\xi^2$ is large relative to $\Delta$ (high rounding propensity, small determinant)
2. $\gamma$ is far from 1 (so $\beta_2 - \beta_1$ is large, amplifying the bias)

In practice, $\sigma_\xi^2/\Delta \approx 0.05$–$0.10$ across groups and $|c|$ is of similar magnitude to $\sigma_\pi^2$ and $\sigma_{FE}^2$, so $a, b$ are small but non-negligible. Groups with higher rounding (Q1, female, young) receive larger downward corrections.

---

## Scope and limitations

- **Const model only.** For the WRCH model, the interaction `infl_tm1 · FE_tm1_dm` introduces a third regressor contaminated by `infl_tm1 · ξ`, yielding a $3\times 3$ EIV system. The structure is less clean because `infl_tm1` is measured without error but scales the contamination, so the off-diagonal entries of the "true" covariance matrix mix time-varying inflation with the constant $\sigma_\xi^2$. Deferred.

- **Rounding assumption.** The identification of $\sigma_\xi^2$ rests on the assumption that rounding is the **dominant** source of measurement error and that the uniform rounding model holds. If respondents have non-uniform heaping patterns (e.g., asymmetric rounding), the formula is an approximation.

- **Fixed structural params.** $a$ and $b$ are treated as known when computing SE. A full uncertainty accounting would require bootstrapping both the structural parameter estimation and the OLS regression jointly.
