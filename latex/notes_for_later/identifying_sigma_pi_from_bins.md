# Identifying $\sigma_\pi^2$ from Probabilistic Bin Questions

## Motivation

The model implies that optimal attention satisfies

$$\gamma^* = \max\!\left\{0,\;1 - \frac{\tilde\lambda}{2\rho_\pi^2\sigma_\pi^2}\right\}$$

so the structural cost parameter is recoverable as

$$\tilde\lambda^g = (1-\gamma^g)\cdot 2(\rho_\pi^g)^2\cdot\sigma_\pi^{2,g}.$$

Currently the table reports $\bar\lambda^g = (1-\gamma^g)\cdot 2(\rho_\pi^g)^2$, which implicitly assumes $\sigma_\pi^2$ is common across groups and divides it out. This assumption is not innocuous: groups with food/energy-heavy baskets (Q1), or in more volatile inflation environments, perceive a more volatile inflation process, so $\sigma_\pi^{2,g}$ genuinely differs across groups. The probabilistic bin questions allow us to measure $\sigma_\pi^{2,g}$ directly and recover a clean group-specific $\tilde\lambda^g$.

---

## What $\sigma_\pi^2$ is and why it is endogenous

$\sigma_\pi^2$ is the **steady-state prior variance** — the variance of the agent's belief about current inflation $\pi_t$ *before* observing the signal $s_t$ in period $t$, in the stationary Kalman filter equilibrium. It is the solution to the discrete Riccati fixed-point:

$$\sigma_\pi^2 = \rho_\pi^2(1-\gamma)\sigma_\pi^2 + \sigma_\nu^2 \implies \sigma_\pi^2 = \frac{\sigma_\nu^2}{1-\rho_\pi^2(1-\gamma)}.$$

This object is **endogenous** in three ways:

1. It depends on $\gamma$ — the very parameter being estimated. A group that pays less attention ($\gamma$ low) carries more residual uncertainty into the next period, which raises $\sigma_\pi^2$.
2. It depends on $\rho_\pi$ — groups that perceive inflation as more persistent face a more uncertain prior even at the same shock variance.
3. It depends on $\sigma_\nu^2$ — the variance of the structural inflation shock, which can differ across groups if their effective consumption baskets differ (food/energy shares, country of residence).

Because $\sigma_\pi^2$ is endogenous to the Kalman equilibrium, it is **not** a free parameter one can simply hold fixed when doing comparative statics across groups. The earlier formula $\bar\lambda^g = (1-\gamma^g)\cdot 2(\rho_\pi^g)^2$ implicitly divided through by a common $\sigma_\pi^2$, which is wrong if groups differ in perceived inflation volatility.

---

## Why the bin variance identifies $\sigma_\pi^2$ directly

The CES probabilistic questions (C1150_1-8 until wave 30; C1152_1-10 from wave 31) ask respondents to distribute 100 points across inflation outcome bins for the **next 12 months**. The variance of this subjective distribution equals the agent's perceived uncertainty about next-period inflation.

In the steady-state Kalman filter, the agent's predictive variance for $\pi_{t+1}$ given current information is:

$$\text{Var}_{\text{agent}}(\pi_{t+1}\mid s_t) = \rho_\pi^2\cdot\underbrace{(1-\gamma)\sigma_\pi^2}_{\sigma_{\pi|s}^2} + \sigma_\nu^2 = \sigma_\pi^2,$$

where the last equality uses the fixed-point equation. In steady state, the agent's predictive variance for next-period inflation **equals the prior variance $\sigma_\pi^2$** — the same object that appears in the cost formula. There is no detour through $\sigma_\nu^2$ required.

Therefore: the variance of individual $i$'s probabilistic bin distribution is a direct proxy for $\sigma_\pi^{2,i}$, and averaging within groups (with ceteris-paribus weights) gives $\hat\sigma_\pi^{2,g}$.

---

## Implementation steps

### 1. Harmonise C1150 and C1152

The two versions have different bin structures:

| Variable | Waves | Bins | Upper tail |
|---|---|---|---|
| C1150_1-8 | 1–30 (until Jun 2022) | 8 bins, ±0/2/4/8% cutoffs | ≥8% / ≤−8% |
| C1152_1-10 | 31+ (from Jul 2022) | 10 bins, ±0/2/4/8/12% cutoffs | ≥12% / ≤−12% |

Use **bin midpoints** for interior bins. For open-ended tails, assign a fixed value (e.g., midpoint of the tail assuming uniform or half-normal; sensitivity check with alternative assumptions). C1150 tail (≥8%) can be assigned 10%; C1152 tail (≥12%) can be assigned 14% — but this should be checked against the empirical distribution.

### 2. Compute individual variance

For each respondent $i$ in wave $t$, let $p_{i,k}$ be the probability assigned to bin $k$ and $m_k$ the midpoint of bin $k$. Compute:

$$\hat\mu_i = \sum_k p_{i,k}\cdot m_k, \qquad \hat\sigma_{\pi,i}^2 = \sum_k p_{i,k}\cdot(m_k - \hat\mu_i)^2.$$

This gives an individual-level perceived variance in **annual** terms (since the question is about 12-month inflation).

### 3. Transform to quarterly (qoq) scale

The main analysis uses quarterly inflation (qoq), converted via `bring_to_qoq()` in `EA_analysis.R`. The annual variance needs to be converted to the same scale. Under the AR(1) model, if annual inflation is approximately the sum of 4 quarterly periods and shocks are approximately uncorrelated at quarterly frequency, then $\sigma_{\pi,\text{qoq}}^2 \approx \sigma_{\pi,\text{annual}}^2 / 4$. This is a rough approximation; a more careful conversion uses the AR(1) autocorrelation structure. Document which conversion is used.

### 4. Aggregate to group level

Use the **same ceteris-paribus (wb_wgt) weights** as in the main analysis to aggregate $\hat\sigma_{\pi,i}^2$ to group level:

$$\hat\sigma_\pi^{2,g} = \frac{\sum_{i\in g} w_{i}\,\hat\sigma_{\pi,i}^2}{\sum_{i\in g} w_{i}}.$$

This ensures the group-level variance is comparable to the group-level $\hat\gamma^g$ and $\hat\rho_\pi^g$ estimates.

---

## Updated cost formula and table

With $\hat\sigma_\pi^{2,g}$ in hand, the structural cost parameter is:

$$\hat{\tilde\lambda}^g = (1-\hat\gamma^g)\cdot 2(\hat\rho_\pi^g)^2\cdot\hat\sigma_\pi^{2,g}.$$

**Current table** reports: $\hat\gamma^g$, $\hat\rho_\pi^g$, $\bar\lambda^g = (1-\hat\gamma^g)\cdot 2(\hat\rho_\pi^g)^2$.

**Updated table** should report: $\hat\gamma^g$, $\hat\rho_\pi^g$, $\hat\sigma_\pi^{2,g}$, $\hat{\tilde\lambda}^g$.

This separates the two channels: a group can have low $\gamma^g$ because (i) it faces low perceived inflation uncertainty $\hat\sigma_\pi^{2,g}$ (making attention less valuable), or (ii) it faces high information costs $\hat{\tilde\lambda}^g$ (making attention more expensive). The updated table makes this decomposition visible.

---

## Caveats

- **Horizon mismatch:** The bin question covers 12-month inflation; the model and main regression use quarterly qoq. The qoq transformation introduces approximation error that affects the level of $\hat{\tilde\lambda}^g$ but not cross-group comparisons (since all groups are transformed the same way).
- **Perceived vs. objective variance:** $\hat\sigma_\pi^{2,g}$ is the group's *perceived* inflation uncertainty, not the objective variance of HICP. This is actually what the model calls for — the agent optimises based on perceived uncertainty — but it means $\hat{\tilde\lambda}^g$ is identified relative to perceived volatility. Agents who are systematically mis-calibrated about inflation volatility will have distorted $\hat{\tilde\lambda}^g$.
- **Bin probability mass on extremes:** Respondents who stack mass on extreme bins mechanically produce high variance estimates. Winsorise $\hat\sigma_{\pi,i}^2$ at the same bounds used for point forecasts, or report robustness to tail assumptions.
- **Wave coverage:** C1150/C1152 are monthly, so coverage is good. Make sure the individual variance is computed at the same wave as the AH observation used in the main estimation (or averaged over waves for that respondent, consistent with how $\gamma^g$ is identified).
- **Bin harmonisation and tail assignment:** C1150 (waves 1–30) has a ±8% outer boundary; C1152 (waves 31+) extends to ±12%. A respondent who places mass on the ≥12% bin of C1152 mechanically generates a much larger variance estimate than one who places mass on the ≥8% bin of C1150 in an earlier wave. This introduces a level discontinuity at the instrument switchover (wave 31, July 2022 — the high-inflation period). For cross-group comparisons the bias is innocuous only if groups are proportionally represented across waves; this assumption may fail since later waves include more countries and may have different demographic composition. Report robustness by restricting to C1152 waves only (post-wave-31 sample).
- **Alternative prior proxy — past inflation variance:** The steady-state argument relies on the agent's forward-looking predictive distribution equalling $\sigma_\pi^2$ in equilibrium. An alternative (and arguably cleaner) proxy for $\sigma_\pi^{2,g}$ is the **rolling variance of past realised HICP**, computed country-by-country and averaged with CP-weights within each group. This avoids the tail-assignment problem and the bin-harmonisation discontinuity. It is also conceptually closer to the Kalman prior: the prior $\sigma_\pi^2$ represents uncertainty about $\pi_t$ *before* the period-$t$ signal, which a rational agent would calibrate from the historical distribution of $\pi_t$. The bin question, by contrast, captures the *posterior predictive* distribution for next-period inflation — equivalent to $\sigma_\pi^2$ only in the steady-state limit. Using past inflation variance as a sensitivity check (and presenting the bin-based estimate as the baseline) would strengthen identification claims.
