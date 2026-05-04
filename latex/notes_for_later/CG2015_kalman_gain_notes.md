# Coibion & Gorodnichenko (2015) — Kalman Gain Notes

**Paper:** "Information Rigidity and the Expectations Formation Process: A Simple Framework and New Facts," *AER* 2015.

---

## Their core regression

They run the **forecast error regression** at the consensus (mean) level:

$$\underbrace{\bar{F}_{t,h} - x_{t+h}}_{\text{avg forecast error}} = \alpha + \beta_1 \underbrace{(\bar{F}_{t,h} - \bar{F}_{t-1,h})}_{\text{forecast revision}} + \varepsilon_t$$

Under FIRE, $\beta_1 = 0$ — forecast errors should be orthogonal to anything in the information set, including past revisions. They find $\beta_1 > 0$ pervasively across countries and agent types, rejecting FIRE.

---

## Where the Kalman gain enters

They consider two imperfect information models as explanations for $\beta_1 > 0$:

1. **Sticky information** (Mankiw & Reis 2002): agents update their full information set with probability $\lambda$ each period. This yields $\beta_1 = (1-\lambda)/\lambda$.

2. **Noisy information / Kalman filter** (Sims 2003, Woodford 2003): agents observe noisy signals and update via a Kalman filter with gain $G$.

Under the noisy information model, the consensus forecast evolves as:

$$\bar{F}_{t,h} = (1 - G)\,\bar{F}_{t-1,h+1} + G\,\bar{s}_t$$

where $\bar{s}_t$ is the average noisy signal received by agents and $G$ is the Kalman gain:

$$G = \frac{\sigma_\pi^2}{\sigma_\pi^2 + \sigma_\varepsilon^2}$$

with $\sigma_\pi^2$ the variance of the true signal and $\sigma_\varepsilon^2$ the variance of noise.

Substituting the Kalman update into the forecast error regression yields:

$$\beta_1 = \frac{1 - G}{G}$$

The Kalman gain is therefore directly recoverable from the estimated coefficient:

$$\boxed{G = \frac{1}{1 + \beta_1}}$$

- $\beta_1 = 0 \;\Rightarrow\; G = 1$: full information, FIRE holds.
- $\beta_1 > 0 \;\Rightarrow\; G < 1$: imperfect attention / noisy information.

C&G's primary estimand is $\beta_1$, not $G$ directly — but the mapping is one-to-one and trivial to invert.

---

## State-dependence finding

They document that $\beta_1$ varies over time, and in particular is **lower** (i.e., $G$ is higher) during **high-inflation episodes**. Agents appear to pay more attention when inflation is large and salient — an endogenous response of attention to the signal environment.

This is directly relevant to the **linear-attention specification** in this paper, which allows $\gamma$ to vary linearly with the level of lagged inflation $\pi_{t-1}$.

---

## Implied Kalman gains in the CG literature

Estimates across key papers (G = 1/(1+β₁)):

| Paper | Agent type / survey | β₁ | Implied G |
|---|---|---|---|
| Coibion & Gorodnichenko (2012, AER P&P) | Households — Michigan Survey (US) | ~1.8–2.2 | ~0.31–0.36 |
| Coibion & Gorodnichenko (2012, AER P&P) | Professional forecasters — SPF (US) | ~0.6–0.9 | ~0.53–0.63 |
| Coibion & Gorodnichenko (2015, AER) | Households — Michigan + G7 equivalents | ~1.5–2.5 | ~0.29–0.40 |
| Pfäuti (2025, JMCB) | Households — US aggregate time series (structural) | — (direct γ) | ~0.3–0.5 |
| Bordalo, Gennaioli, Ma, Shleifer (2020, AER) | Professional forecasters — SPF | negative at some horizons | >1 (overreaction) |

Pattern: professionals roughly twice as attentive as households (G ≈ 0.5–0.6 vs. 0.3–0.4). β₁ also varies over time — lower (higher G) during high-inflation episodes (CG 2015), consistent with the linear-attention specification in this paper.

---

## ECB CES papers on inflation attention

Papers using the ECB CES that are directly relevant:

| Paper | What they study | Demographic cuts | Method |
|---|---|---|---|
| Coibion et al. (Econometrica 2025; ECB WP 2914) | Learning/updating as inflation rose; RCT info treatments in Netherlands + full CES | None on Kalman gain | RCT updating coefficient |
| D'Acunto, Charalambakis, Georgarakos, Kenny et al. (NBER WP 32488, 2024) | Overview: attention heterogeneity, anchoring, financial literacy | Gender, age, income, fin. literacy — descriptive only | Descriptive + self-reported attention |
| Charalambakis, Meyer, Kenny et al. (*Economics Letters* 2024) | Heterogeneous responsiveness of 3y expectations to food/energy shocks | Financial literacy, ECB trust — not gender/age/income | OLS updating regression |
| Reiche & Meyler (ECB WP 2642, 2022) | Uncertainty, rounding, response quality | Age — descriptive only | Descriptive |
| Bańkowska et al. (ECB OP 287, 2021) | Foundational CES overview | Gender, age, income — descriptive | Descriptive |
| Gautier & Montornès (BdF WP 1007, 2025) | Panel conditioning: repeat participation lowers reported expectations | None | Within-person regression |

**Not CES but relevant for demographic cuts:**
- Buelens & Lindén (EC Discussion Paper 225, 2023) — uses EC Business and Consumer Survey; disaggregates revealed and self-reported inattention by gender, age, income, education. Closest existing paper to this paper's demographic scope, but uses a different attention measure (not Kalman gain).
- Shabalina & Tzaawa-Krenzler (2024) — US/Australian surveys; income heterogeneity in attention; HANK model.

**Gap:** No existing paper estimates the Kalman gain (CG-style β₁ or structural γ) separately by gender, age, income, and education from a household panel. This paper does.

---

## Why the CG test fails on the 2020–2026 ECB CES sample

The CG regression should yield β > 0 under information rigidity regardless of the *direction* of shocks — not just when surprises are consistently positive. Here is why the sign should hold in both directions, and why it nevertheless breaks down in this sample.

**Why direction doesn't matter in principle.** Under sticky information, if inflation rises and agents are slow to update, they revise up but not enough — realized inflation still exceeds the revised forecast. Positive revision, positive forecast error → β > 0. If inflation falls and agents are slow, they revise down but not enough — realized inflation comes in below forecast. Negative revision, negative forecast error → also β > 0. Systematic underreaction produces a positive covariance regardless of direction.

**The actual problem: a level shift that reverses within the sample.** The CG test breaks down not because shocks come from both directions, but because the inflation *level* surged and then sharply reversed within the same sample window. During the surge (2021–2022), agents revised upward — but in a fixed-effects within-individual regression, the realized quarterly inflation at t+2 for many of those observations came in *below* the revised forecast (because they over-anticipated how fast annual inflation would translate into any given quarter, or because the disinflation arrived faster than expected). This creates negative realized-minus-forecast errors for observations with positive revisions. The disinflation phase (2023–2025) partially offsets this — agents revised downward while realized inflation was also below their forecasts — but not enough to overcome the Phase 1 contribution.

**The deeper identification failure.** CG's β = (1−G)/G > 0 relies on Cov(revision, forecast error) > 0 in population. That covariance is positive when shocks are *persistent*: an upward revision at t signals that realized inflation will keep running above forecasts for a while. But a surge-then-reversal episode is exactly a case where that persistence breaks — a large upward revision in 2022 is followed by a negative forecast error in 2023 when disinflation arrives faster than expected. The test cannot distinguish "agents overreacted" from "the inflation process mean-reverted sharply," and in the 2020–2026 ECB CES sample these two are confounded. This is why the CG approach is not used as a robustness check in this paper.

---

## Why this paper's approach differs

C&G work with **consensus forecasts** (the cross-sectional mean across all agents in each wave), so their estimated $G$ is an **aggregate Kalman gain** — individual variation is averaged away by construction.

This paper exploits the **panel structure** of the ECB CES: because many individuals appear across multiple waves, group-level Kalman gains can be estimated separately for demographic subgroups (gender, age, income quintile, education). That disaggregation — and the bias-corrected estimator $\gamma_\text{true}$ that accounts for survey rounding — is the methodological contribution that C&G's consensus-level approach cannot deliver.
