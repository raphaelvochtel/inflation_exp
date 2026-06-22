# The Steady-State Assumption: A Full Explanation

---

## 1. Background: what the agent is doing

The model assumes each household tries to form a rational estimate of current inflation by combining two things: (1) their prior belief — what they thought inflation was doing before this period — and (2) a noisy signal — new information they pick up about inflation (news, prices at the register, conversations, etc.). The quality of the signal they acquire is a *choice*: paying more attention gets you a less noisy signal, but attention is costly (time, cognitive effort). This is the rational inattention (RI) framework of Sims (2003), applied to inflation by Pfäuti (2023).

More precisely, the agent observes a signal s_t = π_t + ε_t, where π_t is true inflation and ε_t is noise. The agent chooses how much noise to tolerate: a smaller noise variance means they gathered better information, but it also means they paid more attention (higher cost λ̃). The parameter γ — the Kalman gain — summarises how much the agent updates their beliefs in response to the signal. γ = 0 means they ignore the signal entirely and just keep their prior. γ = 1 means they throw away the prior and fully adopt the signal. In between is partial updating.

---

## 2. How beliefs evolve: the Kalman filter recursion

Assume true inflation follows an AR(1):

$$\pi_t = \rho_\pi \cdot \pi_{t-1} + \nu_t, \qquad \nu_t \sim N(0, \sigma_\nu^2)$$

Here ρ_π is the persistence of inflation (how much last period's inflation predicts this period's) and σ²_ν is the variance of unpredictable inflation shocks. Both are taken as known by the agent.

At any given period, the agent holds a belief distribution over the true value of π_t. Because everything is Gaussian, this belief is fully described by a mean and a variance. The variance of the posterior belief — call it σ²_{π|s,t}, following the appendix notation σ²_{π|s} — is what we care about. It measures how uncertain the agent is about the current state of inflation *after* observing their signal this period.

The recursion for σ²_{π|s,t} works in two steps each period:

**Step 1 — Prediction (form the prior for the new period):**

Before seeing any signal for period t, the agent's prior uncertainty about π_t is:

$$\Sigma_t = \rho_\pi^2 \cdot \sigma_{\pi|s,t-1}^2 + \sigma_\nu^2$$

The first term says: whatever uncertainty I had after last period (σ²_{π|s,t-1}), it gets amplified by ρ²_π as the AR(1) carries it forward. The second term adds fresh uncertainty from the new shock ν_t that I can't predict.

**Step 2 — Update (after observing the signal):**

The agent observes their signal and updates. The Kalman gain γ_t tells them how much weight to put on the new information relative to their prior. The optimal gain (minimising mean squared error of the belief, given the signal quality chosen) is:

$$\gamma_t = \frac{\Sigma_t}{\Sigma_t + \sigma_\varepsilon^2}$$

where σ²_ε is the noise variance of the signal (which the agent is choosing). After updating, the posterior variance is:

$$\sigma_{\pi|s,t}^2 = (1 - \gamma_t) \cdot \Sigma_t$$

The posterior is always less uncertain than the prior — the agent learned something from the signal. How much less uncertain depends on γ_t.

Now the loop: σ²_{π|s,t} feeds back into Σ_{t+1}, which determines γ_{t+1}, and so on. This recursion — Σ_{t+1} = ρ²_π · σ²_{π|s,t} + σ²_ν — is the **Riccati equation** for this problem.

---

## 3. The Riccati fixed point: what "steady state" actually means

The Riccati equation is a *difference equation* in Σ_t. Starting from any initial prior variance Σ_0, the sequence Σ_1, Σ_2, Σ_3, … evolves according to this recursion. Under mild conditions (the system is observable and controllable, both satisfied here), this sequence converges to a unique positive fixed point. Following the appendix notation, this fixed point is called **σ²_π** — the steady-state prior variance. It satisfies:

$$\sigma_\pi^2 = \rho_\pi^2 \cdot (1 - \gamma^*) \cdot \sigma_\pi^2 + \sigma_\nu^2$$

That is, if the agent enters a period with prior variance σ²_π and updates with the optimal gain γ*, the posterior variance is σ²_{π|s} = (1-γ*)·σ²_π, and the AR(1) law of motion maps this posterior back into a prior for the next period with variance ρ²_π·σ²_{π|s} + σ²_ν = σ²_π again. The system is self-reproducing. The agent's information state is in a stable routine.

**Convergence speed matters.** The Riccati recursion converges geometrically to the fixed point, but how fast depends on the parameters. If γ* is close to 1 (agent pays a lot of attention), the posterior is nearly uninformative about the prior, and the system "resets" quickly each period — convergence is fast, maybe 3–5 periods. If γ* is close to 0 (very inattentive agent), the prior barely changes from period to period, convergence is slow — possibly 20–30 periods. For typical estimates in the literature (γ around 0.3–0.5 in monthly data), a rough guess is that convergence from a substantially displaced starting point takes somewhere in the range of 10–20 months. This is not negligible relative to the panel lengths in this data.

---

## 4. What the steady-state assumption actually asserts

The paper — following Pfäuti (2023) and the broader LQG-RI literature — assumes that agents are already at the fixed point throughout the estimation sample. This means:

1. **γ is constant over time.** The Kalman gain the agent applies to their signal does not change from wave to wave.
2. **σ²_π is constant over time.** The prior variance entering each period is always the steady-state value.
3. **ρ_π is constant over time.** The agent's perceived inflation process does not change.
4. **These quantities are constant within groups.** All individuals in a given sociodemographic group share the same steady-state (γ^g, ρ^g_π, σ^{2,g}_π).

If any of these fail — if γ is drifting, if σ²_π is shifting, if agents are re-learning ρ_π — the model is misspecified in ways that contaminate each of the paper's three key identification steps.

---

## 5. The three places where this assumption does work in this paper

### 5a. The optimal attention formula

The structural decomposition rests on the closed-form Pfäuti (2023) optimal attention formula:

$$\gamma^* = \max\!\left\{0,\; 1 - \frac{\tilde\lambda}{2\rho_\pi^2 \sigma_\pi^2}\right\}$$

This formula is the fixed-point solution to the agent's optimisation problem. It says: the optimal Kalman gain at the steady state is determined by the ratio of information costs to the value of attention (which scales with ρ²_π and σ²_π).

**This formula is only valid at the fixed point.** Away from it, the optimal Kalman gain is a function of the current prior variance Σ_t, not the steady-state value σ²_π. If the agent is mid-convergence — say, because the inflation process just shifted and they are re-learning — then at each period t the optimal gain is:

$$\gamma_t^* = \max\!\left\{0,\; 1 - \frac{\tilde\lambda}{2\rho_\pi^2 \Sigma_t}\right\}$$

where Σ_t is time-varying. As Σ_t converges to σ²_π, γ*_t converges to the steady-state formula — but before convergence, γ*_t and σ²_π are moving targets and the formula cannot be directly inverted to recover λ̃.

**Consequence:** the inversion λ̃ = (1 − γ) · 2ρ²_π · σ²_π that backs out information costs is only a valid structural statement if γ and σ²_π are the steady-state quantities. If either is a transient value, the recovered λ̃ is not the agent's structural information cost — it is a composite of the cost and where the agent happens to be in the convergence trajectory.

### 5b. The bin variance identification of σ²_π

The survey asks respondents to place probabilities over ranges of next-year inflation (C1150 / C1152). The variance of this elicited distribution is used as a measure of σ²_{π,g}.

The argument for why this works is:

In steady state, the agent's prior at the start of period t has variance σ²_π. After observing the signal, the posterior has variance σ²_{π|s} = (1-γ*)·σ²_π (using the appendix notation). The agent then asks: what is my predictive distribution for π_{t+1}? They form this by applying the AR(1) law of motion to their current posterior:

$$\text{Var}(\pi_{t+1} \mid \text{current info}) = \rho_\pi^2 \cdot \sigma_{\pi|s}^2 + \sigma_\nu^2 = \rho_\pi^2 \cdot (1 - \gamma^*) \cdot \sigma_\pi^2 + \sigma_\nu^2$$

Now substitute the fixed-point condition, which says exactly that ρ²_π·σ²_{π|s} + σ²_ν = ρ²_π·(1-γ*)·σ²_π + σ²_ν = σ²_π:

$$\text{Var}(\pi_{t+1} \mid \text{current info}) = \sigma_\pi^2$$

So in steady state, the predictive variance for next-period inflation equals σ²_π exactly. The bin question elicits this predictive distribution, so its variance directly measures the steady-state prior variance. Clean identification.

**Away from steady state:** the posterior variance is σ²_{π|s,t} = (1-γ_t)·Σ_t, not the steady-state σ²_{π|s} = (1-γ*)·σ²_π. The predictive variance is then ρ²_π·σ²_{π|s,t} + σ²_ν = ρ²_π·(1-γ_t)·Σ_t + σ²_ν, which is not σ²_π unless both Σ_t = σ²_π and γ_t = γ*. During a period of elevated uncertainty (e.g. the 2022 inflation surge), Σ_t > σ²_π and the bin variance would reflect this elevated transient uncertainty, not the structural steady-state prior. The identification breaks down.

### 5c. The IFE-IV estimator

The Anderson-Hsiao IV estimator recovers a single constant γ for each group by pooling variation across waves within individuals. The regression imposes that the coefficient on ΔE_{t-3} is the same in every wave. But if the true γ is time-varying — higher during the inflation surge when uncertainty was elevated, lower before and after — then the IFE-IV estimate is a weighted average of the time-varying path {γ_t}, where the weights are determined by within-individual variation in the regressor ΔE_{t-3}.

This is not a fatal problem for estimating "attention on average," but it means the recovered γ̂ is not the steady-state Kalman gain — it's a period-specific average that depends on when within-individual variation happens to be largest. During the surge, ΔE_{t-3} was large and variable, so those waves get more weight. The estimated γ̂ will be tilted toward the surge-period gain, which may be higher than the genuine steady-state value.

---

## 6. Why the 2020–2026 sample is particularly bad for this assumption

The steady-state assumption is standard in the RI literature, but the plausibility of the approximation depends enormously on the sample period. For a low-inflation country during a stable macroeconomic environment (say, Germany 2010–2019), it is quite defensible to assume that households have settled into a stable inflation-attention routine. The assumption is innocuous because the underlying process barely moved.

The 2020–2026 sample is about as far from that as possible:

**The regime change.** Euro Area inflation went from near-zero in 2020–2021 to above 10% in 2022–2023 and back toward target by 2025. This is not a "large shock within a stable regime" — this is the textbook case of an agent who has to re-learn the mean, the persistence, and the variance of the inflation process from scratch. Even agents who held a broadly correct model before 2020 could not have had well-calibrated beliefs about a 10% inflation environment. The convergence clock was reset.

**COVID disruptions.** The early waves (2020–early 2021) coincide with supply-and-demand dislocations that produced unusual price dynamics — inflation initially fell, then commodity prices surged. It is hard to argue that respondents in these waves were anywhere near a steady state; they were observing an unprecedented sequence of signals.

**σ_ν² itself was shifting.** Not only were agents uncertain about π_t — the structural variance of inflation shocks was also changing. A rational agent who recognises this would update their estimate of σ_ν², which changes the fixed point of the Riccati equation itself. A shifting fixed point means the agent can never catch up to it, let alone converge to it.

**The convergence window is too short.** If convergence to a new steady state (after the 2022 surge) takes roughly 15–25 months for an agent with moderate attention, then post-surge convergence runs from roughly late 2023 into 2025. The CES data ends in 2026, so the "post-surge steady state" is at best captured in the last 12–18 months of the sample — and even that assumes inflation was genuinely stable by then. This leaves a large fraction of the sample in non-steady-state territory.

---

## 7. How this paper compares to Pfäuti — honestly

The note this replaces claimed the paper is "not worse than Pfäuti" on this assumption. That is not correct.

Pfäuti (2023) estimates the Kalman gain from an aggregate time-series regression of mean expected inflation on lagged mean expected inflation and lagged actual inflation. He needs γ to be a stable long-run average across his sample. He **never separately identifies σ²_π**. The parameters ρ_π and γ are sufficient for his purposes because he is not attempting the decomposition into σ²_π and λ̃.

This paper requires σ²_π additionally, and the identification of σ²_π relies on the bin variance being equal to σ²_π — which is only true at the fixed point (see Section 5b). So:

- Pfäuti: needs γ to be approximately constant → one load-bearing use of the steady-state assumption.
- This paper: needs γ to be approximately constant AND σ²_π to be the fixed-point value AND the bin variance to equal σ²_π → three load-bearing uses, of which two are novel to this paper.

This paper is strictly more vulnerable to non-steady-state dynamics than Pfäuti, not equivalently so.

---

## 8. Why the λ̃ estimates are particularly fragile: the Jensen's inequality problem

This section is not in the standard treatment but matters for interpretation.

The IFE-IV estimator recovers γ̂ = a weighted average of γ_t across waves. The bin averaging gives σ̂²_π = a weighted average of the bin variance across waves. Then the structural formula is applied:

$$\hat{\tilde\lambda} = (1 - \hat\gamma) \cdot 2\hat\rho_\pi^2 \cdot \hat\sigma_\pi^2$$

But the correct object (if γ and σ²_π were time-varying) would be something like the average of (1-γ_t)·2ρ²_π·Σ_t across time. These are not the same. The product of averages is not the average of products, unless γ_t and Σ_t are uncorrelated over time. They are not: both are higher during the surge (γ is higher because the Kalman gain rises with prior variance; Σ_t is higher because the agent's predictive uncertainty is elevated). The two quantities are positively correlated, which means:

$$\underbrace{(1-\hat\gamma)\cdot\hat\sigma_\pi^2}_{\text{product of averages}} \neq \underbrace{\overline{(1-\gamma_t)\cdot\Sigma_t}}_{\text{average of products}}$$

The direction of the bias is determined by the sign of Cov(γ_t, Σ_t) — positive covariance means the product of averages *underestimates* the average of products. But even this is not clean because (1-γ_t) and Σ_t enter with opposite signs in the product: when Σ_t is high, γ_t is high, so (1-γ_t) is low. These effects partially cancel. The net bias on λ̃ is indeterminate in sign without calibration.

**This is worse than a known direction of bias.** If the bias were one-sided, you could at least bound the true λ̃. With indeterminate sign, the recovered λ̃ levels cannot be reliably interpreted as structural parameters. They are composites of genuine information costs, time-varying uncertainty, and the mismatch between when the regression weights and the bin weights fall within the sample.

---

## 9. What survives: the ordinal comparison

The λ̃ *levels* are hard to defend structurally. However, the *cross-group comparison* is more robust.

If the non-steady-state contamination hits all groups with roughly the same force and timing — all groups experienced the same surge, in the same country-waves — then the transient components largely cancel when comparing λ̃_A to λ̃_B across groups. The group-relative ordering of information costs can still reflect genuine differences even if the levels are contaminated.

The paper's defensible core is therefore ordinal: "group A faces higher information costs than group B." The cardinal reading — "the information cost for group A is 0.15" — is much weaker.

**The caveat to the ordinal argument.** Symmetry of contamination across groups is itself an assumption — and it is an assumption about exactly the thing the paper is investigating. If high-education households re-learned the new inflation process faster after 2022 (plausible: they have more access to financial information), then their post-surge waves are more likely to be in steady state, while low-education households are still in transition. This would make the "contamination is symmetric" assumption false in a direction that confounds the cross-group λ̃ comparison. There is no clean way to rule this out without the kind of sub-period stability test described in Section 11 below.

---

## 10. Why no one tried this decomposition before — and what that means

The usual implicit answer is: the steady-state problem was too daunting, so no one attempted it. This is incorrect.

The real reason is **data availability**. The decomposition requires:

1. A panel survey with enough observations per individual to run the AH IV estimator at the group level (panel depth of roughly 10+ waves per person).
2. Probabilistic density forecasts — bin questions — to identify σ²_π at the individual level.
3. Rich sociodemographic covariates to define groups.

No prior survey combined all three. The NY Fed Survey of Consumer Expectations has panel structure and density forecasts, but started in 2013, covers only the US, and has limited sociodemographic depth. The Michigan Survey has long history but minimal panel structure. The ECB Consumer Expectations Survey, with the C1150/C1152 bin questions and monthly panel design, is the first survey that makes the decomposition mechanically possible.

This means the reason no one tried the decomposition is not that the steady-state problem was considered insurmountable — it's that the necessary data did not exist until 2020. Researchers would face the same issue if they tried it now.

The uncomfortable implication: the only instrument that enables the decomposition was launched at precisely the worst possible time for the identifying assumption. There is no clean pre-surge baseline in the CES. The survey started in January 2020, COVID disruptions began almost immediately, and the inflation surge followed within two years. Every wave of the dataset is contaminated by something unusual. This is not a choice the researcher can make differently; it is a structural feature of the available data.

---

## 11. How bad is it overall — a direct assessment

**The γ̂ estimates** are defensible on roughly the same terms as the rest of the AH-RI literature. The IFE-IV pooling and the averaging over waves means the estimate captures something like "average attention during this period." Whether that corresponds to a steady-state Kalman gain is uncertain, but the concept of "average updating responsiveness" has a coherent interpretation even outside steady state. The existing literature operates under the same assumption without apology.

**The ρ̂_π estimates** are similarly defensible. They are identified from the co-movement structure of expectations and outcomes and do not depend on the bin variance.

**The σ̂²_{π,g} estimates** are more vulnerable. The bin variance is highest precisely during the surge, and averaging over waves includes those high-variance periods. The estimate is likely a positive-biased proxy for the long-run steady-state prior variance. Averaging over individual waves (as currently implemented) partially smooths this, but it does not remove the systematic upward tilt from the surge.

**The λ̃ estimates** are the most fragile. They inherit all the uncertainty from γ̂ and σ̂²_π, and they do so nonlinearly. The levels are not cleanly interpretable as structural parameters. The cross-group ordinal comparison is more robust, but only under the symmetry-of-contamination assumption noted in Section 9.

**The overall posture:** the paper is not saying something that the steady-state assumption makes impossible. But it is saying something weaker than it appears. The decomposition is best understood as a first-pass attempt with a novel identification strategy on novel data, rather than a sharp structural identification. The paper's main contribution is showing that the decomposition is *feasible in principle* and that the cross-group patterns are *consistent with* genuine differences in information costs. Claiming more than that would require the sub-period stability tests described below.

---

## 12. How to handle this in the paper

**What to do:**

Present the steady-state assumption explicitly and honestly in the estimation section. Do not footnote it. Note that it is shared with the LQG-RI literature, but also note — without apology — that this paper has three load-bearing uses of the assumption where Pfäuti has one, because the decomposition requires identifying σ²_π separately.

Frame the λ̃ results as comparative rather than cardinal. The discussion section should emphasise the cross-group ordering of information costs, not the levels.

Run the pre/post-surge stability test. Split the sample at, say, January 2022 (or wave 25) and estimate γ̂_g separately for the pre-surge and post-surge sub-samples. If the estimates are broadly stable, this is genuine positive evidence for the steady-state approximation. If they are not, report the range and use it to bound the extent of the contamination. Either outcome is publishable and honest; pretending the issue doesn't exist is neither.

**What not to do:**

Do not describe the steady-state assumption as "standard and innocuous." In a normal sample period it would be innocuous; in 2020–2026 it is standard but not innocuous. A referee familiar with the learning literature will recognise the difference.

Do not present λ̃ levels without qualification. Numbers like "the information cost for low-income households is 0.23" invite the reader to take the level seriously. Frame them instead as "consistent with X being higher/lower for group A than group B, but the levels should be interpreted cautiously given the sample period."

---

## 13. What the estimates mean when γ, ρ_π, σ²_π vary over time

### 13a. γ̂ and ρ̂_π: interpretable as sample-period means

The AH-IV regression pools variation across waves within individuals and estimates a single coefficient pair (ĉ₁, ĉ₂). If the true γ_t and ρ_{π,t} vary over time, the IV estimator converges to a **variance-weighted average** of the time-varying path — weighted by within-individual variation in the regressor Δ₃E_{t-3} at each wave.

This is standard for any linear model with time-varying coefficients: you get a weighted average of the period-specific coefficients, and the weights come from the "leverage" of each period's observations. The object is still interpretable — it's "average attention over the sample period" — even if it doesn't correspond to the steady-state Kalman gain. The linearity of the updating equation is what makes this clean: the expectation of a linear function of γ_t **is** the linear function of the expectation (modulo the weighting).

So: γ̂ ≈ weighted mean of {γ_t}, ρ̂_π ≈ weighted mean of {ρ_{π,t}}. Perfectly valid as descriptive objects.

### 13b. σ̂²_π: also interpretable as a (simple) mean

The bin-variance estimate averages individual bin variances across an individual's AH-sample waves, then averages across individuals within a group. This is a **linear** operation — it's just an average of Var_bin(i,t) over (i,t) pairs. So σ̂²_π ≈ mean of the time-varying {Σ_t} path (more precisely, the predictive variance at each wave).

Again, as a descriptive object this is fine: "average subjective inflation uncertainty over the sample."

### 13c. λ̃: **not** interpretable as a mean — the Jensen's inequality problem

The structural formula is:

$$\tilde\lambda = (1 - \gamma) \cdot 2\rho_\pi^2 \cdot \sigma_\pi^2$$

What the paper computes is:

$$\hat{\tilde\lambda} = (1 - \hat\gamma) \cdot 2\hat\rho_\pi^2 \cdot \hat\sigma_\pi^2$$

i.e., the **function of the means**. But if parameters are time-varying, the correct time-average object would be:

$$\overline{\tilde\lambda_t} = \overline{(1 - \gamma_t) \cdot 2\rho_{\pi,t}^2 \cdot \Sigma_t}$$

i.e., the **mean of the function**. These differ because:

1. **The function is nonlinear** — it's a product of three time-varying quantities.
2. **The quantities are correlated over time** — during the surge, Σ_t is high (more uncertainty), and γ_t is also high (the Kalman gain rises with prior variance). So (1-γ_t) is low when Σ_t is high — they move in opposite directions within the product.

By Jensen's inequality (or more precisely, by the covariance decomposition):

$$E[f(X)] \neq f(E[X]) \quad \text{when } f \text{ is nonlinear}$$

And specifically:

$$\overline{(1-\gamma_t) \cdot \Sigma_t} = \overline{(1-\gamma_t)} \cdot \overline{\Sigma_t} + \text{Cov}((1-\gamma_t), \Sigma_t)$$

Since (1-γ_t) and Σ_t are **negatively correlated** (high uncertainty → high gain → low (1-γ)), the covariance term is negative. This means the true average of the product is **smaller** than the product of the averages. The paper's λ̃ estimate (product of averages) is likely **upward-biased** relative to the average of the true period-specific λ̃_t.

But even this framing is somewhat confused — because the "true" λ̃ is a structural deep parameter that shouldn't be time-varying at all (it's the agent's cognitive cost structure). What's time-varying is the *observed* gap between optimal attention and full attention, which only equals (1-γ)·2ρ²·σ² at the steady state.

### 13d. Summary of interpretability

| Parameter | Time-varying truth | Estimator recovers | Interpretation |
|-----------|---|---|---|
| γ̂ | γ_t varies | Variance-weighted avg of {γ_t} | "Average attention" — valid descriptive object |
| ρ̂_π | ρ_{π,t} varies | Variance-weighted avg of {ρ_{π,t}} | "Average perceived persistence" — valid |
| σ̂²_π | Σ_t varies | Simple avg of bin variances | "Average subjective uncertainty" — valid |
| λ̃ | **Should be constant** (deep param) | (1-γ̂)·2ρ̂²·σ̂² | **Not** the mean of (1-γ_t)·2ρ²_t·Σ_t; biased by Jensen's; not interpretable as the structural cost without steady state |

The punchline: γ̂ and ρ̂_π survive time-variation because they come from a **linear** estimating equation. σ̂²_π survives because it's a **simple average**. But λ̃ is a **nonlinear combination** of these averages applied through a formula that is only structurally valid at the fixed point — so it inherits both Jensen's inequality bias and the conceptual problem that the formula itself only means "information cost" in steady state.
