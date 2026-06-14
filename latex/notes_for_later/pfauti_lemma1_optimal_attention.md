# Deriving Lemma 1: Optimal Attention to Inflation

*From Pfäuti (2023), "Inflation — who cares? Monetary Policy in Times of Low Attention." This reproduces the Online Appendix A derivation, which is a standard LQG rational-inattention problem (Sims, 2003; Matějka and McKay, 2015).*

## Statement

> **Lemma 1.** The optimal level of attention is given by
> $$\gamma = \max\left\{0,\; 1 - \frac{\tilde\lambda}{2\rho_\pi^2 \sigma_\pi^2}\right\},$$
> which shows that the optimal attention $\gamma$ is (i) decreasing in the relative information cost $\tilde\lambda \equiv \lambda/r$, (ii) increasing in inflation volatility $\sigma_\pi$, and (iii) increasing in perceived persistence $\rho_\pi$.

---

## 1. Setup

Inflation follows an AR(1) with long-run steady state $\pi_{LR} \equiv \mathbb{E}[\pi_t]$:
$$\pi_t = (1-\rho_\pi)\pi_{LR} + \rho_\pi\pi_{t-1} + \varepsilon_t, \qquad \varepsilon_t \sim \mathcal{N}(0,\sigma_\varepsilon^2).$$
Current inflation $\pi_t$ is **unobservable**. The agent acquires a signal $s_t = \pi_t + \xi_t$ at cost $\lambda\,I(\pi_t;\,s_t)$ and uses it to form a nowcast $\pi_{t|t}$ and a one-period-ahead forecast $\pi_{t+1|t}$:
$$\pi_{t|t} \equiv \mathbb{E}[\pi_t \mid s_t], \qquad \pi_{t+1|t} \equiv (1-\rho_\pi)\pi_{LR} + \rho_\pi\,\pi_{t|t}.$$
Her per-period problem — choosing signal precision $\sigma_\xi^2$ — is

$$\max_{\sigma_\xi^2}\;-\,r\,(\pi_{t+1} - \pi_{t+1|t})^2 \;-\; \lambda\, I(\pi_t;\,s_t),$$

with the ingredients:

- **State:** $\pi_t = (1-\rho_\pi)\pi_{LR} + \rho_\pi\pi_{t-1}+\varepsilon_t$ — AR(1) with steady state $\pi_{LR}$, shock variance $\sigma_\varepsilon^2$
- **Prior:** $\pi_t \mid \mathcal{F}_{t-1} \sim \mathcal{N}(\pi_{t|t-1},\sigma_\pi^2)$ — one-step-ahead belief; $\sigma_\pi^2$ endogenous in steady state (see §3)
- **Loss:** $-r\,(\pi_{t+1} - \pi_{t+1|t})^2$ — quadratic in next-period forecast error, stakes $r$
- **Info cost:** $\lambda\, I(\pi_t;\,s_t)$ — linear in mutual information, price $\lambda$

Here $I(\pi_t;\,s_t) = H(\pi_t) - \mathbb{E}[H(\pi_t\mid s_t)]$ is the expected entropy reduction. Intuition: on avearge, how much does observing the signal reduce your uncertainty? If $s_t$ is completely uninformative, your posterior equals your prior, so $H(\pi_t \mid s_t) = H(\pi_t)$ and $I = 0$. If $s_t$ reveals $\pi_t$ perfectly, posterior entropy collapses to zero and $I = H(\pi_t)$. So one implicitly pays per unit of reduced entropy. $I$ is always a scalar (one number summarizing how informative the signal is), but the variance representation is Gaussian-specific.

---

## 2. The optimal signal is Gaussian

With a Gaussian prior and quadratic loss, the unique solution is a **Gaussian signal** (Matějka and McKay, 2015):

$$
s_t = \pi_t + \xi_t, \qquad \xi_t \sim \mathcal N(0,\sigma_\xi^2).
$$

Because the nowcast $\pi_{t|t} = \mathbb{E}[\pi_t\mid s_t]$ is a deterministic linear map of $s_t$, and the forecast $\pi_{t+1|t}$ is a deterministic function of $\pi_{t|t}$, the mutual information between $\pi_t$ and the posterior equals that between $\pi_t$ and $s_t$, and for jointly Gaussian variables takes the closed form

$$
I(\pi_t;\pi_{t|t}) = I(\pi_t;s_t) = \frac{1}{2}\log\frac{\sigma_\pi^2}{\sigma_{\pi\mid s}^2},
$$

where $\sigma_{\pi\mid s}^2 = \sigma_\pi^2\sigma_\xi^2/(\sigma_\pi^2+\sigma_\xi^2)$ is the posterior (filtered) variance.

---

## 3. Reduce to a one-dimensional problem

Substituting the Gaussian structure, the agent chooses only the **posterior precision** — equivalently $\sigma_{\pi\mid s}^2$. Expected loss under Bayesian updating simplifies because the forecast error decomposes as $\pi_{t+1} - \pi_{t+1|t} = \rho_\pi(\pi_t - \pi_{t|t}) + \varepsilon_{t+1}$, so
$$\mathbb{E}\!\left[-r(\pi_{t+1}-\pi_{t+1|t})^2\right] = -r\rho_\pi^2\,\mathbb{E}\!\left[(\pi_t - \pi_{t|t})^2\right] - r\sigma_\varepsilon^2 = -r\rho_\pi^2\,\sigma_{\pi\mid s}^2 - r\sigma_\varepsilon^2.$$
The irreducible future-shock variance $\sigma_\varepsilon^2$ drops out as a constant. The objective therefore becomes

$$
\max_{\sigma_{\pi\mid s}^2 \le \sigma_\pi^2}
\;\left[\; -\,r\rho_\pi^2\,\sigma_{\pi\mid s}^2 \;-\; \frac{\lambda}{2}\log\frac{\sigma_\pi^2}{\sigma_{\pi\mid s}^2} \;\right].
$$

The constraint $\sigma_{\pi\mid s}^2 \le \sigma_\pi^2$ says learning can only weakly reduce variance.

**Remark (endogeneity of $\sigma_\pi^2$).** In the fully dynamic steady state, the one-step-ahead prior variance satisfies the Riccati fixed point: after updating on $s_t$, the posterior variance is $\sigma_{\pi|s}^2 = (1-\gamma)\sigma_\pi^2$; next period's prior variance is then $\rho_\pi^2 \sigma_{\pi|s}^2 + \sigma_\varepsilon^2$ (persistence shrinks the posterior, then a new shock adds variance). Setting prior variance equal across periods gives
$$\sigma_\pi^2 = \rho_\pi^2(1-\gamma)\sigma_\pi^2 + \sigma_\varepsilon^2 \;\;\Longrightarrow\;\; \sigma_\pi^2 = \frac{\sigma_\varepsilon^2}{1 - \rho_\pi^2(1-\gamma)}.$$
This makes $\sigma_\pi^2$ a function of $\gamma$, turning the lemma's FOC into a quadratic fixed-point equation in $\gamma$ alone. Pfäuti sidesteps this by treating $\sigma_\pi^2$ as the agent's *perceived* prior variance — potentially different from the ergodic value — and keeping it exogenous. This yields the clean closed form below and makes $\gamma$ directly estimable from survey updating regressions.

---

## 4. Reparametrize with attention $\gamma$

Define the **attention parameter** (the Kalman/updating gain):

$$
\gamma \;\equiv\; 1 - \frac{\sigma_{\pi\mid s}^2}{\sigma_\pi^2} \;\in\;[0,1]
\quad\Longleftrightarrow\quad
\sigma_{\pi\mid s}^2 = (1-\gamma)\,\sigma_\pi^2.
$$

$\gamma=0$ means the signal is useless (posterior = prior, full inattention); $\gamma=1$ means perfect observation ($\sigma_\xi^2=0$, posterior collapses to the truth). Bayesian updating gives the two-step law of motion the paper brings to the data:

$$
\underbrace{\pi_{t|t} = (1-\gamma)\,\pi_{t|t-1} + \gamma\, s_t}_{\text{update (nowcast)}}, \qquad \underbrace{\pi_{t+1|t} = (1-\rho_\pi)\pi_{LR} + \rho_\pi\,\pi_{t|t}}_{\text{predict (forecast)}}.
$$

The **update** step blends the prior $\pi_{t|t-1}$ and the signal $s_t$ with weight $\gamma$ on new information. The **predict** step then applies the AR(1) to project one period forward. The factor $\rho_\pi$ enters only in the predict step because the agent is forecasting $\pi_{t+1} = (1-\rho_\pi)\pi_{LR} + \rho_\pi\pi_t + \varepsilon_{t+1}$, not $\pi_t$ itself. Note that $\pi_{LR}$ drops out of the forecast *error* $\pi_{t+1} - \pi_{t+1|t} = \rho_\pi(\pi_t - \pi_{t|t}) + \varepsilon_{t+1}$, so all variance calculations below are unchanged.

Substituting $\sigma_{\pi\mid s}^2 = (1-\gamma)\sigma_\pi^2$ and $\tfrac{\sigma_\pi^2}{\sigma_{\pi\mid s}^2} = \tfrac{1}{1-\gamma}$ turns the objective into

$$
\max_{\gamma\in[0,1]}\;
\left[\; -\,r\rho_\pi^2(1-\gamma)\,\sigma_\pi^2 \;-\; \frac{\lambda}{2}\log\frac{1}{1-\gamma} \;\right].
\tag{$\star$}
$$

---

## 5. First-order condition

Let $\Phi(\gamma)$ denote the bracket in $(\star)$. Using $\log\frac{1}{1-\gamma} = -\log(1-\gamma)$:

$$
\Phi(\gamma) = -r\rho_\pi^2(1-\gamma)\sigma_\pi^2 + \frac{\lambda}{2}\log(1-\gamma).
$$

Differentiate:

$$
\Phi'(\gamma) = r\rho_\pi^2\sigma_\pi^2 \;-\; \frac{\lambda}{2}\cdot\frac{1}{1-\gamma}.
$$

Set $\Phi'(\gamma)=0$:

$$
r\rho_\pi^2\sigma_\pi^2 = \frac{\lambda}{2(1-\gamma)}
\;\;\Longrightarrow\;\;
1-\gamma = \frac{\lambda}{2r\rho_\pi^2\sigma_\pi^2} = \frac{\tilde\lambda}{2\rho_\pi^2\sigma_\pi^2},
$$

where $\tilde\lambda \equiv \lambda/r$. The FOC has a clean economic interpretation: the left-hand side $r\rho_\pi^2\sigma_\pi^2$ is the **marginal benefit** of attention — one unit of $\gamma$ reduces forecast-error variance by $\sigma_\pi^2$, worth $r\rho_\pi^2\sigma_\pi^2$ in utility, and this is constant in $\gamma$. The right-hand side $\frac{\lambda}{2(1-\gamma)}$ is the **marginal cost** of information, which is increasing in $\gamma$: as the posterior narrows, each additional bit of entropy reduction becomes more expensive because there is less residual uncertainty to reduce. The optimum balances these. Hence the interior solution is

$$
\boxed{\;\gamma = 1 - \frac{\tilde\lambda}{2\rho_\pi^2\sigma_\pi^2}\;}
$$

**Second-order condition.** $\Phi''(\gamma) = -\dfrac{\lambda}{2(1-\gamma)^2} < 0$, so the stationary point is a maximum and the program is globally concave on $[0,1)$.

**Corner.** If information is expensive relative to the stakes — $\tilde\lambda > 2\rho_\pi^2\sigma_\pi^2$ — the interior solution is negative, which is infeasible. Then the constraint $\gamma\ge 0$ binds and zero attention is optimal. Combining the interior and corner cases gives

$$
\gamma = \max\left\{0,\; 1 - \frac{\tilde\lambda}{2\rho_\pi^2\sigma_\pi^2}\right\}.
$$

---

## 6. Comparative statics

From the closed form, whenever attention is interior ($\gamma>0$):

- **(i) $\partial\gamma/\partial\tilde\lambda < 0$.** Costlier information $\Rightarrow$ less attention. The subtracted term rises in $\tilde\lambda$.
- **(ii) $\partial\gamma/\partial\sigma_\pi > 0$.** More volatile inflation $\Rightarrow$ more attention. $\sigma_\pi^2$ sits in the denominator, so the subtracted term shrinks.
- **(iii) $\partial\gamma/\partial\rho_\pi > 0$.** More persistent inflation $\Rightarrow$ more attention. Higher $\rho_\pi$ raises the stakes of a current-inflation mistake for the forecast $\pi_{t+1|t} = (1-\rho_\pi)\pi_{LR} + \rho_\pi\pi_{t|t}$, again via the denominator.

These are exactly the relationships the paper tests empirically: estimated $\gamma$ is positively correlated with inflation volatility and persistence, and the secular decline in both since the 1970s rationalizes the observed decline in attention. $\blacksquare$

---

### Where this comes from

This is the paper's **own** Appendix A derivation, not an external citation. The architecture — quadratic loss + cost linear in mutual information $\Rightarrow$ Gaussian signal $\Rightarrow$ closed-form gain $\gamma$ — is the standard rational-inattention machinery (Sims, 2003; Matějka and McKay, 2015), surveyed in Maćkowiak, Matějka and Wiederholt (2023). Pfäuti's twist is to apply it to a simple AR(1) inflation-forecasting problem and let the *perceived* $(\rho_\pi,\sigma_\pi)$ differ from their actual counterparts, which is what makes $\gamma$ directly estimable from survey updating regressions.
