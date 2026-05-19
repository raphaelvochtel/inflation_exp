Here is the derivation.

Setup. The misspecified model is eq. (25):
$$\pi_{i,t+2|t} = \alpha + c_1,\pi_{i,t-1|t-3} + c_2,\pi_{i,t-1} + \eta_{i,t}, \quad \eta_{i,t} = (\alpha_i - \alpha) + u_{i,t}.$$

Step 1 — why only $\hat c_1$ is directly biased.

$\pi_{i,t-1}$ is aggregate inflation — it is the same for all individuals in period $t$. Therefore $\text{Cov}(\pi_{i,t-1}, \alpha_i) = 0$. Only $\pi_{i,t-1|t-3}$ — the individual lagged expectation — correlates with $\alpha_i$.

By Frisch-Waugh-Lovell, partialling $\pi_{i,t-1}$ out of $\pi_{i,t-1|t-3}$ leaves the covariance with $\alpha_i$ unchanged (since $\pi_{i,t-1}$ carries zero cross-sectional variation in $\alpha_i$). So the bias on $\hat c_1$ is simply:

$$\text{plim}(\hat c_1^{CS}) - c_1 = \frac{\text{Cov}(\pi_{i,t-1|t-3},;\alpha_i)}{\text{Var}(\tilde\pi_{i,t-1|t-3})}$$

where $\tilde\pi$ denotes the residual after partialling out $\pi_{i,t-1}$.

Step 2 — sign and magnitude of $\text{Cov}(\pi_{i,t-1|t-3},,\alpha_i)$.

Re-index eq. (16) by three months: $\pi_{i,t-1|t-3} = \alpha_i + c_1\pi_{i,t-4|t-6} + c_2\pi_{i,t-4} + u_{i,t-3}$. Iterating backward to stationarity:

$$\pi_{i,t-1|t-3} = \frac{\alpha_i}{1-c_1} + c_2\sum_{j=0}^\infty c_1^j \pi_{i,t-4-3j} + \sum_{j=0}^\infty c_1^j u_{i,t-3-3j}.$$

The inflation terms are aggregate ($\text{Cov}(\pi_{i,t-4-3j}, \alpha_i) = 0$) and $u_{i,t}$ is uncorrelated with $\alpha_i$ by assumption. Taking covariances:

$$\text{Cov}(\pi_{i,t-1|t-3},,\alpha_i) = \frac{\sigma_\alpha^2}{1-c_1} > 0, \qquad \sigma_\alpha^2 := \text{Var}(\alpha_i).$$

Step 3 — bias formula.

Combining steps 1 and 2:

$$\boxed{\text{plim}(\hat c_1^{CS}) - c_1 = \frac{\sigma_\alpha^2/(1-c_1)}{\text{Var}(\tilde\pi_{i,t-1|t-3})} > 0.}$$

The upward bias increases in cross-sectional heterogeneity in persistent biases ($\sigma_\alpha^2$) and in the persistence of expectations ($c_1$, since $1-c_1$ shrinks).

Step 4 — implied bias in $\gamma$.

Since $\gamma = c_2/(c_1 + c_2)$ and $\hat c_1 > c_1$:

$$\text{plim}(\hat\gamma^{CS}) < \gamma.$$

There is a secondary reinforcing effect: through FWL, the projection of $\pi_{i,t-1}$ onto $\pi_{i,t-1|t-3}$ generates a negative covariance between $\tilde\pi_{i,t-1}$ and $\alpha_i$, biasing $\hat c_2$ downward as well — pushing $\hat\gamma$ down from both sides.

**Derivation of the $\hat c_2$ bias.**

By FWL, $\hat c_2$ is the coefficient from regressing $\eta_{i,t}$ on $\tilde\pi_{i,t-1}$, where $\tilde\pi_{i,t-1} = \pi_{i,t-1} - a_0 - a_1 \pi_{i,t-1|t-3}$ is the residual from projecting actual inflation onto lagged expectations and a constant. The bias is:

$$\text{plim}(\hat c_2^{CS}) - c_2 = \frac{\text{Cov}(\tilde\pi_{i,t-1},\, \alpha_i)}{\text{Var}(\tilde\pi_{i,t-1})}.$$

Expanding the covariance:

$$\text{Cov}(\tilde\pi_{i,t-1}, \alpha_i) = \underbrace{\text{Cov}(\pi_{i,t-1}, \alpha_i)}_{=\,0} - a_1\,\text{Cov}(\pi_{i,t-1|t-3}, \alpha_i) = -a_1 \cdot \frac{\sigma_\alpha^2}{1-c_1},$$

where $a_1 = \text{Cov}(\pi_{i,t-1}, \pi_{i,t-1|t-3})/\text{Var}(\pi_{i,t-1|t-3}) > 0$ (inflation and expectations co-move positively). Therefore:

$$\text{plim}(\hat c_2^{CS}) - c_2 = -\frac{a_1\,\sigma_\alpha^2/(1-c_1)}{\text{Var}(\tilde\pi_{i,t-1})} < 0.$$

Both biases are proportional to $\sigma_\alpha^2/(1-c_1)$, so they share the same drivers. The $c_2$ bias is additionally scaled by $a_1$, the degree to which lagged expectations predict current inflation.

---

**Net effect on $\hat\gamma$ — is the bias ambiguous?**

One might worry that the downward bias in $\hat c_2$ and the upward bias in $\hat c_1$ partially cancel in $\hat\gamma$. They do not. Write $\hat c_1 = c_1 + B_1$ and $\hat c_2 = c_2 - B_2$ with $B_1, B_2 > 0$. Then:

$$\hat\gamma^{CS} - \gamma = \frac{(c_2-B_2)(c_1+c_2) - c_2\bigl((c_1+c_2)+B_1-B_2\bigr)}{(c_1+c_2+B_1-B_2)(c_1+c_2)}.$$

The numerator simplifies to $-(B_2 c_1 + c_2 B_1) < 0$ always. So:

$$\text{plim}(\hat\gamma^{CS}) - \gamma = \frac{-(B_2 c_1 + c_2 B_1)}{(c_1+c_2+B_1-B_2)(c_1+c_2)} < 0,$$

provided $\hat c_1 + \hat c_2 = c_1+c_2+B_1-B_2 > 0$.

This is actually guaranteed by the model's DGP — not just taken for granted. The key is to pin down $B_2 - B_1$ using the covariance structure implied by the Kalman filter. In closed form (using the equal-$R^2$ simplification from the next section):

$$B_2 - B_1 = \frac{\sigma_\alpha^2(\tilde a_1 - 1)}{(1-c_1)\,\text{Var}(\tilde E_{t-1|t-3})}, \qquad \tilde a_1 := \frac{\text{Cov}(\pi_{t-1}, E_{t-1|t-3})}{\text{Var}(\pi_{t-1})}.$$

**Deriving $\tilde a_1$ from the model.** Iterating the Kalman recursion to stationarity and using $\alpha_i \perp \pi_t$ (individual intercepts are orthogonal to aggregate inflation) and $u_{i,t} \perp \pi_{t-1}$ (signal noise is independent of actual inflation):

$$\text{Cov}(E_{t-1|t-3},\,\pi_{t-1}) = c_2 \sum_{j=0}^\infty c_1^j\,\text{Cov}(\pi_{t-4-3j},\,\pi_{t-1}) = c_2\sum_{j=0}^\infty c_1^j \rho^{3+3j}\,\text{Var}(\pi) = \frac{c_2\rho^3\,\text{Var}(\pi)}{1-c_1\rho^3},$$

so $\tilde a_1 = c_2\rho^3/(1-c_1\rho^3)$. This is strictly less than 1 iff $c_2\rho^3 < 1 - c_1\rho^3$ iff $\rho^4 < 1$, which always holds since $\rho = c_1+c_2 < 1$.

Therefore, in the model's DGP, $\tilde a_1 < 1$ always. This means $B_2 - B_1 < 0$, and:

$$\hat c_1 + \hat c_2 = \rho + \underbrace{(B_1 - B_2)}_{>0} > \rho > 0.$$

The denominator in the bias formula is strictly positive — not by assumption, but as a consequence of the model. The estimated sum is in fact biased *upward* (cross-sectional OLS overstates inflation persistence), not downward.

**Intuition.** $\gamma = c_2/(c_1+c_2)$ is a *share*, not a simple ratio $c_2/c_1$. An upward bias in $c_1$ shrinks the share of $c_2$ in the sum — pushing $\gamma$ down — regardless of what happens to $c_2$ itself. The downward bias in $c_2$ reduces the numerator directly, reinforcing the same direction. The two channels never offset each other.

---

**What does $B_2 \gtrless B_1$ mean? Direction of bias in $\hat\rho = \hat c_1 + \hat c_2$.**

The sign of $\hat\gamma^{CS} - \gamma$ is always negative (shown above), so $B_2 \gtrless B_1$ does not affect the direction of bias in $\hat\gamma$. It does determine whether the estimated *sum* $\hat\rho := \hat c_1 + \hat c_2$ is biased up or down.

**Simplification.** By the equal-$R^2$ property of FWL, both partialled-out variances satisfy:
$$\frac{\text{Var}(\tilde\pi_{t-1})}{\text{Var}(\tilde E_{t-1|t-3})} = \frac{(1-\rho^2)\text{Var}(\pi_{t-1})}{(1-\rho^2)\text{Var}(E_{t-1|t-3})} = \frac{\text{Var}(\pi_{t-1})}{\text{Var}(E_{t-1|t-3})}.$$

So the condition $B_2 > B_1$ reduces to:
$$a_1 > \frac{\text{Var}(\pi_{t-1})}{\text{Var}(E_{t-1|t-3})} \quad\Longleftrightarrow\quad \text{Cov}(\pi_{t-1}, E_{t-1|t-3}) > \text{Var}(\pi_{t-1}) \quad\Longleftrightarrow\quad \tilde a_1 > 1,$$
where $\tilde a_1 = \text{Cov}(\pi_{t-1}, E_{t-1|t-3})/\text{Var}(\pi_{t-1})$ is the coefficient from regressing $E$ on $\pi$.

**What the model implies.** From the derivation above, $\tilde a_1 = c_2\rho^3/(1-c_1\rho^3) < 1$ always under the model's DGP, so $B_2 < B_1$ always and $\hat\rho = \hat c_1 + \hat c_2 > \rho$. Estimated inflation persistence is biased **upward**. The earlier intuition that large $\sigma(E)/\sigma(\pi)$ in the CES might push $\tilde a_1 > 1$ is wrong: $\tilde a_1$ depends on the *covariance* between $E$ and $\pi$ (driven by the inflation dynamics), not on the total variance of $E$ (which is inflated by $\alpha_i$ and idiosyncratic noise, both orthogonal to $\pi$). These orthogonal components do not enter the numerator of $\tilde a_1$.