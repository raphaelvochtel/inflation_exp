# Attention Decomposition Plot — Derivation and Interpretation

## Setup

From Pfäuti (2023) Lemma 1, the optimal Kalman gain satisfies (assuming interior solution):

$$1 - \gamma_g = \frac{\tilde\lambda_g}{2\rho_{\pi,g}^2 \sigma_{\pi,g}^2}$$

Taking logs:

$$\ln(1 - \gamma_g) = \ln\tilde\lambda_g - \ln 2 - 2\ln\rho_{\pi,g} - \ln\sigma_{\pi,g}^2$$

## Exact additive decomposition relative to the population

Let "pop" denote the population-level estimates (combined row, no split, no CP weights). Subtracting:

$$\ln(1-\gamma_g) - \ln(1-\gamma_\text{pop}) = [\ln\tilde\lambda_g - \ln\tilde\lambda_\text{pop}] - 2[\ln\rho_{\pi,g} - \ln\rho_{\pi,\text{pop}}] - [\ln\sigma_{\pi,g}^2 - \ln\sigma_{\pi,\text{pop}}^2]$$

Rearranging so that rightward = more attentive (multiply both sides by −1):

$$\underbrace{\ln\frac{1-\gamma_\text{pop}}{1-\gamma_g}}_{\text{net (diamond marker)}} = \underbrace{\ln\frac{\sigma_{\pi,g}^2}{\sigma_{\pi,\text{pop}}^2}}_{\sigma^2_\pi\text{ channel (blue)}} + \underbrace{2\ln\frac{\rho_{\pi,g}}{\rho_{\pi,\text{pop}}}}_{\rho_\pi\text{ channel (green)}} + \underbrace{-\ln\frac{\tilde\lambda_g}{\tilde\lambda_\text{pop}}}_{\tilde\lambda\text{ channel (red)}}$$

This identity is **exact** — it follows algebraically from the formula for $1-\gamma$ and requires no approximation. The three bars always sum to the diamond marker.

## What the x-axis measures

The x-axis is $\ln\!\left(\frac{1-\gamma_\text{pop}}{1-\gamma_g}\right)$, a log-ratio of *inattention* levels.

- **Positive** (rightward): group $g$ is more attentive than the population ($\gamma_g > \gamma_\text{pop}$).
- **Negative** (leftward): group $g$ is less attentive than the population.

For small $\gamma$ the approximation $\ln\!\left(\frac{1-\gamma_\text{pop}}{1-\gamma_g}\right) \approx \gamma_g - \gamma_\text{pop}$ is tight (error < 10% for the $\gamma$ values in the data, which all lie in [0.04, 0.12]).

## Direction of each channel

| Channel | Rightward bar means… | Leftward bar means… |
|---|---|---|
| $\sigma^2_\pi$ (blue) | group faces higher prior inflation uncertainty → attention more valuable → more attention | lower uncertainty → less valuable to pay attention |
| $\rho_\pi$ (green) | group perceives inflation as more persistent → forecast errors compound → more attention | lower perceived persistence |
| $\tilde\lambda$ (red) | group faces **lower** information cost than average → attention is cheaper → more attention | higher cost → less attention |

Note: the red channel is plotted as $-\ln(\tilde\lambda_g/\tilde\lambda_\text{pop})$, so its sign is reversed relative to the raw cost difference.

## Quantitative interpretation

A bar reaching from 0 to value $v$ on the x-axis means that channel alone would shift the group's log-inattention by $-v$ relative to the population, or equivalently, it would make the group's inattention $(1-\gamma_g)$ a factor of $e^{-v}$ relative to the population's. For small $|v|$, this is approximately a $v \times 100$% difference in attention.

**Example:** Red bar from 0 to $-0.1$ means $\ln(\tilde\lambda_g/\tilde\lambda_\text{pop}) = 0.1$, so $\tilde\lambda_g \approx 1.105 \cdot \tilde\lambda_\text{pop}$ — the group's information cost is about 10.5% above average, which alone would make them roughly 10% more inattentive (in log-inattention units) than the population.

## Implementation note

All three quantities ($\hat\rho_{\pi,g}$, $\hat\sigma_{\pi,g}^2$, $\hat{\tilde\lambda}_g$) are taken directly from the `results` dataframe (iv9 estimates). The population reference row uses `split == "population"`. See `plot_attention_decomposition()` in `code/hf_Conduct_Analysis.R`.
