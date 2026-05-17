# Measurement Error Bias in Kalman Gain Estimation — Literature Notes

## Setup

The Kalman-gain regression has two regressors that share the same measurement error ξ_{t-3} with opposite signs:

- Regressor 1: π̃_{t-1|t-3} = π*_{t-1|t-3} + ξ_{t-3}
- Regressor 2: FẼ_{t-1} = π_{t-1} − π̃_{t-1|t-3} = FE*_{t-1} − ξ_{t-3}

Because β₂ < β₁ (i.e. γ < 1), the composite error contains (β₂ − β₁)ξ_{t-3} < 0, giving:

- Cov(π̃_{t-1|t-3}, η) < 0  →  β̂₁ downward biased
- Cov(FẼ_{t-1}, η) > 0      →  β̂₂ upward biased
- γ̂ = β̂₂/β̂₁ upward biased from both sides

This is the **multi-regressor EIV (errors-in-variables)** case, not the standard single-regressor attenuation case.

---

## Key findings from literature search

### Upward bias direction — theoretically consistent, not yet derived for this framework

The standard single-regressor EIV result (attenuation toward zero) does not apply here. Multi-regressor EIV bias is direction-ambiguous in general:

- **Pischke (2007), LSE EC524 Measurement Error Lecture Notes** (`econ.lse.ac.uk/staff/spischke/ec524/Merr_new.pdf`): shows that with multiple mismeasured regressors, bias direction depends on the correlation structure and is not generally toward zero. Good citation to support why the upward bias is not surprising.
- **Abel, "Classical Measurement Error with Several Regressors"** (`faculty.wharton.upenn.edu/wp-content/uploads/2018/02/attenuation-bias-17.pdf`): theoretical derivation of the general multi-regressor bias formula. Consistent with the upward result.

No paper found derives the two-regressor ME bias explicitly for the Kalman-gain regression. The derivation in section 4.3 appears novel within this literature.

**Bordalo, Gennaioli, Shleifer (2020, AER)** derive that ME biases their overreaction coefficient toward zero — but their regression has only *one* regressor (forecast revision), so it is not directly comparable.

### Pfäuti (2023/2025)

No appendix discussion of the two-regressor ME bias found in the search. Worth verifying directly before claiming the derivation is novel.

### Rounding propensities for bias correction — appears novel

**Binder (2017, JME)** uses rounding propensities to estimate the *variance of individual beliefs* (uncertainty), not to identify σ²_ξ for a regression bias correction. The two-step procedure — (i) compute σ²_ξ from rounding propensities, (ii) invert the ME bias formula to recover γ* — does not appear in the literature.

Related papers that identify the rounding/ME problem but do not correct the regression:
- **Kézdi & Willis (2008, 2011)**: document systematic rounding in survey expectations; no correction proposed.
- **Comerford (2024, JMCB)**: documents response bias in SCE inflation expectations; no regression correction.

### Motivation for the correction

**Kučinskas & Peters (2024, REStat 106(6))**: explicitly state that micro-level Coibion-Gorodnichenko-style regressions are "very sensitive to noise in expectations" and recommend IV as robust to ME. Useful to cite as motivation for why a bias correction is needed even after within-individual demeaning.

---

## How to frame these contributions in the paper

| Claim | Supporting framing |
|---|---|
| Upward bias direction | "While attenuation toward zero is the standard single-regressor EIV result, the multi-regressor case is more complex (Pischke 2007; Abel). When ξ enters both regressors with opposite signs, β̂₁ is biased downward and β̂₂ upward, pushing γ̂ upward from both sides." |
| Binder extension | "We extend Binder (2017) by using the identified σ²_ξ not only as a measure of individual uncertainty but as an input to a closed-form bias correction of the Kalman gain." |
| Why a correction matters | "Kučinskas & Peters (2024) show that micro-level Kalman-filter regressions are highly sensitive to noise in survey responses, making such a correction essential for credible group comparisons." |

---

## References

- Abel, A. (n.d.). "Classical Measurement Error with Several Regressors." Wharton working paper.
- Binder, C. (2017). "Measuring Uncertainty Based on Rounding." *Journal of Monetary Economics*, 90, 1–12.
- Bordalo, P., Gennaioli, N., Shleifer, A. (2020). "Overreaction in Macroeconomic Expectations." *AER*, 110(9), 2748–2782.
- Comerford, D. (2024). "Response Bias in Survey Measures of Expectations." *JMCB*, 56(4), 933–953.
- Kézdi, G. & Willis, R. (2008, 2011). Work on rounding in survey expectations. HRS-based.
- Kučinskas, S. & Peters, F. (2024). "Measuring Under- and Overreaction in Expectation Formation." *REStat*, 106(6), 1620–1637.
- Pischke, J.-S. (2007). Measurement Error Lecture Notes. LSE EC524.
