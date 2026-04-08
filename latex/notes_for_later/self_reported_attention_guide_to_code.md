# Self-Reported Attention Analysis — Code & Results Guide

## What the code does

`conduct_ordinal_analysis(split, split_labels)` runs an **ordered logit** for each demographic split (gender, age, income quintile, education) using the self-assessed inflation attention variable (`x8110 / self_assessed_att`), which is only available in waves 44, 56, and 68.

**Sample:** observations from `df` restricted to those three waves. Because `df` is already filtered to individuals with ≥21 useable FE observations, the ordinal analysis uses the same individuals as the Kalman-filter estimation — useful for direct comparability, but it means the sample is smaller than a raw cross-section would be.

**Model:** for a split with N groups, the reference category is always the first label (male / 18–34 / Q1 / lower secondary). The model is:

```
P(Y* ≤ τ_k) = logistic(τ_k − β · D_group)
```

where Y* is latent attention and D_group is a set of K−1 dummies for the non-reference groups.

**Standard errors** are clustered by individual (`a0010`), because the same respondent can appear in up to three waves.

**Average marginal effects (AMEs)** are computed manually: for each non-reference group g, the entire sample is counter-factually assigned to group g and then to the reference group, predicted probabilities are obtained from `predict(..., type = "probs")`, and the column-wise mean difference is the AME vector.

---

## The results table (`self_reported_attention.tex`)

Each row is one group label. The reference category row (first in each block) shows only n — it has no coefficient or AME because it is the baseline.

| Column | What it shows |
|--------|--------------|
| **β** | Ordered logit coefficient for that group vs. the reference. Positive = the group's latent attention distribution is shifted right (toward "Very high"). SE in parentheses; stars at 10 / 5 / 1 % based on |t| = \|β/SE\|. |
| **ΔP(Y=k), k=1…5** | Average marginal effect on P(Y=k): the average change in the probability of reporting attention category k when moving from the reference group to this group. By construction the five AMEs sum to zero for each row. |
| **n** | Number of observations (respondent–wave pairs) in waves 44/56/68 for that group. |

### Reading a row

Example: suppose female has β = 0.25** with AMEs (−0.03, −0.02, −0.01, 0.02, 0.04).

- The positive β means women's latent attention sits higher than men's.
- AME(Y=1) = −0.03 means women are 3 pp less likely than men to report "Very low" attention.
- AME(Y=5) = +0.04 means women are 4 pp more likely to report "Very high" attention.
- The middle categories shift less — most of the probability mass moves from the tails.

### Caveats

- **Proportional odds assumption**: the model assumes β shifts the entire latent distribution uniformly across all thresholds. This should be tested with a Brant test before drawing strong conclusions.
- **Cross-sectional**: only three waves are used, so there is no within-individual variation exploited here — unlike the main Kalman-filter estimates. The ordinal results are best read as a descriptive validation.
- **Ordinal ≠ cardinal**: the five categories are ranked but not equally spaced. AMEs for adjacent categories (e.g. 3 vs. 4) are not directly comparable to those for extreme categories (1 vs. 5).
