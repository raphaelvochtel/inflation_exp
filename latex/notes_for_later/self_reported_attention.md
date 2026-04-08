# Inflation Attention Analysis — Overview

## Dependent Variable

Self-assessed inflation attention, measured on a 5-point ordinal scale across survey waves 44, 56, and 68:

| Value | Label |
|-------|-------|
| 1 | Very low |
| 2 | Low |
| 3 | Medium |
| 4 | High |
| 5 | Very high |

The scale is **ordinal**: categories are ranked, but distances between them are not assumed to be meaningful.

## Cross-Group Variables of Interest

- **Gender**: male, female (nominal, binary)
- **Education**: lower secondary, higher secondary, tertiary (ordered groups)
- **Income**: ordered income brackets (ordered groups)
- **Age**: ordered age groups (ordered groups)

## Model: Ordered Logit / Ordered Probit

### Setup

The model assumes an unobserved continuous variable Y* ("true underlying inflation attention") that is coarsened into the observed 5-point scale through four estimated thresholds τ₁ < τ₂ < τ₃ < τ₄:

- Y = 1 if Y* ≤ τ₁
- Y = 2 if τ₁ < Y* ≤ τ₂
- Y = 3 if τ₂ < Y* ≤ τ₃
- Y = 4 if τ₃ < Y* ≤ τ₄
- Y = 5 if Y* > τ₄

The latent variable is modeled as:

> Y* = β · D_female + ε

where ε follows a logistic distribution (ordered logit) or standard normal distribution (ordered probit).

### Regressor Coding

Group variables enter as **dummy variables**, with one reference category omitted per variable. The thresholds play the role of the intercept, so including all group dummies simultaneously would create perfect collinearity — the standard K−1 dummy approach is required.

For a variable with more than two categories (e.g. education), dummies are preferred over integer scores to avoid imposing equal spacing between groups.

### Key Assumption

The **proportional odds assumption**: the effect of a group variable is constant across all thresholds. Concretely, gender shifts the entire latent attention distribution uniformly rather than affecting some parts of the scale differently than others. This assumption should be tested (Brant test).

### Interpretation

The raw coefficient β is not directly interpretable in probability terms. After estimation, **average marginal effects** are computed for each group variable — these give the change in probability of each attention category between groups:

> ΔP(Y = k) = P(Y = k | female) − P(Y = k | male), for k = 1, ..., 5

## Current Scope

For now, models are estimated **separately by group variable** (starting with gender), without controlling for other group variables simultaneously.
