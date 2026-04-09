# Within-Bin Weighting for Ceteris Paribus Attention Estimates

## The Problem

Attention (γ) is estimated separately for each demographic group — separately for men and women, separately for education levels, etc. Each estimate uses only the observations belonging to that group, without controlling for the other demographic dimensions.

This creates a confounding problem. For example, when comparing attention across education levels, low-education individuals tend to be older, male, and lower-income, while high-education individuals tend to be younger, female, and higher-income. Any difference in γ̂ across education groups could therefore reflect age, gender, or income differences rather than education itself. A ceteris paribus interpretation — "holding all else equal, how does education affect attention?" — is not valid without additional adjustment.

This problem cannot be resolved by simply adding control variables to the regression, because γ = β₂/β₁ is a nonlinear ratio of regression coefficients, not a direct OLS parameter.

## The Solution: Exact Bins + Within-Bin Weighting

### Step 1: Define bins

Partition the sample into cells defined by the Cartesian product of all demographic characteristics *except* the one being studied. For the education split, bins are:

> bin = gender × age group × income quintile

With 2 genders × 4 age groups × 5 income quintiles = **40 bins** (per country). Each bin represents a unique covariate profile.

### Step 2: Retain only bins with representation in all groups

For a given bin to contribute to the comparison, all groups being compared must have at least some observations in that bin. Bins where one or more groups are absent are dropped. This is the "common support" condition — we only compare groups in regions of the covariate space where they actually overlap.

### Step 3: Reweight within each bin to equalise group contributions

Even in bins where all groups are present, group sizes will typically differ. Consider the bin **female × 18-34 × Q5** in the education split:

| Education group    | Observations |
|--------------------|-------------|
| Lower secondary    | 20          |
| Higher secondary   | 80          |
| Higher education   | 400         |

Without reweighting, this bin contributes 400 observations to the higher-education estimate and only 20 to the lower-secondary estimate. When averaged across all bins, the effective covariate profile underlying each group estimate is therefore different — higher education is still implicitly dominated by high-income, young, female types, and lower secondary by low-income, older, male types.

The fix is to assign weights within each bin so that each group contributes **equally**. In the example above, lower secondary observations receive weight 20/20 = 1, higher secondary 20/80 = 0.25, and higher education 20/400 = 0.05. The normalisation target (here: 20) can be any common value — what matters is that the ratio of total weight contributed by each group within this bin is 1:1:1.

### Step 4: Combine with survey weights

The final weight for each observation is:

> w_final = w_survey × w_bin

where w_survey is the original CES sampling weight and w_bin is the within-bin equalisation weight. This combined weight is passed to the weighted regression in `conduct_analysis` in place of `wgt`.

## Why This Gives a Ceteris Paribus Interpretation

After reweighting, every bin contributes **equally** to each group's estimate. This means the distribution across covariate profiles (bins) is identical across groups by construction. Formally, the weighted marginal distributions of gender, age, and income are the same for lower-secondary, higher-secondary, and higher-education respondents.

The only dimension on which the weighted samples differ is education itself. Any difference in γ̂ across groups therefore reflects education and not the composition of who belongs to each group. The comparison is ceteris paribus.

## Connection to Entropy Balancing

Within-bin weighting is a special case of a broader class of **reweighting estimators**. Entropy balancing (Hainmueller 2012) solves for weights globally by minimising a divergence measure subject to moment-matching constraints. The bin approach is equivalent to entropy balancing with exact cell constraints on the joint distribution of the covariate bins.

The key trade-off:

- **Bin weighting** is transparent and easy to audit — you can directly inspect the bin table and see which cells are thin or missing. It enforces exact balance on the joint distribution of the covariates used to define bins.
- **Entropy balancing** scales better when the covariate space is large or continuous, but only guarantees marginal (not joint) balance unless interactions are explicitly added.

For the covariate dimensions available in the CES (discrete gender, 4 age groups, 5 income quintiles), the bin approach is tractable and preferable in terms of interpretability.

## Practical Diagnostic

Before running the weighted analysis for a given split, construct the bin contingency table:

```
rows    = groups of the split variable (e.g. male / female)
columns = all bins (e.g. age 18-34 | quint Q1 | educ lower secondary)
cells   = count of individuals in that group × bin combination
```

Columns with zeros indicate missing support — these bins would be dropped. Columns with very small counts relative to others indicate bins where extreme weights will be applied and the contribution to the estimate will rest on very few observations. Both warrant attention before interpreting results.

The diagnostic block in `00_setup_EA.R` (just before `#### ANALYSIS ####`) generates this table for any chosen split.
