# Linear Trend Test for Attention Estimates

## What it is

For each ordered demographic split (age, income quintile, education), we report a second p-value alongside the joint equality test. It is the p-value for the slope in a WLS regression of γ̂_g on group rank (1, 2, ..., G), weighted by 1/SE²_g:

    γ̂_g = α + β · rank_g + ε_g,   weights = 1/SE²_g

H₀: β = 0. Applied to both baseline (γ) and bias-corrected (γ*).

## Why this is better than just the equality test

The joint equality test (χ² Wald) asks "are any of these different?" It has good power against arbitrary deviations from equality but tells you nothing about *direction* or *structure*. With only 3–5 groups, it also has limited power.

The trend test instead asks "does attention increase (or decrease) monotonically with the grouping?" That is directly the economically interesting question — and it maps cleanly onto a theoretical prior.

## Theoretical motivation

Rational inattention (Sims 2003; Maćkowiak & Wiederholt 2009) predicts that agents allocate attention proportionally to the cost of being wrong. Households for whom inflation matters more — because a larger share of their budget is non-discretionary, because they hold fewer financial buffers, or because they have fewer substitution margins — should have a higher opportunity cost of ignoring it.

This maps onto income quintile (lower income → more exposed → higher γ), and plausibly onto education (lower education correlates with less financial hedging) and age (older cohorts may be more fixed-income-dependent). The prediction is **monotone**, not just "different somewhere."

Reporting a trend test lets us make this connection explicit: we are not just documenting heterogeneity, we are testing whether it runs in the direction that theory predicts.

## Why not for gender

Gender has no natural ordering, so rank has no meaning. The trend test would be equivalent to a two-sample t-test on the two γ estimates — which adds no information over the equality test and would require an arbitrary assignment of which group is "higher."

## Implementation note

The WLS approach (regress point estimates on rank, weight by precision) is a standard meta-regression technique (Thompson & Sharp, 1999). It correctly propagates estimation uncertainty in the γ̂_g without requiring access to the full joint distribution of all group estimates.
