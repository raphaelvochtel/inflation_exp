# Why Individual-Level Panel Estimation, Not Aggregate Time Series

---

## The question

"Why not just regress mean expected inflation on lagged mean expected inflation and actual inflation, like Pfäuti (2023) and much of the prior literature?"

---

## Answer 1 — The research question requires cross-group heterogeneity; aggregate time series can't deliver that

An aggregate time-series regression recovers a single Kalman gain for the population. This paper's research question is whether that gain differs by gender, age, income, and education, and why. There is no way to answer that question from aggregate data. You need variation within groups across individuals over time. This is not an econometric subtlety — it is a literal impossibility for aggregate approaches.

---

## Answer 2 — Individual updating is not the same as mean updating

The AH FD estimator takes first differences of each individual's expectations, which removes any time-invariant individual fixed effect in the *level* of inflation expectations. This matters because the level of expectations is correlated with group membership (e.g. lower-income households tend to report higher levels on average), and it may also be correlated with updating behavior. An aggregate regression using group-mean expectations conflates three things:

1. Genuine within-person Kalman updating dynamics — what the paper targets.
2. Composition effects — the set of respondents varies wave to wave, so the group mean shifts partly because different people are answering.
3. Persistent cross-person level differences — correlated with demographics, not with updating.

The panel FD design isolates (1) by construction. Aggregate regressions do not.

---

## Answer 3 — The structural decomposition is impossible without individual-level bin data

This is the decisive argument. Pfäuti (2023) estimates γ and ρ_π from aggregate time series and stops there. He never separately identifies σ²_π because his analysis does not require it. This paper attempts a structural decomposition of cross-group differences in attention into two channels:

- **σ²_π channel:** groups with higher inflation uncertainty find attention more valuable, so lower information costs are needed to rationalize their observed attention.
- **λ̃ channel:** groups with genuinely higher information costs pay less attention even conditional on facing the same uncertainty.

Running this decomposition requires group-level estimates of σ²_π. These are identified from the individual-level probabilistic bin responses (C1150 / C1152): in steady state, each respondent's predictive variance for next-period inflation equals their prior variance σ²_π, so the bin variance is a direct proxy (see `identifying_sigma_pi_from_bins.md`). No aggregate time-series approach can recover σ²_π — it is an individual-level quantity that requires individual-level density forecasts.

Even if you could obtain group-level γ̂ from separate aggregate regressions on group means, the decomposition would still require the bin data. The individual panel and the bin questions are jointly necessary.

---

## Why Pfäuti doesn't need this

Pfäuti's estimand is the population-average Kalman gain over his full time-series sample. His strategy is to find a stable long-run regression coefficient. He has one load-bearing use of the steady-state assumption: γ approximately constant. He does not attempt σ²_π identification and does not attempt any cross-group decomposition.

This paper has three load-bearing uses: (a) γ approximately constant per group, (b) σ²_π at the fixed point per group, (c) bin variance equals σ²_π per group. The extra structural content comes at the cost of extra identifying assumptions. That trade-off is the point — the paper delivers what aggregate time series cannot, and it is explicit about what that requires.

---

## How to state this in the paper (suggested framing)

> Aggregate time-series approaches recover a single population-average Kalman gain from mean expectations (e.g. Pfäuti 2023). This paper asks whether attention differs across sociodemographic groups and, if so, why. Group-level estimation requires individual panel variation within groups; the structural decomposition additionally requires group-level σ²_π, identified here from individual probabilistic bin responses. Neither dimension of the paper's contribution is achievable from aggregate time series.
