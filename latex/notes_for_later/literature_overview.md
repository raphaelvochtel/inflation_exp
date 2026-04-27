# Literature Overview: Inflation Attention & Expectation Formation

## Foundational Theory

- **Mankiw & Reis (2002)** "Sticky Information versus Sticky Prices" — QJE. Each period a fraction λ of agents updates to the full-information rational expectation; the rest hold stale beliefs. Key parameter: updating frequency λ (not the Kalman gain — updating agents update fully).
- **Woodford (2001/2002)** "Imperfect Common Knowledge and the Effects of Monetary Policy". Noisy signal structure: agents observe s_{i,t} = π_{i,t} + ε_{i,t} and update via steady-state Kalman filter. Key parameter: Kalman gain γ. Closest to the model estimated in this paper.
- **Sims (2003)** "Implications of Rational Inattention" — JME. Extends noisy information by making signal precision a choice variable subject to a Shannon capacity constraint. γ is endogenously determined by the information constraint, not a free parameter. Functionally equivalent to Woodford in the Gaussian case but with a deeper microfoundation.

**Key distinction for introduction:** Mankiw-Reis → λ (discrete updating probability). Woodford/Sims → γ (continuous Kalman gain). Both generate observationally similar aggregate dynamics.

---

## Direct Estimation of the Kalman Gain / Information Rigidity

- **Coibion & Gorodnichenko (2015)** "Information Rigidity and the Expectations Formation Process" — AER. Dominant empirical framework. Under sticky information, average forecast errors are predictable from average forecast revisions. Single-coefficient regression yields β = (1−λ)/λ, so λ̂ = 1/(1+β̂). Cross-sectional implementation exploits heterogeneity across individual forecasters with time FEs. Finds substantial rigidity; households more rigid than professionals.
  - **How this paper differs methodologically:** CG derive a testable implication and recover λ from a single coefficient. This paper estimates the structural Kalman updating equation directly (prior and forecast error as separate regressors), identifying γ = β₂/β₁. Does not require taking a stand on sticky vs. noisy information.
  - **Bias concern:** CG's cross-sectional approach cannot remove individual-specific biases b_i. As derived in Section 4, this causes γ to be biased downward (β₁ upward, β₂ downward) with bias proportional to σ²_b (cross-sectional variance of individual biases). Within-individual FE estimation removes this confound.

- **Andrade & Le Bihan (2013)** "Inattentive Professional Forecasters" — JME. Estimates updating frequency / Kalman gain for professional forecasters.

- **Pfäuti (2023/2025)** "Inflation Attention and the Business Cycle". Aggregate time-series identification of the Kalman gain. Also derives optimal γ from a structural model — shows γ is decreasing in information acquisition costs and increasing in inflation volatility and persistence.

---

## Heterogeneous Attention Across Groups

- **Bracha & Tang (2022)** "Inflation Levels and (In)Attention". Income-group differences in attention. Methodology potentially applicable to CES data (flagged for investigation in CLAUDE.md).
- **D'Acunto, Malmendier, Ospina & Weber (2021)** "Exposure to Grocery Prices and Inflation Expectations" — RESTUD. Grocery-shopping exposure drives heterogeneity in expectation formation; closest demographic neighbour to this paper's contribution, though not a Kalman gain estimate.
- **Kohlhas & Walther (2021)** "Asymmetric Attention" — AER. Attention varies with sign of the signal; estimated on survey data.
- **Cavallo, Cruces & Perez-Truglia (2017)** "Inflation Expectations, Learning, and Supermarket Prices" — AEJ Macro. Heterogeneity in updating speed via field experiment.

---

## Methodological Critiques (Relevant for Bias Section)

- **Bordalo, Gennaioli, Ma & Shleifer (2020)** "Overreaction in Macroeconomic Expectations" — AER. Argues CG-type cross-sectional estimates confound attention with overreaction due to persistent individual heterogeneity in forecast levels. Qualitative critique, no closed-form bias formula (this paper provides that).
- **Angeletos, Huo & Sastry (2021)** "Imperfect Macroeconomic Expectations" — AER. Re-examines what cross-sectional regressions identify; discusses conflation of attention and bias from cross-sectional heterogeneity.

---

## Learning-Based Macro Models

- **Milani (2007)** "Expectations, Learning and Macroeconomic Persistence" — JME. Time-varying Kalman gain estimated from macro data via constant-gain learning.
- **Slobodyan & Wouters (2012)** "Learning in a Medium-Scale DSGE Model" — AEJ Macro. Similar approach with richer model.

---

## Measurement / Survey Methodology

- **Binder (2017)** "Measuring Uncertainty Based on Rounding". Cited for rounding-based measurement error methodology (used in Section 4 to identify σ²_ξ).

---

## Priority Citations for This Paper

For the introduction / related literature, the most important are:
1. CG (2015) — dominant prior approach, direct methodological contrast
2. Pfäuti (2023/2025) — closest structural predecessor
3. Bracha & Tang (2022) — closest in terms of demographic attention heterogeneity
4. D'Acunto et al. (2021) — demographic heterogeneity in household expectations
5. Bordalo et al. (2020) + Angeletos et al. (2021) — motivation for bias section
