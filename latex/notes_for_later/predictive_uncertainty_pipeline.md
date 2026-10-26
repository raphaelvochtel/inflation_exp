# Group-specific predictive uncertainty σ²_π: new pipeline (draft)

Supersedes the old midpoint-variance procedure. Implemented 2026-10-13 in `EA_analysis.R` (section "Predictive variance sigma_pi^2") and `hf_Conduct_Analysis.R` (`bin_*` helpers), n_min = 50. Closure rule used: brackets defined on |x|, closed at the lower magnitude edge (survey wording); exact 0 goes to [0,2).

## Maintained assumption
As for the point forecast (see 03_data), the 12-month-ahead annual rate rescaled via g(x) = ((1 + x/100)^(1/4) - 1)·100 is treated as the one-quarter-ahead rate. The bin distribution over the same horizon, transformed with the same g, is then the predictive distribution of π_{t+1}. In steady state its variance equals the prior variance σ²_π (Riccati fixed point). No horizon correction is needed. Common scaling does not matter because only pairwise group comparisons are used.

## Pipeline

1. **Sample.** Only the capped AH-IV estimation sample (`df_ah`: individuals and waves, built from the first 24 (EA) / 12 (US) raw observations of each respondent). This is the same sample used for γ̂, ρ̂, and also for all pooled quantities below (cell moments). Raw observations outside it are never used. Variances are computed for each raw observation (i,t) that survives the AH-IV sample filtering (not per first-differenced observation), so no pairing of bin waves with AH observations is needed.
2. **Transform.** Apply g to all point forecasts (winsorised at [-40, 60] annual) *before* computing any cell moments.
3. **Cell moments (pooled across respondents in the capped AH-IV sample only).** Cells are therefore smaller than with the full survey, so the minimum-n rule matters more. For each regime (8 brackets: waves 1-30; 10 brackets: waves 31+, used in parallel, no collapsing) × wave w × bracket b:
   - assign point forecasts to brackets according to the closure convention in the survey wording (matters because of heaping at 0, 2, 4, ...);
   - μ_{b,w} = mean of the transformed forecasts, s²_{b,w} = their variance;
   - open (end) brackets: median for the location and a robust spread (trimmed variance or (IQR/1.349)²);
   - minimum-n rule: if the cell has fewer than n_min forecasts, fall back to the transformed midpoint with a within-bracket variance based on the bracket width (uniform within the bracket: s²_{b,w} = w_b²/12, with w_b the width of the transformed bracket). Open brackets have no width: use the width of the adjacent bracket.
4. **Individual-wave variance.** With normalised bin probabilities p_{i,b} (drop the wave if total mass < 50):
   - μ̄_i = Σ_b p_{i,b} μ_{b,w}  (mean of respondent i's implied distribution)
   - V_{i,w} = Σ_b p_{i,b} (μ_{b,w} - μ̄_i)² + Σ_b p_{i,b} s²_{b,w}
   (between-bracket + within-bracket term; law of total variance). Removes the zero floor for single-bracket answers.
   Assumption: mass inside a bracket is distributed like the pooled point forecasts in that cell (disagreement is used as a stand-in for within-bracket uncertainty).
5. **Individual aggregation.** σ̃²_i = median over waves of V_{i,w} (current choice), no demeaning. If time composition (2022 surge, regime break at wave 31) turns out to be a problem, fix it later.
6. **Group level.** σ̂²_g = unweighted mean of σ̃²_i within group (no CP weights; they were removed), SE = sd/√n, equality test across groups in the split (currently ANOVA F-test).
7. **Decomposition.** λ̃_g = 2(1 - γ̂_g) ρ̂_g² σ̂²_g.

## Robustness / checks
- Old midpoint version (ranking and pairwise differences of σ̂²_g).
- Variance bounds (mass at the edges vs. closest to centre in each bracket).
- Beta-type fit per respondent (Engelberg-Manski-Williams style); diagnostic first: shares of respondent-waves with 1, 2, ≥3 positive bins by group and regime, and share of exact zeros under midpoints.
- Level shift at the wave 30/31 regime break (individuals spanning it).
- Sensitivity to: winsorisation bounds (open-bracket moments), n_min, closure convention.
- Rounding-based proxy (ranking only; see CLAUDE.md for caveats).

## Known caveats / open items
- Extra variance in subjective distributions beyond the model (uncertainty about π_LR and parameters) is an additive wedge; harmful only if it differs by group.
- Bunching/heaping in the probabilities themselves is not removed by this method.
- Individual vs. group level: γ̂_g, ρ̂_g come from a pooled regression, σ̂²_g is a mean of individual values; λ̃_g is exact only if γ_i, ρ_i, σ²_i are uncorrelated within group.
- λ̃ standard errors/Wald tests currently treat σ̂²_g as a constant. Bootstrapping over individuals would cover the full chain. F-test assumes equal variances (consider Welch).
- The same one-step approximation applies to the regression (c_2 loading) and to the bins. It is maintained once and should be defended in the data section.
