# Plan: Individual-level Rounding Shares (Binder approach)

## Context

The current `hat_sigma_xi_sq` formula computes `p_r` as the **group-level mean** of a per-observation binary indicator (`round_to_r = 1` if response is a multiple of r). This conflates two things: a respondent who genuinely rounds to 5 (and therefore always reports multiples of 5) vs. a respondent whose true belief happens to be near a round number on a given wave. The fix, following Binder (2017), is to use **within-person variation across waves** to separate the two. A true coarse-rounder is consistently at round numbers; an accidental hit looks random in the person's own time series.

The additional refinement: when aggregating individual-level rounding shares to group level, use the existing **bin-weights** (already computed per individual in `00_setup_EA.R`) rather than simple means. This ensures the rounding estimates inherit the same demographic rebalancing applied to the attention estimates.

The fix is small: one new aggregation step before the existing `summarise` block. The `hat_sigma_xi_sq` formula and everything downstream remain unchanged.

---

## Files to modify

| File | Change |
|------|--------|
| `code/00_setup_EA.R` | Replace group-level `mean(round_to_r)` with per-individual shares aggregated via bin-weights |

No new files needed.

---

## Literature references

- **Binder (2017)** — "Measuring Uncertainty Based on Rounding: New Method and Application to Inflation Expectations." *Journal of Monetary Economics* 90. **Primary reference.** Uses the Michigan Survey of Consumers (a rotating panel like the CES) to identify respondent rounding types from within-person answer patterns across waves. Estimates a latent-class mixture model; shows that raw cross-sectional rounding shares overstate measurement error because they attribute accidental round-number hits to genuine rounding.
- **Manski & Molinari (2010)** — "Rounding Probabilistic Expectations in Surveys." *Journal of Business & Economic Statistics* 28(2). Treats rounding as interval censoring; derives bounds on distributional parameters. Useful as a methodological counterpoint — our approach assumes a specific rounding model rather than partial identification.
- **Kleinjans & van Soest (2014)** — "Rounding, Focal Point Answers and Nonresponse to Subjective Probability Questions." *Journal of Applied Econometrics* 29(4). Applies a latent-class rounding model to HRS probability questions; directly estimates the share of respondents using each focal point. Structurally closest to what we do, but for binary probability questions rather than continuous inflation expectations.
- **Chetty, Friedman, Olsen & Pistaferri (2011)** — "Adjustment Costs, Firm Responses, and Micro vs. Macro Labor Supply Elasticities." *QJE* 126(2). The canonical polynomial-counterfactual bunching estimator. An alternative identification strategy (cross-sectional histogram shape rather than panel variation) — discussed and set aside in favour of Binder because the CES panel structure makes within-person identification more credible.

---

## What Binder (2017) does — and why it fits this paper

**Setting:** Michigan Survey of Consumers, 12-month ahead inflation point forecasts, rotating panel (respondents observed ~6 times). Same structure as CES, though CES tenures are longer (useful).

**Core idea:** A respondent's *rounding type* is latent. You cannot determine it from a single answer. But across repeated observations, a true coarse-rounder will *consistently* report multiples of 5 or 10, while someone whose true belief is near a round number will deviate on other waves. Binder formalises this as a mixture model: each respondent is assigned a probability of belonging to each rounding type based on their personal response pattern.

**Simplified version used here (no full mixture model):** For each respondent $i$, compute
$$\tilde{p}_{r,i} = \frac{\#\{\text{own waves where } c1120_i \equiv 0 \pmod{r}\}}{\text{own total waves}}$$
This is a fractional "propensity to report multiples of r" at the individual level. It lies in [0,1]. A consistent rounder has $\tilde{p}_{r,i} \approx 1$; an accidental hit gives a value close to $1/\lfloor r_{\max}/r \rfloor$ (the base rate).

This sidesteps Binder's full EM estimation while capturing her key insight: **within-person consistency distinguishes genuine rounders from accidental hits.**

**Aggregation to group level using bin-weights:** The existing code already computes per-individual bin-weights (`w_bin`) to rebalance demographic compositions within each split (lines 283–315 of `00_setup_EA.R`). These weights should be applied when aggregating $\tilde{p}_{r,i}$ to the group-level $q_r$:

$$q_{r,g} = \frac{\sum_{i \in g} w_{\text{bin},i} \cdot \tilde{p}_{r,i}}{\sum_{i \in g} w_{\text{bin},i}}$$

This ensures the rounding estimate is on the same demographic basis as the attention estimate — they are now fully consistent.

---

## Implementation plan

### Step 1 — Compute per-individual rounding shares

Add this block **once**, before the split loop (or at the start of each split iteration, operating on `df_for_split`). The `round_to_r` binary indicators already exist per observation (computed at lines 26–32).

```r
# per-individual fractional rounding propensities
indiv_rounding <- df %>%
  group_by(a0010) %>%
  summarise(
    indiv_p_0_5  = mean(round_to_0_5,  na.rm = TRUE),
    indiv_p_1    = mean(round_to_1,    na.rm = TRUE),
    indiv_p_2    = mean(round_to_2,    na.rm = TRUE),
    indiv_p_2_5  = mean(round_to_2_5,  na.rm = TRUE),
    indiv_p_5    = mean(round_to_5,    na.rm = TRUE),
    indiv_p_10   = mean(round_to_10,   na.rm = TRUE),
    indiv_p_20   = mean(round_to_20,   na.rm = TRUE),
    .groups = "drop"
  )
```

Then join onto the per-individual weight table (`df_wb_ind`, already computed in the split loop at lines 283–288):

```r
df_wb_ind <- df_wb_ind %>%
  left_join(indiv_rounding, by = "a0010")
```

### Step 2 — Aggregate to group level using bin-weights

Replace the `mean(round_to_r)` lines inside the `group_by %>% summarise` block (lines 331–337) with weighted means of the individual-level propensities:

**Current:**
```r
round_to_0_5 = mean(round_to_0_5, na.rm = TRUE),
round_to_1   = mean(round_to_1,   na.rm = TRUE),
...
round_to_20  = mean(round_to_20,  na.rm = TRUE)
```

**Replace with** (operating on `df_wb_ind` grouped by split variable, using bin-weights `w_bin`):
```r
round_to_0_5 = weighted.mean(indiv_p_0_5, w = w_bin, na.rm = TRUE),
round_to_1   = weighted.mean(indiv_p_1,   w = w_bin, na.rm = TRUE),
round_to_2   = weighted.mean(indiv_p_2,   w = w_bin, na.rm = TRUE),
round_to_2_5 = weighted.mean(indiv_p_2_5, w = w_bin, na.rm = TRUE),
round_to_5   = weighted.mean(indiv_p_5,   w = w_bin, na.rm = TRUE),
round_to_10  = weighted.mean(indiv_p_10,  w = w_bin, na.rm = TRUE),
round_to_20  = weighted.mean(indiv_p_20,  w = w_bin, na.rm = TRUE)
```

The `hat_sigma_xi_sq` formula on line 341 **does not change**. It now receives better-identified `q_r` inputs instead of raw `p_r`.

### Step 3 — Verify variable name for bin-weights

Check that the bin-weight variable in `df_wb_ind` is named `w_bin` (or whatever the actual column name is at lines 283–315). Adjust the `weighted.mean` calls accordingly.

---

## Why this is better than the current approach

| Approach | Unit of observation | Identifies genuine rounders? | Uses bin-weights? |
|---|---|---|---|
| Current (raw p_r) | Per observation | No — accidental hits counted equally | No |
| Binder (this plan) | Per individual, aggregated | Yes — within-person consistency | Yes |
| Chetty (set aside) | Cross-sectional histogram | Partially — requires smooth belief distribution | N/A |

The individual-level approach is also more honest about what is being estimated: the *share of people* who are coarse-rounders, rather than the *share of observations* that happen to be round.

---

## Verification

1. Run `code/00_master.R` — should complete without error.
2. Compare new `round_to_r` values in `desc_stats_table` against old ones — expect **lower** values for coarser levels (5, 10, 20) because accidental hits no longer inflate the count; finest level (0.5) should be similar.
3. Check `hat_sigma_xi_sq` — should be modestly lower for all groups.
4. Check `gamma_true` — should shift slightly (less over-correction).
5. Spot-check: pick a respondent with many waves who always reports multiples of 5 → their `indiv_p_5` should be close to 1. Pick one who varies → `indiv_p_5` should be close to 0.2 (the base rate for multiples of 5 in a uniform grid).
