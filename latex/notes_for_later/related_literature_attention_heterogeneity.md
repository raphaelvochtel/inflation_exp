# Related Literature: Heterogeneous Inflation Attention

Search conducted 2026-06-15. Looking for papers closest to this paper's two goals:
1. Quantifying inflation *attention* (updating speed / Kalman gain) differences across demographic groups
2. Investigating the underlying causes of those differences (structural decomposition into uncertainty vs. cost channels)

---

## Tier 1: Genuinely close — worth citing or positioning against

**Madeira & Zafar (2015)** — "Heterogeneous Inflation Expectations and Learning," *JMCB* 47(5).
Estimates a learning model on the Michigan Survey allowing demographic heterogeneity in *updating speed*. Finds women, ethnic minorities, and less-educated agents are slower updaters. Direct predecessor on goal (A); no structural decomposition into uncertainty vs. cost, and different methodology (calibrated learning vs. AH-IV). **Not in bib.**

**Shabalina & Tzaawa-Krenzler (2025)** — "Heterogeneous Attention to Inflation and Monetary Policy," WP (Frankfurt, April 2025).
Shows attention varies by income in US/Australian household data; builds a HANK model with endogenous attention. Closest competitor on the income channel. Key gap vs. this paper: attention is self-reported, not revealed via AH-IV; no σ²_π / λ̃ decomposition; only income, not all four demographics. **Not in bib.**

**Macaulay & Moberly (2025)** — "Heterogeneity in Imperfect Inflation Expectations," *JMCB* (July 2025).
Adds novel questions to the Bundesbank survey to elicit individual-level perceived persistence and signal uncertainty; infers individual Kalman gains. Methodology is close; finds large individual-level heterogeneity in γ. Main message is aggregate amplification, not demographic decomposition; no σ²_π / λ̃ split. **Not in bib.**

---

## Tier 2: Background context, not essential

**Benchimol, Bounader & Dotta (2025)** — "Estimating Behavioral Inattention," *JEBO* (2025).
Cross-country structural estimation of attention parameters; finds that macroeconomic volatility raises attention — consistent with the σ²_π channel at the macro level. No demographic identification. **Not in bib.**

**Armantier, Nelson, Topa, van der Klaauw & Zafar (2016)** — "The Price Is Right," *Review of Economics and Statistics* 98(3).
RCT embedded in the NY Fed SCE; finds heterogeneous updating by gender, income, education, and financial literacy. Already in bib as `armantier_price_2016`.

---

## Tier 3: Low fit — levels not attention, or purely theoretical

- **Doh, Lee & Park (2025)**, *JFE* 23(1) — studies expectation *level* heterogeneity and level responses to monetary policy shocks, not updating speed.
- **Shintani & Ueda (2023)**, *JEDC* 150 — methodological paper distinguishing sticky vs. noisy information; no demographic disaggregation.
- **Maćkowiak & Wiederholt (2025)**, ECB WP 3054 — rational inattention during an RCT; aggregate focus, no demographic decomposition.
- **Macaulay (2021)**, *European Economic Review* 135 — theoretical HA model where inattention generates wealth inequality; useful as background motivation for why richer households pay more attention, but purely theoretical.

---

## Bottom line

The triple combination that defines this paper — (i) revealed Kalman-gain estimation via AH-IV, (ii) all four demographic dimensions jointly with ceteris paribus weighting, (iii) structural σ²_π / λ̃ decomposition — does not exist in any single prior paper. **Madeira & Zafar (2015)** and **Shabalina & Tzaawa-Krenzler (2025)** are the two to engage with most directly in the introduction and discussion.
