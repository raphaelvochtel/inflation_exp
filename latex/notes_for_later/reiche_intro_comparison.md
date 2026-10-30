# Reiche et al. (2025), "Who's on FIRE?" — introduction vs. our introduction

Written 2026-10-30 from four screenshots of the Reiche et al. introduction (pp. 1-4) that the user pasted into the session. **Only the introduction was seen**, not their reference list or the rest of the paper. For references that are not in `latex/literature.bib`, titles below are my best guess from author-year and have to be checked in Zotero / their bibliography. The previous session in which this comparison was first made left no file (nothing in `claude_logs/` or `notes_for_later/`); this file replaces it.

Citation status was checked against `latex/contents/01-07*.tex` (the appendix was not searched; commented-out text counts as "cited" in the grep, so "only in comments" is flagged by hand).

---

## 1. What their paper does (as stated in the intro)

- DNB Household Survey (DHS), monthly 1y-ahead inflation point forecasts since Dec 2019; 1,773 respondents with more than 36 consecutive months. Random assignment to national vs euro-area question; half of the sample gets regular information on the ECB target and realised inflation.
- **Person-specific** time-series regressions (one per respondent) inside a Bayesian updating framework (stationary AR(1) inflation, noisy observation) that nests FIRE, noisy / sticky / rational-inattention models (via the Coibion-Gorodnichenko 2015 reduced form) and four heuristics (naive, adaptive, mean-reverting, fundamentalist; Pesaran & Weale 2006).
- Findings: on average overreaction to current inflation (rejects FIRE); only 2.5% of respondents FIRE-consistent, predominantly wealthier, highly educated men; heuristic users are more often female, lower-educated, lower-income; for ~50% no simple heuristic can be identified.

## 2. How it relates to us

- **Closest paper to ours**: same direction of question (who updates how, split by gender / education / income), consumer survey, Kalman-type updating framework.
- **Differences to state in the intro**: (i) they classify forecasting *rules* per person and then describe who falls where; we estimate attention per *group* and decompose group gaps into σ²_π and λ̃. (ii) Person-by-person time series need long panels (36+ consecutive months, 1,773 respondents); the AH-IV estimator works with short panels and therefore also with the CES and the SCE. (iii) We use the probabilistic bins for σ²_π; they do not decompose.
- The claim "to my knowledge, the first paper that tries to decompose revealed inflation attention ..." (intro, last sentence of the method paragraph) survives, but the paper has to be named next to it. At the moment `reiche_whos_2025` is cited once only, in `06_discussion.tex` (Limitations, as an example of a long panel); not in the intro.
- Their gap statement is worth borrowing: (a) reduced-form over/underreaction papers "usually impose a common updating coefficient across agents, preventing an assessment of heterogeneity in belief formation"; (b) RCTs give causal evidence on information treatments but "by design eliminate inattention", and rely on single waves. (b) is an argument for our observational panel design, since attention is exactly what an RCT switches off.
- Their finding that FIRE-consistent respondents are mostly wealthier, highly educated men is about forecast rationality, not attention; no contradiction with our small gender gap, but a sentence is warranted in the gender / education discussion.

## 3. References: status in our project

### A. Already in `literature.bib`, not (or only in comments) cited in the paper -> cheap to add

| Key | What it is | Where it would go |
|---|---|---|
| `reiche_whos_2025` | the paper itself | intro: closest paper (see 2); discussion keeps the DHS remark |
| `reiche_beyond_2025` | Reiche, gender gap and forecast confidence | intro / results gender: cited only inside commented text in `01_introduction.tex` |
| `stanislawska_heterogeneous_2024` | Stanisławska & Paloviita, CES: responsiveness of medium-term expectations to inflation and short-term expectations, lower with high trust in the central bank and high financial literacy | **related, not competing (read in full 2026-10-30)**: same survey and groups, but the object is the responsiveness of 2-3y expectations (anchoring) to Δ3 of yoy HICP, reduced form, FE, no lagged revision, no IV, groups entered jointly as additive interactions (incl. financial literacy and trust in the ECB); their β is roughly our ĉ₂ = γ·ρ, so attention and perceived persistence are not separated; findings: women (+0.03pp) and low-income (food) respond more, no clear age pattern, high trust and high financial literacy lower responsiveness. Uncited in the paper (checked in all contents files except `99_old`) |
| `macaulay_heterogeneity_2026` | Macaulay & Moberly, German survey: individual laws of motion from perceived uncertainty and perceived persistence | **close competitor (same ingredients as sigma^2 and rho)**; uncited in the paper |
| `bordalo_over-reaction_2020` | individual overreaction | one sentence on over/underreaction literature (common coefficient) |
| `angeletos_imperfect_nodate` | Angeletos, Huo, Sastry | same sentence; sluggish-then-overshooting |
| `kohlhas_asymmetric_nodate` | Kohlhas & Walther, asymmetric attention | same sentence; state-dependent attention (also relevant to the US window columns) |
| `chen_biases_2022` | Chen, Gornicka, Zdarek, euro-area survey biases | same sentence; EA-specific |
| `adam_overconfidence_2025` | Adam, Kuang, Xie | same sentence |
| `link_attention_2024` | Link, Peichl, Pfäuti: attention to the macroeconomy | attention rises with inflation; motivates why the 2013-19 vs 2020-25 US columns can differ |
| `weber_tell_2025` | Weber et al., learning in low and high inflation | same |
| `granziera_five_2025` | Granziera, Reiche et al., five facts | expectations behave differently in high inflation; group heterogeneity facts |
| `carrol_macroeconomic_2003` | Carroll 2003, epidemiological sticky information | next to Mankiw & Reis 2002 in the first paragraph (Reiche cite it together with Woodford and Sims) |

Note: Reiche cite "Woodford 2003", we cite `woodford_imperfect_2001`; same paper (NBER WP 2001, published in the 2003 volume), only the year differs.

### B. Not in `literature.bib` -> have to be added (titles are guesses, verify)

Priority for *our* paper (high = directly serves a claim we make or a section that is still open):

| Reference (as in their intro) | Likely paper | Priority | Why |
|---|---|---|---|
| D'Acunto et al. 2019 | probably "Cognitive abilities and inflation expectations" (AEA P&P) | **high** | cognitive ability / numeracy -> cost of processing inflation information; fits the open Education paragraph ("xxx") and the information-cost literature search |
| ~~D'Acunto, Malmendier & Weber 2021~~ | **already in the bib** as `dacunto_gender_2020` ("Gender Roles and the Gender Expectations Gap", the working-paper version of the PNAS paper); wrongly listed as missing earlier | none | cite the published PNAS version if preferred |
| Kim & Binder 2023 | Kim, G. and Binder, C. (2023). "Learning-through-survey in inflation expectations." *American Economic Journal: Macroeconomics* 15(2), 254-278 (reference copied from the Stanisławska & Paloviita reference list) | **high** | the standard reference for the survey-tenure effect; belongs next to `gautier_measuring_2025` in the tenure paragraph of `06_discussion.tex` and the open tenure-robustness item; not in the bib |
| Piccolo et al. 2025 | unknown | check | cited by Reiche together with Reiche 2025 for upward bias of women, low-income, low-education; read the abstract before deciding |
| Coibion, Gorodnichenko & Weber 2022 | probably "Monetary policy communications and their effects on household inflation expectations" (JPE) | medium | policy implications: do communication treatments move expectations, and for whom |
| Coibion, Georgarakos, Gorodnichenko & Weber 2023 | probably "Forward guidance and household expectations" (JEEA) | medium | same |
| Haaland, Roth & Wohlfart 2023 | "Designing information provision experiments" (JEL) | medium | the RCT argument in the intro |
| Coibion & Gorodnichenko 2025 | unknown | check | cited by Reiche with the RCTs |
| Broer & Kohlhas 2024; Gemmi & Valchev 2025 | probably "Forecaster (mis-)behavior" (REStat); a "biased surveys" type paper | medium | complete the list of reduced-form over/underreaction papers with a common coefficient |
| Mikosch et al. 2024; Moessner 2024 | unknown | low-medium | information acquisition / importance of expectations when inflation is high; supports the state-dependence caveat (steady-state assumption, window columns) |
| Born et al. 2025 | unknown | check | the reference Reiche use for "overreaction to current inflation on average"; may be a closely related paper, look it up |
| Mankiw, Reis & Wolfers 2004; Bachmann, Berg & Sims 2015 | disagreement; inflation expectations and readiness to spend | low | background only |
| D'Acunto & Weber 2024; D'Acunto et al. 2024 | overview of subjective expectations; household expectations and monetary policy | low | only if the intro gets an opening paragraph on why expectations matter |
| Vissing-Jorgensen 2003; Leombroni et al. 2020; Schnorpfeil et al. 2025 | asset pricing and expectations | low | same |
| Pesaran & Weale 2006; Lakonishok et al. 1994; Keynes 1937; Nerlove 1958; Sargent 1993 | heuristics / adaptive expectations | skip | heuristics are not our topic; Nerlove / Sargent only if we want to remark that rho -> 1 reduces our updating rule to adaptive expectations |

## 4. Structural observations (intro only)

- **No explicit gap sentence.** Their third paragraph says what is missing (heterogeneity in updating by consumer type; common coefficients; RCTs remove inattention). Ours moves from FIRE straight to the objective.
- **No results preview.** The old results paragraphs are commented out (lines 11-21 of `01_introduction.tex`, old-pipeline numbers); theirs has a findings paragraph. Needs rewriting for the current binary-split results (also on the CLAUDE.md remaining-work list for the conclusion).
- **Opening.** They open with why expectations matter (consumption, saving, policy transmission, asset pricing); we open with slow adjustment. Optional; the commented-out monetary-policy paragraph at the end of the file is the same idea.

## 5. Suggested text for the positioning (not yet in the tex)

> Closest to this paper is \textcite{reiche_whos_2025}, who estimate person-specific updating regressions on the Dutch DHS and relate the resulting forecasting rules to sociodemographic characteristics. Their design requires respondents observed for more than 36 consecutive months, whereas the AH-IV estimator used here works with short panels and therefore allows to use the CES and SCE. Moreover, they classify forecasting rules rather than decomposing attention into uncertainty and information cost components.

> Reduced-form tests of over- and underreaction \parencite{bordalo_over-reaction_2020, angeletos_imperfect_nodate, kohlhas_asymmetric_nodate, chen_biases_2022, adam_overconfidence_2025} typically impose a common updating coefficient across agents and thus cannot speak to heterogeneity across households.

---

## Correction (2026-10-30, later in the session)

Section 2 above and the first version of the updating paragraph in `01_introduction_new.tex` said that Reiche et al. only classify forecasting rules and "stop at describing who follows which rule", implying that none of their estimates is attention-like. **That was an overreach; only their introduction has been read.** The introduction itself says that they recover each respondent's sensitivities to past inflation and past forecasts, that adaptive expectations are the Kalman filter with fully persistent inflation, that the noisy-information models map into their reduced-form updating parametrization (Coibion & Gorodnichenko 2015), and that on average the coefficients are close to the parameters implied by noisy information. So their individual weights are very likely Kalman-gain-type objects. What the introduction does not show is whether they relate these weights to structural determinants (uncertainty, persistence, costs); the intro text now says only that they do not decompose into structural determinants, with a TODO. To be settled with the full paper: (1) are the person-level coefficients explicitly mapped into a gain / attention, (2) does anything relate them to uncertainty or costs, (3) how they deal with measurement error in the own-past-forecast regressor.

### Settled with the full paper (2026-10-30, CESifo WP 12450, Reiche, Galati, Moessner & van Rooij)

- They call the gain parameter attention (Section 2: "differences in the gain parameter g and the prior-weighting parameter lambda capture the degree of attention and memory"), back out an aggregate gain and persistence (Table 3: g-hat about 0.65 monthly, rho-hat about 0.95, FE in levels with the lagged own forecast, Nickell bias dismissed because T > 27 on average) and estimate per-person weights on the own past forecast and current inflation (Eq. 6, Table 4: mean beta1 0.29, beta2 0.29, beta3 0.39, only the 1,773 respondents with 36+ months). Individuals are then sorted into FIRE / naive / adaptive / mean-reverting / fundamentalist types by restrictions on the betas (TOST equivalence tests).
- Demographics enter only through logit regressions of type membership (Table 6): women, lower education and lower income are more likely naive / adaptive / mean-reverting / fundamentalist; only 46 respondents (2.5%) are FIRE or data consistent. No individual gain is related to demographics, uncertainty, persistence or costs. So the reading "they estimate attention-like objects but not its determinants" is right; the intro sentence now says that.
- Comparison point for our paper: their aggregate g-hat of about 0.65 is an order of magnitude above our gamma-hat of about 0.06. In their specification g = 1 - beta1/(rho*lambda), so classical measurement error in the lagged own forecast (beta1 biased down) pushes g-hat up, the same direction as our E_{t-6} result (about 4.7x); with T about 55, Nickell bias should be small. Magnitude not checked; frequency (monthly, k = 12) and level specification also differ. Worth one sentence in the Instrument Choice section.
- Their Section 5 conclusion also uses "information processing ability, attention, and experience" as the explanation for the demographic pattern, which fits our lambda-tilde story, and cites D'Acunto, Malmendier & Weber (2021) for women, D'Acunto et al. (2019, AEA P&P) for cognitive abilities (reference confirmed: "Cognitive Abilities and Inflation Expectations", AEA Papers and Proceedings 109, 562-66).
- Reference list entries confirmed from their bibliography: Piccolo, Russo, Granziera & Castelnuovo (2025), "Households' macroeconomic beliefs: The role of education"; Born, Enders & Mueller (2025), "On FIRE, News, and Expectations", Routledge, pp. 178-194; Coibion & Gorodnichenko (2025), "The new causal macroeconomics of surveys and experiments", JEEA; Gemmi & Valchev (2025), "Biased surveys", JMP; Broer & Kohlhas (2024), REStat 106, 1334-1351; Link, Peichl, Roth & Wohlfart (2024), "Attention to the Macroeconomy", CESifo WP 10858 (so the bib key link_attention_2024 is Roth / Wohlfart, not Pfaeuti: check the author field); Mikosch, Roth, Sarferaz & Wohlfart (2024), AEJ Macro 16(2), 375-405; Moessner (2024), National Institute Economic Review 270, 55-63; Schnorpfeil, Weber & Hackethal (2025), "Inflation and trading", JFE 173, 104166; Leombroni, Piazzesi, Schneider & Rogers (2020), "Inflation and the price of real assets", NBER WP 26740 (my earlier guess for Leombroni et al. was wrong).

### Decision (2026-10-30): Stanisławska & Paloviita (2024) dropped from the introduction
The user removed it from `01_introduction_new.tex`. It is not cited anywhere in the paper now (`stanislawska_heterogeneous_2024` is in the bib only). Possible use in `05_results.tex` as corroboration, not as positioning: women (+0.03pp) and low-income households respond more to food inflation (Gender / Income paragraphs), financial literacy lowers the pass-through from short- to medium-term expectations (Education paragraph); object is medium-term anchoring, coefficient not separable into attention and persistence.

### Bartolomeo, Ferlaino & Serpieri (Sapienza WP 280, April 2026), read in full 2026-10-30
- Mechanism: only asset holders make intertemporal decisions and so need to forecast inflation (real return on savings); a wider consumption gap (asset holders / non-asset holders) raises the cost of misperceiving inflation (reference dependence: preserving a relative consumption position), so attention rises. Evidence is reduced-form and aggregate (US quarterly 1983Q2-2019Q3, Bracha-Tang DK share on the consumption ratio of Gaudio 2025, coefficient -11.9, Newey-West SEs, explicitly not causal); the model is a TANK model with endogenous attention (logistic in the gap, calibration of the attention-gap sensitivity by SMM).
- Appendix B uses the same rational inattention formula as ours (Pfauti 2024): 1 - gamma = lambda-tilde / (2 rho^2 sigma^2), with lambda-tilde = lambda / r the cost-to-stakes ratio; a wider gap raises the stakes r (equivalently lowers lambda-tilde). So their mechanism acts on our lambda-tilde through the *stakes*, with richer asset-holding households facing higher stakes. Our Income paragraph in `05_results.tex` argues the opposite direction for low-income households (they cannot afford to misforecast, higher r, lower lambda-tilde). Both can hold (their stakes channel is about savers), but the two stakes arguments should be reconciled or at least not contradict each other in the text.
- The bib entry `bartolomeo_inflation_nodate` has no year; the paper is a 2026 working paper (Di Bartolomeo, Ferlaino & Serpieri, "Inflation Inattention and the Consumption Gap", Sapienza Department of Economics and Law, Working Paper No. 280).

### Macaulay & Moberly (2026), JMCB 58(4), DOI 10.1111/jmcb.13261, read in full 2026-10-30
- Data: one wave (Nov 2021) of the Bundesbank Online Panel Households, 4,110 households, two added questions: (i) uncertainty about *current* inflation (probability that past-12-month inflation lies within +-1pp, +-2pp if the point estimate >= 5%, around the respondent's own point estimate -> triangular distribution -> V^p), (ii) perceived persistence rho-tilde from a hypothetical shock scenario (current inflation +1pp, how does the 12-month expectation change). Existing density question gives V^f (forecast variance, our sigma^2).
- Their Kalman gain is *inferred*, not estimated from updating: chi = 1 - V^p/V^f (steady-state filter; they say the steady-state assumption "is required to identify the Kalman gain in the absence of panel data" and is commonly made in the rational inattention literature, citing Mackowiak & Wiederholt 2009: a citation we can use for our steady-state discussion). No panel, no revealed attention.
- Findings: mean perceived persistence 0.18 (0.21 in German data) with 68% reporting zero; mean Kalman gain 0.8 (vs ~0.5 in CG-type regressions, vs our ~0.06); large heterogeneity; heterogeneity in rho-tilde amplifies the aggregate consumption response to inflation shocks by an order of magnitude (15.5x on impact) and matches the 2020 German VAT cut (1.5% vs 1.6%).
- Household characteristics (Table 3, controls incl. age, gender, education, coefficients on those only in the online appendix): hand-to-mouth households have higher gains (+8.6%) and perceive more persistence, which the authors call "at odds with simple models of rational inattention" (low-liquidity households should value information less); higher income goes with lower uncertainty about current and future inflation and lower perceived shock volatility but *no* difference in perceived persistence or Kalman gain. Both income results line up with ours (low-income groups have higher sigma^2, no significant attention gap by income).
- Section 3.2: among households who see inflation as persistent and stationary, higher perceived persistence goes with lower uncertainty and higher gains, read as endogenous information acquisition (more persistent inflation makes information more valuable): supports the sign of rho in our optimality condition.
- They do not impose or test the rational inattention optimality condition and do not recover information costs. So the earlier intro claim "the literature does not ask why groups differ" was wrong for them too (they relate gains and components to characteristics); the correct framing is: measured / inferred gains by characteristics exist, but nothing reads group gaps in *revealed* attention through the optimality condition.
- Bib key `macaulay_heterogeneity_2026`: the bib entry should carry JMCB 58(4), 2026.
