# Where This Paper Fits in the Literature

## The Three Strands This Paper Sits Between

### 1. Rational Inattention Theory (foundations)

The theoretical backbone comes from **Sims (2003)**, who formalised rational inattention using Shannon channel capacity: agents optimally choose *what* to pay attention to given a finite information-processing constraint. **Woodford (2001)** and **Mankiw & Reis (2002)** developed parallel models (imperfect common knowledge / sticky information) emphasising that sluggish expectation updating is rational, not irrational. **Maćkowiak & Wiederholt (2009, 2015)** and **Maćkowiak, Matějka & Wiederholt (2018, 2023)** extended this to price-setting and business cycles. In all these models the Kalman gain γ is the key object — a lower γ means less attention — and it is endogenously determined by the signal-to-noise ratio of the environment.

The Kalman filter framework we use (steady-state updating, signal extraction) maps directly onto this tradition. Our γ is exactly the object these theories predict should vary with inflation volatility and information costs.

### 2. Aggregate Inflation Attention Measurement

The empirical literature on measuring inflation attention has grown sharply since the post-pandemic surge:

- **Pfäuti (2023)** estimates γ from the autocorrelation structure of aggregate U.S. inflation expectations data (time-series approach). He shows attention has declined since the Great Inflation, and derives the macroeconomic implications for monetary policy and the ZLB. His **2025 follow-up** estimates an attention threshold at ~4% inflation using the same aggregate methodology.

- **Bracha & Tang (2025)** construct two direct individual-level inattention measures from the NY Fed SCE (a "non-response" measure and a measure of forecast sluggishness), documenting more attention when inflation is high. This is probably the methodologically closest paper: they work at the individual level with survey data and focus on updating behaviour.

- **Buelens (2025, EJPE)** uses Google search volume as a proxy for inflation attention in the euro area. Cross-country heterogeneity documented but no sociodemographic disaggregation.

- **Korenok, Munro & Chen (2026)** similarly use internet search data and Twitter mentions across 38 countries to estimate attention thresholds (typically 2–4%).

- **Braitsch & Mitchell (2022)** propose a daily attention measure from the Cleveland Fed COVID survey.

- **Link, Peichl, Pfäuti, Roth & Wohlfart (2024)** study attention to the macroeconomy more broadly using German survey data.

**The gap:** All of these aggregate or country-level measures cannot be disaggregated by sociodemographic group. Pfäuti's approach uses only time-series moments; Google trends are aggregate. Individual survey data are needed for group-level attention.

### 3. Demographics and Inflation Expectations

A parallel strand documents that demographic groups differ in their *level* of inflation expectations:

- **Malmendier & Nagel (2016)** — individuals overweight inflation experienced during their lifetimes, with young people updating more strongly than old. This is foundational for the age heterogeneity we document: Malmendier & Nagel explain *why* age differences exist.

- **Bryan & Venkatu (2001)** and **D'Acunto, Malmendier & Weber (2020)** — women consistently report higher inflation expectations than men, attributed to gender role-driven differences in exposure to grocery prices. D'Acunto, Malmendier, Ospina & Weber (2021) confirm this via grocery price exposure directly.

- **de Bruin et al. (2010)** — demographic variables (education, income, age) predict inflation expectation levels and uncertainty.

- **Armantier et al. (2016)** — randomised information experiment shows Bayesian updating on average, with heterogeneous processing by gender.

- **Weber, D'Acunto, Gorodnichenko & Coibion (2022)** — review of the entire subjective inflation expectations literature, highlighting open questions around heterogeneity.

- **Binder (2017)** — rounding of survey responses as an uncertainty proxy; documents that uncertainty is higher for lower-income, lower-education, and female respondents.

**What is missing from this strand:** The demographic heterogeneity literature almost entirely focuses on *levels* of inflation expectations (who expects higher inflation) and *biases* (who systematically over/under-estimates). Very little work asks whether demographic groups differ in their *updating behaviour* — i.e., in how strongly they respond to new information, which is what γ measures.

### 4. The Closest Existing Paper

**Buelens & Lindén (2025, European Commission)** is the most directly related paper. They study self-reported and revealed inattention across socioeconomic groups (gender, income, education, age) in the euro area using the European Commission Business and Consumer Survey (BCS). Their "revealed attention" index measures how well consumer perceptions match actual inflation outcomes. They find structural differences across groups (e.g. lower income and education → higher inattention) and show that groups with higher inattention also overestimate inflation more.

**Key differences from this paper:**
1. The BCS is a repeated cross-section — Buelens & Lindén cannot observe the same individual updating over time. Their revealed attention is therefore a snapshot of perception accuracy, not a measure of within-person updating behaviour.
2. Their measure conflates *attention* with *bias*: a group that overestimates inflation will look inattentive even if they update just as strongly as other groups, simply because their baseline is off.
3. Our individual fixed effects remove persistent heterogeneity in bias and identify attention purely from within-person dynamics: did *this person* revise more when their own forecast error was larger?

---

## Where This Paper Contributes

The paper fills the intersection of strands 2 and 3, in a way that strand 4 only partially addresses:

| What we do | Why it's new |
|---|---|
| Estimate γ (Kalman gain) separately for demographic groups | No existing paper does this for any survey with the required panel depth |
| Use individual fixed effects to purge persistent bias | Distinguishes attention from the well-known expectation level heterogeneity |
| Apply this to the ECB CES — a long EA panel | Allows the euro area focus; CES respondents stay in for up to ~24 months |
| Include a self-reported attention check (ordered logit) | Allows triangulation between revealed and stated attention |
| Linear-attention model (β₂ + β₃π interaction) | Connects to the Pfäuti/Bracha-Tang result that attention rises with inflation, now at group level |

**The argument in one sentence:** Existing approaches to measuring inflation attention either use aggregate time-series (Pfäuti) or coarse proxies (Google searches, "don't know" responses) that cannot be disaggregated; the CES panel structure allows individual-level Kalman gain estimation with within-person identification, making demographic disaggregation possible for the first time in the euro area context.

---

## Potential Referee Concerns and Responses

**"Buelens & Lindén (2025) already do this."**
Their measure is based on perception accuracy in a cross-section, not on updating dynamics in a panel. Ours isolates updating behavior via individual FE and the forecast error regression. The two concepts are related but distinct: a biased-but-attentive agent looks inattentive in their framework.

**"Is the CES panel long enough? Only ~24 months per respondent."**
The identification is demanding but the sample is large. We have hundreds of thousands of person-waves. The key is within-person variation in the forecast error ($\pi_t - \pi_{t|t-1}$), which is substantial over our sample period given the post-pandemic inflation surge.

**"Why not use US SCE?"**
SCE respondents are surveyed at most 12 times (monthly for one year). The US analysis was abandoned precisely because this provides too few within-person observations per respondent for reliable γ estimation.

---

## Literature Map (Summary)

```
Theoretical foundations
  Sims (2003), Woodford (2001), Mankiw-Reis (2002)
  Maćkowiak-Wiederholt (2009, 2015, 2018), Maćkowiak-Matějka-Wiederholt (2023)
         |
         v
Aggregate attention measurement                Demographic expectations heterogeneity
  Pfäuti (2023, 2025)                            Malmendier-Nagel (2016)
  Bracha-Tang (2025)                             D'Acunto-Malmendier-Weber (2020, 2021)
  Buelens (2025, Google)                         Bryan-Venkatu (2001)
  Korenok et al. (2026)                          de Bruin et al. (2010)
  Link et al. (2024)                             Armantier et al. (2016)
  Braitsch-Mitchell (2022)                       Binder (2017)
         |                                       |
         +---------------+  +-------------------+
                         |  |
                         v  v
              Buelens-Lindén (2025) [closest existing work]
              [cross-section, perception accuracy, no FE]
                         |
                         v
              THIS PAPER: panel-based γ estimation
              with individual FE, ECB CES, EA focus
```
