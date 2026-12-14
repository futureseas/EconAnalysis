<!-- Mirror of Google Doc "c4_aggregate_harvest" (1Rec9xItLhY3l_atrhFOrmhlH88CDf42QvOGPKHCjWN4).
     Revision: AHj4eMRgYUX1D1uDBxNJuElWfx_t2GeB3p-mdcYCR_IgyRaqLbkZqulX0mefxI75p8DAkAciAikXF1fzuZfK1LfW4PktaGl9IK_bYJ7niu9J
     Do not edit here: edit the Google Doc and re-sync. -->

# Climate-driven species distributions, participation and aggregate harvest: projections for a CPS fleet segment

November 2026

NOTES: Bait not well represented in PacFIN. See if C4 use bait

SDM is more an habitat model – Try OOS with SDM from the papers.

Focus the paper about the margins of participation and landings, rather than actual values. The message for people who want to predict into the future 

See [Scenario layout.indd](https://www.pcouncil.org/documents/scenarios-for-west-coast-fisheries-climate-and-communities-initiative/) if scenarios can be included here as another column

Wind projections might be included too.

# 1. Introduction

Previous work estimated three building blocks for the U.S. West Coast coastal pelagic species (CPS) fleet: (i) species distribution models (SDMs) that map daily habitat suitability near each port for market squid, Pacific sardine, northern anchovy and other species [ref]; (ii) a nested-logit discrete choice model (DCM) of the daily decision to participate and, if so, in which port and for which species (Quezada-Escalona et al. 2026); and (iii) Bayesian landings models of monthly vessel landings conditional on fishing (Quezada-Escalona et al. 2025). Each model takes SDM output as an input, but they have not been combined. 

This article connects them to answer one question: how much does climate-driven change in species availability change the aggregate harvest of a fleet segment once vessels are allowed to re-allocate effort across species and ports? We apply the linked models to the “Southern CCS industrial squid-specialist” fleet segment, formed by 46 vessels that participate in Los Angeles, Monterey, Santa Barbara, San Francisco and Morro Bay areas, comparing current SDMs (2000–2019) with SDMs projected for 2070–2090 under three downscaled earth-system models (GFDL, IPSL, HADL) [forcing scenario??? These are the ones that were retrieved from Barb’s folder]. We use the published specifications, re-estimated for forecasting as described below. Full methods are in the cited papers; here we describe only how the models are linked and how well they reproduce observed landings.

The paper proceeds as follows.{--….--}{++ Section 2 describes how the three models are linked, from daily participation choices to monthly activity and from monthly activity to landings. Section 3 tests how well the linked models reproduce the segment's observed landings, in and out of sample. It then projects effort and harvest under the three climate models and decomposes the change in harvest into a participation margin and a landings margin. Section 4 discusses caveats and next steps, and Section 5 concludes.++}

# 2. Methods

Methods for each block are in the cited papers; here we describe only how they are linked and how well the linked models reproduce observed landings. 

## 2.1 Participation (all species). 

For each vessel *v* and day *d* we compute the nested-logit probabilities $[equation]$ of each of the 15 “Southern CCS industrial squid-specialist” alternatives *j* (14 port–species pairs plus no participation). We write *j = (p, s)* when port and species need to be distinguished. We use a version of the published participation model re-estimated for forecasting: it drops the lagged-choice (state-dependence) terms, which cannot be simulated decades ahead, and uses the SDMs employed here. Our implementation of its choice probabilities reproduces the estimated log-likelihood to within 0.5 log-points. Because the DCM chooses among species, every alternative responds to every SDM: a decline in squid availability can shift effort toward anchovy. 

Only the SDM-based availability (30-day lagged moving average for Market squid, northern anchovy, Pacific sardine and Chub mackerel) differs across scenarios. All other covariates (prices, wind, distances, unemployment and the missing-data indicators) are drawn by sample enumeration. For each predicted day, we draw five days on which the same vessel was observed in the same calendar month in 2013–2017, compute the choice probabilities with each drawn day's covariates and the scenario's SDM, and average the five. The same draws are used in every scenario, so only the SDMs differ. In the DCM, a missing distance to the catch area or a missing availability measure is set to zero and flagged by a dummy (d_d: distance missing; d_cd: availability and distance missing), so these indicators shift the utility of an alternative whenever its covariates are imputed.[^1] Covariates are drawn jointly, as complete observed days, so an imputed zero always comes with its indicator; only the SDM-based availability, which is never missing, is replaced, as in estimation.

The DCM estimation data contain only a subset of each vessel's days (about 110–170 per year), and the logit describes choices on those days. To keep predictions on the same basis, each calendar day is weighted by an exposure factor $[equation]$, the share of days in month *m* on which vessel *v* appears in the choice data (e.g., 12 of 31 days gives 0.39). Expected fishing days are:

$[equation]$.

The factor is identical across scenarios, so it affects levels but not the projected changes.

The exposure factor is specific to each vessel and calendar month, so it also fixes the historical fishing season (most sampled days fall in June–November). Projections therefore capture reallocation across species and ports within the current season, but not shifts of effort into months that were rarely fished, even if future SDMs make those months more favorable.

## 2.2 From daily choices to monthly activity

The landings models predict a vessel’s landings of a species in a port-month, given that it landed there that month. The daily logit therefore has to be mapped into monthly activity. We compared three rules:

  1. Probabilistic: $[equation]$;
  1. Threshold: a month is active if $[equation]$;
  1. Intensity: expected active vessel-months are $[equation]$, where $[equation]$ is the observed number of fishing days per active vessel-port-month for species *s* in the DCM data: 6.5 for market squid, 6.2 for northern anchovy, 2.6 for Pacific sardine. The ratio is computed for each vessel, alternative and month; in practice it lies between 0 and 1 (99th percentile 0.68 for squid), so it acts as the expected fraction of a typical active month.

Rule A assumes independence across days. Fishing days are persistent, so it more than doubles the number of active vessel-port-months (3,472 predicted vs 1,399 observed for market squid in 2013–2017). Rule B discards the many months with less than one expected day and predicts essentially no sardine. Rule C reproduces both the fishing days and the active vessel-months and is our main specification:

$[equation]$

The 1,399 active vessel-port-months for market squid in the DCM data match the 1,409 in the landings data for the same segment and years, which supports defining activity at the vessel-port-month level.

## 2.3 Landings 

Expected landings in an active month, $[equation]$, come from the published landings models for market squid, Pacific sardine and northern anchovy, evaluated at each scenario's monthly SDMs near each port, holding prices at their mean. Because these models predict log landings, we convert predictions back to tons with a standard correction for this retransformation (Duan's smearing factor). 

The landings models include port-by-fleet-segment random effects. Where the Southern CCS industrial squid specialist segment has its own estimated effect at a port (market squid: Los Angeles, Monterey and Santa Barbara; Pacific sardine: Los Angeles and Monterey), we use it. Otherwise we use the population-level coefficients, i.e., the average response across the port–segment combinations in the estimation sample. This applies to all northern anchovy predictions, since the anchovy model was estimated only on the “PNW sardine specialist” and “Southern CCS forage fish diverse” segments, and to market squid landed in San Francisco and Morro Bay (about 6% of projected squid harvest). Chub mackerel and the tunas have no landings model; for them we report effort only.

## 2.4 Runs 

We run the linked models five times. A validation run uses historical SDMs (2000–2019) with the observed sardine closures and prices, so that predictions can be compared with observed landings under the conditions that actually prevailed. This tests the assumptions used to link the participation and landings models before they are applied to future SDMs.

The current baseline uses the same historical SDMs but keeps the sardine fishery open and prices at their mean. The three projections (GFDL, IPSL, HADL) use 2070–2090 SDMs under the same assumptions as the baseline. Because only the SDMs differ between the baseline and the projections, the difference measures the effect of climate-driven changes in species distributions.

# 3. Results

## 3.1 How well do the linked models predict observed landings?

Within the DCM sample (2013–2017), predicted fishing days match observed days closely: market squid 9,062 vs 9,048; northern anchovy 932 vs 936; yellowfin tuna 106 vs 105; chub mackerel 474 vs 425; Pacific sardine 197 vs 272. Bluefin tuna is over-predicted (99 vs 52) because the validation run ignores the 2014 and 2017 bluefin closures.

Table 1 compares predicted and observed aggregate “Southern CCS industrial squid specialist” landings. The participation model is out of sample (OOS) in 2000–2012 and 2018–2019. The landings models were estimated on 2000–2019, so the OOS test applies to the participation block and to the way the blocks are linked, not to the landings coefficients Validation against observed landings is limited to market squid and Pacific sardine, the only species for which segment-level landings are available in the landings data. Northern anchovy projections, the largest in relative terms, therefore rest on effort validated only in sample (2013–2017) and on landings coefficients estimated for other segments.

Table 1. Observed vs predicted “Southern CCS industrial squid-specialist” landings (thousand t/yr; ratio predicted/observed in parentheses).

|  | MSQD in-sample | MSQD OOS | PSDN in-sample | PSDN OOS |
| --- | --- | --- | --- | --- |
| Years | 2013–17 | 2000–12, 2018–19 | 2013–15 | 2000–12 |
| Observed mean | 43.3 | 34.9 | 3.4 | 24.7 |
| Rule C (main) | 62.2 (1.44) | 49.6 (1.42) | 4.2 (1.24) | 6.4 (0.26) |
| Rule A (probabilistic) | 148.4 (3.43) | 123.7 (3.54) | 9.0 (2.65) | 13.5 (0.55) |
| Rule B (threshold) | 111.6 (2.58) | 92.1 (2.64) | 1.0 (0.31) | 1.8 (0.07) |
| Corr. of annual series (C) | 0.25 | −0.45 | 0.90 | 0.36 |

*Notes:* PSDN landings data end in 2015, when the fishery closed. OOS = years outside the DCM estimation sample.

Three findings stand out. First,with rule C the linked models over-predict the level of market squid landings by about 40%, both in and out of sample. This is largely because the landings model itself over-predicts this segment’s landings in sample (about 1.3 times). Second, they do not reproduce year-to-year variation. Third, Pacific sardine is under-predicted before 2013 (ratio 0.26). In the 2000s the segment fished sardine much more than in 2013–2017, and the DCM fixes preferences and fleet composition at their 2013–2017 values. Both failures share a cause: SDMs measure habitat suitability rather than abundance, so neither the squid collapse nor the earlier high-sardine period shows up in them. Projections should therefore be read as changes in 20-year means, not as annual forecasts.

![figure](inline-object)

*Observed and predicted (rule C) annual* *“Southern CCS industrial squid-specialist”* *landings. The shaded band is the DCM estimation sample; other years are out of sample for the participation model.*

## 3.2 Projected change in effort and harvest

Total effort is almost unchanged (−1% to −4%), but its composition shifts. Projected SDMs lose squid and sardine habitat near Los Angeles (squid suitability at LAA falls from 0.44 to 0.32–0.38; sardine from 0.22 to 0.08–0.14). Squid habitat at Monterey, San Francisco and Morro Bay holds steady or improves slightly, and anchovy improves at the central-coast ports. Vessels respond by moving days out of sardine and southern squid into anchovy, mainly at Monterey (Fig. 2). Squid harvest changes by +2% to −9% depending on the ESM. Sardine harvest falls by 22–45%, even with the fishery assumed open. Anchovy roughly doubles, but from a small base, so it offsets only a fraction of the sardine loss. Aggregate CPS harvest is flat under GFDL and falls by 8–12% under IPSL and HADL.

Table 2. “Southern CCS industrial squid-specialist” effort and harvest, current (2000–19) vs 2070–90 (rule C; % change vs current).

|  | Current | GFDL | IPSL | HADL |
| --- | --- | --- | --- | --- |
| *Fishing days / yr* |  |  |  |  |
| MSQD | 1,688 | 1,598 (−5%) | 1,519 (−10%) | 1,456 (−14%) |
| NANC | 192 | 301 (+57%) | 391 (+103%) | 385 (+100%) |
| PSDN | 90 | 60 (−34%) | 47 (−48%) | 43 (−52%) |
| CMCK | 92 | 81 (−12%) | 81 (−12%) | 86 (−7%) |
| Tunas (YTNA + BTNA) | 42 | 44 (+4%) | 44 (+5%) | 46 (+9%) |
| All species | 2,104 | 2,084 (−1%) | 2,082 (−1%) | 2,016 (−4%) |
| *Harvest, thousand t / yr* |  |  |  |  |
| Market squid | 53.7 | 54.9 (+2%) | 50.5 (−6%) | 48.9 (−9%) |
| Northern anchovy | 0.9 | 1.5 (+67%) | 2.0 (+123%) | 2.0 (+120%) |
| Pacific sardine | 7.1 | 5.5 (−22%) | 4.7 (−34%) | 3.9 (−45%) |
| Total (three species) | 61.7 | 61.9 (+0.4%) | 57.2 (−7.3%) | 54.8 (−11.2%) |

![figure](inline-object)

*Projected harvest by port and species (rule C).*

Table 3. Decomposition of the change in harvest (% of current harvest).

| Species | Climate model | Participation | Landings / active month | Interaction | Total |
| --- | --- | --- | --- | --- | --- |
| MSQD | GFDL | −4.5 | +10.6 | −3.0 | +3.0 |
|  | IPSL | −9.0 | +7.9 | −4.5 | −5.6 |
|  | HADL | −12.9 | +11.4 | −7.1 | −8.5 |
| NANC | GFDL | +53.2 | +6.4 | +7.6 | +67.1 |
|  | IPSL | +95.1 | +10.8 | +18.1 | +124.0 |
|  | HADL | +92.2 | +10.7 | +17.4 | +120.3 |
| PSDN | GFDL | −28.2 | +4.0 | +3.2 | −21.1 |
|  | IPSL | −45.9 | +16.1 | −3.3 | −33.0 |
|  | HADL | −52.7 | +14.7 | −6.0 | −44.0 |

*Notes:* the decomposition uses vessel × port × calendar-month climatologies of expected active months and landings, so totals differ slightly from Table 2. Each term is summed over vessel × port × calendar-month cells, with P = expected active months and Q = expected landings per active month: participation = ΔP·Q₀, landings per active month = P₀·ΔQ, interaction = ΔP·ΔQ; the three add up to the total change.

The decomposition shows that the participation margin drives the projections. For squid, it works against the landings margin: wherever a vessel still fishes, the future SDMs raise expected landings per active month by 8–11%, but vessels choose squid less often, mostly at LAA, and the two effects largely cancel. A landings-only projection that held participation at its current pattern would have predicted a squid increase under all three ESMs. The sardine decline and the anchovy increase are almost entirely participation effects.

# 4. Caveats and next steps

1. *Fixed fleet and preferences.* The 46 vessels, their 2013–2017 preferences, prices and non-SDM covariates are held fixed. There is no price feedback, entry or exit, or quota (the sardine fishery is assumed open in all projection runs). The pre-2013 sardine validation shows how far behavior can drift.
1. *Interannual dynamics.* SDMs explain little of the year-to-year variation in aggregate landings (e.g., the 2015–2019 squid decline). Results are statements about 20-year means.
1. *Coverage.* NANC landings for “Southern CCS industrial squid-specialist” rely on population-level effects of a model estimated on other clusters. CMCK and the tunas enter only through effort. Results use posterior means; the ESM spread is the only uncertainty reported here.
1. {++Live bait.++}{++ Live bait is not well represented in PacFIN, because it is reported in CDFW live-bait logbooks rather than on fish tickets. In these logbooks (2000–2018), market squid accounts for only 128 t in total, so the omission does not affect the squid results. Live-bait catch is mostly Pacific sardine and northern anchovy, and 86% of it is taken in the San Diego area, which is not among the segment's alternatives. Most of the rest is taken in the Los Angeles area. The logbooks do not identify vessels, but Quezada et al. (2024) find that bait is a relevant source of revenue only for Pacific Northwest fleet segments, and not for the “Southern CCS industrial squid-specialist” segment.++}
1. *Extension.* The same code runs for Clusters 5–7 by swapping the DCM and its alternatives. Pooling clusters would give fleet-wide harvest and allow quota constraints to be imposed.
1. SDM might not 

# 5. Conclusions

Linking species distribution models with a participation model and landings models shows that the participation margin is central to how climate change affects fishery output. For the Southern CCS industrial squid specialist segment, future SDMs raise expected market squid landings per active month by 8–11%. However, vessels choose squid less often, especially in Los Angeles. Projected squid harvest therefore changes by only +2% to -9%, whereas a landings-only projection would have predicted an increase under all three climate models. Total fishing effort hardly changes, but its composition shifts: vessels move out of Pacific sardine and southern squid into northern anchovy, mainly at Monterey. Aggregate harvest of the three species is stable under GFDL and falls by 7–11% under IPSL and HADL.

The validation qualifies how these results should be read. The linked models capture the effort of the segment well in sample, but over-predict the level of market squid landings by about 40%, miss year-to-year variation, and under-predict Pacific sardine landings before 2013. The projections are therefore best read as relative changes in 20-year means, conditional on current fleet behavior. The sardine decline in particular could be overstated if sardine biomass recovers.

Next steps are to extend the analysis to the other fleet segments.

# References 

[^1]:  Plugging average covariates into the logit would under-predict rarely chosen alternatives: choice probabilities are convex in utility, so the probability evaluated at average conditions is lower than the average probability across actual days (Jensen's inequality). With averaged covariates, predicted 2013–2017 sardine days were 45 versus 272 observed; with sample enumeration, 197.

---

## Comments in the Google Doc

- **Felipe Javier Quezada Escalona** [OPEN] on "connects": not sure about this verb
- **Felipe Javier Quezada Escalona** [OPEN] on "Live bait.": PacFIN check still pending: the fish tickets record bait sales with product use code "B", so we could measure the share of C4 landings sold as bait (and compare clusters). I lost access to PacFIN.
- **Felipe Javier Quezada Escalona** [RESOLVED] on "Expected landings in an active month": Check the rule we use in CJFAS to say a month was active... Might affect previous equation
  - **Felipe Javier Quezada Escalona**: 
- **Felipe Javier Quezada Escalona** [OPEN] on "entry or exit,": I remember trying to explore this but all the vessel where active every season during the sample period
- **Felipe Javier Quezada Escalona** [OPEN] on "Projected SDMs lose squid and sardine habitat near Los Angeles (squid suitability at LAA falls from 0.44 to 0.32–0.38; sardine from 0.22 to 0.08–0.14). Squid habitat at Monterey, San Francisco and Morro Bay holds steady or improves slightly, and anchovy improves at the central-coast ports.": A figure would be nice to show this
- **Felipe Javier Quezada Escalona** [OPEN] on "wind": Check this
- **Felipe Javier Quezada Escalona** [RESOLVED] on "The squid collapse of 2015–2019 is absent.": Explain why
  - **Felipe Javier Quezada Escalona**: 
- **Felipe Javier Quezada Escalona** [RESOLVED] on "published parameters": Actually not true... I reestimate the models using other SDMs that are compatible with future projections
  - **Felipe Javier Quezada Escalona**: 
- **Felipe Javier Quezada Escalona** [OPEN] on "Next steps are to extend the analysis to the other fleet segments.": Not sure if worthy... We don't have all the fleet in the DCM papers... just from 4 to 8?... we are missing 1 to 3. However, cluster 4 most important in landings quantity, and 4 to 8 I think cover a lot of the landings
- **Felipe Javier Quezada Escalona** [RESOLVED] on "d_d: distance missing; d_cd: availability and distance missing), so these indicators shift the utility of an alternative whenever its covariates are imputed": Mmm actually maybe only activate them when no availability or distance observed?
  - **Felipe Javier Quezada Escalona**: 
