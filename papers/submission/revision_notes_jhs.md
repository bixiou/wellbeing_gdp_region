# Revision after the review at the Journal of Economic Psychology → Journal of Happiness Studies

Reviews: `real_review_jep.md` (rejection, December 2026). New version: `papers/wellbeing_jhs.tex` + `papers/wellbeing_jhs_esm.tex` ("Online Resource 1"). New analyses: `code_wellbeing/main.R`, Section 3.5. Numbers below are from the final run (1,000 bootstrap replications).

Decisions taken with Adrien: target the Journal of Happiness Studies; keep the structure and the title; no weighted re-tabulation of the Gallup microdata (the weighted World Happiness Report means are used as a check).

## What changed in the substance

The new country-level inference changes the interpretation of the experiment, and the paper now says so plainly:

- **Robust**: the effect of the question on levels (Gallup's question yields answers about 0.7 points lower than the WVS question, which accounts for the higher level of WVS answers in high-income countries); the Gallup–WVS contrast in predictive capacity, which does not depend on the samples of country-years (all years vs. last observation), on weights, or on functional form; and the region advantage in the WVS, which survives flexible (GAM) income gradients.
- **Fragile**: the effect of the question on the cross-country R². It comes entirely from the 0–10 scale (ladder vs. satisfaction: R² of 0.76 vs. 0.23, randomization-test p ≈ .02), with no difference on the 1–10 scale (0.33 vs. 0.31). Pooling scales, the difference is not significant once countries are resampled. The "share of the Gallup–WVS R² gap due to wording" (56% in the point estimate) is not pinned down: depending on which country is left out, it ranges from 25% to 107%, and the country-bootstrap interval is very wide. The paper now presents it as "about half in the point estimate, imprecise", and calls the remainder an unexplained residual (samples, mode, context, timing), not "samples".
- **Uninformative**: the comparison of income gradients (slopes) across questions: with ten countries, the difference between the ladder and satisfaction slopes has a 95% CI of roughly ±4.5 points. The claim that "the flatter WVS gradient is specific to its samples" is now stated as what the point estimates suggest, not as a finding.
- **Literature**: the four papers suggested by Reviewer 1 place the result in a mixed body of evidence. In the Gallup World Poll (same respondents, 2007–2010), the two questions behave similarly (Helliwell et al. 2010; Barrington-Leigh 2025); in the Global Flourishing Study, the ladder correlates with GDP (0.58) but life satisfaction does not (0.05) (Lomas et al. 2026). The present experiment sits in between and suggests that the scale and context matter.

## Reviewer 1

| # | Comment | Response |
|---|---|---|
| 1 | Literature comparing ladder and life satisfaction for the same respondents | Read the four papers; cited in the introduction (gap: no randomized comparison crossing question and scale), §3.4 (Helliwell's Latin American "boost"), §3.7, §4.5 (distinct constructs: Nilsson, Padgett, Lomas) and §5.2 (synthesis: Gallup World Poll vs. Global Flourishing Study vs. this experiment). Contribution restated accordingly. |
| 2a | Weights for WVS and the experiment but not Gallup | §2.2 explains that only unweighted tabulations of the Gallup microdata are available; check against the weighted WHR means (same country-years: correlation 0.993, same R² on log GDP, 0.64 vs. 0.64); ten-country results with WHR means (R² 0.79 vs. 0.75; share due to wording 52% vs. 56%); symmetric check with unweighted WVS means (R² 0.24 vs. 0.23). |
| 2b | WVS multiple observations per country, Gallup last observation | §3.1 justifies the choices (WVS: one survey every ~5 years; Gallup: annual, pooling would weight countries by their number of waves); new Table 5 reports both datasets with both samples, with country-bootstrap CIs: results unchanged. |
| 2c | Country bootstrap in §3.1 vs. respondent bootstrap in Table 5 | Table 6 (former Table 5) reports both, plus a two-stage bootstrap; all the uncertainty of the ten-country comparison is in the new Table 7 (respondents / countries / both). |
| 2d–e | 342 vs. 340 observations; "missing GDP" | Clarified in §2.1: 342 surveys; no survey lacks GDP (the previous note was wrong); two surveys did not ask happiness and two did not ask satisfaction, hence 340 per indicator (338 for Happy + Satisfied). Table notes corrected. |
| 2f | Same year vs. closest year | §4.1: 9 of 10 countries matched the same year; Saudi Arabia: WVS 2003, Gallup 2006 (closest available). Table note corrected. |
| 3 | Country-level bootstrap; sensitivity to each country | Done: country bootstrap, two-stage bootstrap, leave-one-country-out table (Online Resource 1, Table A10), exact randomization test. The results are discussed in §4.3 and change the interpretation (see above). |
| 4 | Structure: methods not covering all analyses | §3.1 now describes every analysis of Section 3 (variance explained, out-of-sample, functional form, samples, inference, robustness, correlates with their definitions, within-country). New §4.1 "Empirical strategy" for Section 4 (matching, regressions, share due to wording, level decomposition, inference). Results sections no longer introduce methods. |
| 5 | Uncertainty in Tables 1–3 | Bootstrap standard errors (countries resampled, income groups recomputed) in every cell of Tables 1, 2 and 4 (and of the Gallup R² table in Online Resource 1). New statistic: share of cells where region is better by more than 1.96 s.e. |
| 6 | §3.6–3.7 not central; variables undefined | Kept (structure unchanged, at Adrien's request) but the variables, including the exact wording of perceived freedom of choice, are defined in §3.1; §3.7 shortened. If JHS asks for cuts, these sections are the first candidates for the Online Resource. |
| 7 | Functional form (GAM) | New GAM analysis (§3.1, §3.3, §3.5, §4.2; Online Resource 1, Table A4 and Figure A9). The gradients are close to linear (EDF ≈ 1.3 for mean satisfaction and the mean ladder); GAMs raise the R² of happiness indicators slightly but region remains the better out-of-sample predictor for all eight WVS indicators; in the same country-years, neither the Gallup nor the WVS gradient flattens at high incomes, and the WVS gradient is flatter throughout. |

## Reviewer 2

| # | Comment | Response |
|---|---|---|
| 1 | Refocus on the experiment | Not followed, by choice (structure kept). The ten-country comparison is the bridge between the two parts, and the high-income limitation is stated in the abstract, §4.3 and §5.2. |
| 2 | Title suggests causality; temper growth conclusions | Title kept (Adrien's choice), but the introduction now states that the question is predictive, not causal; the conclusion no longer says that "growth is neither necessary nor sufficient" and stresses that cross-sectional evidence does not show that growth is ineffective. |
| 3 | Scale results; share due to wording specific to the ten countries; residual not only samples | All three in the abstract and §4.3; the residual is described as unexplained (composition, mode, context, translation, timing) throughout. |
| 4 | Sensitivity to countries; HC3; direct estimate of slope difference | HC3 in Table 6; leave-one-out table; direct estimate of the difference between pooled slopes with HC3 CI (−0.25, 95% CI ≈ [−4.9; 4.3]). |
| a | Figure 5 band | Band now based on country-clustered standard errors. |
| b | Gallup unweighted | See R1.2a. |
| c | "Non-linearity" of regions | Rephrased in §2.3: region dummies let the fitted mean vary freely across regions. |
| d | Trust/"closer to the truth" | §4.5 retitled "Sample representativeness and what each question measures"; new paragraph: ladder and life satisfaction as related but distinct concepts (Nilsson; Padgett; Lomas); "closer to the truth" removed. |

## Also changed

- Pre-registration (osf.io/7mzn4, 15 April 2025) only announces "[For another project] Analyze the effect of wording on the answer to subjective well-being": the paper now says that the level effects are confirmatory in a broad sense and the cross-country analyses exploratory (also listed as a limitation).
- "Region better in 88% of specifications" is now described as descriptive (correlated estimates), with the range by indicator (77%–99%).
- Journal format (JHS / Springer Nature, to be checked by Adrien, see `TODO.md` §10): abstract ≤ 250 words, six keywords, APA-style references (apacite), Statements and Declarations before the references, ESM as "Online Resource 1", captions above tables, double spacing and line numbers. An anonymized version can be compiled with `\def\forceblind{}`.

## Length (limit: 10,000 words)

Text ≈ 8,400 words (texcount-like count, excluding abstract, references and declarations); with captions, table notes and table contents: 10,375. The cuts made on 7 December (to 9,776 words including tables) were reverted on 10 December, as the limit applies to the text: the earlier estimate of ≈ 11,600 words was a rough count from the PDF that included table numbers and captions.

## Round of 14 December 2026 (Adrien's inline comments)

- New structure of Section 4: GFS first (same respondents, both questions), then the randomized experiment (simplified; details in Online Resource 1), then a pooled model of country means combining Gallup, WVS, GFS and the new survey (Table 7), then representativeness.
- Pooled model (country and item fixed effects, log GDP interacted with question, scale and survey; country-clustered SEs, country bootstrap): life evaluation × log GDP = 0.96 (p < .001), scale −0.07 and WVS 0.10 (n.s.); implied Gallup − WVS gradient difference 0.94 (observed 0.95), 102% due to the question [58%; 190%]. Without the GFS, the attribution flips to the survey (−20% / 112%), and the Gallup World Poll evidence (Barrington-Leigh 2025) goes against the GFS: the conclusion is "the question accounts for a substantial part, shares uncertain".
- Correlates extended to all WVS indicators and to Gallup: freedom of choice contributes 9–42 points of explained variance across WVS indicators (Shapley), but only 13 for Gallup's mean life evaluation (income 32, region 29).
- Gallup rankings: Denmark (22 of the cells), Finland (21), Netherlands (20) most often at the top; Liberia 2019 has the highest share answering 10.
- Length: 7,958 words of text (texcount), abstract 246 words.
