# Preregistration (draft) — Global Flourishing Study, wave 3

To submit through the GFS Registry on OSF (https://www.cos.io/gfs-access-data). Draft prepared on 10 December 2026; to be checked and completed by Adrien (fields marked **[A]**). COS only checks that the form is complete; it is not a peer review.

## 1. Title

Do the Cantril ladder and life satisfaction relate differently to national income? A confirmatory test on wave 3 of the Global Flourishing Study

## 2. Authors

Adrien Fabre (CNRS, CIRED). **[A]** OSF account; co-authors if any.

## 3. Status of the data and prior knowledge (transparency statement)

- I have analyzed waves 1 (2022–2024) and 2 (2024) of the GFS, using the public non-sensitive data, in a working paper on the predictive capacity of GDP per capita for national well-being (code: `code_wellbeing/main.R`, Section 3.6, in https://github.com/bixiou/wellbeing_gdp_region).
- I have **not** accessed wave 3 (2025). The hypotheses below were formed on waves 1–2, and this preregistration is meant to test them out of sample, on a new year of data for the same countries.
- Results on waves 1–2, which motivate the hypotheses (country means with cross-sectional weights, 23 countries): R² of log GDP per capita 0.45 for the ladder vs. 0.04 for life satisfaction in wave 1 (0.24 vs. 0.05 in wave 2); satisfaction − ladder gap of 0.92 points on average in the 12 countries below 30,000 PPP $ vs. 0.08 in the 11 richer ones; slope of the gap on log10 GDP −0.99 (wave 1) and −0.52 (wave 2).

## 4. Research questions

Across countries, is national income (GDP per capita) more closely related to the mean answer to the Cantril ladder than to the mean answer to the life-satisfaction question, when both are asked to the same respondents? Is the gap between the two questions larger in poorer countries?

## 5. Hypotheses (all at the country level, wave 3)

- **H1.** The R² of the regression of the country mean ladder on log10 GDP per capita is larger than the R² of the same regression for life satisfaction.
- **H2.** The country-level gap Q = mean life satisfaction − mean ladder decreases with log10 GDP per capita (negative slope).
- **H3.** The mean gap Q is larger in countries with a GDP per capita below 30,000 PPP $ (constant 2021 international $) than in richer countries.
- **H4** (secondary). In the Shapley (LMG) decomposition of the R² of a regression on log10 GDP and five region dummies (Africa, Asia, Eastern Europe, Latin America, Western, as defined in the working paper), the share attributed to income is larger for the ladder than for life satisfaction.

## 6. Data and variables

- Dataset: GFS wave 3, non-sensitive global data (Center for Open Science), all countries with wave 3 data (expected: the 22 original countries and China).
- Ladder: `WB_TODAY_Y3` (0–10). Life satisfaction: `LIFE_SAT_Y3` (0–10). Happiness: `HAPPY_Y3` (0–10, exploratory). **[A]** check the exact wave 3 variable names in the codebook.
- Weights: wave 3 cross-sectional weights (**[A]** exact name, analogous to `ANNUAL_WEIGHT_C2`).
- Exclusions: answers outside 0–10 (skipped, don't know, refused) are treated as missing. No country is excluded.
- GDP per capita: World Bank WDI, PPP constant 2021 international $, of the median interview year of each country (frozen vintage stored with the code; IMF WEO for missing values, as in the working paper).

## 7. Analyses

- Country means of each question with the cross-sectional weights; one observation per country; OLS on log10 GDP per capita.
- **H1**: statistic R²(ladder) − R²(satisfaction). Test: Monte Carlo randomization test with 100,000 random swaps of the two (centered) country means within countries; one-sided p-value. Also reported: 95% percentile interval from 1,000 country-bootstrap replications.
- **H2**: slope of Q on log10 GDP, HC3 standard error; one-sided test.
- **H3**: difference in mean Q between the two income groups; one-sided Welch t-test across countries, and country-bootstrap interval.
- **H4**: LMG shares for each question; difference of shares with a country-bootstrap interval (descriptive, no test).

## 8. Inference criteria

- Significance level: 5%, one-sided for H1–H3 (directional hypotheses). With three confirmatory hypotheses, I will also report Holm-adjusted p-values and consider a hypothesis supported only if its Holm-adjusted p-value is below 5%.
- H1–H3 are considered replicated if supported; if not, the paper will report that the wave 1–2 pattern did not replicate in wave 3.

## 9. Robustness and exploratory analyses (declared as such)

- Same analyses restricted to respondents interviewed in all three waves (longitudinal weights), and to countries whose survey mode did not change between waves.
- Same analyses for happiness.
- Comparison with the Gallup World Poll and the WVS/EVS in the same countries, as in the working paper.

## 10. Timeline and sharing

Analysis code will be adapted from `code_wellbeing/main.R` (Section 3.6) before accessing wave 3, and shared on OSF/GitHub with the results, as required by the GFS data access agreement (outcomes reporting, code, preprint).
