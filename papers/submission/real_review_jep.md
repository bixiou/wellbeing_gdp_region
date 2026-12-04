Reviewer #1: The paper compares GDP per capita and world region as predictors of national well-being using the World/European Values Surveys and the Gallup World Poll, finding that their predictive power differs between these datasets. To investigate this discrepancy, the author randomizes question wording and response scales in an online survey of 11,000 respondents across ten countries.

The research question is relevant, and the data is impressive. However, the limited engagement with the relevant literature and the methodological inconsistencies raise concerns about whether the paper meets the standards of the Journal of Economic Psychology. In the following lines, I outline my main concerns:

1. The paper overlooks a relevant literature comparing the Cantril ladder and life satisfaction questions administered to the same respondents. These comparisons help assess whether differences between the measures reflect question wording or differences in sample composition. This literature also addresses the relationship of different well-being measures with GDP/world region. In fact, this literature even uses similar datasets to the ones employed here (e.g., Gallup world poll). The author should engage with these studies, explaining how his results relate to the existing body of evidence and clearly outlining the paper's contribution. These are some examples of such papers:

- Helliwell, J. F., Barrington-Leigh, C. P., Harris, A., & Huang, H. (2010). International evidence on the social context of well-being. In E. Diener, J. F. Helliwell, & D. Kahneman (Eds.), International differences in well-being (pp. 291-327). Oxford University Press.

- Lomas, T., Koga, H. K., Padgett, R. N., Pawelski, J. O., Kim, E. S., Makridis, C. A., Gundersen, C., Bradshaw, M., Le Pertel, N., Shiba, K., Felton, C., Helliwell, J. F., Johnson, B. R., & VanderWeele, T. J. (2026). Exploring associations of three evaluative subjective wellbeing measures (Cantril's ladder, life satisfaction, happiness) with 15 childhood and demographic factors across 22 countries. Scientific Reports, 16, 8025.

- Padgett, R. N., Felton, C., Case, B., Lomas, T., Johnson, B., & VanderWeele, T. (2026). Life satisfaction is more strongly correlated with flourishing than Cantril's ladder. Applied Research in Quality of Life, 21, 3337-3348.

- Barrington-Leigh, C. P. (2025). Are international happiness rankings reliable? arXiv.


2. The paper contains methodological inconsistencies: some approaches and descriptions differ across sections or contradict information provided elsewhere in the text. For instance:

- The analyses use weights for the WVS and the survey data collected by the author, but not for the Gallup data.

- In the WVS analyses, the author uses multiple observations per country, whereas the Gallup sample is restricted to the last available observation per year.

- The bootstrap outlined in Section 3.1 resamples countries, retaining all available years for each sampled country, whereas the confidence intervals for R2 in Table 5 are estimated using a respondent-level bootstrap.

- The WVS data description reports 342 country-year observations. Section 2.3 describes a GDP imputation procedure, which suggests that missing GDP should not reduce the sample. However, the notes to Table 1 state "342 country-years (a few with missing GDP are excluded)". The author needs to clarify whether some countries were excluded or not and the exact number of observations excluded.

- Table 1 reports 342 country-year observations, whereas Table 3 uses 340. No further information on this sample discrepancy is available.

- The note in Table 5 states that the WVS and Gallup observations are from the same year. However, Section 4.2 describes the matching procedure as using "the same year (or the closest year, at most three years apart)". This needs clarification.

3. I find the bootstrapping issue outlines in the previous comment particularly relevant. The relationship of interest in Section 4.2 (and in the manuscript more broadly) is a between-country relationship (GDP or region and country-average happiness). Yet the authors chose to resample within countries, leaving out between-country variation when quantifying uncertainty in this relationship. The author should (1) replicate these results using a country-level bootstrap and (2) assess their sensitivity to individual countries. For instance, excluding Japan lowers the estimated share of the Gallup-WVS gap explained by wording from 56% to 38% (section 4.2). How do the results change when each country is excluded from the sample?

4. I found the paper's overall structure somewhat confusing and often had to move back and forth between sections. This partly reflects an empirical strategy section that does not explain all the analyses performed in the paper. For example, the analyses in Sections 3.6 and 3.7 lack a corresponding methods description, while Section 4 sometimes introduces methods alongside the results, as in pages 20 and 22.

5. Tables 1-3 should report measures of uncertainty for the estimates (SE in parentheses or confidence intervals). Without this information, it is difficult to check the precision of the estimates or whether differences between them are statistically significant.

6. Sections 3.6 and 3.7 are not central to the paper. Section 3.6 also includes variables, such as perceived freedom of choice and control, that are not described in sufficient detail (see also point 4). The author should either expand the methods section to explain how these variables were measured and how the analyses were ran or remove these sections.

7. Differences in the predictive power of GDP and world region could also reflect functional form misspecification. For instance, the relationship between GDP and Cantril ladder responses may flatten at different income levels than the relationship between GDP and life satisfaction. A useful extension would be to use generalized additive models (GAMs), allowing the relationship between GDP and each well-being measure to vary flexibly.



Reviewer #2: The paper asks how well GDP per capita predicts national well-being and why the answer differs between the World Values Survey (WVS) and the Gallup World Poll. The author finds that broad world regions generally explain more variation than GDP in WVS, while GDP performs at least as well as region for the Cantril ladder in Gallup. A randomized survey experiment in ten high-income countries varies the question format (and response scale). The experiment finds a clear difference in average scores and reproduces part of the difference in GDP's predictive power observed in those ten countries.

My overall assessment is cautiously positive. The experiment is the clearest original contribution. I found it particularly interesting that the Cantril ladder and the life-satisfaction question can yield different patterns across countries even when administered in the same survey. The descriptive comparison provides useful context, although its length and level of detail seem disproportionate to what it adds. I think the paper would be stronger if it were organized around the experiment and more careful about the scope of its conclusions.

Main issues

1. I think the paper would strongly benefit if it focused more on the experiment. I would retain a short global comparison to establish the discrepancy between GWP (Cantril) and WVS (satisfaction) and move much of the GDP-versus-region analysis to the appendix. The comparison for the ten experimental countries, already in Table 5, could then become the bridge to the experiment. This would also clarify an important limit. The gap in average scores is largest in poorer countries, while the experiment covers only high-income countries. As the author acknowledges, this limits what the experiment can tell us about the worldwide discrepancy between the two surveys.

2. I would reconsider the title. "Does Money Buy National Happiness?" suggests a causal question about whether rising incomes make people happier. The main analysis examines how well GDP per capita predicts differences in reported well-being across countries. Table 5 illustrates why this distinction matters. When the response scales are pooled, the Cantril ladder and the life-satisfaction question yield similar estimated income gradients alongside quite different R2 values. I suggest revising the title to emphasize the predictive question and the comparison between the two survey measures. I would also temper the conclusions about economic growth, given that the main evidence comes from comparisons across countries.

3. In Table 5, the ladder and life-satisfaction R² values differ substantially on the 0-10 scale (.76 versus .23) and are close on the 1-10 scale (.33 versus .31). I would discuss this more explicitly and also report the uncertainty around these differences. Currently, the results about scales are not mentioned in the abstract. The estimate that wording explains about half of the gap is best presented as specific to these ten countries. I would also describe the remainder as an unexplained residual in the abstract. Differences in sample composition are one possible explanation, alongside survey mode, questionnaire context, timing, and potentially other factors.

4. Show how sensitive Table 5 is to individual countries and the choice of standard errors. The respondent bootstrap quantifies uncertainty conditional on the ten countries. A leave-one-country-out analysis for the slopes and the share of the R² gap attributed to wording would show how much those results depend on country composition. I would also report HC3 standard errors (which is better suited for small numbers of observations). This might lead to larger standard errors. A direct estimate and interval for the difference between the pooled slopes would help assess how much the data tell us about their similarity.

Minor issues

a) Figure 5 appears to use the default OLS confidence band, while the standard error reported in the text is clustered by country. Please use a band that also accounts for clustering.
b) Please explain why the Gallup country means are unweighted when the WVS means use survey weights. If the Gallup weights are available, it would be useful to check whether they materially affect the matched comparison.
c) In Section 2.3, I would say that the region dummies allow the fitted mean to vary across regions. The reference to nonlinearity is confusing because the regions are conceptually unordered.
d) In the discussion of which survey to "trust" or which is "closer to the truth," I would distinguish sample representativeness from what each question elicits. Both are relevant to the comparability of the estimates. I would avoid giving the impression that Cantril and satisfaction questions differ only in wording and one might trust one kind of wording more than the other. Cantril and life satisfaction might also be seen as two related, but distinct concepts of wellbeing.
 