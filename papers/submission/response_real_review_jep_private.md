# Response to the JoEP reviews: private notes (not for submission)

Blunt, for Adrien only. What each reviewer got right or wrong, what was done for the JHS version (`papers/wellbeing_jhs.tex`), and what was deliberately ignored. The polite, point-by-point version of the changes is `revision_notes_jhs.md`.

## Bottom line

- **Reviewer 1 did the most useful work.** The comment on the bootstrap (point 3) was the important one, and it hurt: once countries are treated as the sampling unit, the headline "wording explains about half of the Gallup–WVS gap in R²" does not survive as a quantitative claim. The country-bootstrap interval of that share is [−222%; 517%], and leaving out one country moves it between 25% (without Switzerland) and 107% (without the US). The earlier versions (PNAS, JoEP) oversold this number, and two reviewers in a row saw it (PNAS referee, then R1). The JHS version now says "about half in the point estimate, very imprecise", which is the honest statement.
- **What survives is less flashy but solid**: (i) the Gallup–WVS contrast across countries (global sample, not the ten countries); (ii) region beats income in the WVS, now robust to GAMs, symmetric samples and weights; (iii) a large level effect of the question (0.7 points, fully explaining the higher WVS levels in rich countries); (iv) a clean, unexpected wording × scale pattern: the ladder tracks GDP much better than satisfaction on 0–10 (R² 0.76 vs 0.23, swap-test p = .018) and not at all on 1–10 (0.33 vs 0.31). Point (iv) is now the most interesting result of the experiment, and neither reviewer saw it as such (R2 noted the numbers but not their implication).
- **Even the ten-country Gallup–WVS R² gap is not significant at the country level** (country-bootstrap CI [−0.04; 0.92]). Ten countries are simply too few for cross-country R² comparisons. This is a design limitation that no rewriting can fix; the paper now says so and leans on the global comparison for the discrepancy itself.
- **The literature R1 pointed to is genuinely relevant, and partly against us.** Helliwell et al. (2010) and Barrington-Leigh (2025) find that in the Gallup World Poll (same respondents, both questions) ladder and satisfaction behave alike (rank correlation 0.92), i.e. survey differences dominate. Lomas et al. (2026) find the opposite in the Global Flourishing Study (r with GDP: 0.58 for the ladder, 0.05 for satisfaction). Missing these papers in the JoEP submission was a real gap, not a reviewer whim: Helliwell et al. had already formulated (and then abandoned) the very hypothesis that the ladder is more income-oriented. The new framing (mixed evidence; our experiment suggests the scale and context matter) is more defensible.

## Reviewer 1

1. **Literature: right, and important.** See above. Integrated in the introduction, §4.5 and §5.2.
2. **Inconsistencies: mostly right, one embarrassing.**
   - Weights (Gallup unweighted, WVS weighted): fair. The answer is that we only have unweighted tabulations; it makes no difference (WHR weighted means: same R² on log GDP, 0.64 vs 0.64; ten-country R² 0.79 vs 0.75; unweighted WVS means: R² 0.24 vs 0.23). Now documented both ways.
   - WVS all country-years vs. Gallup last observation: a fair inconsistency in presentation, irrelevant in substance (WVS last obs.: 0.22 vs 0.23; Gallup all years: 0.61 vs 0.61). Now a dedicated table (Table 4). The reviewer's wording ("last available observation per year") is muddled, but the point stands.
   - Two bootstraps: right, and this is point 3.
   - **"342 country-years (a few with missing GDP are excluded)": that note was simply wrong.** No survey lacks GDP; two surveys did not ask happiness and two did not ask satisfaction, hence 340. Careless note in the submitted version.
   - "Same year" vs. "closest year": right, the table note contradicted the text. Only Saudi Arabia is off (WVS 2003 vs Gallup 2006). Fixed.
3. **Country bootstrap and leave-one-out: right, and decisive.** Done, with a two-stage bootstrap and an exact swap test on top. Consequences above.
4. **Structure / methods scattered: right.** Both sections now open with a full empirical strategy.
5. **SEs in Tables 1–3: right but low stakes.** Bootstrap SEs added to every cell. The differences are large enough that this changes nothing (region significantly better in about half of the cells, better in point estimate in all but one).
6. **§3.6–3.7 not central: right, ignored by choice.** You want to keep them; they are now properly described in the methods. They are the first thing to cut if an editor asks for length. I would not die on this hill: §3.7 (happiest countries) is the weakest section of the paper.
7. **GAMs: reasonable request, empirically a non-issue.** Gradients are essentially linear in log GDP (EDF ≈ 1.3 for mean satisfaction and mean ladder); GAMs do not rescue income vs. region; in the common country-years neither the ladder nor satisfaction flattens at high income. Done in a few lines + Online Resource. The reviewer's specific hypothesis (ladder and satisfaction flatten at different incomes) is rejected.

**Not answered**: nothing substantive. R1's implicit verdict ("does not meet JoEP standards") was fair for the submitted version, mainly because of points 1 and 3.

## Reviewer 2

1. **Refocus the paper on the experiment: rejected, and the new results confirm this was the right call.** After country-level inference, the experiment's cross-country claims are the fragile part of the paper; making them its centerpiece would be building on sand. The robust contributions are the region-vs-income benchmark and the dataset dependence, plus the level effect. The ten-country table remains the bridge. If a JHS reviewer asks the same, answer with the confidence intervals.
2. **Title: R2 is right, you chose to keep it.** "Does Money Buy National Happiness?" reads as causal, and the answer the paper gives is about prediction. I added an explicit "predictive, not causal" sentence in the introduction and toned down the growth conclusions, but expect the same complaint again. A safer alternative, if you change your mind: "How Well Does GDP Predict National Well-Being? It Depends on the Survey and the Question".
3. **Scale results, share specific to ten countries, residual ≠ samples: right on all three.** The R² pattern by scale (0.76 vs 0.23 on 0–10; 0.33 vs 0.31 on 1–10) was in the table and should have been in the abstract; it now is. "Residual = samples" was an overreach, now "unexplained residual (samples, mode, context, timing)".
4. **Leave-one-out, HC3, direct slope difference: right.** HC3 inflates the SEs as expected; the slope difference between ladder and satisfaction is −0.25 with a 95% CI of about [−4.9; 4.3], i.e. uninformative. The claim "both questions yield gradients as steep as Gallup's, the flat WVS gradient is sample-specific" is now only "the point estimates suggest". Another oversold sentence from the submitted version.
- a. **Figure 5 band: right, trivial.** Fixed (clustered).
- b. **Gallup weights:** same as R1.2.
- c. **"Non-linearity" of regions: right, sloppy wording.** Fixed.
- d. **"Which survey to trust": right.** The ladder and life satisfaction are better seen as related but distinct constructs (Nilsson; Padgett; Lomas), which also gives a substantive reading of the 0–10 result. §4.5 rewritten.

## What I would still worry about at JHS

- **Ten countries.** Any reviewer who computes country-level uncertainty will see that the experiment cannot quantify the share of the discrepancy. The paper now says it first, which is the best defense.
- **The 0–10 vs 1–10 interaction is post hoc and not pre-registered** (the OSF registration only says "[For another project] Analyze the effect of wording on the answer to subjective well-being"). It is presented as exploratory; it should be, as the swap-test p = .018 on one of several comparisons would not survive a multiple-testing correction.
- **Consent statement**: Springer requires one for research with human participants; the declarations currently state funding, IRB approval and preregistration only. Add a sentence if consent was collected on the welcome page.
- **Length**: 9,776 words excluding references. If the 10,000 limit includes references (≈ 1,700), more cuts are needed.
