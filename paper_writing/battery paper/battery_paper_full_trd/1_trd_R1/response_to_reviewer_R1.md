# TRD-D-26-04361: Response to Reviewers, Round 1 (Revision Plan)

Manuscript: battery_paper_full_trd/battery_paper.tex
Contents:
  Part 1. Reviewer 2 (comments received November 22), R2 Comments 1-7
  Part 2. Reviewer 3 (comments received December 7), R3 Comments 1-6
Cross-references between reviewers use "R2 Comment N" and "R3 Comment N".


######################################################################
# PART 1. REVIEWER 2
######################################################################

Manuscript: battery_paper_full_trd/battery_paper.tex
Reviewer 2, initial submission, comments received November 22
Plan drafted: 2026-12-10


Legend for each comment:
  - Reviewer comment: verbatim text (paragraph breaks added for readability)
  - Diagnosis: what the manuscript and code currently do
  - Response strategy: accept / accept in part / clarify
  - Analyses to run: new estimation or tabulation, with the script to start from
  - Manuscript edits: where the text, tables, or equations change
  - Status: [ ] to do, [x] done


======================================================================
## Reviewer 2: Summary and Overall Assessment
======================================================================

> This manuscript uses a discrete choice experiment to examine consumers'
> willingness to pay (WTP) for battery-health attributes in the U.S. used
> battery electric vehicle (BEV) market. Mixed logit and latent class choice
> models are employed to estimate consumer preferences and explore preference
> heterogeneity. The study addresses an important issue in used-BEV
> transactions, where uncertainty about battery condition may influence
> purchasing decisions. The relatively large sample and the empirical findings
> provide useful insights into how consumers value battery-health information.
>
> The manuscript is generally well organized, and the research approach is
> clear. However, some conclusions require stronger support from the reported
> statistical analyses, while several modeling decisions would benefit from
> additional justification. The interpretation of battery degradation WTP and
> certain experimental attributes also needs clarification. My specific
> comments are provided below.
>
> Overall Assessment: The manuscript offers useful evidence on consumers'
> valuation of battery-health attributes in the used-BEV market. The main
> issues concern the correspondence between statistical results and their
> interpretation, the robustness of the latent class specification, and the
> clarity of several reported estimates. Most of these concerns could be
> addressed through additional analyses where necessary, more explicit
> methodological descriptions, and revisions to the interpretation of the
> findings.

Response strategy: thank the reviewer, then a one-paragraph summary of the
main changes: (1) treatment-by-attribute tests added, (2) degradation WTP
units corrected and an annual-rate conversion reported, (3) 6- vs 7-class
comparison and multi-start stability reported, (4) screening flow table and
platform breakdown added, (5) consistency fixes.

Priority ranking (by risk to the paper's main claims):
  1. Comment 4 (degradation units). The headline number is mislabeled. Must fix.
  2. Comment 1 (information treatment). Discussion overclaims. Needs a new test.
  3. Comment 3 (6 vs 7 classes). BIC favors 7. Needs a real argument.
  4. Comment 2 (post-DCE covariates). Needs a sensitivity model.
  5. Comment 5 (screening, platform). Mostly tabulation.
  6. Comments 6 and 7. Text and table fixes.


======================================================================
## R2 Comment 1. Information treatment conclusions
(Sections 3.1, 5.3, 5.4)
======================================================================

> 1. The conclusions regarding the information treatment are not fully
> supported by the statistical analysis presented. (Sections 3.1, 5.3, and
> 5.4)
>
> The authors introduce basic- and extended-information treatments to examine
> whether additional battery-related information affects consumer choices. In
> Section 5.3, however, the treatment effect is assessed primarily by
> comparing the proportions of respondents who opted out of all six choice
> tasks. This test establishes whether the two groups differ in that
> particular outcome, but it does not determine whether the additional
> information influenced preferences for individual vehicle attributes or
> broader choice patterns.
>
> Section 5.4 goes further by suggesting that the information treatment did
> not change overall purchasing decisions. The evidence presented does not
> appear sufficient to support such a broad interpretation. A comparison of
> attribute preferences or choice-model estimates across the two treatment
> groups, potentially through treatment-by-attribute interactions, would help
> establish whether the information affected consumer choices in other ways.
> Otherwise, the conclusions should be limited to the opt-out outcome actually
> tested.
>
> The extended treatment also combines information on battery lifespan,
> replacement costs, and warranty coverage. Its observed effect should
> therefore not be attributed specifically to warranty information.

### Response
We thank the reviewer's comments. We added two analyses.

First, we estimate the WTP-space mixed logit model of Table 3 separately for respondents with short vs. long information treatment. Separate estimation gives each group its own scale parameter, which is equivalent to interacting every parameter (including scale) with the treatment. No mean WTP, standard deviation, or scale parameter differs significantly between these two groups (Wald test on the six mean WTPs, chi2(6) = 4.75, p = 0.577. LR test against the pooled model, chi2(12) = 8.16, p = 0.773). These results are reported in the new Supplementary Material S1 (Table S1).

Second, we test the full distribution of opt-out choices (0 to 6 tasks), not only the all-six share. Section 5.3 opens with
a new Table 6 summarizing opt-out behavior for each group and the full sample. The revised text reads (Section 5.3):

> "Regarding the impact of the information treatment on opt-out, the share
> of respondents who opted out of all six tasks is 6.87% (=104/1,513) for the
> basic-information group and 6.80% (=106/1,559) for the extended-information
> group. A chi-square test finds no difference in this share between
> treatment groups (chi2 ≈ 0, p = 0.99). The full distribution of opt-out
> choices also does not differ between arms (chi2(6) = 3.95, p = 0.684)."

The split-sample WTP test is summarized in a new paragraph at the end of
Section 5.1 that cites Supplementary Material S1 (quoted in full in
response_to_reviewer_R1.tex).

[TO ADD once drafted: the Sec 3.1 bundling sentence and the Sec 5.4 rewrite
that removes the warranty attribution.]

### Diagnosis
- Sec 5.3 (tex line 450) tests only the all-six opt-out share: 6.81%
  (103/1,513) basic vs 6.80% (106/1,559) extended, chi-square p = 1.00.
- Sec 5.4 (line 470) says the treatment "changed neither market engagement
  nor the broad pattern of choices" and "additional warranties did not change
  stated purchasing decisions." Neither claim is tested. The second also
  attributes the bundled treatment to warranties alone. The reviewer is right
  on both counts.
- Sec 3.1 (line 170) promises a test of "consumers' choices and their
  propensity to opt out." Only the second was delivered.
- Existing code to build on:
  `logitr_analysis/logit_original/5_mxl_model_battery_info_treat.R` (split-sample
  MXL by treatment, car/SUV) and
  `apollo_analysis/archive/2b_5c_3threshold_info_treat_interact*.R`
  (earlier LC with treatment interactions). Both use older specifications.

### Response strategy
Accept. Run the interaction test the reviewer asks for, and rewrite 5.3 and
5.4 so every claim matches a reported test.

### Analyses to run
All analyses in `logitr` only (author decision 2026-12-16: no Apollo for
this comment).

- [x] A1. Split-sample WTP-space MXL by treatment arm (basic n = 1,513,
      extended n = 1,559), same specification and settings as the main model
      (`3_mxl_model_battery_loss.R`: 500 Sobol draws, 10 multi-starts, panel).
      Each arm has its own scale parameter, so a scale difference between arms
      cannot appear as a WTP difference. Report per-attribute z-tests of the
      mean and SD WTP differences, a joint Wald test on the six mean WTP
      differences, and an LR test of split vs pooled model (the LR test also
      picks up scale differences). Script: `7a_mxl_info_treat_split.R`.
      Result (2026-12-16): no mean WTP, SD, or scale difference is
      significant (smallest p = 0.056, cell replacement, -$1,400). Wald
      chi2(6) = 4.75, p = 0.58. LR chi2(12) = 8.16, p = 0.77. Output:
      `code/output/model_output/battery_analysis/logitr/0_info_treat_*.csv`.
- [ ] A2. Dropped as a separate analysis. `logitr` 1.2.0 cannot let the scale
      parameter vary with a covariate, so the scale issue is handled by the
      split-sample design in A1.
- [x] A3. Distribution of the number of opt-outs (0 to 6) by treatment arm,
      chi-square test. Task-level opt-out propensity is covered by the
      no-choice WTP comparison in A1. Script: `7b_info_treat_compare.R`.
      Result: chi2(6) = 3.95, p = 0.68. Mean opt-outs 1.12 basic vs 1.11
      extended. Note: DCE choices give 104/1,513 basic all-six opt-outs,
      while Sec 5.3 reports 103 (from the follow-up question, n = 209).

### Manuscript edits
- [ ] Sec 3.1 (line 170): keep the design description. Add one sentence
      stating the treatment bundles lifetime, replacement cost, and warranty
      information, so effects cannot be attributed to any one component.
- [ ] Sec 4 (Method): add a short paragraph specifying the split-sample
      comparison (arm-specific scale, z-tests, Wald and LR tests).
- [x] Sec 4.3 retitled "Opt-out and Thematic Analysis of Reasons", with
      full-sample description added. 210 systematic opt-outs, 209 reasons.
- [x] Sec 5.3 (line 450): report A1 to A3. Done 2026-12-16: new Table 6
      (opt-out distribution) opens 5.3, treatment paragraph corrected
      (104/1,513, p = 0.99) and moved under it, cites Supplementary S1. If no WTP difference is significant,
      say the treatment did not shift attribute valuations *within the
      precision of the test* (report the minimum detectable difference or CI
      widths).
- [ ] Sec 5.4 (line 470): rewrite the two sentences. Remove "additional
      warranties did not change stated purchasing decisions." Refer to the
      "extended battery information treatment" instead. Limit claims to what
      A1 to A3 show.
- [x] Add a short supplementary table with arm-specific WTPs and
      difference tests. Done: `supplementary_material.tex`, Table S1.
- [ ] Contingency: if A1 shows significant WTP differences, the "visible
      attributes" argument in 5.4 needs reframing, and the Abstract
      sentence on information treatment needs checking.


======================================================================
## R2 Comment 2. Timing of attitudinal covariates in the class membership model
(Sections 3.1 and 4.2)
======================================================================

> 2. The timing of some attitudinal variables may affect the interpretation of
> the latent class membership model. (Sections 3.1 and 4.2)
>
> Section 3.1 indicates that respondents answered questions about BEV
> knowledge, risk attitudes, and perceptions of battery performance after
> completing the discrete choice experiment. Table 5 shows that some related
> variables were subsequently included in the latent class membership model.
>
> This raises a question about the extent to which these responses reflect
> pre-existing attitudes. Having received battery-related information and
> completed six choice tasks, respondents may have formed or revised their
> views during the experiment. Such variables can still be useful for
> describing associations with class membership, but their interpretation as
> prior determinants of consumer preferences requires caution.
>
> The authors should clarify when the relevant variables were measured and
> distinguish associations with class membership from explanations of what
> shaped those preferences. A sensitivity analysis using characteristics
> collected before the choice experiment would also be useful for examining
> whether the main class structure remains stable.

### Diagnosis
Membership covariates in Table 5 (`attachments/model_summary_6c.tex`) by
timing relative to the DCE:
- Post-DCE (Section 5 of survey): range anxiety, risk-taking propensity,
  EV battery knowledge, battery environmentally positive, battery
  functionally negative.
- Pre-DCE (Sections 1 and 2): electrical outlet access, primary vehicle fuel
  type (ICEV), primary vehicle typical range, SUV as next vehicle.
- End of survey (Section 6) but plausibly fixed: household income.
Five of ten covariates were measured after the DCE and, for half the sample,
after the extended information treatment.

### Response strategy
Accept. Clarify timing, soften causal language, and add a pre-DCE-only
sensitivity model.

### Analyses to run
- [x] B1. Re-estimate the 6-class LCCM with membership covariates limited to
      pre-DCE items plus income (outlet access, ICEV-only household, primary
      vehicle range, SUV next, income). Same 2,916 respondents, warm start
      from the main estimates. Script: `apollo_analysis/2c_6c_3threshold_preDCE.R`.
      Result (2026-12-16): LL -16,648.08, 96 parameters, BIC 34,234
      (main: LL -16,537.86, 121 parameters, BIC 34,258). LR test of the five
      post-DCE covariates: chi2(25) = 220.4, so they add to membership fit.
- [x] B2. Compare B1 to the main model. Script: `3e_compare_preDCE_6c.R`.
      Result: class shares change by at most 0.5 pp (Class 3: 16.6% vs
      16.1%). 94.9% of respondents keep the same modal class, adjusted Rand
      index 0.88. Class WTPs for Classes 1-5 correlate at r = 0.999, median
      absolute change 3.8%. Significance by the paper's rule (max of
      attribute and price robust p, as in Table A.1): in Classes 1-4 no WTP
      significant at 5% loses significance or changes sign (Class 3 no-choice
      ** to *). In Class 5, range loss <12%, pack, cell, and range 200+ go
      from * to . (10% level), with similar point estimates. Two
      insignificant WTPs flip sign (Class 4 pack replace, Class 5 range
      <130 mi). Tables: `3g_preDCE_6c_tables.R` writes Table S2
      (`s_preDCE_6c.tex`) and the response-letter WTP table
      (`r2c2_wtp_compare.tex`). Output:
      `code/output/model_output/battery_analysis/apollo/0_preDCE_6c_*.csv`.
      Random-start check (2026-12-18, `2d_6c_3threshold_preDCE_random.R`,
      `3f_compare_preDCE_random_6c.R`): two runs from random starting
      values (seeds 3, 4) reach the same optimum (LL -16,648.08, same class
      shares and price coefficients, 94.9% agreement with the main model).
      Seeds 1 and 2 were interrupted before finishing.


### Manuscript edits
- [x] Sec 3.1 (line 212): state explicitly which covariates were collected
      before and after the DCE.
- [x] Sec 4.2 (line 312): add a sentence that post-DCE attitudinal items are
      treated as correlates of class membership, not prior determinants.
- [ ] Sec 5.2.2 class profiles: scan for causal wording ("which shaped",
      "explains") about attitudes and rephrase as associations.
- [x] Add B1 and B2 as a robustness table in the appendix or supplement,
      with one or two sentences in 5.2.1.
- [x] Limitations paragraph (line 491): add the measurement-timing point.
      Done 2026-12-18 (one sentence). Sec 4.2 sentence and Supplementary S2
      also done. Response letter (.tex) has the Comment 2 response.


======================================================================
## R2 Comment 3. Justification for the six-class solution
(Section 5.2.1, Table 4)
======================================================================

> 3. The selection of the six-class model would benefit from a more detailed
> justification. (Section 5.2.1 and Table 4)
>
> The authors select the six-class solution based on model fit, class size,
> and interpretability. This is a reasonable approach. Nevertheless, Table 4
> shows that the seven-class model has a lower BIC (34,224 versus 34,258) and
> slightly higher entropy than the six-class model. Although the manuscript
> notes that additional classes account for relatively small shares of
> respondents, this explanation alone does not fully establish why the
> six-class solution is preferable.
>
> A closer comparison of the six- and seven-class solutions would be helpful,
> particularly regarding class characteristics and the stability of the main
> parameter estimates. It would be useful to know whether the additional
> class represents a distinct group of consumers or simply subdivides an
> existing segment without adding much explanatory value. Results from
> multiple starting values or other stability checks, if available, would
> provide further support for the selected model.

### Diagnosis
- Table 4: BIC 6c = 34,258, 7c = 34,224, 8c = 34,229. So BIC is minimized at
  7. Entropy 0.730 (6c) vs 0.736 (7c). The current text (line 363) says "the
  improvement in BIC diminishes substantially beyond six classes," which is
  true but does not answer why 7 is not chosen.
- 7c has a 5.6% class. Other shares are close to 6c (22.2/18.3/16.5/15.9/
  12.6/8.8 vs 22.7/20.8/18.5/16.6/12.8/8.7), which suggests the 7th class
  splits an existing class. Needs confirmation.
- Stability: `2b_6c_3threshold.R` has a commented 10-run loop and commented
  random starts. The current run warm-starts from run 1
  (`apollo_readBeta(... "_lc_6c_1")`). No multi-start record is reported.
- Existing outputs: `2b_7c_3threshold.R`, `3a_summarize_model_coef_7c.R`,
  `3b_summarize_class_profile_7c.R`.

### Response strategy
Accept in part. Keep six classes but replace the current justification with
evidence: a cross-tab showing what the 7th class is, WTP comparison, and
multi-start results. Acknowledge that BIC alone favors seven.

### Analyses to run
- [x] C1. Cross-tab posterior modal assignment, 6c vs 7c. Identify which 6c
      class(es) the 7th class draws from.
      Result (2026-12-18, `3i_compare_6c_7c.R`): six 7c classes each match
      one 6c class (93.5-98.1% of members from that class). The extra 7c
      class (5.6%, 152 modal members) has no majority source: 63 from
      Class 2, 63 from Class 6, 17 from Class 1. The six matched classes
      reproduce the 6c WTPs (r = 0.999 for Classes 1-5, median absolute
      change 5.1%).
- [x] C2. Extra 7c class vs the 7c counterparts of its two source classes
      (Classes 2 and 6), delta-method WTP differences: none of 20
      significant (all p > 0.28). SEs of $1,400 to $171,000.
- [-] C3. Multi-start stability for 6c and 7c (dropped, see below): 20 or more random starts
      (uncomment the `runif` start block or use `apollo_searchStart`). Report
      the share of runs reaching the best LL, LL spread, and whether class
      shares and main WTPs replicate across the top runs.
- [x] C4. Average posterior probability of the modal class: 0.813 (6c) vs
      0.803 (7c). Extra 7c class: 0.757.
- [x] C5. Extra 7c class: price coefficient -0.414 (p = 0.37), 0 of 10
      WTPs significant at 5% (paper rule), refurbishment WTPs about
      -$80,000. Other 7c classes: 7-8 of 10 significant, except the Class 6
      counterpart (0 of 10, price p = 0.05).
- [x] C3. Dropped (author decision 2026-12-18): C1, C2, C4, C5 are enough
      for the response. Multi-start runs were stopped. Scripts
      `2h_6c/7c_3threshold_multistart.R` and `3h_multistart_6c_7c.R` are kept
      but not used in the paper.

### Manuscript edits
- [x] Sec 5.2.1 (line 363): rewrite the selection paragraph. Done
      2026-12-18 as a footnote after "We selected a six-class solution..."
      (author choice). Main-text sentences kept as written. State that BIC
      is lowest at seven classes (34,224 vs 34,258), then give the C1 to C3
      evidence for why six is kept.
- [x] Add an appendix table with the 6c vs 7c cross-tab and WTP comparison.
      Done as Supplementary S3, Table S3 (`3j_6c_7c_tables.R`,
      `attachments/s_6c_7c.tex`).
- [-] Dropped with C3: Add the multi-start result in one or two sentences (and a footnote on
      the number of starts).


======================================================================
## R2 Comment 4. Definition and units of the battery degradation variable
(Sections 4.1 and 5.1, Table 3, Conclusion)
======================================================================

> 4. The definition of the battery degradation variable and the units of its
> WTP estimate need to be clarified. (Sections 4.1 and 5.1, Table 3, and
> Conclusion)
>
> The manuscript explains that the annual battery degradation rate used in the
> experimental design was transformed to present battery range and state of
> health at different vehicle ages. It also describes the comparison of
> alternative attribute specifications. The use of a transformed variable in
> the final model is therefore understandable.
>
> The remaining issue concerns the interpretation of the estimated WTP. In
> Table 3, the degradation variable is described as the percentage range loss
> between Year 3 and Year 8. Section 5.1 and the Conclusion, however,
> interpret the estimate of approximately -$980 as the WTP change associated
> with a one-percentage-point increase in the annual range-loss rate. These
> measures refer to different time horizons and may not have the same
> economic interpretation.
>
> The authors should specify exactly how the degradation variable was
> calculated for the final model and explain how the reported estimate was
> converted into an annual WTP measure. The terminology and units should then
> be checked across the Abstract, Table 3, Results, and Conclusion. Given that
> this estimate is one of the paper's main quantitative findings, its
> interpretation needs to be unambiguous.

### Diagnosis (the reviewer is correct, and this is an error in the paper)
- Code (`logitr_analysis/1_data.R`, `apollo_analysis/1_apollo_data.R`):
    range_t = range_0 * (1 - r)^t, with r = annual degradation rate (1%-8%)
    range_loss = (range_3 - range_8) / range_3 * 100 = [1 - (1 - r)^5] * 100
  So the model variable is the cumulative five-year proportional range loss
  (Year 3 to Year 8), in percentage points. It is not an annual rate.
- The -$980 is per percentage point of five-year cumulative loss. The paper
  currently calls it "per percentage point of annual range loss" in four
  places: Abstract (line 84), Introduction (line 112), Sec 5.1 (line 352),
  Conclusion (line 481, "per percentage point per year").
- Mapping of design levels to the model variable:
    r = 1%: 4.9%   r = 2%: 9.6%   r = 3%: 14.1%  r = 4%: 18.5%
    r = 5%: 22.6%  r = 6%: 26.6%  r = 7%: 30.4%  r = 8%: 34.1%
  Each 1-pp step in the annual rate adds about 3.6 to 4.8 pp of five-year
  loss (derivative 5(1 - r)^4), about 4.2 pp on average across the design.
- Implied WTP per 1-pp increase in the annual degradation rate:
  roughly -$3,500 (at r = 8%) to -$4,700 (at r = 1%), about -$4,100 averaged
  over the design range. The paper's annual interpretation understates the
  penalty about fourfold.
- LCCM piecewise breakpoints (12%, 24% five-year loss) correspond to annual
  rates of about 2.5% and 5.3%. Levels 1-2% fall in "<12%", 3-5% in "12-24%",
  6-8% in "24%+".
- Related inconsistency: class text (lines 376, 408) labels the lowest
  segment "5-12%" while Table 5 says "<12%". Pick one (5-12% is accurate
  given the 4.9% minimum).

### Response strategy
Accept fully. Correct the wording, define the variable with an equation, and
report an annual-rate WTP conversion as a secondary number.

### Analyses to run
- [ ] D1. Compute the annual-rate WTP with delta-method SE (or from the
      10k-draw simulation already used for Table 3): WTP_annual(r) =
      WTP_loss x 5(1 - r)^4. Report at r = 1%, 4.5%, 8%, or the
      discrete-step average (~4.17 pp per 1-pp step).
- [ ] D2. Same conversion for class-specific piecewise WTPs if the class text
      keeps "per percentage point" language. At minimum, relabel them as per
      pp of five-year loss.
- [ ] D3. Optional robustness: re-estimate the MXL with the annual rate r as
      the regressor (one of the six specs already compared in the footnote
      at line 246) and report it in a footnote. Confirms the converted number.

### Manuscript edits
- [ ] Sec 3.1 / Table 1: keep the annual rate as the design parameter, add
      the compounding formula.
- [ ] Sec 4.1 (line 246): add the explicit definition
      RangeLoss = (Range_Y3 - Range_Y8) / Range_Y3 x 100 = [1 - (1 - r)^5] x 100,
      and state its range in the data (4.9% to 34.1%).
- [ ] Table 3 (`attachments/mxl_results.tex`): row label "Five-year range
      loss, Year 3 to Year 8 (percentage points)". Add a table note with the
      annual-rate conversion.
- [ ] Abstract (line 84), Intro (line 112), Sec 5.1 (line 352),
      Conclusion (line 481): change to "per percentage point of five-year
      range loss" and give the annual-rate equivalent once (Abstract and
      Conclusion can carry only one of the two to save words). Check the
      abstract word limit after the edit.
- [ ] Sec 5.2.2 class text (lines 376, 385, 392, 408): relabel units and fix
      "5-12%" vs "<12%".
- [ ] Table 5 and Tables A.1, A.3 row labels: "Range loss (Year 3 to Year 8)".
- [ ] Check Figure 5 (`0_lc6_class_profiles_no_optout.png`) axis labels and
      `5_visualize_lc6_profiles_no_optout.R`.
- [ ] Check highlights.tex and cover letter for the "$980 per year" phrasing.
- [ ] Lit comparison (Table A.4, `wtp_lit_summary.tex`, Sec 2.4): if
      degradation WTP is compared with other studies, make sure units match.


======================================================================
## R2 Comment 5. Sample screening and sample-size reduction
(Sections 3.2 and 4.2)
======================================================================

> 5. More detail is needed on the sample-screening procedure and the
> reduction in sample size between models. (Sections 3.2 and 4.2)
>
> The survey initially included 3,657 respondents, of whom 3,072 were retained
> after quality screening. The latent class model was then estimated using
> 2,916 respondents. The authors describe the main screening criteria,
> including completion time, attention checks, response consistency, and the
> quality of open-ended answers, but the specific thresholds and numbers of
> exclusions under each criterion are not reported.
>
> A concise summary of the screening procedure would make the data
> preparation easier to assess and reproduce. The authors should also explain
> the missing covariate data responsible for the exclusion of another 156
> respondents from the latent class analysis. This information would help
> readers judge whether the reduction in sample size could have affected the
> estimated class profiles.
>
> Since respondents were recruited through both Prolific and Dynata,
> reporting the contribution of each platform to the final sample would also
> be useful. If there are substantial differences between the two sources,
> the authors could briefly discuss whether platform composition may have
> influenced the main results.

### Diagnosis
- Sec 3.2 (line 219) lists criteria (completion time, attention check,
  internal inconsistency, open-ended text, DCE speeding) without thresholds
  or counts. 3,657 to 3,072 = 585 removed.
- Sec 4.2 (line 268) mentions "missing data on covariates" for the 156
  dropped from the LCCM without naming the variables.
- Relevant scripts: `3aa_flag_data_issues.R` (attention check, straightlining,
  entropy, Mahalanobis), `1b_response_time_checks.R` (survey and DCE
  durations), `3ab_get_missing_income.R`, `missing_values.R`.
- Data source flag exists (`data_source`: prolific, dynata, prolific_round2),
  so platform counts are straightforward.

### Response strategy
Accept. Add a sample-flow table and platform breakdown, plus a platform
robustness check.

### Analyses to run
- [ ] E1. Sample flow (sequential exclusions with counts): 3,657 initial,
      minus completion-time threshold (state cutoff), minus attention-check
      failure, minus inconsistency flags (state rule), minus open-ended
      quality, minus DCE speeding (state cutoff), = 3,072. Report overlaps or
      apply in a fixed order.
- [ ] E2. LCCM exclusions: which covariates are missing and how many each
      (income is the likely main source). Compare the 156 excluded vs 2,916
      retained on demographics and treatment arm, and the MXL WTPs on the
      2,916 subsample vs the full 3,072.
- [ ] E3. Platform composition of the final 3,072 and the 2,916 (Prolific
      R1, Prolific R2, Dynata). Demographic comparison by platform.
- [ ] E4. MXL with platform interactions (price and key attributes x Dynata),
      or split-sample MXL by platform, with an LR test. Also class shares by
      platform from the LCCM posterior.

### Manuscript edits
- [ ] Sec 3.2 (line 219): concise text with thresholds plus a sample-flow
      table (appendix) or a short flow figure.
- [ ] Sec 3.2: add platform counts and field dates by platform.
- [ ] Sec 4.2 (line 268): name the missing covariates and state that the
      excluded cases do not differ systematically (if E2 supports it).
- [ ] Sec 5.1 or appendix: platform robustness (E4) in one or two sentences.


======================================================================
## R2 Comment 6. Interpretation of the battery pack replacement attribute
(Table 1 and Section 5.4)
======================================================================

> 6. The interpretation of WTP for battery pack replacement should take
> account of the broad definition of this attribute. (Table 1 and Section
> 5.4)
>
> Table 1 defines complete battery pack replacement as the replacement of the
> original pack with a new, refurbished, or used pack. These conditions may
> differ substantially in expected battery life, reliability, and
> performance, and consumers may value them differently.
>
> Because they are combined into a single attribute level, the estimated
> coefficient reflects respondents' valuation of the combined description
> rather than separate preferences for each replacement condition. This
> distinction deserves attention when interpreting the reported WTP penalty.
>
> The authors should clarify how this attribute was presented to respondents
> and discuss whether combining these replacement conditions may have
> influenced their evaluations. It would also be useful to consider how
> replacement history was interpreted alongside the displayed battery SOH and
> range information.
>
> Section 5.4 already acknowledges that consumers may have difficulty
> distinguishing the technical implications of different refurbishment
> methods. A more specific discussion of the pack replacement attribute would
> build on this point and clarify the scope of the estimated WTP, without
> implying that separate valuations can be recovered from the existing
> experimental design.

### Diagnosis
- Table 1 (line 190) defines pack replacement as "replaced with a new,
  refurbished, or used pack." The choice card (Figure 2) likely shows only
  the short label. Need to confirm exactly what respondents saw in the
  attribute description page and on the card (survey.qmd / app.R for the
  battery DCE).
- Refurbishment status and range/SOH were varied independently in the random
  design. So a pack-replaced vehicle could show low SOH, which is a
  realistic only for a used or refurbished replacement pack. This is the
  point the reviewer raises about joint interpretation.

### Response strategy
Accept. Text-only change. No new design is possible, and the reviewer
explicitly does not ask for one.

### Analyses to run
- [ ] F1. Pull the exact wording from the survey instrument (attribute
      definition page and choice card).

### Manuscript edits
- [ ] Sec 3.1: state how the attribute was displayed (definition page
      wording vs card label).
- [ ] Sec 5.4 (line 474): add a paragraph or extend the second caveat. The
      pack WTP is a valuation of the combined description (new, refurbished,
      or used pack), averaged over whatever respondents assumed. It cannot be
      decomposed. Because SOH and range were shown alongside, the penalty is
      conditional on displayed health, so it reflects concerns beyond
      current capacity (reliability, workmanship, unknown provenance).
      Add F2 if run.
- [ ] Limitations (line 491): one sentence noting separate valuations for
      new vs used replacement packs are left to future designs.


======================================================================
## R2 Comment 7. Consistency of methods, units, and cross-references
(Sections 4.1, 4.2, 5.2, and Appendix)
======================================================================

> 7. Several methodological descriptions, units, and cross-references should
> be checked for consistency. (Sections 4.1, 4.2, 5.2, and Appendix)
>
> (a) Section 4.2 identifies Class 1 as the reference class in the class
> membership model, whereas Section 5.2.2 and Table 5 indicate that Class 5
> serves as the reference class. The authors should clarify whether the
> classes were relabeled after estimation and use consistent references
> throughout the manuscript.
>
> (b) The mixed logit formulation also describes an individual-specific scale
> parameter and integrates over its distribution, while Table 3 reports a
> single scale estimate. It should be made clear whether the scale parameter
> was treated as fixed or random in the estimated model. Similarly, the
> negative-valued estimates labeled as standard deviations in Table 3 require
> clarification if they represent signed distributional scale parameters.
>
> (c) The WTP expression in Equation (9) should explicitly account for the
> price variable being measured in units of $10,000. Although the reported
> WTP values appear consistent with this conversion, the units should be
> stated clearly in the equation or accompanying text.
>
> (d) The references to Tables A.2 and A.3 in Section 5.2.2 also appear to be
> reversed and should be corrected.
>
> (e) Finally, the discussion of Class 3's range preferences should
> distinguish between a positive and statistically significant marginal WTP
> within a range segment and a statistically insignificant difference in
> marginal WTP across segments. The current wording could be interpreted as
> suggesting that additional range beyond 130 miles has no significant value,
> although the corresponding segment-specific WTP estimates remain positive
> and statistically significant.

(Sub-labels a to e added for tracking. They are not in the original.)

### 7(a) Reference class
Diagnosis: in `2b_6c_3threshold.R` the membership parameters of class "a"
are fixed to zero. After estimation the classes were reordered for
presentation (see memory note original_lc6_class_blocks_2026_08_06), and
estimation class "a" became paper Class 5. Sec 4.2 (line 312) still says
"the first class (s = 1)."
- [ ] Sec 4.2 (line 312): say one class is normalized to zero for
      identification, and that classes are numbered by presentation order
      after estimation, with Class 5 as the reference.
- [ ] Confirm Table 5 shows zeros or "ref." for Class 5 membership rows.

### 7(b) Scale parameter and signed SDs
Diagnosis: the estimated logitr model (`3_mxl_model_battery_loss.R`) uses
`scalePar = 'price'` with no `randScale`, so lambda is a single fixed
parameter (0.987). Eqs (6) to (8) wrongly write lambda_n, g(lambda), and a
double integral. logitr estimates normal SDs without a sign constraint, so
negative values in Table 3 are a sign normalization. Only |SD| matters.
- [ ] Sec 4.1 eqs (6)-(8) (lines 242-260): replace lambda_n with lambda,
      drop g(lambda) and the integral over lambda, and fix the text
      "individual-specific scale parameter."
- [ ] Table 3: report |SD|, or keep signed values with a note: "SD
      parameters are estimated without sign constraint. Only the absolute
      value is identified." Prefer reporting absolute values.
- [ ] Check that Sec 5.1 text quotes SDs as positive (it does: $13,950 etc.).

### 7(c) WTP equation units
- [ ] Eq. (9) (line 336): write WTP_{s,k} = -(beta_{s,k} / beta_{s,price})
      x $10,000, or state below it that price enters in $10,000 so ratios
      are multiplied by 10,000. Also mention attribute units (range per 100
      miles, mileage per 10,000 miles) so the reported dollar values are
      reproducible. The pairwise formula at line 300 already has the
      x $10,000.

### 7(d) Appendix table references reversed
Diagnosis: appendix order is A.1 profile (tab:lc6_profile), A.2 metadata
(tab:lc6_metadata), A.3 pairwise (tab:wtp_pairwise_tests). Line 371 says
"Metadata on opt-out behavior and pairwise WTP differences are provided in
Tables \ref{tab:wtp_pairwise_tests} and \ref{tab:lc6_metadata},
respectively," which reverses them.
- [ ] Line 371: swap the two \ref commands.
- [ ] Recompile and check every A.x reference in the PDF.

### 7(e) Class 3 range wording
Diagnosis: line 392 says "marginal range beyond 130 miles provides no
statistically significant incremental value." Segment WTPs are $20,820***
(130-200) and $25,470*** (200+), both significant. What is insignificant is
the difference between them (-$4,650, Table A.3). The same paragraph also
writes "p = 0.003," which breaks the paper's asterisk convention.
- [ ] Rewrite: marginal WTP remains positive and significant in every
      segment. It falls significantly from the first to the second segment
      ($17,880**), and the second and third segments do not differ
      significantly. So the premium is concentrated below 130 miles, while
      range above 130 miles is still valued.
- [ ] Replace "(p = 0.003)" with asterisk notation.
- [ ] Apply the same within-segment vs across-segment distinction to the
      Class 2 text (line 385) and the degradation pairwise statements.


======================================================================
## R2 Additional issues found while preparing this plan (not raised by reviewer)
======================================================================

- [ ] Degradation segment label mismatch: text "5-12%" vs Table 5 "<12%"
      (see Comment 4).
- [ ] Explicit p-value at line 392 (see 7e). Search for other "$p =" in the
      text outside Sec 5.3's chi-square report.
- [ ] Sec 5.4 (line 470) cites "additional warranties." Covered by
      Comment 1.
- [ ] After Comment 4 corrections, recheck highlights.tex and the cover
      letter for the same unit error.



######################################################################
# PART 2. REVIEWER 3
######################################################################

> This paper investigates used BEV buyers' WTP for battery health-related
> attributes using a national survey. The authors develop a mixed logit model
> and find that electric driving range, mileage, battery degradation, and
> refurbishment history influence consumers' willingness to purchase used EVs.
> Additionally, the paper identifies six consumer segments using a latent
> class choice model. Overall, the manuscript is well-structured and addresses
> important questions regarding the secondary battery electric vehicle (BEV)
> market.
>
> I have several comments and suggestions that I believe could further
> strengthen the manuscript.

Response strategy: thank the reviewer. Reviewer 3's comments are lighter than
Reviewer 2's. Four of six ask for added context or exposition (pricing
background, design details, platform description, policy discussion). One
asks for a figure. One asks us to sharpen the contribution of the opt-out
analysis. None challenges the estimates.

Priority ranking (by effort and risk):
  1. Comment 4 (WTP plots). New figure. Must use the corrected degradation
     units from Reviewer 2 Comment 4.
  2. Comment 6 (policy implications). New subsection. Largest writing task.
  3. Comment 5 (opt-out contribution). Rewrite plus one optional tabulation.
  4. Comment 1 (used-EV pricing background). Literature search plus a
     paragraph.
  5. Comments 2 and 3. Factual clarifications. Comment 3 needs information
     only the authors have (compensation, platform rationale).


======================================================================
## R3 Comment 1. Background on how used EV prices are set
(Page 2, Lines 7-11)
======================================================================

> Page 2, Lines 7-11: Could the authors provide additional background on how
> sellers determine prices for used EVs? Specifically, what are the key
> factors influencing used EV prices, and how do the relative importance and
> valuation of these factors differ between used and new BEVs? For example,
> do factors such as battery health, mileage, and driving range carry
> different weights in determining the value of a used BEV compared to a new
> BEV?

### Diagnosis
- Page 2, lines 7-11 is the end of the Introduction's information-problem
  paragraph (tex line 108): "sellers cannot credibly signal battery quality
  and struggle to recoup the true value of their vehicles at resale..."
- The paper asserts sellers cannot price battery quality but never describes
  how used EV prices are actually set. Section 2.1 (line 127) compares used
  and new BEV *buyers* (demographics, charging, affordability) but not
  *pricing*.
- Partial answer already in the paper: the Limitations paragraph (line 491)
  and Table A.4 compare our range WTP ($11,070 per 100 miles, about $111 per
  mile) with new-BEV benchmarks ($51-$70 per mile in Forsythe et al. 2023;
  $66-$75 in Dimitropoulos et al. 2013). That is direct evidence that range
  carries more weight in the used market. Mileage, SOH, and refurbishment
  have no new-vehicle counterpart, which is itself part of the answer.
- Bibliography already has candidates: Pedrosa et al. 2018 (second-hand EV
  market), "The Second-Hand Market in the EV Transition", a hedonic used-car
  reliability price paper, Bruckmann et al. 2021 and Lim et al. 2015 (resale
  anxiety), Hagman et al. 2016 (TCO).

### Response strategy
Accept. Add a short paragraph on used-EV price formation and make the
used-vs-new comparison explicit using the paper's own estimates. Be clear
that our DCE measures buyer WTP, not seller pricing, so the comparison is
about how buyers weight attributes.

### Analyses to run
- [ ] G1. Literature search: hedonic or transaction-price studies of used
      BEV depreciation (U.S. and Europe), dealer and auction valuation
      practice (wholesale auction indices, valuation guides), and evidence on
      whether battery SOH reports affect transaction prices. Verify each
      source before citing. Do not cite from memory.
- [ ] G2. Short comparison table or sentence: our used-market WTP vs
      new-market benchmarks for range (inflation-adjusted, per mile),
      reusing Table A.4. Note mileage, degradation, and refurbishment are
      used-market-only attributes.

### Manuscript edits
- [ ] Introduction (after line 108) or Section 2.1 (line 127): new paragraph.
      Used EV prices are set mainly from age, mileage, model, and trim via
      wholesale and valuation-guide benchmarks. Battery condition is rarely
      priced explicitly because it is rarely observed. New-vehicle price
      cuts and incentives shift used values. Then say which factors weigh
      differently for used vs new.
- [ ] Section 5.1 or 5.4: one or two sentences contrasting our range WTP with
      new-BEV benchmarks (move from Limitations, or cross-reference it).
- [ ] Keep it to one paragraph. The reviewer asked for background, not a new
      literature strand.


======================================================================
## R3 Comment 2. Number of choice sets in the random design
(Page 7, Line 14)
======================================================================

> Page 7, Line 14: How many choice experiment sets were selected from the
> random design? Please clarify the number of choice sets ultimately included
> in the survey.

### Diagnosis
- Page 7, line 14 is Section 3.1 (tex line 168): "Choice profiles were
  generated as a random design using the cbcTools R package..."
- From `code/doe/design-12-10-25/DOE_battery.R`: `cbc_design(method =
  'random', n_resp = 1000, n_alts = 3, n_q = 6, no_choice = TRUE)` for each
  of the four versions (car-low, car-high, SUV-low, SUV-high). So the design
  holds 4 x 1,000 x 6 = 24,000 choice questions, each with three BEV
  alternatives plus the opt-out.
- From `survey_prolific_round2_feb_26/app.R` (line 330):
  `battery_respondentID <- sample(battery_survey$respID, 1)`. Each respondent
  is assigned one design block (six questions) at random, with replacement.
  Some blocks may have been used by more than one respondent and some not at
  all. Needs checking for each platform's app (survey_prolific,
  survey_dynata).
- The manuscript does not state the design size or the assignment rule.

### Response strategy
Accept. Report design size and the number of unique blocks actually fielded.

### Analyses to run
- [ ] H1. Confirm the same design file and assignment code were used for
      Prolific R1, Dynata, and Prolific R2.
- [ ] H2. In the final sample (3,072), count distinct `battery_respID`
      values per version, and how many were shown to more than one
      respondent. Report the number of unique choice questions fielded.

### Manuscript edits
- [ ] Section 3.1 (line 168): add one or two sentences. "The design contains
      1,000 blocks of six questions for each of the four versions (24,000
      choice questions in total). Each respondent was randomly assigned one
      block within their version. The final sample saw N unique blocks
      (M unique choice questions)." Fill N and M from H2.


======================================================================
## R3 Comment 3. Rationale and description of the two survey platforms
(Page 10, Lines 9-12)
======================================================================

> 3. Page 10, Lines 9-12:
> Why did the authors choose two different platforms to administer the
> survey? Do these platforms have overlapping respondent populations? Could
> the authors provide a brief introduction to both platforms, including their
> general survey quality (e.g., acceptance rates), key differences, and the
> standard compensation offered to respondents?

### Diagnosis
- Page 10, lines 9-12 is Section 3.2 (tex line 217): "administered online
  through two research platforms (Prolific and Dynata) between December 2025
  and April 2026... All participants received platform-standard
  compensation."
- Three waves in the data (`data_source`): Prolific round 1, Dynata, Prolific
  round 2 (Feb 2026). The manuscript mentions two platforms but not the
  rounds, field dates per platform, or counts.
- Nothing in the repo records compensation amounts, platform approval-rate
  filters, or the reason for using two platforms. Authors must supply these.
- Overlap: Prolific is an opt-in research participant pool. Dynata is a panel
  aggregator with its own panels and partners. Cross-platform overlap cannot
  be ruled out from our data, but each platform deduplicates within its own
  panel, and our screening already checks response quality.

### Response strategy
Accept. Add a short platform description. Use real numbers from the authors'
records for compensation and quality screens.

### Information needed from the authors
- [ ] Why two platforms (e.g., reach and sample size within budget,
      demographic coverage beyond Prolific's younger, more educated pool,
      a second Prolific round to top up a quota).
- [ ] Compensation per completed survey on each platform (Prolific: amount
      and implied hourly rate. Dynata: incentive as reported by the vendor).
- [ ] Prolific prescreening filters used (approval rate threshold, number of
      prior submissions, U.S. residence) and Dynata targeting or quotas.
- [ ] Completion and screen-out counts per platform, if available from
      the platform dashboards (`quota_dashboard_Dynata/` may help).

### Analyses to run
- [ ] I1. Counts per platform at each stage: started, completed, removed by
      quality screens, final sample, LCCM sample. This is the same table as
      Reviewer 2 Comment 5 (E1, E3), broken out by platform.
- [ ] I2. Removal rate by platform as a quality indicator (we cannot report
      the platforms' own acceptance rates, but we can report ours).
- [ ] I3. Overlap check within our data: duplicate Prolific IDs across the
      two Prolific rounds, and duplicate response fingerprints (ZIP, birth
      year, gender, household profile) across platforms.
- [ ] I4. Platform robustness of the main results. Same as Reviewer 2
      Comment 5 (E4). Do once.

### Manuscript edits
- [ ] Section 3.2 (line 217): two to four sentences describing both platforms,
      the reason for using both, field dates and N per platform (and per
      Prolific round), compensation, and prescreening filters.
- [ ] Add per-platform counts to the sample-flow table planned under
      Reviewer 2 Comment 5.
- [ ] One sentence on overlap (I3 result) and the platform robustness check.

### Overlap with Reviewer 2
Reviewer 2 Comment 5 (screening thresholds, platform contribution, platform
differences). Build one sample-flow table that answers both.


======================================================================
## R3 Comment 4. Visualizing how individual attributes affect WTP
(Page 17, Lines 23-31)
======================================================================

> 4. Page 17, Lines 23-31:
> Rather than reporting only the average effects, readers may benefit from
> visualizations illustrating how individual BEV attributes influence WTP.
> For example, the authors could provide a line plot showing WTP (y-axis) as
> a function of driving range (x-axis, ranging from 50 to 350 miles), while
> holding all other attributes constant. Similar plots could be developed for
> other attributes. These visualizations would provide a more intuitive
> understanding of the marginal effects of individual attributes and
> facilitate comparisons of their relative impacts on WTP.

### Diagnosis
- Page 17, lines 23-31 is the first paragraph of Section 5.1 (tex line 352),
  which reports the MXL mean WTPs.
- In the MXL every attribute enters linearly, so a WTP-vs-range line is a
  straight line with slope $11,070 per 100 miles. The figure is still useful
  for comparing magnitudes across attributes and for showing heterogeneity
  (bands from the 10k simulated draws already used in Table 3).
- The LCCM uses piecewise range and degradation, so class-specific curves
  show kinks and are more informative. The current Figure 5 shows class WTPs
  as point estimates, not curves.
- Existing code: `logitr_analysis/logit_original/6_mxl_uncertainty.R`
  (already builds `range_seq <- seq(0, 350, by = 10)` and an uncertainty
  plot, `uncertainty_degradation_plot.png`, `uncertainty_combined_plot.png`)
  and `apollo_analysis/6_lc_uncertainty_nonlinear.R` (class curves, older
  quadratic spec). Both need updating to the final specification.
- Range at Year 3 in the data runs from about 40 to 340 miles, so the
  reviewer's 50-350 axis should be trimmed to the observed range to avoid
  extrapolation.

### Response strategy
Accept. Add one multi-panel figure in Section 5.1, and optionally class-level
curves for the LCCM.

### Analyses to run
- [ ] J1. MXL figure, four panels, common y-axis in dollars, relative to a
      reference vehicle (e.g., 150 miles, 30,000 miles, 2% annual
      degradation, original battery):
        (a) range at Year 3 (observed range, about 40-340 miles)
        (b) mileage (15,000-60,000)
        (c) degradation, x-axis as the annual rate 1%-8% using the
            conversion from Reviewer 2 Comment 4 (curve is slightly concave
            because loss = 1 - (1 - r)^5)
        (d) refurbishment as points with intervals (categorical)
      Show the mean line with a 95% CI band (from parameter draws) and
      optionally the 25th-75th percentile band of individual WTP draws to
      show heterogeneity.
- [ ] J2. LCCM figure: WTP vs range and WTP vs degradation for Classes 1-5,
      showing the piecewise kinks. Exclude Class 6 (flagged unreliable) or
      grey it out.
- [ ] J3. Follow the xti_ggplot conventions (Roboto Condensed, white
      background, direct labels).

### Manuscript edits
- [ ] Section 5.1 (after line 352): insert the J1 figure and two or three
      sentences reading it (e.g., moving from 100 to 200 miles is worth about
      the same as removing N annual degradation points).
- [ ] Section 5.2.2: J2 figure next to Figure 5, or in the appendix.

### Overlap with Reviewer 2
Reviewer 2 Comment 4 (degradation units). Panel (c) must use the corrected
definition. Do the Reviewer 2 conversion first.


======================================================================
## R3 Comment 5. Contribution of the opt-out barrier findings
(Section 5.3)
======================================================================

> 5. Section 5.3:
> Similar barriers have been extensively discussed in previous EV market
> research, including studies cited in the Literature Review section. Could
> the authors further elaborate on the additional insights provided by these
> findings and explain their contributions to the existing literature?

### Diagnosis
- Section 5.3 (tex lines 438-450) describes the 10 themes and co-occurrences
  and cites only Krishna (2021) in the results. It does not compare against
  the barrier literature in Section 2.1 (line 125, adoption-barrier reviews)
  or say what is new.
- What is actually distinctive about our opt-out sample, and could be argued:
  1. Population: used-vehicle intenders, not general or new-car buyers.
  2. Context: barriers stated *after* battery-health attributes were fully
     disclosed. Battery concerns (n = 37) rank only fifth, behind general
     disinterest, cost, charging, and range. Full battery disclosure does
     not remove most barriers. This links to the paper's main claim.
  3. Behavioral grounding: the respondents rejected every offered BEV in six
     tasks. Their reasons are tied to revealed choice behavior in the
     experiment, not general attitudes.
  4. Used-specific themes: used-vehicle distrust (n = 13), battery
     replacement cost inside economic barriers, which new-BEV barrier
     studies do not capture.
  5. Co-occurrence structure (charging x range cluster, battery degradation
     x used-vehicle distrust) shows barriers bundle, so single-barrier
     policies have limited reach.
- The opt-out sample (n = 209) overlaps heavily with LCCM Class 5 (75.4% of
  Class 5 opt out of all six tasks). This link is not drawn in 5.3.

### Response strategy
Accept. Add a paragraph that positions the findings against prior barrier
studies and states the contributions above. Avoid overclaiming novelty for
themes that are well known (charging, range, cost).

### Analyses to run
- [ ] K1. Cross-tab opt-out respondents by LCCM class (most should be
      Class 5, some Class 2). Lets 5.3 connect the stated reasons to the
      class profile.
- [ ] K2. Optional: theme prevalence by information treatment arm.
      `8d_thematic_by_treatment.R` already exists. Report if it adds to
      Reviewer 2 Comment 1.
- [ ] K3. Collect two or three directly comparable barrier studies (Krishna
      2021, Loh 2024 on used EV owners' concerns, the reviews cited at line
      125) and note where our ranking agrees or differs.

### Manuscript edits
- [ ] Section 5.3, new closing paragraph (after line 448 or 450): agreement
      with prior work on charging, range, and cost. Then what is new: (1)
      barriers persist under full battery disclosure, (2) used-specific
      barriers (used-vehicle distrust, replacement cost), (3) reasons tied
      to observed opt-out behavior, (4) bundled barriers.
- [ ] Introduction (line 112) and Conclusion (line 489): make sure the stated
      contribution of the thematic analysis matches the new paragraph.


======================================================================
## R3 Comment 6. Policy and practical implications
======================================================================

> 6. Policy and Practical Implications:
> Given the six identified classes of used BEV buyers, as well as the
> characteristics of respondents who chose the opt-out option, what are the
> implications for promoting green and sustainable transportation? Could the
> authors discuss how these findings might inform targeted policies or market
> strategies to encourage greater adoption of used BEVs?

### Diagnosis
- Implications are currently scattered:
  - Class-level market strategies inside each class profile (lines 380, 387,
    396, 403): SOH-linked financing, multi-dimensional disclosure,
    performance-oriented marketing, transparency for budget buyers.
  - Section 5.4 (line 472): certification, wholesale data gap, OEM control
    of BMS data, OEM-backed certified pre-owned programs.
  - Conclusion (line 489): charging access and affordability for the most
    disengaged.
- There is no dedicated policy section, and nothing on public policy
  instruments (disclosure standards, incentives, charging access) or on
  sustainability outcomes. The reviewer is asking for a synthesis.

### Response strategy
Accept. Add a short "Policy and practical implications" subsection (5.5 or
inside the Conclusion) that maps segments to instruments. Keep claims tied to
our estimates and avoid generic EV policy boilerplate.

### Draft structure (to be written, then printed in chat for approval)
- Battery-health disclosure and certification (Classes 1 and 2, about 43%
  of the sample): our WTPs give a lower bound on the value of standardized
  SOH reporting. Candidate instruments to verify and cite: SOH reporting
  requirements in vehicle regulation (e.g., California's Advanced Clean Cars
  II battery SOH monitor, the EU battery passport), OEM or third-party
  certification, BMS data access rules.
- Range and affordability (Classes 3 and 4): Class 3 values range most
  below 130 miles, so short-range used BEVs need price discounts or
  range-based information. Class 4 is price-dominated, so used-EV purchase
  incentives and low-cost financing matter more than information for this
  group. Verify the current status of federal and state used-EV incentives
  before writing (federal used clean vehicle credit status as of 2026, state
  programs such as California's used-EV assistance programs).
- Refurbished batteries and circularity: a quarter of buyers do not penalize
  refurbishment (MXL), and Class 3 is indifferent. Refurbished packs paired
  with warranties can extend vehicle life and keep batteries in use longer,
  which supports battery circular-economy goals.
- Opt-out and Class 5 (8.7%): battery information will not move this group.
  Their stated barriers are charging, cost, and general disinterest.
  Charging access for renters and multi-unit housing, and exposure through
  peers or test drives, are the relevant levers. Policy should not count on
  this group in the near term.
- Sustainability link: used BEVs extend the use of embodied battery
  emissions and widen BEV access for lower-income households. Tie to
  Section 1 (line 104) rather than add new claims.

### Analyses to run
- [ ] L1. Size the addressable segments with numbers already in hand (class
      shares, opt-out shares, income, renter share, outlet access) so the
      policy text quotes our own figures.
- [ ] L2. Verify every policy instrument cited (regulation names, effective
      dates, credit status). Do not rely on memory.

### Manuscript edits
- [ ] New subsection 5.5 "Policy and practical implications" (about 400-500
      words), or expand 5.4. Move the class-level strategy sentences from the
      class profiles into it, or cross-reference them, to avoid repetition.
- [ ] Conclusion (lines 481-489): one or two sentences pointing to 5.5.
- [ ] Highlights: consider one policy-oriented highlight.


======================================================================
## Additional notes for Reviewer 3 response
======================================================================

- [ ] Comment numbering: the reviewer's first two comments are unnumbered
      in the original. The response letter should use 1 to 6 as here.
- [ ] Page and line references in the response letter must point to the
      revised manuscript. Turn on line numbers in the revised PDF.


======================================================================
## Work plan and checklist (Reviewer 3)
======================================================================

Shared with Reviewer 2 (do once):
- [ ] Degradation unit fix (R2 Comment 4), needed before R3 Comment 4 figure
- [ ] Sample-flow and platform table (R2 Comment 5), covers R3 Comment 3

Analysis (R, battery_analysis paths):
- [ ] H1-H2 design blocks fielded
- [ ] I1-I4 platform counts, overlap check, robustness
- [ ] J1-J3 WTP curves (MXL and LCCM)
- [ ] K1-K3 opt-out x class cross-tab, comparison studies
- [ ] G1-G2 used-EV pricing literature, used vs new comparison
- [ ] L1-L2 segment sizing, verify policy instruments

Information needed from the authors:
- [ ] Reason for two platforms, compensation, prescreening filters

Manuscript (print proposed edits in chat before editing the .tex):
- [ ] Comment 1: Introduction or Section 2.1 paragraph, Section 5.1 sentence
- [ ] Comment 2: Section 3.1 design sentences
- [ ] Comment 3: Section 3.2 platform description
- [ ] Comment 4: new figure and text in Section 5.1 (and 5.2.2)
- [ ] Comment 5: new paragraph in Section 5.3
- [ ] Comment 6: new Section 5.5, Conclusion pointer
- [ ] Recompile with latexmk, check figure and table numbering

Response letter:
- [ ] Draft point-by-point responses, quoting revised text with page and line
      numbers
