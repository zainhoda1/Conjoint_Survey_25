# Battery paper R1: fix two screening bugs and re-run (started 2026-12-20)

No blue highlighting for number changes caused by this fix (author decision).
Vehicle paper data and scripts are not touched.

## Bugs
- Bug 1: Prolific round 1 approvals were computed before the 2026-05-28 fix
  in `approval_functions.R` ("4" vs "option_4"). 75 respondents who opted out
  of all six battery tasks were rejected. 62 of them pass the 30-second rule.
- Bug 2: `dynata_testing/1b_dce_cleaning_battery.R` used `distinct(respID)`,
  dropping 92 Dynata respondents who shared a design ID across car/SUV x budget
  blocks. Fix: `distinct(respID, psid)`.
  (The same line exists in `dynata_testing/1a_dce_cleaning_vehicle.R`. Not
  fixed here; flag to the vehicle paper.)

## Steps
- [x] 0. Back up every data file that will be overwritten (`*_prefix.parquet`)
- [x] 1. Round 1 approvals recomputed with the fixed function: 696 good
      (602 + 75 battery all-opt-out + 19 vehicle all-opt-out, same bug).
      Written to `approve_battery_round1.parquet`; `approve.parquet` untouched.
- [x] 2. `prolific_testing/1b_dce_cleaning_battery_round1.R` created. With old
      approvals it reproduces the saved 576-respondent file exactly. With
      fixed approvals: 696 -> 656 after the 30-second rule.
- [x] 3. Dynata fixed and re-run: 474.
- [x] 4. Joint build re-run. data_joint_vehicle.parquet was stale relative to
      the vehicle inputs, so it was restored from backup (vehicle paper data
      unchanged). Old respondents' rows in data_joint unchanged.
- [x] 5. Re-run `3a_variable_cleaning.R`, `3ab_get_missing_income.R`,
      `apollo_analysis/1_apollo_data.R`, `logitr_analysis/1_data.R`.
      Done: N = 3,244 (Dynata 474, Prolific R1 656, R2-4 2,114). Old
      respondents identical except FA factor scores (not used in models).
      Full opt-outs 290 (was 210).
- [x] 6. 80 new opt-out texts coded in `8a_recode_themes_detailed.R` (289 total).
      Top three themes unchanged. Show coding to author.
- [x] 7. Re-run logitr MXL (main, treatment split), tables. Platform split (7d) running.
- [x] 8. Re-run Apollo LCCM 1-8 classes, 6c profiles, pre-DCE sensitivity,
      6c vs 7c comparison, opt-out analysis, figures.
- [x] 9. Update every number in paper, supplement, response letter
      (no highlighting for these changes). Recompile.
- [ ] 10. Draft Comment 5 response with the corrected sample flow.

## Review

# PLANNED (postponed, decided 2026-12-21): single analysis sample + rerun whole paper
Do this after the remaining reviewer comments are drafted, so data/models change only once more.

## Sample definition (agreed with user)
1. Eligible and complete responses (one number, reported first): passed screener and reached end page
   (test entries and Dynata soft launch already removed), minus duplicate entries, minus incomplete
   records (missing choice tasks, next-vehicle type, or class-membership covariates; no-vehicle
   households KEPT as their own level).
2. Then quality screens: hidden bot trap (attention_check_toyota), failed "select Strongly agree"
   attention check, same non-opt-out answer in all six tasks, battery choice section < 30 s.
3. One final sample for both MXL and LCCM (expected about 3,040).
Missing covariate values (40 respondents) look like surveydown recording loss (questions were required);
describe them as "incomplete survey records". 4 respondents miss vehicle count + fuel + charger.

## Code already fixed (not yet run)
- [x] Attention check added in the three battery cleaning scripts (prolific 1b, prolific 1b_round1, dynata 1b).
- [x] battery apollo 1_apollo_data.R: no_vehicle level, Veh_primary_range_lc (0 for no vehicle),
      complete-case filter, inner_join. MXL scripts already take psids from data_apollo_battery.parquet.
- [x] All LCCM scripts (2b_2c..8c, 2c preDCE, 2d, 2h_6c, 2h_7c): gamma_noveh_* dummy, fixed in the
      reference class, Veh_primary_range_lc in membership and filters. 3a label "No Household Vehicle".
- [x] 3b profile scripts and 2b_1c filter use Veh_primary_range_lc.
- NOT changed: 3a_variable_cleaning.R (shared with vehicle paper; its no_vehicle rule is ordered after is.na()).

## Rerun order when we come back
1. prolific 1b (R2-4), prolific 1b_round1, dynata 1b -> 1_dynata_prolific_joint.R (restore data_joint_vehicle.parquet after!)
   -> 3a_variable_cleaning.R -> 3ab_get_missing_income.R -> battery apollo 1_apollo_data.R -> logitr 1_data.R
2. Build the sample-flow counts table (Table S4) by platform with the agreed ordering.
3. logitr: 3_mxl (main), 7a/7b/7c (treatment), 7d (platform), 4_mxl_results_table; port mxl_results_R1.
4. Apollo: 2b 1c-8c (run_lc.sh), 2c preDCE, then 3a/3b all k, 3d, 3i, 3j, 3k, 3e, 3g, 7_lc_fit; fig values for
   5_visualize (hard-coded!), pairwise header (hard-coded in 3d), 3g note N (hard-coded).
5. Opt-out themes: check 8a coding covers all full opt-outs in new sample; 8g figure.
6. sample_vs_acs (3b_summary_stats lines 1-34 + 365-end), map.
7. Update every number in paper, supplement, letter (no highlighting for fix-driven numbers); re-check class claims;
   Table 5 gets a "No Household Vehicle" row; Comment 5 response with final flow.
   Also refresh: R2 C7(e) Class 3 numbers ($17,010, $25,520); R3 C2 letter counts (3,244 respondents, 2,201 distinct
   versions, 13,206 choice sets; recompute distinct block x battery_respID in final sample).
