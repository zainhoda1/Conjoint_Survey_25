source(here::here('code', 'setup.R'))

# Sample flow for the battery paper (R2 Comment 5, Table S4).
#
# Order agreed for R1:
#   1. Eligible and complete responses: passed the screener and reached the end
#      page (test entries and the Dynata soft launch are already removed in
#      0_complete_response.R), minus duplicate entries, minus incomplete records
#      (incomplete choice tasks, missing next-vehicle type, or a missing
#      class-membership covariate; no-vehicle households are kept).
#   2. Quality screens, applied in order: hidden bot trap, failed attention
#      check, same non-opt-out answer in all six tasks, battery choice section
#      under 30 seconds.
# The final count must equal the respondents in data_apollo_battery.parquet.

# Counts before data.parquet (from 0_complete_response.R console output and
# data/data_cleaning_check_versions.xlsx): reached the end page after the
# screener, then duplicates and missing next-vehicle type removed there.
pre <- tribble(
  ~platform  , ~completed , ~duplicate , ~missing_type ,
  "Prolific" , 712 + 2362 , 4 + 1      , 0 + 1         ,
  "Dynata"   , 594        , 0          , 1
)

# Respondents in data.parquet (after 0_complete_response.R) ----
prolific_r1 <- read_parquet(here("data", "prolific_testing", "data.parquet")) |>
  mutate(psid = prolific_pid, platform = "Prolific")
prolific_r24 <- read_parquet(here(
  "data",
  "prolific_testing",
  "data_round_2+3+4_may_26.parquet"
)) |>
  mutate(psid = prolific_pid, platform = "Prolific")
dynata <- read_parquet(here("data", "dynata_testing", "data.parquet")) |>
  mutate(platform = "Dynata")

keep_cols <- c(
  "psid", "platform", "attention_check_toyota",
  "attitudes_2_a_attention_check_agree", "time_min_battery_cbc",
  paste0("battery_cbc_q", 1:6, "_button"),
  paste0("vehicle_cbc_q", 1:6, "_button"),
  "attitudes_1_b_ev_range", "attitudes_2_b_risk_taker",
  "attitudes_2_a_ev_battery_environment", "attitudes_2_a_ev_battery_function",
  "charger_access", "household_veh_count", "household_veh_fuel",
  "primary_veh_range", "hh_income", "zip_code"
)

raw <- bind_rows(
  prolific_r1 |> select(any_of(keep_cols)),
  prolific_r24 |> select(any_of(keep_cols)),
  dynata |> select(any_of(keep_cols))
)

raw |> count(platform) # 3,068 Prolific, 593 Dynata

# Income after the ZIP-code median fill (3ab_get_missing_income.R) where
# available; respondents outside data_clean_variables keep their raw value.
income_filled <- read_parquet(here(
  "data",
  "dynata_prolific_joint",
  "data_clean_variables.parquet"
)) |>
  distinct(psid, hhincome_num)

same_non_optout <- function(q1, q2, q3, q4, q5, q6) {
  (q1 == q2) & (q2 == q3) & (q3 == q4) & (q4 == q5) & (q5 == q6) &
    (q1 != "option_4")
}

flags <- raw |>
  left_join(income_filled, by = join_by(psid), relationship = "many-to-one") |>
  mutate(
    battery_incomplete = if_any(starts_with("battery_cbc_q"), is.na),
    vehicle_incomplete = if_any(starts_with("vehicle_cbc_q"), is.na),
    # Prolific approval also checked the vehicle DCE; Dynata battery cleaning
    # checked the battery DCE only.
    incomplete_tasks = battery_incomplete |
      (platform == "Prolific" & vehicle_incomplete),
    no_vehicle = household_veh_count %in% 0,
    income = coalesce(hhincome_num, as.numeric(hh_income)),
    missing_covariate = is.na(attitudes_1_b_ev_range) |
      is.na(attitudes_2_b_risk_taker) |
      is.na(attitudes_2_a_ev_battery_environment) |
      is.na(attitudes_2_a_ev_battery_function) |
      is.na(charger_access) |
      is.na(income) |
      (!no_vehicle & (is.na(household_veh_fuel) | is.na(primary_veh_range))),
    incomplete_record = incomplete_tasks | missing_covariate,
    bot = !is.na(attention_check_toyota),
    attention_fail = !(attitudes_2_a_attention_check_agree %in% "strongly_agree"),
    straightline = coalesce(
      same_non_optout(
        battery_cbc_q1_button, battery_cbc_q2_button, battery_cbc_q3_button,
        battery_cbc_q4_button, battery_cbc_q5_button, battery_cbc_q6_button
      ),
      FALSE
    ) |
      (platform == "Prolific" &
        coalesce(
          same_non_optout(
            vehicle_cbc_q1_button, vehicle_cbc_q2_button, vehicle_cbc_q3_button,
            vehicle_cbc_q4_button, vehicle_cbc_q5_button, vehicle_cbc_q6_button
          ),
          FALSE
        )),
    # A missing section timer is dropped by the cleaning scripts' >= 0.5 filter
    speeder = is.na(time_min_battery_cbc) | time_min_battery_cbc < 0.5
  )

# Sequential exclusions, in the agreed order ----
flow <- flags |>
  mutate(
    step = case_when(
      incomplete_record ~ "incomplete_record",
      bot ~ "bot",
      attention_fail ~ "attention_fail",
      straightline ~ "straightline",
      speeder ~ "speeder",
      TRUE ~ "final"
    )
  )

counts <- flow |>
  mutate(step = factor(step, levels = c(
    "incomplete_record", "bot", "attention_fail", "straightline", "speeder",
    "final"
  ))) |>
  count(platform, step, .drop = FALSE) |>
  pivot_wider(names_from = step, values_from = n, values_fill = 0) |>
  left_join(pre, by = join_by(platform)) |>
  mutate(
    eligible_complete = completed - duplicate - missing_type - incomplete_record
  ) |>
  select(
    platform, completed, duplicate, missing_type, incomplete_record,
    eligible_complete, bot, attention_fail, straightline, speeder, final
  )

counts <- bind_rows(
  counts,
  counts |> summarise(platform = "Total", across(where(is.numeric), sum))
)
print(counts, width = Inf)

# Check against the analysis sample ----
model_psid <- unique(read_parquet(here(
  "data",
  "dynata_prolific_joint",
  "data_apollo_battery.parquet"
))$psid)

final_psid <- flow$psid[flow$step == "final"]
c(
  flow_final = length(final_psid),
  model_sample = length(model_psid),
  in_both = length(intersect(final_psid, model_psid))
)

# Components of the incomplete-record step
flags |>
  summarise(
    missing_covariate_only = sum(missing_covariate & !incomplete_tasks),
    n_incomplete_tasks = sum(incomplete_tasks),
    .by = platform
  )

write_csv(
  counts,
  here(
    "code",
    "output",
    "model_output",
    "battery_analysis",
    "0_sample_flow.csv"
  )
)
