source(here::here('code', 'setup.R'))

# ----Data----
## ----Load dataset----

data_dce <- read_parquet(here(
  "data",
  "dynata_prolific_joint",
  "data_joint_battery.parquet"
)) %>%
  mutate(respID_qID = paste0(respID, "_", qID))

# n_distinct(data_dce$respID)
# n_distinct(data_dce$psid)

# ### subset
# ###  BEV price >20K
# bev_price <- data_dce %>%
#   filter(!is.na(powertrain) & price >= 20000)
# ### at least see 3 choice sets that include BEV
# bev_count <- bev_price %>%
#   group_by(respID, powertrain) %>%
#   count() %>%
#   filter(powertrain == "bev" & n > 2)
# ### among the 3 choice sets, at least see different price
# veh_price <- data_dce %>%
#   filter(!is.na(powertrain)) %>%
#   filter(
#     respID %in% bev_count$respID & respID_qID %in% bev_price$respID_qID
#   ) %>%
#   filter(powertrain == "bev") %>%
#   group_by(respID, price) %>%
#   count() %>%
#   group_by(respID) %>%
#   count() %>%
#   filter(n >= 2) %>%
#   as.data.frame()
#
# data_dce <- data_dce %>%
#   filter(
#     respID %in% veh_price$respID & respID_qID %in% bev_price$respID_qID
#   ) %>%
#   select(-respID_qID)
#

data_variable <- read_parquet(here(
  "data",
  "dynata_prolific_joint",
  "data_clean_variables.parquet"
))

data_variable <- data_variable %>%
  select(
    psid,
    next_veh_budget,
    ends_with("_num"),
    ends_with("_cate"),
    starts_with("ATT_"),
    starts_with("FA_"),
    starts_with("knowledge_"),
    starts_with("Veh_"),
    starts_with("EV_"),
    starts_with("next_veh_fuel_"),
    battery_info_treat
  ) %>%
  mutate(
    hhincome_num_10k = hhincome_num / 10000,
    next_veh_budget_k = next_veh_budget / 1000
  )

# Battery paper R1 (2026-12-21): one analysis sample for the MXL and the LCCM.
# Households with no vehicle skip the fuel and primary-vehicle questions, so
# they get their own fuel level instead of NA. 3a_variable_cleaning.R intends
# this but its is.na() rule runs first; it is fixed here, not in 3a, because
# 3a is shared with the vehicle paper. Primary-vehicle range is set to 0 for
# them in a separate LCCM column (the no-vehicle dummy absorbs the level).
# Respondents missing any class-membership covariate are then dropped.
data_variable <- data_variable |>
  mutate(
    Veh_hh_fuel = if_else(
      Veh_hh_count %in% 0 & is.na(Veh_hh_fuel),
      "no_vehicle",
      Veh_hh_fuel
    ),
    Veh_primary_range_lc = if_else(
      Veh_hh_fuel %in% "no_vehicle",
      0,
      Veh_primary_range
    )
  ) |>
  filter(if_all(
    c(
      ATT_range_anxiety,
      ATT_risktaker,
      ATT_EVB_environment,
      ATT_EVB_function,
      EV_charger,
      knowledge_ev,
      hhincome_num_10k,
      Veh_hh_fuel,
      Veh_primary_range_lc
    ),
    \(x) !is.na(x)
  ))

# variable correlation
# cor(
#   data_variable$next_veh_budget,
#   data_variable$hhincome_num,
#   use = "complete.obs"
# )

## ----Data Processing----
data_dce <- data_dce %>%
  mutate(
    mileage = mileage / 10000, #3 - 6
    price = price / 10000, # 0.5 - 6
    battery_range_year0 = battery_range_year0 / 100, # 1-3
    battery_range_year3 = battery_range_year3 / 100, # 1-3
    battery_range_year8 = battery_range_year8 / 100, # 0.5 - 2
    battery_degradation = (battery_degradation * 100)
  )

## ---- Dummy encode----
data_dce_dummy <- cbc_encode(
  data_dce %>%
    select(!c(psid, price, respID_qID)),
  coding = 'dummy',
  ref_levels = list(battery_refurbish = 'original', budget = 'low')
) %>%
  as.data.frame()

data_dce_dummy <- cbind(
  data_dce_dummy,
  data_dce %>%
    select(psid, price, respID_qID) %>%
    mutate(price = case_when(is.na(price) ~ 0, T ~ price))
)

data_dce_dummy_apollo <- data_dce_dummy %>%
  select(
    psid,
    respID,
    qID,
    altID,
    choice,
    mileage,
    battery_range_year0,
    battery_range_year3,
    battery_range_year8,
    battery_degradation,
    battery_refurbishcellreplace,
    battery_refurbishpackreplace,
    price,
    vehicle_typesuv
  ) %>%
  pivot_wider(
    id_cols = c(psid, respID, qID, vehicle_typesuv),
    names_from = altID,
    values_from = c(
      mileage,
      battery_range_year0,
      battery_degradation,
      battery_range_year3,
      battery_range_year8,
      battery_refurbishcellreplace,
      battery_refurbishpackreplace,
      price,
      choice
    ),
    names_glue = "{.value}_{altID}"
  ) %>%
  mutate(
    choice = case_when(
      choice_1 == 1 ~ 1,
      choice_2 == 1 ~ 2,
      choice_3 == 1 ~ 3,
      choice_4 == 1 ~ 4
    )
  ) %>%
  select(-c(choice_1, choice_2, choice_3, choice_4))


data_covariate <- data_dce_dummy_apollo %>%
  inner_join(data_variable, by = "psid") # complete-case sample (see above)
# n_distinct(data_covariate$psid) #373

data_covariate_num <- data_covariate %>%
  mutate(
    across(
      any_of(c(
        "ATT_range_anxiety",
        "ATT_EVB_environment",
        "ATT_EVB_function",
        "ATT_price_sensitive",
        "ATT_techsavvy",
        "ATT_risktaker"
      )),
      ~ case_when(
        grepl("strongly_disagree", ., ignore.case = TRUE) ~ 1,
        grepl("somewhat_disagree", ., ignore.case = TRUE) ~ 2,
        grepl("neutral", ., ignore.case = TRUE) ~ 3,
        grepl("somewhat_agree", ., ignore.case = TRUE) ~ 4,
        grepl("strongly_agree", ., ignore.case = TRUE) ~ 5,
        TRUE ~ NA
      )
    ),
    across(
      any_of(c(
        "next_veh_fuel_new_bev",
        "next_veh_fuel_used_bev",
        "next_veh_fuel_new_phev",
        "next_veh_fuel_used_phev"
      )),
      ~ case_when(
        grepl("very_unlikely", ., ignore.case = TRUE) ~ 1,
        grepl("somewhat_unlikely", ., ignore.case = TRUE) ~ 2,
        grepl("neutral", ., ignore.case = TRUE) ~ 3,
        grepl("somewhat_likely", ., ignore.case = TRUE) ~ 4,
        grepl("very_likely", ., ignore.case = TRUE) ~ 5,
        TRUE ~ NA
      )
    ),
    ATT_climate = case_when(
      grepl("not_at_all", ATT_climate, ignore.case = TRUE) ~ 1,
      grepl("a_little", ATT_climate, ignore.case = TRUE) ~ 2,
      grepl("moderate", ATT_climate, ignore.case = TRUE) ~ 3,
      grepl("a_lot", ATT_climate, ignore.case = TRUE) ~ 4,
      grepl("great_deal", ATT_climate, ignore.case = TRUE) ~ 5,
      TRUE ~ NA
    )
  )

data_covariate_dummy <- cbc_encode(
  data_covariate %>%
    select(!psid) %>%
    mutate(
      obsID = row_number(),
      altID = row_number(),
      profileID = row_number()
    ) %>%
    mutate(
      knowledge_gas = as.character(knowledge_gas),
      knowledge_plugin = as.character(knowledge_plugin),
      knowledge_ev = as.character(knowledge_ev),
      knowledge_subsidy = as.character(knowledge_subsidy)
    ),
  coding = 'dummy',
  ref_levels = list(
    gender_cate = 'female',
    ethnicity_cate = 'hispanic',
    race_cate = 'white_only',
    education_cate = 'high_school',
    student_cate = 'student',
    employment_cate = 'full_time',
    hhtenure_cate = 'own',
    hhtype_cate = 'sf_detached',
    ATT_EVB_environment = 'neutral',
    ATT_EVB_function = 'neutral',
    ATT_techsavvy = 'neutral',
    ATT_risktaker = 'neutral',
    ATT_price_sensitive = 'neutral',
    ATT_climate = 'not_at_all',
    ATT_political = 'conservative',
    ATT_voting = 'democratic',
    Veh_hh_fuel = 'icev_only',
    EV_charger = 'no',
    EV_neighbor = 'no',
    knowledge_gas = '0',
    knowledge_plugin = '0',
    knowledge_ev = '0',
    knowledge_subsidy = '0'
  )
) %>%
  as.data.frame()

# ----Survey timing variables (per respondent)----

data_time <- read_parquet(here(
  "data",
  "dynata_prolific_joint",
  "data_joint.parquet"
)) %>%
  mutate(
    across(
      c(
        time_start,
        time_end,
        time_p_battery_pageQ1_button,
        time_p_battery_pageQ2_button,
        time_p_battery_pageQ3_button,
        time_p_battery_pageQ4_button,
        time_p_battery_pageQ5_button,
        time_p_battery_pageQ6_button,
        time_q_battery_cbc_q1_button,
        time_q_battery_cbc_q2_button,
        time_q_battery_cbc_q3_button,
        time_q_battery_cbc_q4_button,
        time_q_battery_cbc_q5_button,
        time_q_battery_cbc_q6_button
      ),
      ~ ymd_hms(., tz = "UTC")
    ),
    duration_q1 = as.numeric(
      time_q_battery_cbc_q1_button - time_p_battery_pageQ1_button,
      units = "secs"
    ),
    duration_q2 = as.numeric(
      time_q_battery_cbc_q2_button - time_p_battery_pageQ2_button,
      units = "secs"
    ),
    duration_q3 = as.numeric(
      time_q_battery_cbc_q3_button - time_p_battery_pageQ3_button,
      units = "secs"
    ),
    duration_q4 = as.numeric(
      time_q_battery_cbc_q4_button - time_p_battery_pageQ4_button,
      units = "secs"
    ),
    duration_q5 = as.numeric(
      time_q_battery_cbc_q5_button - time_p_battery_pageQ5_button,
      units = "secs"
    ),
    duration_q6 = as.numeric(
      time_q_battery_cbc_q6_button - time_p_battery_pageQ6_button,
      units = "secs"
    ),
    duration_battery_dce = as.numeric(
      time_p_battery_pageQ6_button - time_p_battery_pageQ1_button,
      units = "secs"
    ),
    duration_full_survey = as.numeric(
      time_end - time_start,
      units = "secs"
    )
  ) %>%
  select(
    psid,
    duration_q1,
    duration_q2,
    duration_q3,
    duration_q4,
    duration_q5,
    duration_q6,
    duration_battery_dce,
    duration_full_survey
  )

### Loading data from package
database_all <- data_covariate_num %>%
  mutate(
    battery_range_year3_1 = battery_range_year0_1 *
      (1 - battery_degradation_1 / 100)^3,
    battery_range_year3_2 = battery_range_year0_2 *
      (1 - battery_degradation_2 / 100)^3,
    battery_range_year3_3 = battery_range_year0_3 *
      (1 - battery_degradation_3 / 100)^3,
    battery_range_year8_1 = battery_range_year0_1 *
      (1 - battery_degradation_1 / 100)^8,
    battery_range_year8_2 = battery_range_year0_2 *
      (1 - battery_degradation_2 / 100)^8,
    battery_range_year8_3 = battery_range_year0_3 *
      (1 - battery_degradation_3 / 100)^8,
    # battery_range_loss_1 = battery_range_year0_1 - battery_range_year8_1,
    # battery_range_loss_2 = battery_range_year0_2 - battery_range_year8_2,
    # battery_range_loss_3 = battery_range_year0_3 - battery_range_year8_3,

    battery_range_loss_1 = (battery_range_year3_1 - battery_range_year8_1) /
      battery_range_year3_1 *
      100,
    battery_range_loss_2 = (battery_range_year3_2 - battery_range_year8_2) /
      battery_range_year3_2 *
      100,
    battery_range_loss_3 = (battery_range_year3_3 - battery_range_year8_3) /
      battery_range_year3_3 *
      100,

    # battery_range_loss_1 = (battery_range_year0_1 - battery_range_year8_1) /
    #   battery_range_year0_1 *
    #   100,
    # battery_range_loss_2 = (battery_range_year0_2 - battery_range_year8_2) /
    #   battery_range_year0_2 *
    #   100,
    # battery_range_loss_3 = (battery_range_year0_3 - battery_range_year8_3) /
    #   battery_range_year0_3 *
    #   100,
    battery_range_loss_4 = 0,
    battery_range_year0_1_quadratic = battery_range_year0_1^2,
    battery_range_year0_2_quadratic = battery_range_year0_2^2,
    battery_range_year0_3_quadratic = battery_range_year0_3^2,
    battery_range_year0_4_quadratic = 0,
    battery_range_loss_1_quadratic = battery_range_loss_1^2,
    battery_range_loss_2_quadratic = battery_range_loss_2^2,
    battery_range_loss_3_quadratic = battery_range_loss_3^2,
    battery_range_loss_4_quadratic = 0
  ) %>%
  left_join(data_time, by = "psid")

write_parquet(
  database_all,
  here(
    "data",
    "dynata_prolific_joint",
    "data_apollo_battery.parquet"
  )
)
