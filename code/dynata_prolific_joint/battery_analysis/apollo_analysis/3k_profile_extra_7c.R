source(here::here('code', 'setup.R'))

# R2 Comment 3: who is in the additional class of the seven-class model?
# The additional class draws mainly from six-class Classes 2 and 6
# (3i_compare_6c_7c.R). This script compares its members with the members of
# Classes 2 and 6 who stay in their matching class, on observed choice
# behavior, response time, and stated characteristics.

model_dir <- here("code", "output", "model_output", "battery_analysis", "apollo")

load_lc <- function(k) {
  list(
    model = readRDS(file.path(model_dir, paste0("piecewise_rangeloss_car_suv_lc_", k, "c_1_model.rds"))),
    inputs = readRDS(file.path(model_dir, paste0("car_suv_lc_", k, "c_apollo_inputs_piecewise_rangeloss.rds"))),
    prob = readRDS(file.path(model_dir, paste0("car_suv_lc_", k, "c_apollo_probabilities_piecewise_rangeloss.rds")))
  )
}
lc6 <- load_lc(6)
lc7 <- load_lc(7)

paper_class <- c(a = "Class 5", b = "Class 1", c = "Class 3", d = "Class 6", e = "Class 2", f = "Class 4")

modal <- function(lc) {
  post <- apollo_conditionals(lc$model, lc$prob, lc$inputs)
  m <- as.matrix(post[, -1])
  tibble(respID = post[[1]], modal = letters[max.col(m, ties.method = "first")])
}

# Additional 7c class = "d" (no majority source class, see 3i)
assign <- modal(lc6) |>
  transmute(respID, class6 = paper_class[modal]) |>
  left_join(modal(lc7) |> rename(class7 = modal), by = "respID") |>
  mutate(
    group = case_when(
      class7 == "d" ~ str_c("Additional (from ", class6, ")"),
      class6 == "Class 2" & class7 == "e" ~ "Class 2 (stays)",
      class6 == "Class 6" & class7 == "f" ~ "Class 6 (stays)",
      TRUE ~ NA_character_
    )
  ) |>
  filter(!is.na(group))

count(assign, group)

# Choice-task behavior, one row per respondent ----
db <- lc7$inputs$database

task <- db |>
  mutate(
    chose_bev = choice %in% 1:3,
    price_chosen = case_when(choice == 1 ~ price_1, choice == 2 ~ price_2, choice == 3 ~ price_3),
    min_price = pmin(price_1, price_2, price_3),
    range_chosen = case_when(
      choice == 1 ~ battery_range_year3_1, choice == 2 ~ battery_range_year3_2, choice == 3 ~ battery_range_year3_3
    ),
    max_range = pmax(battery_range_year3_1, battery_range_year3_2, battery_range_year3_3),
    refurb_chosen = case_when(
      choice == 1 ~ battery_refurbishpackreplace_1 + battery_refurbishcellreplace_1,
      choice == 2 ~ battery_refurbishpackreplace_2 + battery_refurbishcellreplace_2,
      choice == 3 ~ battery_refurbishpackreplace_3 + battery_refurbishcellreplace_3
    ),
    n_refurb_offered = battery_refurbishpackreplace_1 + battery_refurbishcellreplace_1 +
      battery_refurbishpackreplace_2 + battery_refurbishcellreplace_2 +
      battery_refurbishpackreplace_3 + battery_refurbishcellreplace_3
  )

resp <- task |>
  summarise(
    n_optout = sum(choice == 4),
    # among tasks where a BEV was chosen
    pct_cheapest = mean(price_chosen[chose_bev] == min_price[chose_bev]),
    pct_longest_range = mean(range_chosen[chose_bev] == max_range[chose_bev]),
    # refurbished battery chosen when at least one original battery was offered
    pct_refurb_when_original_offered = mean(refurb_chosen[chose_bev & n_refurb_offered < 3] == 1),
    # same alternative position in every task (a sign of low attention)
    same_position_all6 = n_distinct(choice) == 1,
    psid = first(psid),
    .by = respID
  )

# The saved Apollo database predates the duration columns, so join them from
# the current data file by psid
durations <- read_parquet(here("data", "dynata_prolific_joint", "data_apollo_battery.parquet")) |>
  distinct(psid, duration_battery_dce)
resp <- resp |> left_join(durations, by = "psid")

indiv <- db |>
  distinct(respID, .keep_all = TRUE) |>
  transmute(
    respID,
    extended_info = battery_info_treat == 1,
    price_sensitive = ATT_price_sensitive > 3,
    range_anxiety = ATT_range_anxiety > 3,
    likely_used_bev = next_veh_fuel_used_bev >= 4,
    knowledge_ev = knowledge_ev == 1,
    income_k = hhincome_num / 1000,
    budget_k = next_veh_budget_k,
    age = age_num
  )

profile <- assign |>
  left_join(resp, by = "respID") |>
  left_join(indiv, by = "respID") |>
  summarise(
    n = n(),
    mean_optout = mean(n_optout),
    pct_never_optout = mean(n_optout == 0) * 100,
    pct_cheapest = mean(pct_cheapest, na.rm = TRUE) * 100,
    pct_longest_range = mean(pct_longest_range, na.rm = TRUE) * 100,
    pct_refurb_chosen = mean(pct_refurb_when_original_offered, na.rm = TRUE) * 100,
    pct_same_position = mean(same_position_all6) * 100,
    median_dce_sec = median(duration_battery_dce, na.rm = TRUE),
    pct_extended_info = mean(extended_info) * 100,
    pct_price_sensitive = mean(price_sensitive, na.rm = TRUE) * 100,
    pct_range_anxiety = mean(range_anxiety, na.rm = TRUE) * 100,
    pct_likely_used_bev = mean(likely_used_bev, na.rm = TRUE) * 100,
    pct_knowledge_ev = mean(knowledge_ev, na.rm = TRUE) * 100,
    mean_income_k = mean(income_k, na.rm = TRUE),
    mean_budget_k = mean(budget_k, na.rm = TRUE),
    mean_age = mean(age, na.rm = TRUE),
    .by = group
  ) |>
  arrange(group)

print(profile, width = Inf)

write_csv(profile, file.path(model_dir, "0_7c_extra_class_profile.csv"))

# How close to "never a refurbished battery" is the additional class?
# Share of respondents who never chose a refurbished battery when an
# original one was in the choice set
assign |>
  left_join(resp, by = "respID") |>
  mutate(group2 = if_else(str_starts(group, "Additional"), "Additional class", group)) |>
  summarise(
    n = n(),
    pct_never_refurb = mean(pct_refurb_when_original_offered == 0, na.rm = TRUE) * 100,
    .by = group2
  )

# Share of all 2,916 respondents who never chose a refurbished battery when an
# original one was offered (among those who chose at least one BEV)
resp |>
  filter(!is.na(pct_refurb_when_original_offered)) |>
  summarise(n = n(), pct_never_refurb = mean(pct_refurb_when_original_offered == 0) * 100)
