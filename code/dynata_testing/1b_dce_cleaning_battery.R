source(here::here('code', 'setup.R'))

# Import raw data

data_raw <- read_parquet(here(
  "data",
  "dynata_testing",
  "data.parquet"
))

# Read in choice questions and join it to the choice_data
survey_battery <- read_parquet(here(
  "data",
  "shiny_download",
  "survey_d_data",
  'design_battery.parquet'
))

nrow(data_raw)

## Checking input data:

data_raw %>%
  group_by(next_veh_style, budget) %>%
  count()

# Compute time values for each page
data <- data_raw %>%
  # Select important columns
  select(
    psid,
    time_start,
    time_min_total,
    time_min_battery_cbc,
    battery_respID,
    next_veh_budget,
    vehicle_type = next_veh_style,
    budget,
    starts_with("battery_cbc_q"),
    attitudes_2_a_attention_check_agree
  ) %>%
  select(-next_veh_budget) %>%
  rename(respID = battery_respID)


nrow(data)

# Battery filtering ----

# Drop anyone who didn't complete all choice questions
data_battery <- data %>%
  filter(!is.na(battery_cbc_q1_button)) %>%
  filter(!is.na(battery_cbc_q2_button)) %>%
  filter(!is.na(battery_cbc_q3_button)) %>%
  filter(!is.na(battery_cbc_q4_button)) %>%
  filter(!is.na(battery_cbc_q5_button)) %>%
  filter(!is.na(battery_cbc_q6_button))

print("Drop anyone who didn't complete all choice questions")
nrow(data_battery)

# Drop anyone who answered the same question for all choice questions except no-choice
data_battery <- data_battery %>%
  mutate(
    cbc_all_same = (battery_cbc_q1_button == battery_cbc_q2_button) &
      (battery_cbc_q2_button == battery_cbc_q3_button) &
      (battery_cbc_q3_button == battery_cbc_q4_button) &
      (battery_cbc_q4_button == battery_cbc_q5_button) &
      (battery_cbc_q5_button == battery_cbc_q6_button) &
      (battery_cbc_q2_button != 'option_4')
  ) %>%
  filter(!cbc_all_same) %>%
  select(-cbc_all_same)

print("Drop anyone who answered the same question for all choice questions except no-choice")
nrow(data_battery)

# Drop anyone who failed the embedded attention check ("Please select
# Strongly agree" row in the refurbished-battery attitude matrix). Added
# 2026-12-21 for the battery paper R1; battery pipeline only.
data_battery <- data_battery %>%
  filter(attitudes_2_a_attention_check_agree %in% "strongly_agree") %>%
  select(-attitudes_2_a_attention_check_agree)

print("Drop anyone who failed the embedded attention check")
nrow(data_battery)

# Drop respondents who went too fast
# Look at summary of completion times
summary(data_battery$time_min_total)
summary(data_battery$time_min_battery_cbc)

# Drop anyone who finished the choice question section in under 30 seconds
data_battery <- data_battery %>%
  filter(time_min_battery_cbc >= 0.5) %>%
  # drop duplicate respondents only. respID is the design version and repeats
  # across the car/SUV x budget blocks, so distinct(respID) alone dropped
  # different respondents who were shown different designs.
  distinct(respID, psid, .keep_all = TRUE)

print("Drop anyone who finished the choice question section in under 30 seconds")
nrow(data_battery)

# Create battery choice data ---------

# First convert the data to long format
choice_data_battery <- data_battery %>%
  pivot_longer(
    cols = battery_cbc_q1_button:battery_cbc_q6_button,
    names_to = "qID",
    values_to = "choice"
  ) %>%
  # Convert the qID variable and choice column to a number
  mutate(
    qID = parse_number(qID),
    choice = parse_number(choice)
  ) %>%
  left_join(
    survey_battery,
    by = c("vehicle_type", "budget", "respID", "qID")
  ) %>%
  # Convert choice column to 1 or 0 based on if the alternative was chosen
  mutate(
    choice = ifelse(choice == altID, 1, 0)
  )

# head(choice_data_battery)

# Remove bad respID

# Create new values for respID & obsID
nRespondents <- nrow(data_battery)
nAlts <- max(survey_battery$altID)
nQuestions <- max(survey_battery$qID)
choice_data_battery$respID <- rep(seq(nRespondents), each = nAlts * nQuestions)
choice_data_battery$obsID <- rep(seq(nRespondents * nQuestions), each = nAlts)

# Reorder columns - it's nice to have the "ID" variables first
choice_data_battery <- choice_data_battery %>%
  select(ends_with("ID"), "choice", everything())

# Fix no choice coding for battery health attributes
choice_data_battery <- choice_data_battery %>%
  mutate(
    battery_health_year0 = ifelse(no_choice, NA, battery_health_year0),
    battery_health_year3 = ifelse(no_choice, NA, battery_health_year3),
    battery_health_year8 = ifelse(no_choice, NA, battery_health_year8)
  ) %>%
  select(-battery_condition)

head(choice_data_battery)

# Save cleaned data for modeling
write_parquet(
  choice_data_battery,
  here(
    "data",
    "dynata_testing",
    "choice_data_battery.parquet"
  )
)

