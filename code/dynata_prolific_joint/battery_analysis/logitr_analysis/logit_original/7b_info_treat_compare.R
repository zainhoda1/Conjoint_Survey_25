source(here::here('code', 'setup.R'))

# Information treatment test (R2 Comment 1, analyses A1 and A3).
#
# A1: compare the split-sample WTP-space MXL models from
#     7a_mxl_info_treat_split.R. The two arms are independent samples, so the
#     variance of a difference is the sum of the two variances.
#     - z-test per parameter (mean WTP, |SD|, and the scale parameter)
#     - joint Wald test on the six mean WTP differences
#     - LR test of split vs pooled model (mxl_wtp_model_all.RData, same draws);
#       this test also picks up a scale difference
# A3: distribution of the number of opt-outs (0 to 6) by arm, chi-square test.
#
# WTP units: price is in $10,000, so WTP x 10,000 = dollars per unit of the
# attribute (mileage per 10,000 miles, range per 100 miles, range loss per
# percentage point, refurbishment vs none, no-choice vs a BEV alternative).

model_dir <- here("code", "output", "model_output", "battery_analysis", "logitr")

load(file.path(model_dir, "mxl_wtp_model_basic_info.RData"))
load(file.path(model_dir, "mxl_wtp_model_extended_info.RData"))
load(file.path(model_dir, "mxl_wtp_model_all.RData"))

summary(wtp_model_basic)
summary(wtp_model_extended)

# A1. Parameter-by-parameter differences ----
# SDs from logitr can carry either sign; only the magnitude is meaningful.
par_names <- names(coef(wtp_model_basic))
is_sd <- str_starts(par_names, "sd_")

compare_table <- tibble(
  parameter = par_names,
  basic = coef(wtp_model_basic),
  basic_se = logitr::se(wtp_model_basic), # fixest masks se()
  extended = coef(wtp_model_extended),
  extended_se = logitr::se(wtp_model_extended)
) |>
  mutate(
    basic = if_else(is_sd, abs(basic), basic),
    extended = if_else(is_sd, abs(extended), extended),
    diff = extended - basic,
    diff_se = sqrt(basic_se^2 + extended_se^2),
    z = diff / diff_se,
    p = 2 * pnorm(-abs(z)),
    sig = case_when(
      p < 0.001 ~ "***",
      p < 0.01 ~ "**",
      p < 0.05 ~ "*",
      TRUE ~ ""
    )
  )

print(compare_table, n = Inf, width = Inf)

# Dollar version of the WTP rows (scale parameter excluded)
compare_table |>
  filter(parameter != "scalePar") |>
  mutate(across(c(basic, basic_se, extended, extended_se, diff, diff_se), \(x) {
    round(x * 10000, -1)
  })) |>
  select(parameter, basic, basic_se, extended, extended_se, diff, diff_se, z, sig) |>
  print(n = Inf, width = Inf)

# A1. Joint Wald test on the six mean WTP differences ----
mean_pars <- c(
  "mileage",
  "battery_range_year3",
  "battery_range_loss",
  "battery_refurbishpackreplace",
  "battery_refurbishcellreplace",
  "no_choice"
)
d <- coef(wtp_model_extended)[mean_pars] - coef(wtp_model_basic)[mean_pars]
v <- vcov(wtp_model_extended)[mean_pars, mean_pars] +
  vcov(wtp_model_basic)[mean_pars, mean_pars]
wald_stat <- as.numeric(t(d) %*% solve(v) %*% d)
wald_df <- length(mean_pars)
wald_p <- pchisq(wald_stat, df = wald_df, lower.tail = FALSE)

tibble(test = "Wald, six mean WTPs", stat = wald_stat, df = wald_df, p = wald_p)

# A1. LR test: split vs pooled ----
ll_pooled <- as.numeric(wtp_model_all$logLik)
ll_split <- as.numeric(wtp_model_basic$logLik + wtp_model_extended$logLik)
lr_stat <- 2 * (ll_split - ll_pooled)
lr_df <- length(coef(wtp_model_basic))
lr_p <- pchisq(lr_stat, df = lr_df, lower.tail = FALSE)

tibble(
  test = "LR, split vs pooled",
  ll_basic = as.numeric(wtp_model_basic$logLik),
  ll_extended = as.numeric(wtp_model_extended$logLik),
  ll_pooled = ll_pooled,
  stat = lr_stat,
  df = lr_df,
  p = lr_p
)

# A3. Number of opt-outs (0 to 6) by arm ----
data_model <- read_parquet(here(
  "data",
  "dynata_prolific_joint",
  "data_apollo_battery.parquet"
))

data_dce <- read_parquet(here(
  "data",
  "dynata_prolific_joint",
  "data_logitr_dce_covariate_battery.parquet"
)) |>
  filter(psid %in% data_model$psid)

optout_counts <- data_dce |>
  filter(no_choice == 1) |>
  summarise(n_optout = sum(choice), .by = c(respID, battery_info_treat)) |>
  mutate(
    treatment = if_else(battery_info_treat == 1, "Extended", "Basic"),
    n_optout = factor(n_optout, levels = 0:6)
  )

optout_table <- table(optout_counts$treatment, optout_counts$n_optout)
optout_table
round(prop.table(optout_table, margin = 1) * 100, 1)

optout_chisq <- chisq.test(optout_table)
optout_chisq

# Mean number of opt-outs per respondent, for the text
optout_counts |>
  summarise(
    n = n(),
    mean_optout = mean(as.numeric(as.character(n_optout))),
    .by = treatment
  )

# Save ----
write_csv(
  compare_table,
  file.path(model_dir, "0_info_treat_wtp_compare.csv")
)

write_csv(
  tibble(
    test = c("Wald, six mean WTPs", "LR, split vs pooled", "Chi-square, opt-out count 0-6"),
    stat = c(wald_stat, lr_stat, unname(optout_chisq$statistic)),
    df = c(wald_df, lr_df, unname(optout_chisq$parameter)),
    p = c(wald_p, lr_p, optout_chisq$p.value)
  ),
  file.path(model_dir, "0_info_treat_joint_tests.csv")
)
