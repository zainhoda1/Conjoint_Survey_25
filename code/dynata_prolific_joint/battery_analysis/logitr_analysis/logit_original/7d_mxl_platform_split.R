source(here::here('code', 'setup.R'))

# Platform robustness check (R2 Comment 5).
#
# Split-sample WTP-space MXL by recruitment platform (Prolific vs. Dynata),
# with the same specification and settings as the main model in
# 3_mxl_model_battery_loss.R and the treatment split in 7a. Each platform gets
# its own scale parameter, so a difference in choice consistency between panels
# cannot appear as a difference in WTP.

# Data Upload----

data_model <- read_parquet(here(
  "data",
  "dynata_prolific_joint",
  "data_apollo_battery.parquet"
))

platform <- read_parquet(here(
  "data",
  "dynata_prolific_joint",
  "data_joint_battery.parquet"
)) |>
  distinct(psid, data_source) |>
  mutate(dynata = data_source == "dynata")

data_dce <- read_parquet(here(
  "data",
  "dynata_prolific_joint",
  "data_logitr_dce_covariate_battery.parquet"
)) |>
  filter(psid %in% data_model$psid) |>
  left_join(platform, by = join_by(psid), relationship = "many-to-one")

data_prolific <- data_dce |> filter(!dynata)
data_dynata <- data_dce |> filter(dynata)

n_distinct(data_prolific$respID) # 2,770
n_distinct(data_dynata$respID) # 474

# Estimate MXL model----
## Same random parameters and settings as the saved main model
## (mxl_wtp_model_all.RData: 1000 Sobol draws, 10 multi-starts)
randPars <- c(
  mileage = "n",
  battery_range_year3 = "n",
  battery_range_loss = "n",
  battery_refurbishpackreplace = "n",
  battery_refurbishcellreplace = "n"
)
numDraws <- 1000
numCores <- 1

mxl_model_wtp <- function(data, start_vals) {
  set.seed(6789)
  model <- logitr(
    data = data,
    outcome = "choice",
    obsID = "obsID",
    panelID = "respID",
    pars = c(
      "mileage",
      "battery_range_year3",
      "battery_range_loss",
      "battery_refurbishpackreplace",
      "battery_refurbishcellreplace",
      "no_choice"
    ),
    scalePar = 'price',
    randPars = randPars,
    numMultiStarts = 10,
    drawType = "sobol",
    numDraws = numDraws,
    numCores = numCores,
    startVals = start_vals
  )
  cat('n =', length(unique(data$respID)), '\n')
  return(model)
}

## model estimation ----

## Start both platforms from the pooled WTP estimates (see 7a).
load(here(
  "code",
  "output",
  "model_output",
  "battery_analysis",
  "logitr",
  "mxl_wtp_model_all.RData"
))
start_vals <- coef(wtp_model_all)

### Prolific
wtp_model_prolific <- mxl_model_wtp(data_prolific, start_vals)
summary(wtp_model_prolific)

### Dynata
wtp_model_dynata <- mxl_model_wtp(data_dynata, start_vals)
summary(wtp_model_dynata)

## model save ----
save(
  wtp_model_prolific,
  wtp_model_dynata,
  file = here(
    "code",
    "output",
    "model_output",
    "battery_analysis",
    "logitr",
    "mxl_wtp_model_platform_split.RData"
  )
)

## Mean WTP differences (Dynata - Prolific), independent samples ----
compare <- tibble(
  parameter = names(coef(wtp_model_prolific)),
  is_sd = str_starts(parameter, "sd_"),
  prolific = if_else(is_sd, abs(coef(wtp_model_prolific)), coef(wtp_model_prolific)),
  dynata = if_else(is_sd, abs(coef(wtp_model_dynata)), coef(wtp_model_dynata)),
  diff = dynata - prolific,
  se_diff = sqrt(logitr::se(wtp_model_prolific)^2 + logitr::se(wtp_model_dynata)^2), # fixest masks se()
  z = diff / se_diff,
  p = 2 * pnorm(-abs(z))
)
print(compare, n = Inf)

## Wald test on the six mean WTPs
mean_pars <- c(
  "mileage", "battery_range_year3", "battery_range_loss",
  "battery_refurbishpackreplace", "battery_refurbishcellreplace", "no_choice"
)
d <- coef(wtp_model_dynata)[mean_pars] - coef(wtp_model_prolific)[mean_pars]
V <- vcov(wtp_model_dynata)[mean_pars, mean_pars] + vcov(wtp_model_prolific)[mean_pars, mean_pars]
wald <- as.numeric(t(d) %*% solve(V) %*% d)
c(wald = wald, df = length(d), p = pchisq(wald, length(d), lower.tail = FALSE))

write_csv(
  compare,
  here(
    "code",
    "output",
    "model_output",
    "battery_analysis",
    "logitr",
    "0_platform_wtp_compare.csv"
  )
)
