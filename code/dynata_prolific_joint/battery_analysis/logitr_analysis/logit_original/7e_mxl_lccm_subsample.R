source(here::here('code', 'setup.R'))

# LCCM-subsample check (R2 Comment 5).
#
# Re-estimates the main WTP-space MXL on the 3,079 respondents used in the
# latent class model (complete covariates), to check whether excluding the 165
# respondents with missing covariates changes the aggregate valuations.
# Same specification and settings as 3_mxl_model_battery_loss.R.

# Data Upload----

data_model <- read_parquet(here(
  "data",
  "dynata_prolific_joint",
  "data_apollo_battery.parquet"
))

lccm_ids <- read_parquet(here(
  "code",
  "output",
  "model_output",
  "battery_analysis",
  "apollo",
  "0_Combined_6c_class_probabilities.parquet"
))$respID

lccm_psid <- data_model |>
  filter(respID %in% lccm_ids) |>
  distinct(psid) |>
  pull(psid)

data_dce <- read_parquet(here(
  "data",
  "dynata_prolific_joint",
  "data_logitr_dce_covariate_battery.parquet"
)) |>
  filter(psid %in% lccm_psid)

n_distinct(data_dce$respID) # 3,079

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

load(here(
  "code",
  "output",
  "model_output",
  "battery_analysis",
  "logitr",
  "mxl_wtp_model_all.RData"
))

wtp_model_lccm_sample <- mxl_model_wtp(data_dce, coef(wtp_model_all))
summary(wtp_model_lccm_sample)

save(
  wtp_model_lccm_sample,
  file = here(
    "code",
    "output",
    "model_output",
    "battery_analysis",
    "logitr",
    "mxl_wtp_model_lccm_sample.RData"
  )
)

## Compare with the full-sample model (dollars) ----
tibble(
  parameter = names(coef(wtp_model_all)),
  full = round(coef(wtp_model_all) * 1e4, -1),
  lccm_sample = round(coef(wtp_model_lccm_sample) * 1e4, -1)
) |>
  print(n = Inf)
