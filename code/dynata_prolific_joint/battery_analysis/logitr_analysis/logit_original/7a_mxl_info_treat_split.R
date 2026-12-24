source(here::here('code', 'setup.R'))

# Information treatment test (R2 Comment 1, analysis A1).
#
# Split-sample WTP-space MXL by treatment arm, with the same specification and
# settings as the main model in 3_mxl_model_battery_loss.R. Estimating each arm
# separately gives each arm its own scale parameter, which is equivalent to a
# pooled model with treatment x attribute interactions on every WTP and on the
# scale. logitr cannot let the scale vary with a covariate in a pooled model,
# so this is how a scale difference is kept from appearing as a WTP difference.
#
# Difference tests are in 7b_info_treat_compare.R.

# Data Upload----

data_model <- read_parquet(here(
  "data",
  "dynata_prolific_joint",
  "data_apollo_battery.parquet"
))

data_dce <- read_parquet(here(
  "data",
  "dynata_prolific_joint",
  "data_logitr_dce_covariate_battery.parquet"
))

data_dce <- data_dce |>
  filter(psid %in% data_model$psid)

# battery_info_treat: 0 = basic information, 1 = extended information
data_basic <- data_dce |> filter(battery_info_treat == 0)
data_extended <- data_dce |> filter(battery_info_treat == 1)

n_distinct(data_basic$respID) # 1,577
n_distinct(data_extended$respID) # 1,667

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

## Start both arms from the pooled WTP estimates. The pooled model is nested in
## the split model, so starting there keeps each arm from stopping at a local
## optimum worse than the pooled fit (which makes the LR test in 7b invalid).
load(here(
  "code",
  "output",
  "model_output",
  "battery_analysis",
  "logitr",
  "mxl_wtp_model_all.RData"
))
start_vals <- coef(wtp_model_all)

### Basic information arm
wtp_model_basic <- mxl_model_wtp(data_basic, start_vals)
summary(wtp_model_basic)

### Extended information arm
wtp_model_extended <- mxl_model_wtp(data_extended, start_vals)
summary(wtp_model_extended)

## model save ----
save(
  wtp_model_basic,
  file = here(
    "code",
    "output",
    "model_output",
    "battery_analysis",
    "logitr",
    "mxl_wtp_model_basic_info.RData"
  )
)

save(
  wtp_model_extended,
  file = here(
    "code",
    "output",
    "model_output",
    "battery_analysis",
    "logitr",
    "mxl_wtp_model_extended_info.RData"
  )
)
