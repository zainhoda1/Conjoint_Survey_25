source(here::here('code', 'setup.R'))

# R2 Comment 3, analysis C3: summary of the multi-start runs from
# 2h_6c_3threshold_multistart.R and 2h_7c_3threshold_multistart.R.
# For each number of classes: final LL of every run, how many runs reach the
# best LL (within 1 LL unit), and whether those runs recover the reported
# model (same LL and the same set of class-specific price coefficients).

model_dir <- here("code", "output", "model_output", "battery_analysis", "apollo")
ms_dir <- file.path(model_dir, "multistart")

runs <- tibble(file = list.files(ms_dir, pattern = "^multistart_lc_\\dc_\\d+\\.rds$", full.names = TRUE)) |>
  mutate(
    k = as.integer(str_extract(basename(file), "(?<=lc_)\\d")),
    res = purrr::map(file, readRDS),
    run = map_int(res, "run"),
    LL = map_dbl(res, "LL"),
    successful = map_lgl(res, "successful"),
    # Class-specific price coefficients, sorted, as a label-free fingerprint
    price = purrr::map(res, \(r) sort(r$estimate[str_starts(names(r$estimate), "b_price_")]))
  )

# Reported models
reported <- tibble(k = c(6L, 7L)) |>
  mutate(
    model = purrr::map(k, \(x) readRDS(file.path(model_dir, paste0("piecewise_rangeloss_car_suv_lc_", x, "c_1_model.rds")))),
    LL_reported = map_dbl(model, "maximum"),
    price_reported = purrr::map(model, \(m) sort(m$estimate[str_starts(names(m$estimate), "b_price_")]))
  ) |>
  select(-model)

runs <- runs |>
  left_join(reported, by = "k") |>
  mutate(
    gap_to_reported = LL - LL_reported,
    max_price_diff = map2_dbl(price, price_reported, \(a, b) max(abs(a - b)))
  )

runs |>
  select(k, run, LL, gap_to_reported, max_price_diff, successful) |>
  arrange(k, desc(LL)) |>
  print(n = Inf)

summary_ms <- runs |>
  summarise(
    n_runs = n(),
    LL_reported = first(LL_reported),
    LL_best = max(LL),
    LL_worst = min(LL),
    n_at_best = sum(LL > max(LL) - 1),
    n_at_reported = sum(abs(gap_to_reported) < 1 & max_price_diff < 0.01),
    .by = k
  )
summary_ms

write_csv(
  runs |> select(k, run, LL, gap_to_reported, max_price_diff, successful),
  file.path(model_dir, "0_multistart_6c_7c_runs.csv")
)
write_csv(summary_ms, file.path(model_dir, "0_multistart_6c_7c_summary.csv"))
