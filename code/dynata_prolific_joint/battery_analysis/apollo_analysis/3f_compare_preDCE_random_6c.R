source(here::here('code', 'setup.R'))

# R2 Comment 2, random-start check of B1.
# Compares the random-start runs of the pre-DCE covariate model
# (2d_6c_3threshold_preDCE_random.R) with the warm-start run (2c) and the main
# model (2b). Class order is arbitrary in a random-start run, so each run's
# classes are matched to the main model's by the permutation that maximizes
# agreement in modal class assignment.

model_dir <- here("code", "output", "model_output", "battery_analysis", "apollo")
# Runs that finished estimation (runs 1 and 2 were interrupted)
runs <- list.files(model_dir, pattern = "^preDCE_random_.*_model\\.rds$") |>
  str_extract("(?<=_6c_)\\d+") |>
  as.integer()

model_main <- readRDS(file.path(model_dir, "piecewise_rangeloss_car_suv_lc_6c_1_model.rds"))
inputs_main <- readRDS(file.path(model_dir, "car_suv_lc_6c_apollo_inputs_piecewise_rangeloss.rds"))
prob_main <- readRDS(file.path(model_dir, "car_suv_lc_6c_apollo_probabilities_piecewise_rangeloss.rds"))

model_warm <- readRDS(file.path(model_dir, "preDCE_piecewise_rangeloss_car_suv_lc_6c_1_model.rds"))

# Apollo class letter in the main model -> paper class number (same map as 3a/3b)
paper_class <- c(a = "Class 5", b = "Class 1", c = "Class 3", d = "Class 6", e = "Class 2", f = "Class 4")

modal_class <- function(model, prob, inputs) {
  post <- apollo_conditionals(model, prob, inputs)
  tibble(respID = post[[1]], modal = max.col(as.matrix(post[, -1]), ties.method = "first"))
}

adjusted_rand <- function(tab) {
  n <- sum(tab)
  sum_ij <- sum(choose(tab, 2))
  sum_a <- sum(choose(rowSums(tab), 2))
  sum_b <- sum(choose(colSums(tab), 2))
  expected <- sum_a * sum_b / choose(n, 2)
  (sum_ij - expected) / ((sum_a + sum_b) / 2 - expected)
}

# All 720 orderings of six classes
perms <- as.matrix(expand.grid(rep(list(1:6), 6)))
perms <- perms[apply(perms, 1, \(p) length(unique(p)) == 6), ]

modal_main <- modal_class(model_main, prob_main, inputs_main)

compare_run <- function(r) {
  model <- readRDS(file.path(model_dir, paste0("preDCE_random_piecewise_rangeloss_car_suv_lc_6c_", r, "_model.rds")))
  inputs <- readRDS(file.path(model_dir, paste0("preDCE_random_car_suv_lc_6c_apollo_inputs_", r, ".rds")))
  prob <- readRDS(file.path(model_dir, paste0("preDCE_random_car_suv_lc_6c_apollo_probabilities_", r, ".rds")))

  modal_run <- modal_class(model, prob, inputs)
  tab <- table(
    main = modal_main$modal,
    run = modal_run$modal[match(modal_main$respID, modal_run$respID)]
  )
  # perm[k] = run class matched to main class k
  best <- perms[which.max(apply(perms, 1, \(p) sum(tab[cbind(1:6, p)]))), ]

  # Class shares and price coefficients in main-model order
  pi_run <- colMeans(apollo_conditionals(model, prob, inputs)[, -1])[best]
  price_run <- model$estimate[paste0("b_price_", letters[1:6])][best]

  tibble(
    run = r,
    LL = model$maximum,
    BIC = model$BIC,
    pct_same_as_main = sum(tab[cbind(1:6, best)]) / sum(tab),
    ari_vs_main = adjusted_rand(tab),
    class = paper_class,
    share = pi_run,
    b_price = price_run
  )
}

# maps::map (loaded in setup.R) masks purrr::map
results <- purrr::map(runs, compare_run) |> list_rbind()

# One row per run: fit and agreement with the main model
run_summary <- results |>
  distinct(run, LL, BIC, pct_same_as_main, ari_vs_main) |>
  mutate(LL_warm = model_warm$maximum, LL_gap = LL - LL_warm)
run_summary

# Class shares and price coefficients by run, in paper class order
results |>
  select(run, class, share, b_price) |>
  arrange(class, run) |>
  print(n = Inf)

write_csv(results, file.path(model_dir, "0_preDCE_6c_random_starts.csv"))
