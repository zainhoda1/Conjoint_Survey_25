source(here::here('code', 'setup.R'))

# R2 Comment 2, comparison B2.
# Main 6-class LCCM (2b_6c_3threshold.R) vs the same model with pre-DCE
# membership covariates only (2c_6c_3threshold_preDCE.R). Both use the same
# 2,916 respondents. B1 starts from the main estimates, so Apollo class
# letters a-f refer to the same segments in both models (checked below with
# the posterior cross-tab).
#   1. Fit and class shares
#   2. Agreement of posterior modal class (cross-tab, % same, adjusted Rand)
#   3. Class-specific WTPs side by side, with delta-method SEs

model_dir <- here("code", "output", "model_output", "battery_analysis", "apollo")

model_main <- readRDS(file.path(model_dir, "piecewise_rangeloss_car_suv_lc_6c_1_model.rds"))
inputs_main <- readRDS(file.path(model_dir, "car_suv_lc_6c_apollo_inputs_piecewise_rangeloss.rds"))
prob_main <- readRDS(file.path(model_dir, "car_suv_lc_6c_apollo_probabilities_piecewise_rangeloss.rds"))

model_pre <- readRDS(file.path(model_dir, "preDCE_piecewise_rangeloss_car_suv_lc_6c_1_model.rds"))
inputs_pre <- readRDS(file.path(model_dir, "preDCE_car_suv_lc_6c_apollo_inputs_piecewise_rangeloss.rds"))
prob_pre <- readRDS(file.path(model_dir, "preDCE_car_suv_lc_6c_apollo_probabilities_piecewise_rangeloss.rds"))

# Apollo class letter -> paper class number (same map as 3a/3b)
paper_class <- c(a = "Class 5", b = "Class 1", c = "Class 3", d = "Class 6", e = "Class 2", f = "Class 4")

# 1. Fit ----
fit <- tibble(
  model = c("Main", "Pre-DCE covariates"),
  n = c(model_main$nIndivs, model_pre$nIndivs),
  k = c(length(model_main$estimate) - length(model_main$apollo_fixed),
        length(model_pre$estimate) - length(model_pre$apollo_fixed)),
  LL = c(model_main$maximum, model_pre$maximum),
  AIC = c(model_main$AIC, model_pre$AIC),
  BIC = c(model_main$BIC, model_pre$BIC)
)
fit

# 2. Posterior class membership ----
get_posterior <- function(model, prob, inputs) {
  post <- apollo_conditionals(model, prob, inputs)
  names(post) <- c("respID", names(paper_class))
  post
}
post_main <- get_posterior(model_main, prob_main, inputs_main)
post_pre <- get_posterior(model_pre, prob_pre, inputs_pre)

# Class shares = mean posterior probability
shares <- tibble(
  letter = names(paper_class),
  class = paper_class,
  share_main = colMeans(post_main[names(paper_class)]),
  share_pre = colMeans(post_pre[names(paper_class)])
) |>
  arrange(class)
shares

modal <- function(post) names(paper_class)[max.col(as.matrix(post[names(paper_class)]), ties.method = "first")]
assign <- tibble(
  respID = post_main$respID,
  main = paper_class[modal(post_main)],
  pre = paper_class[modal(post_pre[match(post_main$respID, post_pre$respID), ])]
)

crosstab <- table(Main = assign$main, PreDCE = assign$pre)
crosstab
pct_same <- mean(assign$main == assign$pre)
pct_same

# Adjusted Rand index (Hubert and Arabie 1985), from the contingency table
adjusted_rand <- function(tab) {
  n <- sum(tab)
  sum_ij <- sum(choose(tab, 2))
  sum_a <- sum(choose(rowSums(tab), 2))
  sum_b <- sum(choose(colSums(tab), 2))
  expected <- sum_a * sum_b / choose(n, 2)
  (sum_ij - expected) / ((sum_a + sum_b) / 2 - expected)
}
ari <- adjusted_rand(crosstab)
ari

# 3. Class-specific WTPs ----
# WTP = -(b_attr / b_price) x 10,000 (price enters in $10,000)
attrs <- c(
  "no_choice", "mileage", "range_pw1", "range_pw2", "range_pw3",
  "loss_pw1", "loss_pw2", "loss_pw3", "packreplace", "cellreplace"
)

wtp_delta <- function(model, attr, letter) {
  res <- apollo_deltaMethod(
    model,
    deltaMethod_settings = list(
      expression = setNames(
        paste0("-10000 * b_", attr, "_", letter, " / b_price_", letter),
        "wtp"
      )
    )
  )
  tibble(wtp = res$Value, se = res$s.e.)
}

wtp <- expand_grid(letter = names(paper_class), attr = attrs) |>
  mutate(
    main = map2(attr, letter, \(a, l) wtp_delta(model_main, a, l)),
    pre = map2(attr, letter, \(a, l) wtp_delta(model_pre, a, l))
  ) |>
  unnest_wider(c(main, pre), names_sep = "_") |>
  mutate(
    class = paper_class[letter],
    diff = pre_wtp - main_wtp,
    pct_diff = diff / abs(main_wtp) * 100
  ) |>
  select(class, attr, main_wtp, main_se, pre_wtp, pre_se, diff, pct_diff) |>
  arrange(class)
print(wtp, n = Inf, width = Inf)

# Price coefficients, which set the WTP scale
price <- tibble(
  letter = names(paper_class),
  class = paper_class,
  main = model_main$estimate[paste0("b_price_", letter)],
  pre = model_pre$estimate[paste0("b_price_", letter)]
) |>
  arrange(class)
price

# Correlation of the 50 class-attribute WTPs across models, excluding Class 6
# (flagged unreliable in the paper)
wtp |>
  filter(class != "Class 6") |>
  summarise(r = cor(main_wtp, pre_wtp), median_abs_pct_diff = median(abs(pct_diff)))

# Save ----
write_csv(fit, file.path(model_dir, "0_preDCE_6c_fit.csv"))
write_csv(shares, file.path(model_dir, "0_preDCE_6c_shares.csv"))
write_csv(as.data.frame(crosstab), file.path(model_dir, "0_preDCE_6c_crosstab.csv"))
write_csv(wtp, file.path(model_dir, "0_preDCE_6c_wtp_compare.csv"))
