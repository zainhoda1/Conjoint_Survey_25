source(here::here('code', 'setup.R'))

# R2 Comment 3, analyses C1, C2, C4, C5: six- vs seven-class LCCM.
#   C1. Cross-tab of posterior modal class, 6c (paper classes) vs 7c
#   C4. Average posterior probability of the modal class (class separation)
#   C5. Class-specific WTPs in the 7c model and how many are significant
#   C2. WTP differences between the 7c classes that split a 6c class
# Models come from 2b_6c_3threshold.R and 2b_7c_3threshold.R (same 2,916
# respondents). WTP significance follows the rule of the paper's class tables:
# the larger of the attribute and price robust p-values.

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

# Apollo class letter in the 6c model -> paper class number (same map as 3a/3b)
paper_class <- c(a = "Class 5", b = "Class 1", c = "Class 3", d = "Class 6", e = "Class 2", f = "Class 4")

posterior <- function(lc) {
  post <- apollo_conditionals(lc$model, lc$prob, lc$inputs)
  k <- ncol(post) - 1
  names(post) <- c("respID", letters[1:k])
  post
}
post6 <- posterior(lc6)
post7 <- posterior(lc7)

modal <- function(post) {
  m <- as.matrix(post[, -1])
  tibble(
    respID = post$respID,
    modal = colnames(m)[max.col(m, ties.method = "first")],
    p_modal = apply(m, 1, max)
  )
}
modal6 <- modal(post6) |> mutate(class6 = paper_class[modal])
modal7 <- modal(post7) |> rename(class7 = modal, p_modal7 = p_modal)

assign <- modal6 |>
  select(respID, class6, p_modal6 = p_modal) |>
  left_join(modal7, by = "respID")

# C1. Cross-tab ----
crosstab <- table(`6c` = assign$class6, `7c` = assign$class7)
crosstab

# Share of each 7c class drawn from each 6c class (column percentages)
round(prop.table(crosstab, margin = 2) * 100, 1)

# 7c class shares (mean posterior)
shares7 <- colMeans(post7[, -1])
round(shares7 * 100, 1)

# C4. Average posterior probability of the modal class ----
assign |>
  summarise(avg_p_modal = mean(p_modal6), n = n(), .by = class6) |>
  arrange(class6)
assign |>
  summarise(avg_p_modal = mean(p_modal7), n = n(), .by = class7) |>
  arrange(class7)
c(avg_6c = mean(assign$p_modal6), avg_7c = mean(assign$p_modal7))

# C5. 7c WTPs and significance ----
attrs <- c(
  "no_choice", "mileage", "range_pw1", "range_pw2", "range_pw3",
  "loss_pw1", "loss_pw2", "loss_pw3", "packreplace", "cellreplace"
)

est7 <- read_csv(
  file.path(model_dir, "piecewise_rangeloss_car_suv_lc_7c_1_estimates.csv"),
  show_col_types = FALSE
) |>
  select(parameter = 1, estimate = Estimate, p = `Rob.p-val(0)`)

wtp7 <- expand_grid(letter = letters[1:7], attr = attrs) |>
  mutate(
    b = est7$estimate[match(str_c("b_", attr, "_", letter), est7$parameter)],
    p_attr = est7$p[match(str_c("b_", attr, "_", letter), est7$parameter)],
    b_price = est7$estimate[match(str_c("b_price_", letter), est7$parameter)],
    p_price = est7$p[match(str_c("b_price_", letter), est7$parameter)],
    wtp = -10000 * b / b_price,
    p_wtp = pmax(p_attr, p_price),
    sig = case_when(p_wtp < 0.001 ~ "***", p_wtp < 0.01 ~ "**", p_wtp < 0.05 ~ "*", p_wtp < 0.1 ~ ".", TRUE ~ "")
  )

wtp7 |>
  summarise(
    share = shares7[first(letter)],
    b_price = first(b_price),
    p_price = first(p_price),
    n_sig_5pct = sum(p_wtp < 0.05),
    .by = letter
  )

wtp7 |>
  mutate(cell = str_c(round(wtp, -1), sig)) |>
  select(letter, attr, cell) |>
  pivot_wider(names_from = letter, values_from = cell) |>
  print(width = Inf)

# C2. Where does the extra 7c class come from, and does it differ? ----
# Each 7c class is matched to the 6c class that supplies most of its members.
# Six 7c classes match one 6c class each (94-98% of members). The remaining
# class has no majority source: it draws from several 6c classes.
col_pct <- prop.table(crosstab, margin = 2)
match7 <- tibble(
  class7 = colnames(col_pct),
  source6 = rownames(col_pct)[apply(col_pct, 2, which.max)],
  pct_from_source = apply(col_pct, 2, max)
)
match7

new_class <- match7$class7[which.min(match7$pct_from_source)]
donors6 <- names(sort(crosstab[, new_class], decreasing = TRUE))[1:2]
donors7 <- match7$class7[match7$source6 %in% donors6 & match7$class7 != new_class]
c(new_class = new_class, donors6 = donors6, donors7 = donors7)

# Delta-method test of WTP differences between two 7c classes
wtp_diff <- function(l1, l2) {
  purrr::map(attrs, \(a) {
    res <- apollo_deltaMethod(
      lc7$model,
      deltaMethod_settings = list(
        expression = setNames(
          str_c("-10000 * b_", a, "_", l1, " / b_price_", l1, " + 10000 * b_", a, "_", l2, " / b_price_", l2),
          "diff"
        )
      )
    )
    tibble(attr = a, diff = res$Value, se = res$s.e., z = res$Value / res$s.e., p = 2 * pnorm(-abs(z)))
  }) |>
    list_rbind() |>
    mutate(pair = str_c(l1, " - ", l2), .before = 1)
}

# Extra class vs the 7c counterparts of its two main source classes
diffs <- purrr::map(donors7, \(d) wtp_diff(new_class, d)) |> list_rbind()
print(diffs, n = Inf)

# Save ----
# Per 7c class: matched 6c class, share, separation, price, and WTP precision
class_summary7 <- match7 |>
  left_join(
    assign |> summarise(avg_p_modal = mean(p_modal7), n_modal = n(), .by = class7),
    by = "class7"
  ) |>
  left_join(
    wtp7 |>
      summarise(b_price = first(b_price), p_price = first(p_price), n_sig_5pct = sum(p_wtp < 0.05), .by = letter),
    by = c("class7" = "letter")
  ) |>
  mutate(share = shares7[class7])
class_summary7

separation6 <- assign |>
  summarise(avg_p_modal = mean(p_modal6), n_modal = n(), .by = class6)

write_csv(class_summary7, file.path(model_dir, "0_7c_class_summary.csv"))
write_csv(separation6, file.path(model_dir, "0_6c_separation.csv"))
write_csv(as.data.frame(crosstab), file.path(model_dir, "0_6c_7c_crosstab.csv"))
write_csv(wtp7, file.path(model_dir, "0_7c_wtp.csv"))
write_csv(diffs, file.path(model_dir, "0_7c_split_wtp_diff.csv"))
