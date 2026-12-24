source(here::here('code', 'setup.R'))

# LaTeX tables for R2 Comment 2.
# Table S2 (supplementary material): main LCCM vs pre-DCE covariate LCCM, fit,
#           class shares, and agreement of class assignment.
# WTP table (response letter only): class-specific WTPs from both models.
# Inputs come from 3e_compare_preDCE_6c.R. WTP significance follows the rule
# used for the paper's class tables (3b): the weaker (larger) of the robust
# p-values of the attribute and price coefficients.

model_dir <- here("code", "output", "model_output", "battery_analysis", "apollo")
table_dir <- here(
  "paper_writing",
  "battery paper",
  "battery_paper_full_trd",
  "1_trd_R1",
  "attachments"
)

fit <- read_csv(file.path(model_dir, "0_preDCE_6c_fit.csv"))
shares <- read_csv(file.path(model_dir, "0_preDCE_6c_shares.csv"))
crosstab <- read_csv(file.path(model_dir, "0_preDCE_6c_crosstab.csv"))
wtp <- read_csv(file.path(model_dir, "0_preDCE_6c_wtp_compare.csv"))

paper_class <- c(a = "Class 5", b = "Class 1", c = "Class 3", d = "Class 6", e = "Class 2", f = "Class 4")

fmt_sig <- function(p) {
  case_when(p < 0.001 ~ "***", p < 0.01 ~ "**", p < 0.05 ~ "*", p < 0.1 ~ ".", TRUE ~ "")
}

# Robust p-values for every WTP, max(p_attr, p_price)
wtp_pval <- function(file) {
  est <- read_csv(file.path(model_dir, file), show_col_types = FALSE) |>
    select(parameter = 1, p = `Rob.p-val(0)`) |>
    filter(str_starts(parameter, "b_")) |>
    mutate(
      letter = str_extract(parameter, "[a-f]$"),
      attr = str_remove(str_remove(parameter, "^b_"), "_[a-f]$")
    )
  price <- est |> filter(attr == "price") |> select(letter, p_price = p)
  est |>
    filter(attr != "price") |>
    left_join(price, by = "letter") |>
    mutate(class = paper_class[letter], p_wtp = pmax(p, p_price)) |>
    select(class, attr, p_wtp)
}

wtp <- wtp |>
  left_join(
    wtp_pval("piecewise_rangeloss_car_suv_lc_6c_1_estimates.csv") |> rename(main_p = p_wtp),
    by = c("class", "attr")
  ) |>
  left_join(
    wtp_pval("preDCE_piecewise_rangeloss_car_suv_lc_6c_1_estimates.csv") |> rename(pre_p = p_wtp),
    by = c("class", "attr")
  ) |>
  mutate(main_sig = fmt_sig(main_p), pre_sig = fmt_sig(pre_p))

# WTPs whose sign or significance level changes
wtp |>
  filter(main_sig != pre_sig | sign(main_wtp) != sign(pre_wtp)) |>
  select(class, attr, main_wtp, main_sig, pre_wtp, pre_sig)

# Agreement statistics ----
tab <- xtabs(Freq ~ Main + PreDCE, crosstab)
pct_same <- sum(diag(tab)) / sum(tab)
pct_same_by_class <- diag(tab) / rowSums(tab)

adjusted_rand <- function(tab) {
  n <- sum(tab)
  sum_ij <- sum(choose(tab, 2))
  sum_a <- sum(choose(rowSums(tab), 2))
  sum_b <- sum(choose(colSums(tab), 2))
  expected <- sum_a * sum_b / choose(n, 2)
  (sum_ij - expected) / ((sum_a + sum_b) / 2 - expected)
}
ari <- adjusted_rand(tab)

wtp_agree <- wtp |>
  filter(class != "Class 6") |>
  summarise(r = cor(main_wtp, pre_wtp), median_abs_pct = median(abs(pct_diff)))

lr_stat <- 2 * (fit$LL[fit$model == "Main"] - fit$LL[fit$model != "Main"])
lr_df <- fit$k[fit$model == "Main"] - fit$k[fit$model != "Main"]
lr_p <- pchisq(lr_stat, df = lr_df, lower.tail = FALSE)
c(pct_same = pct_same, ari = ari, lr_stat = lr_stat, lr_df = lr_df, lr_p = lr_p)
wtp_agree

# Table S2 ----
share_rows <- shares |>
  arrange(class) |>
  mutate(
    same = pct_same_by_class[class],
    row = sprintf(
      "%s & %.1f\\%% & %.1f\\%% & %.1f\\%%\\\\",
      class, share_main * 100, share_pre * 100, same * 100
    )
  ) |>
  pull(row)

fmt_num <- function(x, d = 2) formatC(x, format = "f", digits = d, big.mark = ",")
fit_main <- fit |> filter(model == "Main")
fit_pre <- fit |> filter(model != "Main")

table_s2 <- c(
  "\\begin{table}[pos=H]",
  "\\fontfamily{ptm}\\selectfont",
  "\\caption{Latent Class Model with Pre-DCE Membership Covariates Compared with the Main Model.}",
  "\\label{table:s_preDCE_6c}",
  "\\centering",
  "\\begin{tabular}{lrrr}",
  "\\toprule",
  " & \\multicolumn{2}{c}{Class share} & Same modal class\\\\",
  "\\cmidrule(lr){2-3}",
  "Class & Main model & Pre-DCE covariates & (\\% of main-model class)\\\\",
  "\\midrule",
  share_rows,
  sprintf("All respondents & 100.0\\%% & 100.0\\%% & %.1f\\%%\\\\", pct_same * 100),
  "\\midrule",
  sprintf("Log-likelihood & %s & %s & \\\\", fmt_num(fit_main$LL), fmt_num(fit_pre$LL)),
  sprintf("Parameters & %d & %d & \\\\", fit_main$k, fit_pre$k),
  sprintf("BIC & %s & %s & \\\\", fmt_num(fit_main$BIC), fmt_num(fit_pre$BIC)),
  "\\midrule",
  sprintf("\\multicolumn{3}{l}{Adjusted Rand index, modal class assignment} & %.2f\\\\", ari),
  sprintf("\\multicolumn{3}{l}{Correlation of class-specific WTPs, Classes 1--5} & %.3f\\\\", wtp_agree$r),
  sprintf("\\multicolumn{3}{l}{Median absolute change in class-specific WTPs, Classes 1--5} & %.1f\\%%\\\\", wtp_agree$median_abs_pct),
  sprintf(
    "\\multicolumn{3}{l}{LR test: post-DCE covariates jointly zero} & $\\chi^2(%d) = %.1f$, $p %s$\\\\",
    lr_df, lr_stat, if_else(lr_p < 0.001, "< 0.001", sprintf("= %.3f", lr_p))
  ),
  "\\bottomrule",
  "\\end{tabular}",
  "\\begin{minipage}{\\textwidth}\\footnotesize",
  "Class numbers follow Table~5 of the main paper. Both models use the same 3,042 respondents.",
  "\\end{minipage}",
  "\\end{table}"
)
writeLines(table_s2, file.path(table_dir, "s_preDCE_6c.tex"))

# WTP table for the response letter ----
attr_labels <- c(
  no_choice = "No-Choice Option (opt-out)",
  mileage = "Mileage (10,000 miles)",
  range_pw1 = "Range (Year 3): $<$130 miles",
  range_pw2 = "Range (Year 3): 130--200 miles",
  range_pw3 = "Range (Year 3): 200+ miles",
  loss_pw1 = "Range Loss: $<$12\\%",
  loss_pw2 = "Range Loss: 12\\%--24\\%",
  loss_pw3 = "Range Loss: 24\\%+",
  packreplace = "Refurbishment: Pack Replace",
  cellreplace = "Refurbishment: Cell Replace"
)

fmt_wtp <- function(x, sig) str_c(formatC(round(x, -1), format = "d", big.mark = ","), sig)

wtp_rows <- wtp |>
  mutate(
    cell = str_c(fmt_wtp(main_wtp, main_sig), " & ", fmt_wtp(pre_wtp, pre_sig))
  ) |>
  select(class, attr, cell) |>
  pivot_wider(names_from = class, values_from = cell) |>
  mutate(attr = factor(attr, levels = names(attr_labels))) |>
  arrange(attr) |>
  mutate(
    row = str_c(
      attr_labels[as.character(attr)], " & ",
      `Class 1`, " & ", `Class 2`, " & ", `Class 3`, " & ",
      `Class 4`, " & ", `Class 5`, " & ", `Class 6`, "\\\\"
    )
  ) |>
  pull(row)

table_wtp <- c(
  "\\begin{table}[pos=H]",
  "\\fontfamily{ptm}\\selectfont",
  "\\caption{Class-Specific WTP (\\$): Main Model (M) and Pre-DCE Covariate Model (P).}",
  "\\label{table:r2c2_wtp_compare}",
  "\\begin{adjustbox}{width=\\textwidth, center}",
  "\\begin{tabular}{lrrrrrrrrrrrr}",
  "\\toprule",
  " & \\multicolumn{2}{c}{Class 1} & \\multicolumn{2}{c}{Class 2} & \\multicolumn{2}{c}{Class 3} & \\multicolumn{2}{c}{Class 4} & \\multicolumn{2}{c}{Class 5} & \\multicolumn{2}{c}{Class 6}\\\\",
  "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}\\cmidrule(lr){6-7}\\cmidrule(lr){8-9}\\cmidrule(lr){10-11}\\cmidrule(l){12-13}",
  str_c("Attribute", strrep(" & M & P", 6), "\\\\"),
  "\\midrule",
  wtp_rows,
  "\\bottomrule",
  "\\end{tabular}",
  "\\end{adjustbox}",
  "\\begin{minipage}{\\textwidth}\\footnotesize",
  "WTP significance takes the larger of the attribute and price p-values (robust standard errors), as in Table~A.1 of the main paper. Class~6 WTPs are flagged as unreliable in the main paper. Signif. codes: 0 `***' 0.001 `**' 0.01 `*' 0.05 `.' 0.1.",
  "\\end{minipage}",
  "\\end{table}"
)
writeLines(table_wtp, file.path(table_dir, "r2c2_wtp_compare.tex"))
