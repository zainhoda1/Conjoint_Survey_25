source(here::here('code', 'setup.R'))

# LaTeX tables for R2 Comment 1.
# Table S1 (supplementary material): split-sample WTP-space MXL by information
#           treatment, with difference tests and joint tests.
# Opt-out table (main paper, Section 5.3): number of opt-outs (0 to 6) by
#           information treatment and for the full sample.
# Models come from 7a_mxl_info_treat_split.R; tests mirror 7b_info_treat_compare.R.

model_dir <- here("code", "output", "model_output", "battery_analysis", "logitr")
table_dir <- here(
  "paper_writing",
  "battery paper",
  "battery_paper_full_trd",
  "1_trd_R1",
  "attachments"
)

load(file.path(model_dir, "mxl_wtp_model_basic_info.RData"))
load(file.path(model_dir, "mxl_wtp_model_extended_info.RData"))
load(file.path(model_dir, "mxl_wtp_model_all.RData"))

fmt_p <- function(p) ifelse(p < 0.001, "$<$0.001", sprintf("%.3f", p))
fmt_sig <- function(p) {
  case_when(p < 0.001 ~ "***", p < 0.01 ~ "**", p < 0.05 ~ "*", p < 0.1 ~ ".", TRUE ~ "")
}

# Table S1 ----
# Labels match Table 3 of the main paper
labels <- c(
  scalePar = "$\\lambda$ (scale)",
  mileage = "Mileage",
  battery_range_year3 = "Range (Year 3)",
  battery_range_loss = "Range loss, Year 3 to Year 8 (percentage points)",
  battery_refurbishpackreplace = "Battery Refurbishment: Pack Replace",
  battery_refurbishcellreplace = "Battery Refurbishment: Cell Replace",
  no_choice = "No choice (opt-out)",
  sd_mileage = "SD: Mileage",
  sd_battery_range_year3 = "SD: Range (Year 3)",
  sd_battery_range_loss = "SD: Range loss, Year 3 to Year 8 (percentage points)",
  sd_battery_refurbishpackreplace = "SD: Battery Refurbishment: Pack Replace",
  sd_battery_refurbishcellreplace = "SD: Battery Refurbishment: Cell Replace"
)

par_names <- names(coef(wtp_model_basic))
is_sd <- str_starts(par_names, "sd_")

est <- tibble(
  parameter = par_names,
  b = coef(wtp_model_basic),
  b_se = logitr::se(wtp_model_basic), # fixest masks se()
  e = coef(wtp_model_extended),
  e_se = logitr::se(wtp_model_extended)
) |>
  mutate(
    # SDs are identified only in absolute value
    b = if_else(is_sd, abs(b), b),
    e = if_else(is_sd, abs(e), e),
    b_p = 2 * pnorm(-abs(b / b_se)),
    e_p = 2 * pnorm(-abs(e / e_se)),
    diff = e - b,
    diff_se = sqrt(b_se^2 + e_se^2),
    z = diff / diff_se,
    diff_p = 2 * pnorm(-abs(z))
  )
print(est, n = Inf, width = Inf)

par_rows <- est |>
  mutate(
    row = str_c(
      labels[parameter], " & ",
      sprintf("%.3f", b), " & ", sprintf("%.3f", b_se), " & ", fmt_sig(b_p), " & ",
      sprintf("%.3f", e), " & ", sprintf("%.3f", e_se), " & ", fmt_sig(e_p), " & ",
      sprintf("%.3f", diff), " & ", sprintf("%.2f", z), " & ", fmt_p(diff_p), "\\\\"
    )
  ) |>
  pull(row)

# Fit statistics
fit_stats <- function(model) {
  ll <- as.numeric(model$logLik)
  ll0 <- as.numeric(model$nullLogLik)
  k <- length(coef(model))
  n_obs <- model$n$obs
  c(
    obs = sprintf("%s $\\times$ 6 $=$ %s", format(n_obs / 6, big.mark = ","), format(n_obs, big.mark = ",")),
    pars = as.character(k),
    ll = format(round(ll, 2), big.mark = ",", nsmall = 2),
    ll0 = format(round(ll0, 2), big.mark = ",", nsmall = 2),
    aic = format(round(-2 * ll + 2 * k, 2), big.mark = ",", nsmall = 2),
    bic = format(round(-2 * ll + k * log(n_obs), 2), big.mark = ",", nsmall = 2),
    r2 = sprintf("%.4f", 1 - ll / ll0)
  )
}
fit_b <- fit_stats(wtp_model_basic)
fit_e <- fit_stats(wtp_model_extended)
fit_labels <- c(
  obs = "Observations",
  pars = "Parameters",
  ll = "Log-Likelihood",
  ll0 = "Null Log-Likelihood",
  aic = "AIC",
  bic = "BIC",
  r2 = "McFadden $R^2$"
)
fit_rows <- str_c(
  "\\multicolumn{1}{l}{", fit_labels, "} & \\multicolumn{3}{r}{", fit_b,
  "} & \\multicolumn{3}{r}{", fit_e, "} & & & \\\\"
)

# Joint tests
mean_pars <- par_names[!is_sd & par_names != "scalePar"]
d <- coef(wtp_model_extended)[mean_pars] - coef(wtp_model_basic)[mean_pars]
v <- vcov(wtp_model_extended)[mean_pars, mean_pars] +
  vcov(wtp_model_basic)[mean_pars, mean_pars]
wald_stat <- as.numeric(t(d) %*% solve(v) %*% d)
wald_p <- pchisq(wald_stat, df = length(mean_pars), lower.tail = FALSE)

lr_stat <- 2 * (as.numeric(wtp_model_basic$logLik + wtp_model_extended$logLik) -
  as.numeric(wtp_model_all$logLik))
lr_p <- pchisq(lr_stat, df = length(par_names), lower.tail = FALSE)

joint_rows <- c(
  sprintf(
    "\\multicolumn{7}{l}{Wald test: six mean WTPs equal across arms} & \\multicolumn{3}{r}{$\\chi^2(%d) = %.2f$, $p = %.3f$}\\\\",
    length(mean_pars), wald_stat, wald_p
  ),
  sprintf(
    "\\multicolumn{7}{l}{LR test: all parameters equal across arms (pooled LL $=$ %s)} & \\multicolumn{3}{r}{$\\chi^2(%d) = %.2f$, $p = %.3f$}\\\\",
    format(round(as.numeric(wtp_model_all$logLik), 2), big.mark = ",", nsmall = 2),
    length(par_names), lr_stat, lr_p
  )
)

table_s1 <- c(
  "\\begin{table}[pos=H]",
  "\\fontfamily{ptm}\\selectfont",
  "\\caption{Mixed Logit Model Estimates in WTP Space by Information Treatment (price unit: \\$10,000).}",
  "\\label{table:s_info_treat_mxl}",
  "\\begin{adjustbox}{width=\\textwidth, center}",
  "\\begin{tabular}{lrrlrrlrrr}",
  "\\toprule",
  " & \\multicolumn{3}{c}{Basic information} & \\multicolumn{3}{c}{Extended information} & \\multicolumn{3}{c}{Difference (Extended $-$ Basic)}\\\\",
  "\\cmidrule(lr){2-4}\\cmidrule(lr){5-7}\\cmidrule(l){8-10}",
  "Parameter & Estimate & Std. Error & & Estimate & Std. Error & & Estimate & $z$ & $p$-value\\\\",
  "\\midrule",
  "\\multicolumn{10}{l}{\\textbf{\\textit{Mean parameters}}}\\\\[1.5ex]",
  par_rows[!is_sd],
  "\\addlinespace[1.5ex]\\multicolumn{10}{l}{\\textbf{\\textit{Standard deviation}}}\\\\[1.5ex]",
  par_rows[is_sd],
  "\\midrule",
  fit_rows,
  "\\midrule",
  joint_rows,
  "\\bottomrule",
  "\\end{tabular}",
  "\\end{adjustbox}",
  "\\begin{minipage}{\\textwidth}\\footnotesize",
  "Signif. codes: 0 `***' 0.001 `**' 0.01 `*' 0.05 `.' 0.1.\\\\",
  "\\end{minipage}",
  "\\end{table}"
)

writeLines(table_s1, file.path(table_dir, "s_info_treat_mxl.tex"))

# Opt-out table ----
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
    treatment = factor(if_else(battery_info_treat == 1, "Extended information", "Basic information")),
    n_optout = factor(n_optout, levels = 0:6)
  )

optout_table <- table(optout_counts$treatment, optout_counts$n_optout)
optout_pct <- prop.table(optout_table, margin = 1) * 100
optout_chisq <- chisq.test(optout_table)
optout_table
optout_chisq

mean_optout <- optout_counts |>
  summarise(mean_optout = mean(as.numeric(as.character(n_optout))), .by = treatment) |>
  arrange(treatment)

full_counts <- colSums(optout_table)
full_row <- str_c(
  "Full sample & ", format(sum(full_counts), big.mark = ","), " & ",
  str_c(sprintf("%s (%.1f\\%%)", formatC(full_counts, big.mark = ",", format = "d"), full_counts / sum(full_counts) * 100), collapse = " & "),
  " & ", sprintf("%.2f", mean(as.numeric(as.character(optout_counts$n_optout)))), "\\\\"
)

optout_rows <- map_chr(rownames(optout_table), \(arm) {
  cells <- sprintf("%s (%.1f\\%%)", formatC(optout_table[arm, ], big.mark = ",", format = "d"), optout_pct[arm, ])
  str_c(
    arm, " & ", format(sum(optout_table[arm, ]), big.mark = ","), " & ",
    str_c(cells, collapse = " & "), " & ",
    sprintf("%.2f", mean_optout$mean_optout[mean_optout$treatment == arm]), "\\\\"
  )
})

table_optout <- c(
  "\\begin{table}[pos=H]",
  "\\fontfamily{ptm}\\selectfont",
  "\\caption{Number of Opt-Out Choices per Respondent.}",
  "\\label{table:optout_distribution}",
  "\\begin{adjustbox}{width=\\textwidth, center}",
  "\\begin{tabular}{lrrrrrrrrr}",
  "\\toprule",
  " & & \\multicolumn{7}{c}{Number of tasks (out of 6) with the opt-out chosen} & \\\\",
  "\\cmidrule(lr){3-9}",
  "Treatment & $N$ & 0 & 1 & 2 & 3 & 4 & 5 & 6 & Mean\\\\",
  "\\midrule",
  optout_rows,
  "\\midrule",
  full_row,
  "\\midrule",
  sprintf(
    "\\multicolumn{7}{l}{Pearson $\\chi^2$ test: Basic vs. Extended} & \\multicolumn{3}{r}{$\\chi^2(%d) = %.2f$, $p = %.3f$}\\\\",
    unname(optout_chisq$parameter), unname(optout_chisq$statistic), optout_chisq$p.value
  ),
  "\\bottomrule",
  "\\end{tabular}",
  "\\end{adjustbox}",
  "\\begin{minipage}{\\textwidth}\\footnotesize",
  "Cells show the number of respondents (row percentage), based on observed DCE choices. Of the 210 respondents who opted out of all six tasks, 209 answered the follow-up question on reasons.",
  "\\end{minipage}",
  "\\end{table}"
)

writeLines(table_optout, file.path(table_dir, "optout_distribution.tex"))
