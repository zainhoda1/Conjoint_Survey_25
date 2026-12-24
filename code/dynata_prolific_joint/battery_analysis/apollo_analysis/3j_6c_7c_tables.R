source(here::here('code', 'setup.R'))

# LaTeX table for R2 Comment 3.
# Table S3 (supplementary material): six- vs seven-class LCCM. Rows are the
# seven-class model's classes, labeled by the six-class model class they match.
# Columns: cross-tab of modal class assignment, class share, price
# coefficient, and number of WTPs significant at 5%.
# Inputs: 3i_compare_6c_7c.R.

model_dir <- here("code", "output", "model_output", "battery_analysis", "apollo")
table_dir <- here(
  "paper_writing",
  "battery paper",
  "battery_paper_full_trd",
  "1_trd_R1",
  "attachments"
)

crosstab <- read_csv(file.path(model_dir, "0_6c_7c_crosstab.csv"), show_col_types = FALSE)
class7 <- read_csv(file.path(model_dir, "0_7c_class_summary.csv"), show_col_types = FALSE)

fmt_sig <- function(p) {
  case_when(p < 0.001 ~ "***", p < 0.01 ~ "**", p < 0.05 ~ "*", p < 0.1 ~ ".", TRUE ~ "")
}

# The additional class is the one without a majority source class
extra <- class7$class7[which.min(class7$pct_from_source)]

class7 <- class7 |>
  mutate(
    label = if_else(class7 == extra, "Additional class", str_c("Matches ", source6)),
    order = if_else(class7 == extra, 99L, as.integer(str_extract(source6, "\\d")))
  ) |>
  arrange(order)

counts <- crosstab |>
  pivot_wider(names_from = X6c, values_from = Freq)

rows <- class7 |>
  left_join(counts, by = c("class7" = "X7c")) |>
  mutate(
    row = str_c(
      label, " & ",
      `Class 1`, " & ", `Class 2`, " & ", `Class 3`, " & ",
      `Class 4`, " & ", `Class 5`, " & ", `Class 6`, " & ",
      sprintf("%.1f\\%%", share * 100), " & ",
      sprintf("%.3f%s", b_price, fmt_sig(p_price)), " & ",
      n_sig_5pct, "\\\\"
    )
  ) |>
  pull(row)

table_s3 <- c(
  "\\begin{table}[pos=H]",
  "\\fontfamily{ptm}\\selectfont",
  "\\caption{Seven-Class Model Compared with the Six-Class Model.}",
  "\\label{table:s_6c_7c}",
  "\\begin{adjustbox}{width=\\textwidth, center}",
  "\\begin{tabular}{lrrrrrrrrr}",
  "\\toprule",
  " & \\multicolumn{6}{c}{Respondents by six-class model class} & & & WTPs significant\\\\",
  "\\cmidrule(lr){2-7}",
  "Seven-class model class & Class 1 & Class 2 & Class 3 & Class 4 & Class 5 & Class 6 & Share & Price coef. & at 5\\% (of 10)\\\\",
  "\\midrule",
  rows,
  "\\bottomrule",
  "\\end{tabular}",
  "\\end{adjustbox}",
  "\\begin{minipage}{\\textwidth}\\footnotesize",
  "Respondents are assigned to their modal (most likely) class in each model. Class numbers follow Table~5 of the main paper. WTP significance takes the larger of the attribute and price p-values (robust standard errors). Signif. codes: 0 `***' 0.001 `**' 0.01 `*' 0.05 `.' 0.1.",
  "\\end{minipage}",
  "\\end{table}"
)
writeLines(table_s3, file.path(table_dir, "s_6c_7c.tex"))
