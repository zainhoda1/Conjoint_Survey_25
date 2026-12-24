# rm(list = ls())

source(here::here('code', 'setup.R'))

# UPLOAD MODELS ----

car_suv_lc_6c <- read_csv(here(
  "code",
  "output",
  "model_output",
  "battery_analysis",
  "apollo",
  "piecewise_rangeloss_car_suv_lc_6c_1_estimates.csv"
))
colnames(car_suv_lc_6c)[1] <- "variable"


# ---- Format combined model coefficients ----
# P.Value is retained here; dropped before pivot for the coefficient table,
# but used separately for WTP significance computation.
combined_all <- car_suv_lc_6c %>%
  mutate(vehicle = "Combined") %>%
  as.data.frame() %>%
  select(1:2, 6, 8, 9) %>%
  setNames(c("Variables", "Est.", "Std.Err.", "P.Value", "Segment")) %>%
  mutate(
    Sig. = case_when(
      P.Value < 0.001 ~ "***",
      P.Value < 0.01 ~ "**",
      P.Value < 0.05 ~ "*",
      P.Value < 0.1 ~ ".",
      T ~ " "
    )
  ) %>%
  mutate(across(where(is.numeric), round, 3)) %>%
  filter(!is.na(Std.Err.)) %>%
  mutate(
    Variables = str_replace_all(
      Variables,
      pattern = "b_|gamma_",
      replacement = ""
    )
  ) %>%
  mutate(
    Variables = str_replace_all(
      Variables,
      pattern = "delta",
      replacement = "ASC"
    )
  )


# Helper: parse class suffix to class label (used in both coef and WTP tables)
# Remap: a=old1(BEV-Skeptical)→new5, b=old2(BatHealth)→new1, c=old3(RangeFocus)→new3,
#         d=old4(NonAttend)→new6, e=old5(MultiAttr)→new2, f=old6(BudgetConstr)→new4
parse_class <- function(x) {
  case_when(
    x == "a" ~ "class5",
    x == "b" ~ "class1",
    x == "c" ~ "class3",
    x == "d" ~ "class6",
    x == "e" ~ "class2",
    TRUE ~ "class4"
  )
}

# ---- Coefficient table (no P.Value in output) ----
formatted <- combined_all %>%
  select(-P.Value) %>%
  separate(
    col = Variables,
    into = c("Variables", "Class"),
    sep = "_(?=[^_]+$)",
    extra = "merge",
    fill = "right"
  ) %>%
  mutate(Class = parse_class(Class)) %>%
  pivot_wider(
    id_cols = c(Variables),
    names_from = c(Class, Segment),
    values_from = c(Est., Std.Err., Sig.),
    names_glue = "{.value}_{Segment}_{Class}"
  )

var_meta <- tribble(
  ~variable             , ~label                                              , ~section             , ~fmt     ,
  "no_choice"           , "No-Choice Option (opt-out)"                        , "Vehicle Attributes" , "dollar" ,
  "mileage"             , "Mileage (10,000 miles)"                            , "Vehicle Attributes" , "dollar" ,
  # Range (year 3) piecewise segments
  "range_pw1"           , "BEV Electric Range (Year 3): 40-130 miles"           , "Vehicle Attributes" , "dollar" ,
  "range_pw2"           , "BEV Electric Range (Year 3): 130-200 miles"        , "Vehicle Attributes" , "dollar" ,
  "range_pw3"           , "BEV Electric Range (Year 3): 200-340 miles"           , "Vehicle Attributes" , "dollar" ,
  # Range loss piecewise segments
  "loss_pw1"            , "Range Loss Rate: 5-12%"                             , "Vehicle Attributes" , "dollar" ,
  "loss_pw2"            , "Range Loss Rate: 12%-24%"                          , "Vehicle Attributes" , "dollar" ,
  "loss_pw3"            , "Range Loss Rate: 24-34%"                             , "Vehicle Attributes" , "dollar" ,
  "packreplace"         , "Battery Refurbishment: Pack Replace"               , "Vehicle Attributes" , "dollar" ,
  "cellreplace"         , "Battery Refurbishment: Cell Replace"               , "Vehicle Attributes" , "dollar" ,
  "price"               , "Purchase Price (10,000 USD)"                       , "Vehicle Attributes" , "dollar" ,
  # Active variables
  "ASC"                 , "ASC"                                               , "Active Indicators"  , "number" ,
  "EV_rangeanxiety"     , "Perceived EV Range Anxiety: Agree"                 , "Active Indicators"  , "number" ,
  "risktaker"           , "Risk Taking Propensity: Agree"                     , "Active Indicators"  , "number" ,
  "evenvironment_agree" , "EV Battery Environmentally Positive: Agree"        , "Active Indicators"  , "number" ,
  "evfunction_disagree" , "EV Battery Functionally Negative: Disagree"        , "Active Indicators"  , "number" ,
  "hhincome"            , "Household Income (10,000 USD)"                     , "Active Indicators"  , "number" ,
  "knowledge_ev"        , "EV Battery Knowledge: Yes"                         , "Active Indicators"  , "number" ,
  "ev_charge"           , "Electrical Outlet Access"                          , "Active Indicators"  , "pct"    ,
  "hhveh_fuel"          , "Current Primary Household Vehicle Fuel Type: ICEV" , "Active Indicators"  , "pct"    ,
  "noveh"               , "No Household Vehicle"                              , "Active Indicators"  , "pct"    ,
  "veh_range"           , "Current Primary Vehicle Typical Range (miles)"     , "Active Indicators"  , "number" ,
  "suv"                 , "SUV/Crossover as the Next Vehicle"                 , "Active Indicators"  , "pct"
)

formatted <- formatted %>%
  left_join(
    var_meta %>% select(variable, label, section, fmt),
    by = c("Variables" = "variable")
  ) %>%
  mutate(label = coalesce(label, Variables))

write.csv(
  formatted,
  here::here(
    "code",
    "output",
    "model_output",
    "battery_analysis",
    "apollo",
    "0_car_suv_lc_6c_formatted_model_estimates_piecewise_rangeloss.csv"
  ),
  row.names = FALSE
)

library(glue)
# Create display columns for each class
gt_formatted <- formatted %>%
  mutate(
    Combined_class1 = glue(
      "{Est._Combined_class1}\n({Std.Err._Combined_class1}){Sig._Combined_class1}",
      .na = NULL
    ),
    Combined_class2 = glue(
      "{Est._Combined_class2}\n({Std.Err._Combined_class2}){Sig._Combined_class2}",
      .na = NULL
    ),
    Combined_class3 = glue(
      "{Est._Combined_class3}\n({Std.Err._Combined_class3}){Sig._Combined_class3}",
      .na = NULL
    ),
    Combined_class4 = glue(
      "{Est._Combined_class4}\n({Std.Err._Combined_class4}){Sig._Combined_class4}",
      .na = NULL
    ),
    Combined_class5 = if_else(
      is.na(Est._Combined_class5),
      "0",
      as.character(glue(
        "{Est._Combined_class5}\n({Std.Err._Combined_class5}){Sig._Combined_class5}",
        .na = ""
      ))
    ),
    Combined_class6 = glue(
      "{Est._Combined_class6}\n({Std.Err._Combined_class6}){Sig._Combined_class6}",
      .na = NULL
    )
  ) %>%
  select(label, section, starts_with("Combined_class"))


gt_car_suv_lc_6c <- gt_formatted |>
  group_by(section) %>%
  gt(rowname_col = "label") |>
  cols_align(align = "right", columns = everything()) %>%
  cols_align(align = "left", columns = label) %>%
  cols_label(
    Combined_class1 = "Class 1",
    Combined_class2 = "Class 2",
    Combined_class3 = "Class 3",
    Combined_class4 = "Class 4",
    Combined_class5 = "Class 5",
    Combined_class6 = "Class 6"
  ) |>
  # tab_header(
  #   title = md(
  #     "**BEV Battery Information Valuation: Model Results (Car vs SUV)**"
  #   ),
  #   subtitle = "Est. (SE)[Sig.] for each class"
  # ) %>%
  cols_align(align = "left", everything()) %>%
  tab_options(
    table.font.size = px(13),
    heading.align = "left",
    row_group.font.weight = "bold",
    column_labels.font.weight = "bold"
  ) %>%
  opt_stylize(style = 1, color = "blue") %>%
  text_transform(
    locations = cells_body(columns = starts_with("Combined_class")),
    fn = function(x) lapply(gsub("\n", "<br>", x), gt::html)
  ) %>%
  tab_footnote(
    footnote = "Est. (SE)[Sig.]"
  ) %>%
  tab_footnote(
    footnote = "Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1."
  )

gt_car_suv_lc_6c

gtsave(
  gt_car_suv_lc_6c,
  file = here::here(
    "code",
    "output",
    "model_output",
    "battery_analysis",
    "apollo",
    "0_model_summary_cars_suvs_lc_6c_piecewise_rangeloss.html"
  )
)

# LaTeX export: separate pipeline without text_transform so \n survives in cells,
# then post-process to inject \newline commands before each (SE) block.
gt_car_suv_lc_6c_latex <- gt_formatted |>
  group_by(section) %>%
  gt(rowname_col = "label") |>
  cols_align(align = "right", columns = everything()) %>%
  cols_align(align = "left", columns = label) %>%
  cols_label(
    Combined_class1 = "Class 1",
    Combined_class2 = "Class 2",
    Combined_class3 = "Class 3",
    Combined_class4 = "Class 4",
    Combined_class5 = "Class 5",
    Combined_class6 = "Class 6"
  ) |>
  cols_align(align = "left", everything()) %>%
  tab_options(
    table.font.size = px(9),
    row_group.font.weight = "bold",
    column_labels.font.weight = "bold"
  ) %>%
  cols_width(
    everything() ~ px(70)
  ) %>%
  tab_footnote(footnote = "Est. (SE)[Sig.]") %>%
  tab_footnote(
    footnote = "Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1."
  ) %>%
  as_latex()

# \n in glue strings becomes a literal newline in the LaTeX source.
# Replace "number<newline>(" with "number\newline(" for explicit line breaks
# inside p{width} columns.
latex_str <- as.character(gt_car_suv_lc_6c_latex)
latex_str <- gsub(
  "(-?[0-9]+\\.[0-9]+)\n\\(",
  "\\1\\\\newline\n(",
  latex_str
)

# Force in-place placement and inject caption.
latex_str <- sub(
  "\\\\begin\\{table\\}\\[t\\]",
  "\\\\begin{table}[H]\n\\\\fontfamily{ptm}\\\\selectfont\n\\\\caption{LCCM model results}\\\\label{tab:lc6_model_summary}",
  latex_str
)

# Widen the first (label) column to 150pt (sub replaces first match only).
latex_str <- sub(
  "p\\{\\\\dimexpr [0-9.]+pt",
  "p{\\\\dimexpr 150.00pt",
  latex_str
)

writeLines(
  latex_str,
  con = here::here(
    "paper_writing",
    "battery_paper",
    "attachments",
    "model_summary_6c.tex"
  )
)
