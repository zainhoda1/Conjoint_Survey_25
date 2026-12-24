# 5b_visualize_lc6_profiles_no_optout.R
# Six-class LC model: two-panel profile figure — opt-out bars excluded,
# axis rescaled to the remaining attribute range.
# Panel A: Attribute-Sensitive   (Class 1, 2, 3 — new numbering: BatHealth, MultiAttr, RangeFocus)
# Panel B: Limited-Sensitivity   (Class 4, 5, 6 — new numbering: BudgetConstr, BEVSkep, NonAttend)

source(here::here('code', 'setup.R'))
library(ggplot2)
library(patchwork)
library(dplyr)
library(tidyr)
library(showtext)

font_add_google("Roboto Condensed", "rc")
showtext_auto()
showtext_opts(dpi = 300)

# ── COLORS ────────────────────────────────────────────────────────────────────
COL_POS <- "#2A9D8F" # teal  (positive WTP)
COL_NEG <- "#E07B54" # coral (negative WTP)
COL_INSENS <- "#546E7A" # header bg: insensitive
COL_SENS <- "#1565C0" # header bg: sensitive

# ── ATTRIBUTE METADATA ────────────────────────────────────────────────────────
attr_df <- tibble(
  attr = c(
    "optout",
    "mileage",
    "range_pw1",
    "range_pw2",
    "range_pw3",
    "loss_pw1",
    "loss_pw2",
    "loss_pw3",
    "pack",
    "cell"
  ),
  attr_disp = c(
    "Opt-Out",
    "Mileage (per 10k mi)",
    "Range at yr. 3: 40-130mi (per 100mi)",
    "Range at yr. 3: 130-200mi (per 100mi)",
    "Range at yr. 3: 200-340mi (per 100mi)",
    "Range Loss (Year 3–8): 5-12% (per pp)",
    "Range Loss (Year 3–8): 12-24% (per pp)",
    "Range Loss (Year 3–8): 24-34% (per pp)",
    "Battery Refurbishment: Pack Replace",
    "Battery Refurbishment: Cell Replace"
  )
)

# ── WTP VALUES ($000) ─────────────────────────────────────────────────────────
# WTP = (beta_attr / -beta_price) from unconditional class-level parameters
# Order: optout, mileage, range_pw1, range_pw2, range_pw3,
#        loss_pw1, loss_pw2, loss_pw3, pack, cell
wtp_raw <- tibble(
  attr = attr_df$attr,
  c1 = c(-8.63, -3.00, 5.60, 13.58, 9.42, -1.51, -0.28, 0.01, -7.77, -6.20),
  c2 = c(-91.90, -2.85, 5.85, 4.34, 6.04, -2.29, -2.23, -2.10, -2.53, -3.72),
  c3 = c(-13.41, -2.00, 36.99, 20.95, 26.58, -0.74, -0.69, -0.42, -0.80, -0.80),
  c4 = c(-190.92, -9.26, 16.60, -15.06, 14.71, -0.38, -1.09, -0.83, -21.32, -27.14),
  c5 = c(-19.82, -1.67, 11.73, 9.37, 8.96, -0.77, -0.73, -0.36, -5.31, -5.50),
  c6 = c(-34.53, -0.52, 2.72, 1.69, 2.04, -0.22, -0.15, -0.16, -0.06, 0.16)
)

# Significance: larger of the attribute and price robust p-values
sig_raw <- tibble(
  attr = attr_df$attr,
  c1 = c("", "*", "", "", "*", "*", "", "", "*", "*"),
  c2 = c("***", "***", "*", ".", "***", "***", "***", "***", "*", "**"),
  c3 = c("**", "***", "***", "***", "***", "***", "***", "***", "", ""),
  c4 = c("***", "***", "", "", "*", "", "*", "", "***", "***"),
  c5 = c("***", "***", "***", "***", "***", "***", "***", "*", "***", "***"),
  c6 = c("***", "***", "**", ".", ".", "**", "**", "***", "", "")
)

# ── CLASS METADATA ────────────────────────────────────────────────────────────
# Ordered by paper presentation: new1=c2, new2=c5, new3=c3, new4=c6, new5=c1, new6=c4
class_meta <- tibble(
  id = c("c2", "c5", "c3", "c6", "c1", "c4"),
  num = 1:6,
  n = c(683, 643, 475, 380, 325, 536),
  share = c(22, 21, 16, 12, 11, 18),
  group = c(
    "sensitive",
    "sensitive",
    "sensitive",
    "insensitive",
    "insensitive",
    "insensitive"
  ),
  label = c(
    "Battery Health Attentives",
    "Multi-Attribute Maximizers",
    "Range-Focused, EV-Knowledgeable",
    "Budget-Constrained, Low WTP",
    "Opt-Out Dominant, BEV-Skeptical",
    "Low-Engagement,\nAttribute Non-Attendance"
  ),
  hdr_color = c(
    COL_SENS,
    COL_SENS,
    COL_SENS,
    COL_INSENS,
    COL_INSENS,
    COL_INSENS
  )
)

class_chars <- list(
  c1 = paste0(
    "3/4 opts out all 6 DCEs\n",
    "Oldest avg. age · Least risk-taking\n",
    "Highest range anxiety · Lowest climate concern\n",
    "Most negative attitude toward EV batteries\n",
    "Dominately ICEV-only · Lowest BEV ownership\n",
    "Lowest electric outlet access\n",
    "Highest SUV preference"
  ),
  c2 = paste0(
    "Largest class\n",
    "High and almost consistent loss aversion\n",
    "High concern about EV battery functionality\n",
    "Steady marginal returns to additional range.\n",
    "High SUV preference"
  ),
  c3 = paste0(
    "Highest primary vehicle range\n",
    "High share of current BEV owners\n",
    "Most positive towards EV batteries\n",
    "Highest electrical outlet access\n",
    "High EV exposure · Most EV knowledge\n",
    "High used BEV purchase intention\n",
    "Highest income · Lowest SUV preference"
  ),
  c4 = paste0(
    "Strong opt-out aversion, yet attribute-disengaged\n",
    "Smallest price coefficient, WTPs are ratio-inflated\n",
    "Highest share of information treatment\n",
    "Refurbishment-averse\n",
    "High concern about functionality of EV batteries\n",
    "Lowest ICEV-only · Highest BEV households\n",
    "Highest vehicle budget · Most risk-taking"
  ),
  c5 = paste0(
    "Only 4.6% never opt out\n",
    "High concern about EV battery functionality\n",
    "High Range anxiety\n",
    "High Refurbishment-averse\n",
    "higher premium on minimum viable range\n",
    "Comprehensive evaluations across all vehicle attributes\n",
    "Median-level of household income and vehicle buget"
  ),
  c6 = paste0(
    "Most price-sensitive, small WTPs\n",
    "Lowest household income\n",
    "Accepting low-range BEVs\n",
    "Range loss-averse\n",
    "Lowest vehicle ownership (predominately ICEVs)\n",
    "Lowest share of housing owners\n",
    "Highest share of apartment renters"
  )
)

# ── SHARED AXIS LIMITS — rescaled to non-optout attribute range ───────────────
wtp_vals_no_optout <- unlist(
  wtp_raw %>% filter(attr != "optout") %>% select(-attr)
)
BAR_CAP <- floor(min(wtp_vals_no_optout) * 1.15)
y_lo <- BAR_CAP * 1.22
y_hi <- max(wtp_vals_no_optout) * 1.55

# ── LONG DATA ─────────────────────────────────────────────────────────────────
attr_df_no_optout <- attr_df %>% filter(attr != "optout")

wtp_long <- wtp_raw %>%
  pivot_longer(-attr, names_to = "id", values_to = "wtp") %>%
  left_join(
    sig_raw %>% pivot_longer(-attr, names_to = "id", values_to = "sig"),
    by = c("attr", "id")
  ) %>%
  left_join(attr_df, by = "attr") %>%
  left_join(class_meta, by = "id") %>%
  filter(attr != "optout") %>%
  mutate(
    attr_disp = factor(attr_disp, levels = rev(attr_df_no_optout$attr_disp)),
    wtp_bar = pmax(wtp, BAR_CAP),
    truncated = wtp < BAR_CAP,
    val_label = ifelse(
      truncated,
      paste0(
        ifelse(wtp >= 0, "$", "-$"),
        format(round(abs(wtp) * 1000), big.mark = ",", trim = TRUE),
        sig,
        " ◄"
      ),
      paste0(
        ifelse(wtp >= 0, "$", "-$"),
        format(round(abs(wtp) * 1000), big.mark = ",", trim = TRUE),
        sig
      )
    ),
    fill_col = ifelse(wtp >= 0, COL_POS, COL_NEG),
    text_pos = ifelse(
      wtp >= 0,
      wtp_bar + pmax(abs(wtp_bar) * 0.08, 1.5),
      wtp_bar - pmax(abs(wtp_bar) * 0.08, 1.5)
    ),
    text_hjust = ifelse(wtp >= 0, 0, 1)
  )

# ── THEME ─────────────────────────────────────────────────────────────────────
theme_lc <- theme_minimal(base_family = "rc", base_size = 9) %+replace%
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "gray91", linewidth = 0.3),
    panel.grid.minor = element_blank(),
    axis.title = element_blank(),
    axis.ticks = element_blank(),
    axis.text.x = element_blank(),
    plot.background = element_rect(fill = "white", color = NA),
    plot.margin = margin(0.5, 2, 0.5, 1)
  )

# ── PLOT FUNCTIONS ────────────────────────────────────────────────────────────

make_header <- function(class_id, show_y = TRUE) {
  info <- class_meta %>% filter(id == class_id)
  lbl <- gsub("\n", ", ", info$label)

  ggplot() +
    annotate(
      "rect",
      xmin = -Inf,
      xmax = Inf,
      ymin = -Inf,
      ymax = Inf,
      fill = info$hdr_color,
      color = NA
    ) +
    annotate(
      "text",
      x = 0.5,
      y = 0.70,
      label = paste0("Class ", info$num, ": ", lbl),
      family = "rc",
      fontface = "bold",
      size = 3.5,
      color = "white",
      hjust = 0.5
    ) +
    annotate(
      "text",
      x = 0.5,
      y = 0.25,
      label = paste0("n = ", info$n, "  •  ", info$share, "%"),
      family = "rc",
      size = 3.2,
      color = "white",
      alpha = 0.88,
      hjust = 0.5
    ) +
    scale_x_continuous(limits = c(0, 1)) +
    scale_y_continuous(limits = c(0, 1)) +
    theme_void() +
    theme(plot.margin = margin(0, 0, 0, 0))
}

make_wtp <- function(class_id, show_y = TRUE) {
  d <- wtp_long %>% filter(id == class_id)

  ggplot(d, aes(x = attr_disp, y = wtp_bar)) +
    geom_col(aes(fill = fill_col), width = 0.68, show.legend = FALSE) +
    geom_hline(yintercept = 0, color = "gray40", linewidth = 0.5) +
    geom_text(
      aes(y = text_pos, label = val_label, hjust = text_hjust),
      size = 3.2,
      family = "rc",
      color = "#1A202C"
    ) +
    scale_fill_identity() +
    scale_y_continuous(limits = c(y_lo, y_hi), expand = c(0, 0)) +
    coord_flip(clip = "off") +
    theme_lc +
    theme(
      axis.text.y = if (show_y) {
        element_text(size = 9, hjust = 1, color = "#444444")
      } else {
        element_blank()
      }
    )
}

make_chars <- function(class_id, show_y = TRUE) {
  info <- class_meta %>% filter(id == class_id)
  txt <- class_chars[[class_id]]

  ggplot() +
    annotate(
      "rect",
      xmin = 0,
      xmax = 1,
      ymin = 0,
      ymax = 1,
      fill = "#F5F7FA",
      color = info$hdr_color,
      linewidth = 0.4
    ) +
    annotate(
      "text",
      x = 0.5,
      y = 0.88,
      label = "CLASS CHARACTERISTICS",
      family = "rc",
      fontface = "bold",
      size = 3.2,
      color = info$hdr_color,
      hjust = 0.5
    ) +
    annotate(
      "segment",
      x = 0.08,
      xend = 0.92,
      y = 0.78,
      yend = 0.78,
      color = info$hdr_color,
      alpha = 0.35,
      linewidth = 0.4
    ) +
    annotate(
      "text",
      x = 0.5,
      y = 0.40,
      label = txt,
      family = "rc",
      size = 2.8,
      color = "#333333",
      hjust = 0.5,
      vjust = 0.5,
      lineheight = 1.2
    ) +
    scale_x_continuous(limits = c(0, 1), expand = expansion(add = 0)) +
    scale_y_continuous(limits = c(0, 1), expand = expansion(add = 0)) +
    theme_void() +
    theme(plot.margin = margin(2, 2, 2, 2))
}

make_col <- function(class_id, show_y = TRUE) {
  hdr <- make_header(class_id, show_y = show_y)
  wtp <- make_wtp(class_id, show_y = show_y)
  chars <- make_chars(class_id, show_y = show_y)
  (hdr / wtp / chars) + plot_layout(heights = c(0.5, 3.0, 2.0))
}

# ── ASSEMBLE ──────────────────────────────────────────────────────────────────

# Panel A: Sensitive (new Class 1, 2, 3 = c2, c5, c3) — TOP
col_c2 <- make_col("c2", show_y = TRUE)
col_c5 <- make_col("c5", show_y = FALSE)
col_c3 <- make_col("c3", show_y = FALSE)

panel_a <- (col_c2 | col_c5 | col_c3) +
  plot_layout(widths = unit(c(9.5, 9.5, 9.5), "cm")) +
  plot_annotation(
    title = "Panel A  —  Attribute-Sensitive Classes (Class 1, 2, 3  •  60% of sample)",
    theme = theme(
      plot.title = element_text(
        family = "rc",
        face = "bold",
        size = 10,
        color = COL_SENS,
        hjust = 0,
        margin = margin(b = 2)
      ),
      plot.background = element_rect(
        fill = "white",
        color = "#BBDEFB",
        linewidth = 0.7
      ),
      plot.margin = margin(3, 3, 3, 3)
    )
  )

# Panel B: Limited-Sensitivity (new Class 4, 5, 6 = c6, c1, c4) — BOTTOM
col_c6 <- make_col("c6", show_y = TRUE)
col_c1 <- make_col("c1", show_y = FALSE)
col_c4 <- make_col("c4", show_y = FALSE)

panel_b <- (col_c6 | col_c1 | col_c4) +
  plot_layout(widths = unit(c(9.5, 9.5, 9.5), "cm")) +
  plot_annotation(
    title = "Panel B  —  Limited-Sensitivity Classes (Class 4, 5, 6  •  40% of sample)",
    theme = theme(
      plot.title = element_text(
        family = "rc",
        face = "bold",
        size = 10,
        color = COL_INSENS,
        hjust = 0,
        margin = margin(b = 2)
      ),
      plot.background = element_rect(
        fill = "white",
        color = "#CFD8DC",
        linewidth = 0.7
      ),
      plot.margin = margin(3, 3, 3, 3)
    )
  )

# Final figure — no overall title
final_fig <- (panel_a / panel_b) +
  plot_layout(heights = c(1, 1)) +
  plot_annotation(
    theme = theme(
      plot.background = element_rect(fill = "white", color = NA),
      plot.margin = margin(4, 4, 3, 4)
    )
  )

# ── SAVE ──────────────────────────────────────────────────────────────────────
output_path <- here(
  "code",
  "output",
  "model_output",
  "battery_analysis",
  "apollo",
  "0_lc6_class_profiles_no_optout.png"
)

ggsave(
  output_path,
  plot = final_fig,
  width = 14,
  height = 8.5,
  units = "in",
  dpi = 300,
  device = "png"
)

ggsave(
  here("paper_writing", "battery paper", "battery_paper_full_trd", "1_trd_R1", "images", "0_lc6_class_profiles_no_optout.png"),
  plot = final_fig,
  width = 14,
  height = 8.5,
  units = "in",
  dpi = 300,
  device = "png"
)

cat("Saved:", output_path, "\n")
