# 5b_lc6_wtp_uncertainty.R
# WTP as a function of Year-3 range, by range-loss segment (Classes 1-3) and by
# refurbishment (Classes 1-2, the classes with significant refurbishment WTP),
# for the attribute-sensitive classes of the six-class LCCM. One combined image.
# Updates the archived logitr 3-class figures (logit_latent_class/6_mxl_uncertainty.R).
# Mean WTP with 95% bands from 10,000 draws of the estimates using the robust
# covariance. Panel (a) has one line per model range-loss segment, evaluated
# at the segment midpoint.
# Range covers the design range at Year 3 (39-340 miles), range loss 4.9-34.1%.

source(here::here('code', 'setup.R'))
library(cowplot)
library(showtext)

font_add_google("Roboto Condensed", "Roboto Condensed")
showtext_auto()
showtext_opts(dpi = 300)

font <- 'Roboto Condensed'

# Same three colors, in the same order, for both legends
line_colors <- c("#3B8945", "#3A7BAA", "#AC1926") # green, blue, red

loss_colors <- set_names(line_colors, c("5–12%", "12–24%", "24–34%"))

refurb_colors <- set_names(
  line_colors,
  c("None", "Cell replacement", "Pack replacement")
)

# Apollo class suffix -> paper class (see 3a_summarize_model_coef_6c.R)
class_map <- tibble(
  suffix = c("b", "e", "c"),
  class = c(
    "Class 1\nBattery Health Attentives",
    "Class 2\nMulti-Attribute Maximizers",
    "Class 3\nRange-Focused, EV-Knowledgeable"
  )
)

range_seq <- seq(0.39, 3.40, by = 0.01) # x 100 miles, Year 3
# Range-loss segments of the model (%, Year 3 to Year 8), bounded by the design
# range (4.9-34.1%). Each line is drawn at the segment midpoint.
loss_segments <- tibble(
  segment = names(loss_colors),
  loss = (c(4.9, 12, 24) + c(12, 24, 34.1)) / 2
)

# Load model and draw coefficients ----

lc6 <- readRDS(here(
  "code",
  "output",
  "model_output",
  "battery_analysis",
  "apollo",
  "piecewise_rangeloss_car_suv_lc_6c_1_model.rds"
))

pars <- colnames(lc6$robvarcov)

set.seed(5678)
draws <- as_tibble(MASS::mvrnorm(
  10^4,
  lc6$estimate[pars],
  lc6$robvarcov
))

# Piecewise utility terms (knots as in 2b_6c_3threshold.R)
range_pw <- function(x, b1, b2, b3) {
  b1 * pmin(x, 1.30) + b2 * pmax(0, pmin(x, 2.00) - 1.30) + b3 * pmax(0, x - 2.00)
}
loss_pw <- function(x, b1, b2, b3) {
  b1 * pmin(x, 12) + b2 * pmax(0, pmin(x, 24) - 12) + b3 * pmax(0, x - 24)
}

# Summarize WTP draws ($1,000) for one class at one attribute combination
summarize_wtp <- function(utility, price) {
  vals <- utility / -price * 10
  tibble(
    mean = mean(vals),
    lower = quantile(vals, 0.025),
    upper = quantile(vals, 0.975)
  )
}

# Range x range loss ----

wtp_loss <- class_map |>
  cross_join(expand_grid(range = range_seq, loss_segments)) |>
  mutate(
    stats = pmap(list(suffix, range, loss), \(s, r, l) {
      d <- \(p) draws[[paste0("b_", p, "_", s)]]
      summarize_wtp(
        range_pw(r, d("range_pw1"), d("range_pw2"), d("range_pw3")) +
          loss_pw(l, d("loss_pw1"), d("loss_pw2"), d("loss_pw3")),
        d("price")
      )
    })
  ) |>
  unnest(stats) |>
  mutate(
    range = range * 100,
    segment = factor(segment, levels = names(loss_colors))
  ) |>
  rename(ymin = lower, ymax = upper)

wtp_loss |>
  filter(range %in% c(39, 130, 200, 340)) |>
  select(class, range, segment, loss, mean, ymin, ymax) |>
  print(n = Inf)

# Range x refurbishment ----

wtp_refurb <- class_map |>
  filter(suffix != "c") |>
  cross_join(expand_grid(range = range_seq, refurb = names(refurb_colors))) |>
  mutate(
    stats = pmap(list(suffix, range, refurb), \(s, r, f) {
      d <- \(p) draws[[paste0("b_", p, "_", s)]]
      refurb_term <- switch(
        f,
        "Cell replacement" = d("cellreplace"),
        "Pack replacement" = d("packreplace"),
        0
      )
      summarize_wtp(
        range_pw(r, d("range_pw1"), d("range_pw2"), d("range_pw3")) +
          refurb_term,
        d("price")
      )
    })
  ) |>
  unnest(stats) |>
  mutate(
    range = range * 100,
    class = factor(class, levels = class_map$class),
    refurb = factor(refurb, levels = names(refurb_colors))
  ) |>
  rename(ymin = lower, ymax = upper)

wtp_refurb |>
  filter(range %in% c(39, 130, 200, 340)) |>
  select(class, range, refurb, mean, ymin, ymax) |>
  print(n = Inf)

# Plots ----

wtp_theme <- theme_minimal_grid(font_family = font, font_size = 11) +
  theme(
    legend.position = "bottom",
    strip.background = element_rect(fill = "grey90", color = NA),
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    panel.spacing = unit(1.2, "lines"),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  )

# Breaks: design minimum (~40 mi), the two piecewise knots, design maximum
range_axis <- scale_x_continuous(breaks = c(40, 130, 200, 340))

# One panel per class, combined into a 2 x 3 grid so panel sizes match.
# Row (b) has no Class 3 panel; the empty cell stays blank.
make_panel <- function(data, class_name, group_var, colors, linetypes, legend_name,
                       ylims, show_y) {
  data |>
    filter(class == class_name) |>
    ggplot(aes(x = range)) +
    geom_hline(yintercept = 0, linetype = "dashed", linewidth = 0.3) +
    geom_ribbon(
      aes(ymin = ymin, ymax = ymax, fill = .data[[group_var]]),
      alpha = 0.18
    ) +
    geom_line(
      aes(y = mean, color = .data[[group_var]], linetype = .data[[group_var]]),
      linewidth = 0.9
    ) +
    facet_wrap(~class) +
    range_axis +
    coord_cartesian(ylim = ylims) +
    scale_color_manual(values = colors, name = legend_name) +
    scale_fill_manual(values = colors, name = legend_name) +
    scale_linetype_manual(values = linetypes, name = legend_name) +
    labs(x = NULL, y = if (show_y) "WTP ($1,000)" else NULL) +
    wtp_theme +
    theme(
      legend.position = "none",
      plot.margin = margin(22, 6, 4, 4)
    ) +
    panel_border()
}

loss_ylims <- range(c(wtp_loss$ymin, wtp_loss$ymax))
refurb_ylims <- range(c(wtp_refurb$ymin, wtp_refurb$ymax))
loss_linetypes <- c("5–12%" = "solid", "12–24%" = "solid", "24–34%" = "solid")
refurb_linetypes <- c(
  "None" = "solid",
  "Cell replacement" = "solid",
  "Pack replacement" = "22"
)
loss_legend_name <- "Range loss,\nYear 3 to Year 8"
refurb_legend_name <- "Battery\nrefurbishment"

loss_panels <- map2(class_map$class, c(TRUE, FALSE, FALSE), \(cl, y) {
  make_panel(wtp_loss, cl, "segment", loss_colors, loss_linetypes,
             loss_legend_name, loss_ylims, y)
})
refurb_panels <- map2(class_map$class[1:2], c(TRUE, FALSE), \(cl, y) {
  make_panel(wtp_refurb, cl, "refurb", refurb_colors, refurb_linetypes,
             refurb_legend_name, refurb_ylims, y)
})

legend_of <- function(panel) {
  get_plot_component(
    panel + theme(legend.position = "right"),
    "guide-box-right"
  )
}

x_title <- ggdraw() +
  draw_label("Electric range at Year 3 (miles)", fontfamily = font, size = 11)

panel_grid <- plot_grid(
  plotlist = c(loss_panels, refurb_panels, list(NULL)),
  ncol = 3,
  align = "hv",
  axis = "tblr",
  labels = c(
    "(a) Range and range loss", "", "",
    "(b) Range and battery refurbishment", "", ""
  ),
  label_fontfamily = font,
  label_size = 12,
  hjust = 0,
  label_x = 0.02
)

# Legends sit to the right of each row
legend_col <- plot_grid(
  legend_of(loss_panels[[1]]),
  legend_of(refurb_panels[[1]]),
  ncol = 1
)

lc6_wtp_curves <- plot_grid(
  plot_grid(panel_grid, legend_col, rel_widths = c(1, 0.16)),
  x_title,
  ncol = 1,
  rel_heights = c(1, 0.04)
) +
  theme(plot.background = element_rect(fill = "white", color = NA))

lc6_wtp_curves

ggsave(
  here(
    "paper_writing",
    "battery paper",
    "battery_paper_full_trd",
    "1_trd_R1",
    "images",
    "lc6_wtp_curves.png"
  ),
  lc6_wtp_curves,
  width = 11,
  height = 8,
  dpi = 300
)

