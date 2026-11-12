# 13. Figure 4. Crude and adjusted prevalence ratios for insurance.
#
# One row per country, top to bottom Ethiopia, Zambia, Rwanda. Estimates
# come from R/08_association.R and are rounded to two decimals, as in the
# manuscript table, before they are plotted and printed.

source(file.path("R", "01_setup.R"))
require_packages(c("ggplot2", "patchwork"))
library(ggplot2)
library(patchwork)

assoc <- read_table("insurance_association.csv", "R/08_association.R")
pr_cols <- c("cpr", "cpr_low", "cpr_high", "apr", "apr_low", "apr_high")
assoc[pr_cols] <- lapply(assoc[pr_cols], round, digits = 2)
assoc <- assoc[match(country_order, assoc$country), ]
pr_label <- function(est, lo, hi) sprintf("%.2f (%.2f-%.2f)", est, lo, hi)

# ggplot discrete y: first level is at the bottom.
y_levels <- rev(country_order)

lab_df <- data.frame(
  stratum = factor(assoc$country, levels = y_levels),
  name = assoc$country,
  n = formatC(assoc$n, format = "d", big.mark = ","),
  cpr_lab = pr_label(assoc$cpr, assoc$cpr_low, assoc$cpr_high),
  adj_lab = pr_label(assoc$apr, assoc$apr_low, assoc$apr_high),
  stringsAsFactors = FALSE
)

series_levels <- c("cPR", "aPR")
plot_df <- data.frame(
  stratum = factor(rep(assoc$country, each = 2), levels = y_levels),
  series = factor(rep(series_levels, times = nrow(assoc)), series_levels),
  est = c(rbind(assoc$cpr, assoc$apr)),
  lo = c(rbind(assoc$cpr_low, assoc$apr_low)),
  hi = c(rbind(assoc$cpr_high, assoc$apr_high))
)

font_family <- "Times New Roman"
ink <- "#000000"
heritage_blue <- "#002D72"
spirit_blue <- "#68ACE5"
jhu_gold <- "#CBA052"
grid_col <- "#D6DCE8"
y_pad <- 0.36
y_expand <- expansion(add = y_pad)
# Three equal bands across the panel. Shade the top and bottom rows.
y_lo <- 1 - y_pad
y_hi <- length(y_levels) + y_pad
y_cuts <- seq(y_lo, y_hi, length.out = length(y_levels) + 1L)
zebra <- data.frame(
  ymin = y_cuts[c(1, 3)],
  ymax = y_cuts[c(2, 4)]
)
zebra_fill <- "#EAF1F8"
x_pad <- theme(
  axis.text.x = element_text(color = NA, size = 16),
  axis.ticks.x = element_line(color = NA),
  axis.title.x = element_text(color = NA, size = 17, margin = margin(t = 8)),
  axis.line.x = element_line(color = NA)
)

series_cols <- c("cPR" = spirit_blue, "aPR" = heritage_blue)
series_fill <- c("cPR" = "white", "aPR" = heritage_blue)
series_shape <- c("cPR" = 22, "aPR" = 23)
series_size <- c("cPR" = 2.4, "aPR" = 3.0)

pd <- position_dodge(width = 0.38, reverse = TRUE)

left <- ggplot(lab_df, aes(y = .data$stratum)) +
  geom_rect(
    data = zebra,
    aes(ymin = .data$ymin, ymax = .data$ymax),
    xmin = 0, xmax = 1,
    inherit.aes = FALSE,
    fill = zebra_fill,
    color = NA
  ) +
  geom_text(
    aes(x = 0.02, label = .data$name),
    hjust = 0,
    family = font_family,
    size = 6,
    color = ink
  ) +
  geom_text(
    aes(x = 0.98, label = .data$n),
    hjust = 1,
    family = font_family,
    size = 6,
    color = ink
  ) +
  scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
  scale_y_discrete(limits = y_levels, expand = y_expand) +
  labs(x = "Prevalence ratio") +
  theme_void(base_family = font_family) +
  theme(
    plot.margin = margin(4, 6, 8, 8),
    plot.background = element_rect(fill = "white", color = NA)
  ) +
  x_pad

forest <- ggplot(
  plot_df,
  aes(
    y = .data$stratum, color = .data$series,
    fill = .data$series, shape = .data$series
  )
) +
  geom_vline(
    xintercept = 1, linetype = "dashed", color = jhu_gold, linewidth = 0.45
  ) +
  geom_linerange(
    aes(xmin = .data$lo, xmax = .data$hi),
    position = pd,
    linewidth = 0.45
  ) +
  geom_point(
    aes(x = .data$est, size = .data$series),
    position = pd,
    stroke = 0.75
  ) +
  scale_color_manual(values = series_cols) +
  scale_fill_manual(values = series_fill) +
  scale_shape_manual(values = series_shape) +
  scale_size_manual(values = series_size, guide = "none") +
  scale_x_log10(
    breaks = c(0.75, 1, 1.25, 1.5, 1.75, 2),
    labels = c("0.75", "1", "1.25", "1.5", "1.75", "2"),
    limits = c(0.65, 2)
  ) +
  scale_y_discrete(limits = y_levels, expand = y_expand) +
  labs(
    x = "Prevalence ratio", y = NULL, color = NULL, fill = NULL, shape = NULL
  ) +
  guides(color = guide_legend(override.aes = list(size = 3))) +
  theme_classic(base_family = font_family, base_size = 16.5) +
  theme(
    text = element_text(color = ink),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.line.y = element_blank(),
    axis.text.x = element_text(color = ink, size = 16),
    axis.title.x = element_text(size = 17, margin = margin(t = 8)),
    axis.line.x = element_line(color = ink, linewidth = 0.3),
    axis.ticks.x = element_line(color = ink, linewidth = 0.3),
    panel.grid.major.x = element_line(color = grid_col, linewidth = 0.25),
    panel.grid.major.y = element_blank(),
    legend.position = "top",
    legend.justification = "left",
    legend.direction = "horizontal",
    legend.text = element_text(size = 16),
    legend.margin = margin(0, 0, 0, 0),
    plot.margin = margin(4, 8, 8, 4),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA)
  )

num_x <- c(0, 1.7)
num_lim <- c(0, 3.4)

nums <- ggplot(lab_df, aes(y = .data$stratum)) +
  geom_rect(
    data = zebra,
    aes(ymin = .data$ymin, ymax = .data$ymax),
    xmin = 0, xmax = 3.4,
    inherit.aes = FALSE,
    fill = zebra_fill,
    color = NA
  ) +
  geom_text(
    aes(x = num_x[1], label = .data$cpr_lab),
    hjust = 0, family = font_family, size = 5.6, color = ink
  ) +
  geom_text(
    aes(x = num_x[2], label = .data$adj_lab),
    hjust = 0, family = font_family, size = 5.6, color = ink
  ) +
  scale_x_continuous(limits = num_lim, expand = c(0, 0.02)) +
  scale_y_discrete(limits = y_levels, expand = y_expand) +
  coord_cartesian(clip = "off") +
  labs(x = "Prevalence ratio") +
  theme_void(base_family = font_family) +
  theme(
    plot.margin = margin(4, 10, 8, 4),
    plot.background = element_rect(fill = "white", color = NA)
  ) +
  x_pad

hdr_left <- ggplot() +
  annotate(
    "text",
    x = 0.98,
    y = 1,
    label = "n",
    hjust = 1,
    family = font_family,
    fontface = "bold",
    size = 5.6,
    color = ink
  ) +
  scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
  theme_void(base_family = font_family) +
  theme(
    plot.margin = margin(6, 6, 0, 8),
    plot.background = element_rect(fill = "white", color = NA)
  )

hdr_right <- ggplot() +
  annotate(
    "text",
    x = num_x,
    y = 1,
    label = c("cPR (95% CI)", "aPR (95% CI)"),
    hjust = 0,
    vjust = 0.5,
    lineheight = 0.9,
    family = font_family,
    fontface = "bold",
    size = 5.6,
    color = ink
  ) +
  scale_x_continuous(limits = num_lim, expand = c(0, 0.02)) +
  coord_cartesian(clip = "off") +
  theme_void(base_family = font_family) +
  theme(
    plot.margin = margin(6, 10, 0, 4),
    plot.background = element_rect(fill = "white", color = NA)
  )

fig <- wrap_plots(
  hdr_left,
  guide_area(),
  hdr_right,
  left,
  forest,
  nums,
  ncol = 3,
  widths = c(1.35, 2.7, 2.9),
  heights = c(0.26, 1),
  guides = "collect"
)

save_figure(fig, "figure4_forest_plot", width = 11.4, height = 3.9, dpi = 600)
