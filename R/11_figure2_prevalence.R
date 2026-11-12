# 11. Figure 2. Screening prevalence by country, HIV status, and insurance.
#
# A: country totals for Ethiopia, Zambia, and Rwanda.
# B to D: HIV status by insurance within Zambia, Ethiopia, and Rwanda.
# Bars and labels use the estimates from R/06_prevalence.R, rounded to
# one decimal as printed in the manuscript.

source(file.path("R", "01_setup.R"))
require_packages(c("ggplot2", "patchwork"))
library(ggplot2)
library(patchwork)

prev <- read_table("screening_prevalence.csv", "R/06_prevalence.R")
prev$prev_pct <- round(prev$prevalence, 1)
prev$ci_low_pct <- round(prev$ci_low, 1)
prev$ci_high_pct <- round(prev$ci_high, 1)

font_family <- "Times New Roman"
ink <- "#000000"
heritage_blue <- "#002D72"
spirit_blue <- "#68ACE5"
grid_col <- "#D6DCE8"
fill_vals <- c(
  "Uninsured" = spirit_blue,
  "Insured" = heritage_blue,
  "Total" = "#85C7BB"
)

country_df <- prev[prev$hiv == "All" & prev$insurance == "All", ]
country_df$cluster <- factor(country_df$country, levels = country_order)
country_df$insurance <- "Total"
country_df$fill_key <- "Total"

hiv_ins_country <- function(dat, cty) {
  sub <- dat[dat$country == cty & dat$hiv != "All" & dat$insurance != "All", ]
  if (nrow(sub) != 4L) {
    stop("Expected four HIV by insurance rows for ", cty, call. = FALSE)
  }
  sub$cluster <- factor(sub$hiv, levels = c("HIV-negative", "HIV-positive"))
  sub$insurance <- factor(sub$insurance, levels = c("Uninsured", "Insured"))
  sub
}
zambia_df <- hiv_ins_country(prev, "Zambia")
ethiopia_df <- hiv_ins_country(prev, "Ethiopia")
rwanda_df <- hiv_ins_country(prev, "Rwanda")

y_breaks <- seq(0, 80, 10)
y_limits <- c(0, 96)
pd <- position_dodge(width = 0.78)
cluster_w <- 0.70
simple_w <- 0.62

theme_bar <- function() {
  theme_classic(base_family = font_family, base_size = 11) +
    theme(
      plot.title = element_text(
        face = "bold",
        size = 11,
        hjust = 0,
        color = ink,
        margin = margin(b = 8)
      ),
      axis.title.x = element_blank(),
      axis.title.y = element_blank(),
      axis.text = element_text(size = 11, color = ink),
      axis.line = element_line(color = ink, linewidth = 0.4),
      axis.ticks = element_line(color = ink, linewidth = 0.4),
      panel.grid.major.y = element_line(color = grid_col, linewidth = 0.25),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.box = "horizontal",
      legend.title = element_blank(),
      legend.text = element_text(size = 11, family = font_family, color = ink),
      legend.key.width = unit(0.95, "lines"),
      legend.key.height = unit(0.75, "lines"),
      legend.background = element_blank(),
      legend.spacing.x = unit(0.45, "cm"),
      plot.background = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA),
      plot.margin = margin(6, 8, 2, 6)
    )
}

add_label_y <- function(dat) {
  dat$y_ci <- pmax(dat$ci_high_pct + 2.8, dat$prev_pct + 4.8)
  dat$y_est <- dat$y_ci + 5.4
  dat
}

shared_scales <- function() {
  list(
    scale_fill_manual(
      values = fill_vals,
      breaks = c("Uninsured", "Insured", "Total"),
      limits = c("Uninsured", "Insured", "Total"),
      drop = FALSE
    ),
    scale_y_continuous(name = NULL, breaks = y_breaks, expand = c(0, 0)),
    coord_cartesian(ylim = y_limits, clip = "off"),
    guides(
      fill = guide_legend(
        order = 1,
        override.aes = list(linetype = "blank", color = NA, linewidth = 0)
      )
    ),
    theme_bar()
  )
}

label_layers <- function(grouped = FALSE) {
  if (grouped) {
    est_aes <- aes(
      y = .data$y_est,
      label = sprintf("%.1f", .data$prev_pct),
      group = .data$insurance
    )
    ci_aes <- aes(
      y = .data$y_ci,
      label = sprintf("(%.1f-%.1f)", .data$ci_low_pct, .data$ci_high_pct),
      group = .data$insurance
    )
  } else {
    est_aes <- aes(y = .data$y_est, label = sprintf("%.1f", .data$prev_pct))
    ci_aes <- aes(
      y = .data$y_ci,
      label = sprintf("(%.1f-%.1f)", .data$ci_low_pct, .data$ci_high_pct)
    )
  }
  list(
    geom_text(
      est_aes,
      position = if (grouped) pd else "identity",
      size = 4.5,
      family = font_family,
      color = ink,
      lineheight = 0.9
    ),
    geom_text(
      ci_aes,
      position = if (grouped) pd else "identity",
      size = 3.5,
      family = font_family,
      color = ink,
      lineheight = 0.9
    )
  )
}

clustered_bars <- function(dat, title, x_expand) {
  dat <- add_label_y(dat)
  ggplot(
    dat,
    aes(x = .data$cluster, y = .data$prev_pct, fill = .data$insurance)
  ) +
    # show.legend = TRUE keeps the "Total" key, which has no bars here.
    geom_col(position = pd, width = cluster_w, color = NA, show.legend = TRUE) +
    geom_errorbar(
      aes(ymin = .data$ci_low_pct, ymax = .data$ci_high_pct),
      position = pd,
      width = 0.15,
      linewidth = 0.4,
      color = ink
    ) +
    label_layers(grouped = TRUE) +
    scale_x_discrete(expand = expansion(add = x_expand)) +
    labs(title = title) +
    shared_scales()
}

simple_bars <- function(dat, title, x_expand) {
  dat <- add_label_y(dat)
  ggplot(
    dat,
    aes(x = .data$cluster, y = .data$prev_pct, fill = .data$fill_key)
  ) +
    geom_col(width = simple_w, color = NA) +
    geom_errorbar(
      aes(ymin = .data$ci_low_pct, ymax = .data$ci_high_pct),
      width = 0.15,
      linewidth = 0.4,
      color = ink
    ) +
    label_layers(grouped = FALSE) +
    scale_x_discrete(expand = expansion(add = x_expand)) +
    labs(title = title) +
    shared_scales()
}

hide_y <- theme(
  axis.text.y = element_blank(),
  axis.ticks.y = element_blank()
)

p_a <- simple_bars(country_df, "A. By country", x_expand = 0.45) +
  guides(fill = "none")
p_b <- clustered_bars(
  zambia_df,
  "B. Zambia, by HIV status and health insurance",
  x_expand = 0.55
) + hide_y
p_c <- clustered_bars(
  ethiopia_df,
  "C. Ethiopia, by HIV status and health insurance",
  x_expand = 0.55
) +
  guides(fill = "none")
p_d <- clustered_bars(
  rwanda_df,
  "D. Rwanda, by HIV status and health insurance",
  x_expand = 0.55
) + hide_y +
  guides(fill = "none")

panels <- (p_a | p_b) / (p_c | p_d) +
  plot_layout(guides = "collect") &
  theme(
    legend.position = "bottom",
    legend.box = "horizontal",
    legend.box.margin = margin(t = 2, b = 0),
    plot.background = element_rect(fill = "white", color = NA)
  )

y_lab <- ggplot() +
  theme_void() +
  annotate(
    "text",
    x = 0.5,
    y = 0.56,
    label = "Weighted prevalence of cervical screening (%)",
    angle = 90,
    family = font_family,
    size = 4.05,
    color = ink
  ) +
  theme(
    plot.margin = margin(0, 0, 0, 2),
    plot.background = element_rect(fill = "white", color = NA)
  )

fig <- (y_lab | panels) +
  plot_layout(widths = c(0.045, 1))

save_figure(
  fig, "figure2_screening_prevalence",
  width = 10.80, height = 8.40, dpi = 600
)
