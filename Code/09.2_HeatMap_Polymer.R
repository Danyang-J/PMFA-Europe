library(dplyr)
library(purrr)
library(tidyr)
library(ggplot2)
library(patchwork)
source("Code/heatmap_exact_uncertainty.R")

# ------------------------------------------------------------------------------
# Countries to include in the heatmaps
# ------------------------------------------------------------------------------
Systems <- c("AT","BE","BG","HR","CY",
             "CZ","DK","EE","FI","FR",
             "DE","EL","HU","IE","IT",
             "LV","LT","LU","MT","NL",
             "NO","PL","PT","RO","SK",
             "SI","ES","SE","CH","UK",
             "EU")

Systems.fullname <- Systems

fs_cell  <- 2.45   # mm
fs_axis  <- 7.5    # pt, axis labels
fs_title <- 8.5    # pt, panel titles

# ------------------------------------------------------------------------------
# Exact aggregation: sum flows within each Monte Carlo iteration, then calculate
# the mean and standard deviation. This retains covariance across pathways.
# ------------------------------------------------------------------------------
heatmap_exact <- load_heatmap_exact_emissions(Systems, excel.file = excel.file)
df_polymer <- heatmap_exact$polymer
df_phase_total <- heatmap_exact$total

# ------------------------------------------------------------------------------
# ------------------------------------------------------------------------------
make_heatmap_polymer <- function(df_polymer, df_phase_total, phase_target,
                         Systems, Systems.fullname) {
  
  fmt_mean_sd <- function(m, s){
    paste0(round(m), " \u00B1 ", round(s))
  }
  
  df0 <- df_polymer %>%
    filter(phase == phase_target) %>%
    mutate(country_full = dplyr::recode(country, !!!setNames(Systems.fullname, Systems)))
  
  # Drop polymers with total==0 (within this phase)
  keep_mat <- df0 %>%
    group_by(mat) %>%
    summarise(tot = sum(EM.mean, na.rm = TRUE), .groups = "drop") %>%
    filter(tot != 0) %>%
    pull(mat)
  df0 <- df0 %>% filter(mat %in% keep_mat)
  
  # Order countries: desc total -> largest at TOP
  ord_country <- df0 %>%
    group_by(country_full) %>%
    summarise(tot = sum(EM.mean, na.rm = TRUE), .groups = "drop") %>%
    arrange(desc(tot)) %>%
    pull(country_full)
  y_levels_display <- rev(ord_country)  # largest at TOP
  
  # Order polymers: desc total -> largest at LEFT
  ord_mat <- df0 %>%
    group_by(mat) %>%
    summarise(tot = sum(EM.mean, na.rm = TRUE), .groups = "drop") %>%
    arrange(desc(tot)) %>%
    pull(mat) %>%
    as.character()
  
  bar_col <- if (phase_target == "MP") "#CC79A7" else "#0072B2"
  eu_red  <- "#FB8072"
  
  # Heatmap data
  df_plot <- df0 %>%
    mutate(
      country_full = factor(country_full, levels = y_levels_display),
      mat       = factor(as.character(mat), levels = ord_mat),
      lab_mean = dplyr::case_when(
        EM.mean == 0  ~ "0",
        EM.mean < 1   ~ "<1",
        TRUE          ~ as.character(round(EM.mean))
      )
    )
  
  cutoff <- stats::quantile(df_plot$EM.mean, probs = 0.95, na.rm = TRUE)
  df_plot <- df_plot %>%
    mutate(text_col = ifelse(EM.mean >= cutoff, "white", "grey20"))
  
  # Exact country totals for the right bar
  df_country_tot <- df_phase_total %>%
    filter(phase == phase_target) %>%
    mutate(
      country_full = dplyr::recode(country, !!!setNames(Systems.fullname, Systems)),
      country_full = factor(country_full, levels = y_levels_display)
    ) %>%
    mutate(
      lab = fmt_mean_sd(tot_mean, tot_sd),
      bar_fill = ifelse(as.character(country_full) == "EU", eu_red, bar_col)
    )
  
  pal_map <- c("#EDF6FA", "#C8E3F0", "#9DCEE4", "#6CAFCF", "#388FBE", "#0072B2", "#00527F")
  pal_mp  <- c("#F8EFF5", "#EACFE0", "#DDAFCB", "#CC8FBA", "#BB6EA6", "#CC79A7", "#8F3E70")
  pal <- if (phase_target == "MP") pal_mp else pal_map
  
  # EU highlight row (heatmap)
  eu_rect <- NULL
  if ("EU" %in% y_levels_display) {
    eu_y <- which(y_levels_display == "EU")
    eu_rect <- data.frame(
      xmin = 0.5,
      xmax = length(ord_mat) + 0.5,
      ymin = eu_y - 0.5,
      ymax = eu_y + 0.5
    )
  }
  
  border_lw <- 0.45
  
  # -------- heatmap ----------
  p_heat <- ggplot(df_plot, aes(x = mat, y = country_full, fill = EM.mean)) +
    geom_tile(color = "white", linewidth = 0.15) +
    geom_text(aes(label = lab_mean, color = text_col), size = fs_cell) +
    scale_color_identity() +
    { if (!is.null(eu_rect)) geom_rect(
      data = eu_rect,
      aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
      inherit.aes = FALSE,
      fill = NA, color = eu_red, linewidth = border_lw
    ) } +
    scale_fill_gradientn(
      colors = pal,
      values = c(0, 0.10, 0.22, 0.36, 0.52, 0.70, 1)
    ) +
    scale_x_discrete(position = "top") +
    annotate("text", x = seq_along(ord_mat),
             y = length(y_levels_display) + 0.75,
             label = ord_mat, hjust = 0.5, vjust = 0,
             size = fs_axis / ggplot2::.pt, colour = "black") +
    coord_cartesian(xlim = c(0.4, length(ord_mat) + 0.6),
                    ylim = c(0.4, length(y_levels_display) + 0.6),
                    expand = FALSE, clip = "off") +
    labs(x = NULL, y = NULL) +
    theme_bw() +
    theme(
      legend.position = "none",
      plot.title = element_blank(),
      axis.text.x.bottom  = element_blank(),
      axis.ticks.x.bottom = element_blank(),
      axis.title.x        = element_blank(),
      axis.text.x.top     = element_blank(),
      axis.ticks.x.top    = element_blank(),
      axis.text.y         = element_text(size = fs_axis, colour = "black"),
      axis.ticks          = element_line(linewidth = 0.25),
      axis.ticks.length   = unit(1.2, "pt"),
      panel.grid  = element_blank(),
      plot.margin = margin(t = 11, r = 0, b = 0, l = 0),
      panel.border = element_rect(color = "black", fill = NA, linewidth = border_lw)
    )
  
  # -------- right bar ----------
  p_right <- ggplot(df_country_tot, aes(y = country_full, x = tot_mean)) +
    geom_col(aes(fill = bar_fill), width = 0.85) +
    scale_fill_identity() +
    geom_errorbarh(
      aes(xmin = pmax(0, tot_mean - tot_sd), xmax = tot_mean + tot_sd),
      height = 0.3, linewidth = 0.25
    ) +
    geom_text(
      aes(x = tot_mean + tot_sd, label = lab),
      hjust = 0,
      nudge_x = 0.1 * max(df_country_tot$tot_mean + df_country_tot$tot_sd, na.rm = TRUE),
      size = fs_cell, color = "grey20"
    ) +
    theme_void() +
    theme(
      plot.margin = margin(t = 11, r = 0, b = 0, l = 0)
    ) +
    annotate("segment", x = -Inf, xend = Inf, y = -Inf, yend = -Inf, linewidth = border_lw) +  # bottom
    annotate("segment", x = -Inf, xend = Inf, y =  Inf, yend =  Inf, linewidth = border_lw) +  # top
    annotate("segment", x =  Inf, xend = Inf, y = -Inf, yend =  Inf, linewidth = border_lw) +  # right
    scale_x_continuous(expand = expansion(mult = c(0, 1.45)))
  
  # Combine (2 panels)
  p_heat + p_right + plot_layout(ncol = 2, widths = c(1, 0.32))
}

# ------------------------------------------------------------------------------
# ------------------------------------------------------------------------------
p_map_pol <- wrap_elements(
  full = make_heatmap_polymer(df_polymer, df_phase_total, "MaP", Systems, Systems.fullname) +
    plot_annotation(title = "Macroplastic emissions per capita (g/cap)") &
    theme(plot.title = element_text(size = fs_title, hjust = 0.5, margin = margin(b = 3)))
)

p_mp_pol <- wrap_elements(
  full = make_heatmap_polymer(df_polymer, df_phase_total, "MP", Systems, Systems.fullname) +
    plot_annotation(title = "Microplastic emissions per capita (g/cap)") &
    theme(plot.title = element_text(size = fs_title, hjust = 0.5, margin = margin(b = 3)))
)

p_final_pol <- (p_map_pol + theme(plot.margin = margin(2, 0, 2, 2))) |
           (p_mp_pol  + theme(plot.margin = margin(2, 2, 2, 0)))

ggsave(
  filename = "Results/Graphs/Heatmap_percap_Polymer_MaP_MP.png",
  plot = p_final_pol, width = 7.2, height = 6.0, dpi = 600
)

ggsave(
  filename = "Results/Graphs/Heatmap_percap_Polymer_MaP.png",
  plot = p_map_pol, width = 3.6, height = 6.0, dpi = 600
)

ggsave(
  filename = "Results/Graphs/Heatmap_percap_Polymer_MP.png",
  plot = p_mp_pol, width = 3.6, height = 6.0, dpi = 600
)
