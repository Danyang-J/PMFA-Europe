library(dplyr)
library(purrr)
library(ggplot2)
library(patchwork)

country <- "EU"

geo <- openxlsx::read.xlsx(file.path("Input", excel.file), sheet = "GeoCode")
population <- setNames(geo[["Population.2020"]], geo[["Abbreviation"]])[[country]]
if (is.null(population) || is.na(population)) {
  stop("Population is missing for ", country)
}

labels <- openxlsx::read.xlsx(file.path("Input", excel.file), sheet = "Label")
product_labels <- setNames(labels[["MediumLabel"]], labels[["Name"]])

result_env <- new.env(parent = emptyenv())
load(file.path("Results", "Emissions", paste0("ProcessedMass_", country, ".Rdata")),
     envir = result_env)
fc_mass <- result_env$FC.Mass

phase_destinations <- list(
  MaP = c("Soil", "Fresh water", "Coastal and ocean water"),
  MP = c("Soil (MP)", "Fresh water (MP)", "Coastal and ocean water (MP)",
         "Subsurface soil (MP)")
)

polymers <- dimnames(fc_mass)[[2]]
products <- setdiff(
  dimnames(fc_mass)[[3]],
  c("Pre-consumer processes", "Post-consumer processes")
)
scale_percap <- 1e9 / population

# Sum each simulation separately to preserve covariance.
heatmap_rows <- list()
row_id <- 0L
for (phase in names(phase_destinations)) {
  destinations <- phase_destinations[[phase]]
  for (product in products) {
    for (polymer in polymers) {
      emission_sim <- apply(
        fc_mass[destinations, polymer, product, , drop = FALSE],
        4,
        sum
      ) * scale_percap
      row_id <- row_id + 1L
      heatmap_rows[[row_id]] <- data.frame(
        phase = phase,
        product = product,
        polymer = polymer,
        EM.mean = mean(emission_sim),
        EM.sd = stats::sd(emission_sim)
      )
    }
  }
}
df_product_polymer <- bind_rows(heatmap_rows)

export_dpi <- 600
cell_width <- 0.28
cell_height <- 0.166
bar_width <- 0.68
panel_padding <- 0.2

format_emission <- function(x) {
  ifelse(x > 0 & x < 1, "<1", as.character(round(x)))
}

max_product_rows <- df_product_polymer %>%
  filter(EM.mean > 0) %>%
  distinct(phase, product) %>%
  count(phase) %>%
  pull(n) %>%
  max()
panel_height <- (max_product_rows + panel_padding) * cell_height

make_heatmap_product_polymer <- function(data, phase_target) {
  df0 <- data %>% filter(phase == phase_target)

  keep_products <- df0 %>%
    group_by(product) %>%
    summarise(total = sum(EM.mean, na.rm = TRUE), .groups = "drop") %>%
    filter(total != 0) %>%
    pull(product)
  df0 <- df0 %>% filter(product %in% keep_products)

  product_order <- df0 %>%
    group_by(product) %>%
    summarise(total = sum(EM.mean, na.rm = TRUE), .groups = "drop") %>%
    arrange(desc(total)) %>%
    pull(product) %>%
    as.character()
  product_levels_display <- rev(product_order)

  polymer_order <- df0 %>%
    group_by(polymer) %>%
    summarise(total = sum(EM.mean, na.rm = TRUE), .groups = "drop") %>%
    arrange(desc(total)) %>%
    pull(polymer) %>%
    as.character()

  df_plot <- df0 %>%
    mutate(
      product = factor(product, levels = product_levels_display),
      polymer = factor(polymer, levels = polymer_order),
      label = format_emission(EM.mean)
    )

  df_plot <- df_plot %>%
    mutate(colour_value = EM.mean^(1 / 3))

  cutoff <- stats::quantile(df_plot$EM.mean, probs = 0.95, na.rm = TRUE)
  df_plot <- df_plot %>%
    mutate(text_col = ifelse(EM.mean >= cutoff & colour_value >= 0.55 * max(colour_value), "white", "grey20"))

  product_total_rows <- list()
  total_id <- 0L
  for (product in product_order) {
    emission_sim <- apply(
      fc_mass[phase_destinations[[phase_target]], , product, , drop = FALSE],
      4,
      sum
    ) * scale_percap
    total_id <- total_id + 1L
    product_total_rows[[total_id]] <- data.frame(
      product = product,
      total_mean = mean(emission_sim),
      total_sd = stats::sd(emission_sim)
    )
  }
  df_product_total <- bind_rows(product_total_rows) %>%
    mutate(
      product = factor(product, levels = product_levels_display),
      label = paste(format_emission(total_mean), "±", format_emission(total_sd))
    )

  pal_map <- c("#EDF6FA", "#C8E3F0", "#9DCEE4", "#6CAFCF", "#388FBE", "#0072B2", "#00527F")
  pal_mp <- c("#F8EFF5", "#EACFE0", "#DDAFCB", "#CC8FBA", "#BB6EA6", "#CC79A7", "#8F3E70")
  palette <- if (phase_target == "MP") pal_mp else pal_map
  bar_col <- if (phase_target == "MP") "#CC79A7" else "#0072B2"
  border_lw <- 0.45

  p_heat <- ggplot(df_plot, aes(x = polymer, y = product)) +
    geom_tile(
      data = filter(df_plot, EM.mean == 0),
      fill = "white", color = "white", linewidth = 0.15
    ) +
    geom_tile(
      data = filter(df_plot, EM.mean > 0),
      aes(fill = colour_value), color = "white", linewidth = 0.15
    ) +
    geom_text(aes(label = label, color = text_col), size = 2.45) +
    scale_color_identity() +
    scale_fill_gradientn(
      colors = palette,
      values = c(0, 0.10, 0.22, 0.36, 0.52, 0.70, 1)
    ) +
    scale_x_discrete(position = "top") +
    scale_y_discrete(
      limits = product_levels_display,
      labels = product_labels,
      drop = FALSE
    ) +
    labs(x = NULL, y = NULL) +
    theme_bw() +
    theme(
      legend.position = "none",
      plot.title = element_blank(),
      axis.text.x.bottom = element_blank(),
      axis.ticks.x.bottom = element_blank(),
      axis.title.x = element_blank(),
      axis.text.y = element_text(size = 7.5, colour = "black"),
      axis.ticks.length = grid::unit(1.2, "pt"),
      axis.text.x.top = element_text(size = 7, colour = "black", angle = 0, hjust = 0.5, vjust = 0.5),
      panel.grid = element_blank(),
      plot.margin = margin(t = 0, r = 0, b = 0, l = 0),
      panel.border = element_rect(color = "black", fill = NA, linewidth = border_lw)
    )

  p_right <- ggplot(df_product_total, aes(y = product, x = total_mean)) +
    geom_col(fill = bar_col, width = 0.85) +
    geom_errorbarh(
      aes(xmin = pmax(0, total_mean - total_sd), xmax = total_mean + total_sd),
      height = 0.3, linewidth = 0.25
    ) +
    geom_text(
      aes(x = total_mean + total_sd, label = label),
      hjust = 0,
      nudge_x = 0.1 * max(df_product_total$total_mean + df_product_total$total_sd, na.rm = TRUE),
      size = 2.45, color = "grey20"
    ) +
    theme_void() +
    theme(plot.margin = margin(t = 0, r = 0, b = 0, l = 0)) +
    annotate("segment", x = -Inf, xend = Inf, y = -Inf, yend = -Inf, linewidth = border_lw) +
    annotate("segment", x = -Inf, xend = Inf, y = Inf, yend = Inf, linewidth = border_lw) +
    annotate("segment", x = Inf, xend = Inf, y = -Inf, yend = Inf, linewidth = border_lw) +
    scale_x_continuous(expand = expansion(mult = c(0, 1.35))) +
    scale_y_discrete(limits = product_levels_display, drop = FALSE)

  title <- if (phase_target == "MaP") "Macroplastic" else "Microplastic"
  phase_plot <- p_heat + p_right +
    plot_layout(
      widths = grid::unit(c((length(polymer_order) + panel_padding) * cell_width, bar_width), "in"),
      heights = grid::unit(panel_height, "in")
    ) +
    plot_annotation(title = paste(title, "emissions per capita (g/cap)")) &
    theme(plot.title = element_text(size = 8.5, hjust = 0.5, margin = margin(b = 7)))
  patchworkGrob(phase_plot)
}

p_map <- make_heatmap_product_polymer(df_product_polymer, "MaP")
p_mp <- make_heatmap_product_polymer(df_product_polymer, "MP")

top_align <- function(plot) {
  grid::grobTree(
    plot,
    vp = grid::viewport(y = 1, height = sum(plot$heights), just = c("centre", "top"))
  )
}

p_final <- gtable::gtable(
  widths = grid::unit.c(sum(p_map$widths), grid::unit(0.06, "in"), sum(p_mp$widths)),
  heights = grid::unit.pmax(sum(p_map$heights), sum(p_mp$heights))
)
p_final <- gtable::gtable_add_grob(
  p_final, list(top_align(p_map), top_align(p_mp)), t = 1, l = c(1, 3)
)

save_heatmaps <- function(plots) {
  # Measure labels on the export device.
  measure_file <- tempfile(fileext = ".png")
  grDevices::png(measure_file, width = 1, height = 1, units = "in", res = export_dpi)
  on.exit({
    grDevices::dev.off()
    unlink(measure_file)
  })
  for (phase in names(plots)) {
    plot <- plots[[phase]]
    width <- grid::convertWidth(sum(plot$widths), "in", valueOnly = TRUE)
    height <- grid::convertHeight(sum(plot$heights), "in", valueOnly = TRUE)
    ggsave(
      filename = paste0("Results/Graphs/Heatmap_percap_EU_ProductCategory_Polymer_", phase, ".png"),
      plot = plot, width = width, height = height, dpi = export_dpi, bg = "white"
    )
  }
}

save_heatmaps(list(MaP_MP = p_final, MaP = p_map, MP = p_mp))
