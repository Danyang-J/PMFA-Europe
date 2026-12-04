library(dplyr)
library(ggplot2)
library(tidyr)
library(ggrepel)

plot_family <- "sans"

in_dir   <- "Results/Tables/EM"
out_png  <- "Results/Graphs/Country_MaP_MP_MedianGroups.png"
out_csv  <- "Results/Graphs/Country_MaP_MP_MedianGroups_data.csv"

group_levels <- c("HH", "HL", "LH", "LL")
group_labels <- c(
  "HH" = "G1: High in both",
  "HL" = "G2: High macroplastics",
  "LH" = "G3: High microplastics",
  "LL" = "G4: Low in both"
)
group_cols   <- c("HH" = "#1771B2", "HL" = "#CC79A7", "LH" = "#F59B4B", "LL" = "#656565")
group_shapes <- c("HH" = 21, "HL" = 24, "LH" = 23, "LL" = 22)
group_sizes  <- c("HH" = 3.5, "HL" = 2.75, "LH" = 3.1, "LL" = 3.2)
ring_label   <- "Coastal and ocean water share > 10%"

bar_linewidth <- 0.8
bar_alpha     <- 0.40

files <- list.files(in_dir, pattern = "^EM_prodpol_[A-Z]{2}\\.csv$", full.names = TRUE)
country_codes <- tools::file_path_sans_ext(sub("^EM_prodpol_", "", basename(files)))
keep <- country_codes != "EU"
files <- files[keep]
country_codes <- country_codes[keep]

country_df <- bind_rows(lapply(seq_along(files), function(i) {
  d <- read.csv(files[i], check.names = FALSE)
  is_mp <- grepl("\\(MP\\)", d$dest)
  total <- sum(d$EM.percap.mean, na.rm = TRUE)
  coastal <- sum(d$EM.percap.mean[grepl("^Coastal and ocean water", d$dest)], na.rm = TRUE)
  tibble(
    country      = country_codes[i],
    map          = sum(d$EM.percap.mean[!is_mp], na.rm = TRUE),
    map_sd       = sqrt(sum(d$EM.percap.sd[!is_mp]^2, na.rm = TRUE)),
    mp           = sum(d$EM.percap.mean[is_mp], na.rm = TRUE),
    mp_sd        = sqrt(sum(d$EM.percap.sd[is_mp]^2, na.rm = TRUE)),
    total        = total,
    mp_share     = 100 * sum(d$EM.percap.mean[is_mp], na.rm = TRUE) / total,
    coastal_share = 100 * coastal / total
  )
}))

source("Code/functions.needed.analysis.R")
exact_tot <- load_heatmap_exact_emissions(country_df$country, excel.file = excel.file)$total
exact_sd <- exact_tot %>%
  dplyr::select(country, phase, tot_sd) %>%
  tidyr::pivot_wider(names_from = phase, values_from = tot_sd) %>%
  dplyr::rename(map_sd_exact = MaP, mp_sd_exact = MP)
country_df <- country_df %>%
  dplyr::left_join(exact_sd, by = "country") %>%
  dplyr::mutate(map_sd = map_sd_exact, mp_sd = mp_sd_exact) %>%
  dplyr::select(-map_sd_exact, -mp_sd_exact)

med_map <- median(country_df$map)
med_mp  <- median(country_df$mp)

country_df <- country_df %>%
  mutate(
    group = paste0(ifelse(map > med_map, "H", "L"), ifelse(mp > med_mp, "H", "L")),
    group = factor(group, levels = group_levels),
    xmin = pmax(0, map - map_sd), xmax = map + map_sd,
    ymin = pmax(0, mp - mp_sd),   ymax = mp + mp_sd
  )

write.csv(country_df %>%
            mutate(group_label = group_labels[as.character(group)],
                   median_map = med_map, median_mp = med_mp) %>%
            arrange(group, desc(map)),
          out_csv, row.names = FALSE)

x_upper <- max(country_df$xmax) * 1.05
y_upper <- 180
y_lower <- 20   # no country is below ~25 g/cap; start the axis at 20 to reduce empty space
marine_col <- "#00837E"
country_df <- country_df %>% mutate(label = country,
  lab_col = "black",   # NO/DK no longer marked (discussed in the text instead)
  lab_face = "plain",
  nx = ifelse(country == "DK", 0, 0),   # manual nudge for the crowded cluster around the median line
  ny = ifelse(country == "DK", 0, 0))

p <- ggplot(country_df, aes(x = map, y = mp)) +
  geom_vline(xintercept = med_map, colour = "#FB8072", alpha = 0.85, linewidth = 0.8) +
  geom_hline(yintercept = med_mp,  colour = "#FB8072", alpha = 0.85, linewidth = 0.8) +
  geom_segment(aes(x = xmin, xend = xmax, y = mp, yend = mp, colour = group),
               linewidth = bar_linewidth, alpha = bar_alpha, lineend = "round", show.legend = FALSE) +
  geom_segment(aes(x = map, xend = map, y = ymin, yend = ymax, colour = group),
               linewidth = bar_linewidth, alpha = bar_alpha, lineend = "round", show.legend = FALSE) +
  geom_point(aes(fill = group, shape = group, size = group), colour = "black", stroke = 0.25) +
  ggrepel::geom_text_repel(
    aes(label = label, colour = I(lab_col), fontface = lab_face),
    nudge_x = country_df$nx, nudge_y = country_df$ny,
    size = 3.35, seed = 7,
    box.padding = 0.25, point.padding = 0.2,
    force = 1.0, force_pull = 1.0, max.iter = 20000, max.overlaps = Inf,
    min.segment.length = 0.4, segment.color = "grey25", segment.alpha = 0.9, segment.size = 0.4,
    show.legend = FALSE
  ) +
  annotate("text", x = med_map, y = -Inf, label = sprintf("%.0f", med_map),
           vjust = 1.85, colour = "#E8524A", size = 3.4, family = plot_family) +
  annotate("text", x = -Inf, y = med_mp, label = sprintf("%.0f", med_mp),
           hjust = 1.35, colour = "#E8524A", size = 3.4, family = plot_family) +
  scale_fill_manual(values = group_cols, breaks = group_levels, labels = unname(group_labels[group_levels]), name = NULL) +
  scale_shape_manual(values = group_shapes, breaks = group_levels, labels = unname(group_labels[group_levels]), name = NULL,
                     guide = guide_legend(order = 1, nrow = 2, byrow = TRUE)) +
  scale_size_manual(values = group_sizes, guide = "none") +
  scale_colour_manual(values = group_cols, guide = "none") +
  scale_x_continuous(name = "Macroplastic emissions per capita (g/cap)",
                     limits = c(0, x_upper), breaks = seq(0, x_upper, by = 200),
                     expand = expansion(mult = c(0, 0))) +
  scale_y_continuous(name = "Microplastic emissions per capita (g/cap)",
                     limits = c(y_lower, y_upper), breaks = seq(50, y_upper, by = 50),
                     expand = expansion(mult = c(0, 0))) +
  coord_cartesian(clip = "off") +
  theme_bw(base_size = 12) +
  theme(
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(colour = "grey85", linewidth = 0.35),
    legend.position = "top",
    legend.margin = margin(0, 0, 0, 0),
    legend.box.margin = margin(0, 0, -6, 0),
    legend.key = element_blank(),
    legend.text = element_text(size = 10),
    plot.margin = margin(5.5, 12, 5.5, 5.5),
    axis.text = element_text(color = "black"),
    axis.title = element_text(color = "black"),
    plot.caption = element_text(colour = marine_col, face = "bold", size = 12, hjust = 0.5),
    text = element_text(family = plot_family)
  ) +
  guides(fill = guide_legend(order = 1, nrow = 2, byrow = TRUE,
                             override.aes = list(size = unname(group_sizes[group_levels]),
                                                 colour = "black", stroke = 0.25)))

ggsave(out_png, plot = p, width = 8, height = 5.6, dpi = 400, bg = "white")
message("Saved: ", out_png)
