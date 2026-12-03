library(dplyr)
library(purrr)
library(tidyr)
library(ggplot2)
library(stringr)
library(grid)
library(patchwork)

prod_groups <- list(
  "Pre-consumer processes"  = "Pre-consumer processes",
  "Post-consumer processes" = "Post-consumer processes",
  "Consumer packaging"      = c("ConsumerFilms", "ConsumerBags",
                                "ConsumerBottles", "ConsumerOther"),
  "Non-consumer packaging"  = c("OtherNonConsumerFilms", "NonConsumerBags",
                                "NonConsumerOther"),
  "Construction"            = c("PipesDucts", "Insulation", "WallFloorCoverings",
                                "WindowsProfilesFittedFurniture", "Lining",
                                "BuildingPackagingFilms", "BuildingTextiles", "Geotextiles"),
  "Automotive"              = c("AutomotivePC", "MobilityTextiles"),
  "Agriculture"             = c("AgriculturalFilms", "AgriculturalPipes", "AgriculturalOther",
                                "Agrotextiles", "AgriculturalPackagingFilms",
                                "AgriculturalPackagingBottles"),
  "Hygiene products"        = c("DisposableCleaningCloths", "WetWipes",
                                "Tampons", "PantyLiners", "SanitaryNapkins",
                                "TamponApplicators"),
  "PCCP"                    = "Cosmetics",
  "Clothing"                = c("ApparelPC", "TechnicalClothing"),
  "Household textiles"      = c("HouseholdTextilesPC", "TechnicalHouseholdTextiles"),
  "Other products"          = c("Household", "Furniture",
                                "FabricCoatings", "OtherOther", "HygieneMedicalTextiles",
                                "OtherTechnicalTextiles", "EEEPC", "ShotgunCartridges"),
  "Fishing gear"            = c("FishingGearAqua", "FishingGearInland", "FishingGearOcean")
)

sector_abbrev <- c(
  "Pre-consumer processes"  = "Pre-c",
  "Post-consumer processes" = "Post-c",
  "Consumer packaging"      = "C-pack",
  "Non-consumer packaging"  = "N-pack",
  "Construction"            = "Constr",
  "Automotive"              = "Auto",
  "Agriculture"             = "Agri",
  "Hygiene products"        = "Hygiene",
  "PCCP"                    = "PCCP",
  "Clothing"                = "Cloth",
  "Household textiles"      = "HH Text",
  "Other products"          = "Other",
  "Fishing gear"            = "Fish"
)

Systems <- c("AT","BE","BG","HR","CY",
             "CZ","DK","EE","FI","FR",
             "DE","EL","HU","IE","IT",
             "LV","LT","LU","MT","NL",
             "NO","PL","PT","RO","SK",
             "SI","ES","SE","CH","UK",
             "EU")

color_vector_env <- c("#BEBADA", "#80B1D3", "#FFED6F", "#FDB462")
eu_red <- "#FB8072"

input_dir  <- "Results/Tables/EM"
output_dir <- "Results/Graphs"

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(output_dir, "Percentage_MaP"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(output_dir, "Percentage_MP"),  recursive = TRUE, showWarnings = FALSE)

prod_to_sector <- imap_dfr(prod_groups, ~ tibble(prod = .x, sector = .y))

df_all <- imap_dfr(
  setNames(vector("list", length(Systems)), Systems),
  ~ read.csv(file.path(input_dir, paste0("EM_prodpol_", .y, ".csv")), check.names = FALSE) %>%
    transmute(
      prod    = .[[1]],
      dest    = as.character(.[[3]]),
      EM.mean = .[[8]],
      country = .y
    )
) %>%
  mutate(
    phase = ifelse(grepl(" \\(MP\\)$", dest), "MP", "MaP"),
    dest_clean = sub(" \\(MP\\)$", "", dest),
    country_lab = country
  ) %>%
  inner_join(prod_to_sector, by = "prod")

preferred_order <- c("Fresh water", "Coastal and ocean water", "Soil", "Subsurface soil")
dest_available <- unique(df_all$dest_clean)

dest_other <- df_all %>%
  filter(!(dest_clean %in% preferred_order)) %>%
  group_by(dest_clean) %>%
  summarise(tot = sum(EM.mean, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(tot)) %>%
  pull(dest_clean)

dest_levels_global <- c(intersect(preferred_order, dest_available), dest_other)

pal <- if (length(dest_levels_global) <= length(color_vector_env)) {
  setNames(color_vector_env[seq_along(dest_levels_global)], dest_levels_global)
} else {
  setNames(colorRampPalette(color_vector_env)(length(dest_levels_global)), dest_levels_global)
}

get_country_levels <- function(df, phase_target, Systems) {
  df0 <- df %>% filter(phase == phase_target)
  if (phase_target == "MaP") {
    df0 <- df0 %>% filter(tolower(trimws(dest_clean)) != "subsurface soil")
  }

  ord <- df0 %>%
    group_by(country_lab) %>%
    summarise(tot = sum(EM.mean, na.rm = TRUE), .groups = "drop") %>%
    right_join(tibble(country_lab = Systems), by = "country_lab") %>%
    mutate(tot = replace_na(tot, 0), sys_id = match(country_lab, Systems)) %>%
    arrange(desc(tot), sys_id) %>%
    pull(country_lab)

  rev(ord)
}

get_sector_order <- function(df, phase_target) {
  df0 <- df %>% filter(phase == phase_target)
  if (phase_target == "MaP") {
    df0 <- df0 %>% filter(tolower(trimws(dest_clean)) != "subsurface soil")
  }

  df0 %>%
    group_by(sector) %>%
    summarise(tot = sum(EM.mean, na.rm = TRUE), .groups = "drop") %>%
    filter(tot != 0) %>%
    arrange(desc(tot)) %>%
    pull(sector)
}

country_levels_map <- get_country_levels(df_all, "MaP", Systems)
country_levels_mp  <- get_country_levels(df_all, "MP",  Systems)
sector_order_map   <- get_sector_order(df_all, "MaP")
sector_order_mp    <- get_sector_order(df_all, "MP")

build_pct <- function(df, phase_target, dest_levels, prod_groups, country_levels) {
  df0 <- df %>% filter(phase == phase_target)
  if (phase_target == "MaP") {
    df0 <- df0 %>% filter(tolower(trimws(dest_clean)) != "subsurface soil")
  }

  dest_levels_phase <- intersect(dest_levels, unique(df0$dest_clean))

  df0 %>%
    group_by(sector, country_lab, dest_clean) %>%
    summarise(EM.mean = sum(EM.mean, na.rm = TRUE), .groups = "drop") %>%
    complete(
      sector = names(prod_groups),
      country_lab = factor(country_levels, levels = country_levels),
      dest_clean = dest_levels_phase,
      fill = list(EM.mean = 0)
    ) %>%
    group_by(sector, country_lab) %>%
    group_modify(~{
      d <- .x
      tot <- sum(d$EM.mean, na.rm = TRUE)
      if (!is.finite(tot) || tot <= 0) {
        d$pct <- 0
        return(d)
      }
      d$pct <- 100 * d$EM.mean / tot
      s <- sum(d$pct, na.rm = TRUE)
      idx <- which.max(d$pct)
      d$pct[idx] <- d$pct[idx] + (100 - s)
      d$pct <- pmin(pmax(d$pct, 0), 100)
      d
    }) %>%
    ungroup() %>%
    mutate(
      country_lab = factor(as.character(country_lab), levels = country_levels),
      dest_clean = factor(dest_clean, levels = dest_levels_phase),
      frac = pct / 100
    )
}

df_map <- build_pct(df_all, "MaP", dest_levels_global, prod_groups, country_levels_map)
df_mp  <- build_pct(df_all, "MP",  dest_levels_global, prod_groups, country_levels_mp)

plot_one_sector <- function(df_pct_sector, sec_name, pal, show_legend = TRUE) {
  y_levs <- levels(df_pct_sector$country_lab)
  eu_rect <- NULL
  if ("EU" %in% y_levs) {
    eu_y <- which(y_levs == "EU")
    eu_rect <- data.frame(xmin = 0, xmax = 1, ymin = eu_y - 0.5, ymax = eu_y + 0.5)
  }

  ggplot(df_pct_sector, aes(x = frac, y = country_lab, fill = dest_clean)) +
    geom_col(width = 0.45, color = NA) +
    { if (!is.null(eu_rect)) geom_rect(
      data = eu_rect,
      aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
      inherit.aes = FALSE, fill = NA, color = eu_red, linewidth = 0.5
    ) } +
    scale_fill_manual(values = pal, drop = TRUE) +
    scale_x_continuous(
      breaks = c(0, 0.25, 0.5, 0.75, 1),
      labels = c("0", "0.25", "0.5", "0.75", "1"),
      expand = expansion(mult = c(0, 0.035))
    ) +
    scale_y_discrete(drop = FALSE, position = "left") +
    coord_cartesian(xlim = c(0, 1), clip = "off") +
    labs(
      title = unname(sector_abbrev[sec_name]),
      x = NULL,
      y = NULL,
      fill = "Receiving environmental compartment"
    ) +
    theme_bw(base_size = 11) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      legend.position = if (show_legend) "bottom" else "none",
      legend.key.size = unit(0.35, "cm"),
      legend.title = element_blank(),
      legend.text = element_text(size = 11),
      plot.margin = margin(t = 2, r = 1, b = 2, l = 1),
      panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5),

      axis.text.x = element_text(color = "black", size = 11),
      axis.text.y = element_text(color = "black", size = 11),

      plot.title = element_text(hjust = 0.5, face = "plain", size = 11)
    )

}

save_phase_outputs <- function(df_phase, phase_name, sector_order, out_dir, pal) {
  for (sec in sector_order) {
    dsec <- df_phase %>% filter(sector == sec)
    if (nrow(dsec) == 0 || all(dsec$pct == 0, na.rm = TRUE)) next

    p_sec <- plot_one_sector(dsec, sec, pal, show_legend = TRUE)
    sec_file <- str_replace_all(sec, "[^A-Za-z0-9]+", "_")

    ggsave(
      filename = file.path(out_dir, paste0("Percentage_StackedBar_", phase_name, "_", sec_file, ".png")),
      plot = p_sec, width = 7, height = 8, dpi = 300
    )
  }

  plot_list <- lapply(sector_order, function(sec) {
    dsec <- df_phase %>% filter(sector == sec)
    if (nrow(dsec) == 0 || all(dsec$pct == 0, na.rm = TRUE)) return(NULL)
    plot_one_sector(dsec, sec, pal, show_legend = TRUE)
  })
  plot_list <- Filter(Negate(is.null), plot_list)
  if (length(plot_list) == 0) return(invisible(NULL))

  title_text <- if (phase_name == "MaP") {
    "Share of receiving environmental compartments by sector (macroplastics)"
  } else {
    "Share of receiving environmental compartments by sector (microplastics)"
  }

  p_all <- wrap_plots(plot_list, nrow = 1, guides = "collect") +
    plot_layout(widths = rep(1, length(plot_list))) +
    plot_annotation(
      title = title_text,
      theme = theme(
        plot.title = element_text(hjust = 0.5, face = "bold", margin = margin(b = 10))
      )
    ) &
    theme(
      legend.position = "bottom",
      legend.title = element_blank()
    )

  ggsave(
    filename = file.path(out_dir, paste0("Percentage_StackedBar_Country_Dest_bySector_", phase_name, "_All_patchwork.png")),
    plot = p_all, width = 1.5 * length(plot_list), height = 9, dpi = 300
  )
}

save_phase_outputs(
  df_phase = df_map,
  phase_name = "MaP",
  sector_order = sector_order_map,
  out_dir = file.path(output_dir, "Percentage_MaP"),
  pal = pal
)

save_phase_outputs(
  df_phase = df_mp,
  phase_name = "MP",
  sector_order = sector_order_mp,
  out_dir = file.path(output_dir, "Percentage_MP"),
  pal = pal
)
