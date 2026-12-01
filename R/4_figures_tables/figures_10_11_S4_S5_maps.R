################################################################################
#### Figures 10-11 and S4-S5 -- maps of estimated catch and its uncertainty  ####
################################################################################
#
# Draws the maps from the saved bootstrap results of R/3_models (nothing is refitted):
#   Figure 10 / 11  sharks / skates and rays: average annual catch per 10 km cell and its CV
#   Figure S4 / S5  sharks / skates and rays: annual catch per cell
#
# OUTPUT: OUTPUTS/paper_figures/Figure_10*, Figure_11*, Figure_S4*, Figure_S5*
################################################################################

source("R/00_config.R")
source("R/00_functions.R")
source("R/00_map_features.R")   # coastal cities (sa_coastal_cities) etc.

theme_paper <- theme_bw(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        strip.background = element_rect(fill = "grey95"),
        legend.position  = "bottom",
        axis.text        = element_text(colour = "black"))

save_fig <- function(p, name, width = 170, height = 90) {
  path <- file.path(dirs$figures, name)
  ggsave(path, p, dpi = 600, width = width, height = height,units = "mm", bg = "white")
  message("  saved: ", path)
}


# CITY PLACEMENT 1 ####
text_size = 2.5
city_placement = 
  list(geom_sf(
    data = sa_coastal_cities,
    colour = "black",
    size = 0.6
  ) ,
  # cape town and saldanha
  geom_text(
    data = sa_coastal_cities[c(1,6),],
    aes(
      x = st_coordinates(geometry)[,1],
      y = st_coordinates(geometry)[,2],
      label = NAME
    ),
    size = text_size,
    hjust = -0.1,
    vjust = 0.5,
    colour = "black"
  ),
  # EL, DURBAN
 # geom_text(
#    data = sa_coastal_cities[c(3,5),],
 #   aes(
#      x = st_coordinates(geometry)[,1],
 #     y = st_coordinates(geometry)[,2],
#      label = NAME
 #   ),
#    size = text_size,
 #   hjust = 1.1,
#    vjust = 0.5,
 #   colour = "black"
#  ),
  # Mossel bay
  geom_text(
    data = sa_coastal_cities[c(2),],
    aes(
      x = st_coordinates(geometry)[,1],
      y = st_coordinates(geometry)[,2],
      label = NAME
    ),
    size = text_size,
    hjust = 1,
    vjust = -0.3,
    colour = "black"
  ),
  # Gqeberha
  geom_text(
    data = sa_coastal_cities[c(4),],
    aes(
      x = st_coordinates(geometry)[,1],
      y = st_coordinates(geometry)[,2],
      label = NAME
    ),
    size = text_size,
    hjust = 1,
    vjust = -0.7,
    colour = "black"
  ))
# CITY PLACEMENT 1 ####

#### Figures 10-11 and S4-S5 -- maps of catch and uncertainty ################
grid_file <- file.path(dirs$boot, "grid_average.csv")

if (file.exists(grid_file)) {
  say("Figures 10-11")
  library(rnaturalearth)
  library(rnaturalearthdata)
  
  spatial      <- readRDS(file.path(dirs$data, "spatial_layers.rds"))
  grid_average <- read_csv(grid_file, show_col_types = FALSE) |> filter(framework == main_framework)
  
  pu_map    <- spatial$pu_polys
  footprint <- st_transform(spatial$footprint, st_crs(pu_map))
  bbox      <- st_bbox(footprint)
  
  # -- Extra spatial layers -----------------------------------------------------
  # High-resolution land
  land <- ne_countries(country = c("South Africa", "Namibia", "Lesotho"),
                       scale = "large", returnclass = "sf") |>
    st_transform(st_crs(pu_map))
  
  # MPAs (drop the Z dimension first -- it is what causes "OGR: Corrupt data")
  MPA <- st_read(reference("mpas"), quiet = TRUE) |>
    st_zm() |>
    st_make_valid() |>
    st_transform(st_crs(pu_map))
  
  # -- Catch classes: shared by Figures 10-11 and S4-S5 -----------------------
  # Zeros get their own grey class; ">0–1" holds only positive catches.
  catch_breaks <- c(0, 1, 5, 10, 20, Inf)
  catch_labels <- c("0", ">0–1", "1–5", "5–10", "10–20", ">20")
  catch_cols   <- setNames(c("grey75",                                   # zero catch
                             "#ccece6", "#66c2a4", "#2ca25f", "#006d2c", "#00441b"),
                           catch_labels)
  
  classify_catch <- function(x) {
    cls <- as.character(cut(x, catch_breaks, catch_labels[-1],
                            right = FALSE, include.lowest = TRUE))
    cls[!is.na(x) & x <= 0] <- "0"
    factor(cls, levels = catch_labels)
  }
  
  cv_breaks <- c(0, 25, 50, 100, 200, Inf)
  cv_labels <- c("<25%", "25–50%", "50–100%", "100–200%", ">200%")
  cv_cols   <- setNames(c("#fff5f0", "#fee0d2", "#fc9272", "#de2d26", "#a50f15"), cv_labels)
  
  # -- Map panel ----------------------------------------------------------------
  map_panel <- function(d, fill_var, fill_lab, cols, cities = TRUE) {
    ggplot() +
      geom_sf(data = land, fill = "#fefae0", colour = "grey40", linewidth = 0.2) +   # beige land (reviewer)
      geom_sf(data = d, aes(fill = .data[[fill_var]]), colour = NA) +
      geom_sf(data = MPA, fill = NA, colour = "grey30", linewidth = 0.2) +            # MPAs
      geom_sf(data = footprint, fill = NA, colour = "#1f2a5a", linewidth = 0.15) +    # finer outline (reviewer)
      (if (cities) city_placement else NULL) +
      scale_fill_manual(values = cols, name = fill_lab, drop = TRUE, na.value = "grey90") +
      coord_sf(xlim = bbox[c("xmin", "xmax")], ylim = bbox[c("ymin", "ymax")], expand = TRUE) +
      theme_minimal(base_size = 7) +
      theme(legend.position  = "bottom",
            legend.title     = element_text(size = 7),
            legend.text      = element_text(size = 6.5),
            axis.title       = element_blank(),
            axis.text        = element_text(size = 6, colour = "black"),
            legend.key.width = unit(0.5, "cm"),
            legend.key.height = unit(0.3, "cm"),
            strip.text       = element_text(size = 7),
            panel.grid       = element_line(colour = "grey90")) +
      guides(fill = guide_legend(nrow = 1))
  }
  
  # -- Figures 10-11: mean catch and CV -----------------------------------------
  for (tx in names(taxa)) {
    d <- pu_map |>
      inner_join(grid_average |> filter(taxon == tx), by = "pu_id") |>
      mutate(catch_class = classify_catch(mean_t),
             cv_class    = cut(cv * 100, cv_breaks, cv_labels, right = FALSE, include.lowest = TRUE))
    
    left   <- map_panel(d, "catch_class", "Catch (mt)", catch_cols)
    right  <- map_panel(d, "cv_class",    "CV (%)",     cv_cols)
    fig_no <- if (tx == "Sharks") "10" else "11"
    slug   <- gsub("[^a-z]+", "_", tolower(tx))
    
    if (requireNamespace("patchwork", quietly = TRUE)) {
      save_fig(patchwork::wrap_plots(left, right, ncol = 2),
               paste0("Figure_", fig_no, "_", slug, "_map.png"), width = 12, height = 6)
    } else {
      save_fig(left,  paste0("Figure_", fig_no, "A_", slug, "_catch_map.png"), width = 6, height = 6)
      save_fig(right, paste0("Figure_", fig_no, "B_", slug, "_cv_map.png"),    width = 6, height = 6)
    }
  }
  
  # -- Figures S4-S5: annual catch per cell (same classes) --------------------
  grid_annual <- read_csv(file.path(dirs$boot, "grid_annual.csv"), show_col_types = FALSE) |>
    filter(framework == main_framework)
  
  for (tx in names(taxa)) {
    d <- pu_map |>
      inner_join(grid_annual |> filter(taxon == tx), by = "pu_id") |>
      mutate(catch_class = classify_catch(mean_t))
    
    p <- map_panel(d, "catch_class", "Catch (mt)", catch_cols, cities = FALSE) +
      facet_wrap(~ year, ncol = 3)
    
    fig_no <- if (tx == "Sharks") "S4" else "S5"
    slug   <- gsub("[^a-z]+", "_", tolower(tx))
    save_fig(p, paste0("Figure_", fig_no, "_", slug, "_annual_map.png"), width = 12, height = 10.5)
  }
} else {
  message("No grid outputs found -- maps skipped (see save_grid_for in 00_config.R)")
}
