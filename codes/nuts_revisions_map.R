# ┌────────────────────────────────────────────────────────────────────────────
# │  NUTS CONVERSION WEIGHTS
# │
# │  Script     nuts_revisions_map.R
# │  Objective  Map the NUTS-3 regions that changed in each successive version
# │             transition (2006→2010→…→2024, plus the 2006→2024 jump),
# │             coloured by type of change (merger, split, boundary shift), and
# │             enlarge one example of each type to show the boundaries.
# │  Output     figs/european_nuts_changes.png
# └────────────────────────────────────────────────────────────────────────────

rm(list = ls())

# Get data from Eurostat
library(eurostat)
library(tidyverse)
library(nuts)
source("codes/_nuts_source.R")
require_nuts_version()
library(sf)
library(giscoR)
library(viridis)
library(scales)
library(ggpubr)
library(RColorBrewer)
library(janitor)
library(patchwork)  # for combining plots
library(ggtext)
library(readxl)


# LOAD NUTS DATA
#=====================
# Which countries changed their codes the most?
data("cross_walks")
cross_walks %>% 
  filter(nchar(from_code) == 4) %>% 
  filter(from_code != to_code) %>% 
  group_by(country) %>% 
  summarise(pop21 = sum(pop21)) %>% 
  ungroup() %>%
  arrange(desc(pop21)) %>% 
  print(n = 200)

data("cross_walks")
cross_walks %>% 
  filter(nchar(from_code) == 5) %>% 
  filter(from_code != to_code) %>% 
  group_by(country) %>% 
  summarise(pop21 = sum(pop21)) %>% 
  ungroup() %>%
  arrange(desc(pop21)) %>% 
  print(n = 200)

cross_walks %>% 
  filter(nchar(from_code) == 4) %>% 
  filter(from_code != to_code) %>% 
  filter(country == "Poland") %>% 
  group_by(from_version, to_version) %>% 
  tally() %>% print(n = 200)

# Country totals
country_totals <- cross_walks %>% 
  filter(from_version == 2021, to_version == 2021) %>% 
  filter(nchar(from_code) == 3) %>% 
  group_by(country) %>% 
  summarise(tot_pop21 = sum(pop21), 
            tot_areaKm = sum(areaKm)) %>% 
  ungroup() 

  
# ALL NUTS 3 VERSIONS
#--------------------
res = "10"
versions <- cross_walks %>% 
  distinct(from_version) %>% 
  pull(from_version)
versions

eu_3_maps  <- map(versions, \(x) 
    gisco_get_nuts(nuts_level = 3, epsg = "3857", resolution = res, year = x) %>% 
      clean_names() %>% mutate(from_version = x)
    )
names(eu_3_maps) <- versions

# Build names
nuts_names <- map(eu_3_maps, \(x) x %>% 
      st_set_geometry(NULL) %>% 
      select(geo, nuts_name, name_latn, from_version)) %>% 
  bind_rows() %>% 
  as_tibble() %>% 
  rename(code = geo) %>% 
  arrange(code)

# NUTS 1 WITH UK
eu_1_2021 <- eu_3_maps[["2021"]] %>% 
  mutate(country = substr(geo, 0, 2)) %>% 
  group_by(country) %>% 
  summarise(geometry = st_union(geometry)) %>%
  ungroup()

# NUTS 1 WITHOUT UK
eu_1_2024 <- eu_3_maps[["2024"]] %>% 
  mutate(country = substr(geo, 0, 2)) %>% 
  group_by(country) %>% 
  summarise(geometry = st_union(geometry)) %>%
  ungroup()

# Regex pattern to identify French overseas departments and Iberian islands
overseas_pattern <- "^(FR[9Y]|ES70|PT[23]0)"

# Sanity checks
cross_walks %>% 
  filter(level == 3) %>% 
  anti_join(nuts_names, by = c("from_code" = "code", "from_version")) 

cross_walks %>% 
  filter(level == 3) %>% 
  anti_join(nuts_names, ., by = c("code" = "from_code", "from_version")) %>% 
  distinct(code, nuts_name) %>% print(n = 200)

# Share of area that must be unchanged for a change to count as minor
MINOR_SHARE <- 0.99

# Build reduced version of cross-walk
nuts_3_area_changes <- cross_walks %>% 
  filter(level == 3) %>% 
  # Keep only changes from one version to next and cumulative
  filter((from_version == "2006" & to_version == "2010") |
           (from_version == "2010" & to_version == "2013") |
           (from_version == "2013" & to_version == "2016") |
           (from_version == "2016" & to_version == "2021") |
           (from_version == "2021" & to_version == "2024") |
           (from_version == "2006" & to_version == "2024") ) %>%
  group_by(from_code, from_version, to_version) %>% 
  mutate(w_pop21 = pop21 / sum(pop21),
         w_areaKm = areaKm / sum(areaKm)) %>%
  ungroup() %>%
  # Number of target regions each source region is divided among
  group_by(from_code, from_version, to_version) %>%
  mutate(n_targets = n()) %>%
  # Number of source regions contributing to each target region, and whether
  # any of them is divided
  group_by(to_code, from_version, to_version) %>%
  mutate(n_sources = n(), max_targets = max(n_targets)) %>%
  ungroup() %>%
  # Type of change of the target region, defined as in validation_heterogeneity.R
  mutate(type = case_when(
    n_sources == 1 & max_targets == 1 ~ "Unchanged",
    n_sources  > 1 & max_targets == 1 ~ "Merger",
    n_sources == 1 & max_targets  > 1 ~ "Split",
    TRUE                              ~ "Boundary shift"
  )) %>%
  # Minor change: one earlier region and the target region share more than
  # MINOR_SHARE of the area of both, so that less than 1% of either differs.
  # These are shown in grey on the maps, whatever their type.
  group_by(to_code, from_version, to_version) %>%
  mutate(minor = any(w_areaKm > MINOR_SHARE &
                       areaKm / sum(areaKm) > MINOR_SHARE)) %>%
  ungroup() %>%
  mutate(map_type = ifelse(type != "Unchanged" & minor, "Minor change (<1% of area)", type)) %>%
  select(from_code, to_code, from_version, to_version, country, w_areaKm, names(.)) %>%
  # Create label for facet
  mutate(version_flow_label = paste0(from_version, " → ", to_version), 
         version_flow_label = fct_relevel(version_flow_label, "2006 → 2024", after = Inf)) %>% 
  mutate(overseas = ifelse(grepl(overseas_pattern, from_code) | 
                             grepl(overseas_pattern, to_code), TRUE, FALSE)) 



# NUTS REVISIONS MAP
#===================================
nuts_3_area_changes <- nuts_3_area_changes %>%   
  # Keep only changes that affected boundaries. Pure recodings are dropped.
  filter(type != "Unchanged")

# Number of regions by category shown on the maps
nuts_3_area_changes %>%
  distinct(to_code, from_version, to_version, map_type) %>%
  count(from_version, to_version, map_type) %>%
  pivot_wider(names_from = map_type, values_from = n, values_fill = 0) %>%
  print(width = 200)

nuts_3_area_changes %>% 
  filter(from_version == "2006" & to_version == "2024") %>% 
  group_by(country) %>% 
  tally() %>% 
  print(n = 200)

from_version_year = "2006"
to_version_year = "2024"

nuts_3_area_changes %>% 
  filter(country == "Norway") %>% 
  print(n = 200)

nuts_3_area_changes %>% 
  filter(from_version == "2013" & to_version == "2016") %>% 
  filter(country == "Norway")
  
eu_3_maps[["2016"]] %>% 
  filter(cntr_code == "NO") %>% print(n = 200)


# Colours by type of change (Okabe-Ito, distinguishable under colour blindness)
type_colors <- c("Merger"         = "#0072B2",
                 "Split"          = "#D55E00",
                 "Boundary shift" = "#009E73",
                 "Minor change (<1% of area)" = "#B4BAC1")

# Shared by all panels, so that patchwork collects a single legend
scale_fill_type <- function() {
  scale_fill_manual(name = NULL, values = type_colors,
                    limits = names(type_colors),
                    guide = guide_legend(order = 1))
}

# Continental maps: target regions filled by type of change, with
# minor changes in grey. Projection is
# ETRS89-extended / LAEA Europe (EPSG:3035), the standard for European
# statistical mapping.
plot_eu_changes <- function(from_version_year, to_version_year) {
  
  # EU base map (the UK is not part of the 2024 version)
  eu_1 <- if (to_version_year == "2024") eu_1_2024 else eu_1_2021
  
  changed <- nuts_3_area_changes %>% 
    filter(from_version == from_version_year & to_version == to_version_year) %>% 
    distinct(to_code, map_type)
  
  eu_to <- eu_3_maps[[to_version_year]] %>%   
    inner_join(changed, by = c("geo" = "to_code"))
  
  eu_1  <- st_transform(eu_1, crs = 3035)
  eu_to <- st_transform(eu_to, crs = 3035)
  
  # Continental Europe bounds for EPSG:3035 (LAEA Europe)
  continental_bounds <- list(
    xmin = 2200000, xmax = 6500000,
    ymin = 1380000, ymax = 5500000
  )
  
  ggplot() + 
    geom_sf(data = eu_1, fill = "#F1F3F5", color = "#C9CED4", linewidth = 0.2) + 
    # Thin white outlines only separate neighbouring regions
    geom_sf(data = eu_to, aes(fill = map_type), color = "white", linewidth = 0.1,
            show.legend = TRUE) + 
    coord_sf(
      xlim = c(continental_bounds$xmin, continental_bounds$xmax),
      ylim = c(continental_bounds$ymin, continental_bounds$ymax),
      crs = 3035,
      expand = FALSE
    ) +
    scale_fill_type() +
    theme_void() +
    theme(
      plot.title  = element_markdown(size = 15, hjust = 0.5, margin = margin(b = 5)),
      plot.margin = margin(5, 5, 5, 5)
    ) +
    labs(title = paste0("**", from_version_year, " → ", to_version_year, "**"))
}

# Create all 6 plots
p1 <- plot_eu_changes("2006", "2010")
p2 <- plot_eu_changes("2010", "2013")
p3 <- plot_eu_changes("2013", "2016")
p4 <- plot_eu_changes("2016", "2021")
p5 <- plot_eu_changes("2021", "2024")
p6 <- plot_eu_changes("2006", "2024")

# ZOOMED EXAMPLES OF THE THREE TYPES OF CHANGE
#================================================================
# At continental scale individual changes are hard to see, so a fourth row
# zooms in on one example each of a merger, a split and a boundary shift.
# Higher-resolution geometries (1:3 million) are used for these panels.
zoom_versions <- c("2013", "2016", "2021", "2024")
zoom_maps <- map(zoom_versions, \(x)
  gisco_get_nuts(nuts_level = 3, epsg = "3035", resolution = "03", year = x) %>%
    clean_names())
names(zoom_maps) <- zoom_versions

# Boundaries between the regions of `x` that do not exist between the regions of
# `other`. Lines on the outer border and lines within `tol` metres of a boundary
# in `other` are dropped: the two versions are generalised separately, so the
# same boundary does not coincide exactly.
changed_boundaries <- function(x, other, tol = 1500) {
  interior <- st_buffer(st_union(st_geometry(x)), -50)
  lines    <- st_union(st_boundary(st_geometry(x)))
  lines    <- st_intersection(lines, interior)
  if (nrow(other) > 1) {
    lines <- st_difference(
      lines, st_buffer(st_union(st_boundary(st_geometry(other))), tol))
  }
  # Join the segments, so that dashes run continuously along each boundary
  lines <- lines[!st_is_empty(lines)]
  if (length(lines) == 0) return(lines)
  st_line_merge(st_cast(lines, "MULTILINESTRING"))
}

line_types  <- c("Former boundary" = "21", "New boundary" = "solid")
line_colors <- c("Former boundary" = "white", "New boundary" = "black")

# Legend key with the same dark casing as the former boundaries in the map
draw_key_boundary <- function(data, params, size) {
  casing <- data
  casing$colour    <- "grey25"
  casing$linetype  <- "solid"
  casing$linewidth <- 1.9
  if (data$colour != "white") return(draw_key_path(data, params, size))
  grid::grobTree(draw_key_path(casing, params, size),
                 draw_key_path(data, params, size))
}

plot_zoom <- function(from_version_year, to_version_year, from_codes, to_codes, type) {

  src <- zoom_maps[[from_version_year]] %>% filter(geo %in% from_codes)
  tgt <- zoom_maps[[to_version_year]]   %>% filter(geo %in% to_codes)
  stopifnot(nrow(src) == length(from_codes), nrow(tgt) == length(to_codes))

  # The example must be classified as the type it illustrates
  type_found <- nuts_3_area_changes %>%
    filter(from_version == from_version_year, to_version == to_version_year,
           to_code %in% to_codes) %>%
    pull(type) %>% unique()
  stopifnot(identical(type_found, type))
  tgt$type <- type

  # Boundaries that disappear and boundaries that are drawn anew
  bnd <- list("Former boundary" = changed_boundaries(src, tgt),
              "New boundary"    = changed_boundaries(tgt, src)) %>%
    imap(\(g, n) st_sf(boundary = rep(n, length(g)), geometry = g)) %>%
    bind_rows()

  # Frame: bounding box of all regions involved, padded by 12%
  bb  <- st_bbox(c(st_geometry(src), st_geometry(tgt)))
  pad <- 0.12 * max(bb["xmax"] - bb["xmin"], bb["ymax"] - bb["ymin"])

  # Target codes are placed next to the regions and tied to them by a leader
  # line, so that the codes of small regions stay readable; source codes go in
  # the title
  lab_pts <- suppressWarnings(st_point_on_surface(tgt))
  lab_tgt <- tibble(geo = lab_pts$geo,
                    x   = st_coordinates(lab_pts)[, 1],
                    y   = st_coordinates(lab_pts)[, 2])

  ggplot() +
    geom_sf(data = zoom_maps[[to_version_year]], fill = "#F1F3F5",
            color = "#C9CED4", linewidth = 0.2) +
    # Light tint of the type colour, so that the boundaries stand out
    geom_sf(data = tgt, aes(fill = type), color = NA, alpha = 0.45,
            show.legend = FALSE) +
    # Borders of the target regions in the type colour; the new ones among them
    # are overdrawn in black below, so these mark borders that did not change
    geom_sf(data = tgt, fill = NA, color = type_colors[[type]],
            linewidth = 0.6) +
    # Former boundaries are white dashes on a dark line, new ones solid black
    geom_sf(data = filter(bnd, boundary == "Former boundary"),
            color = "grey25", linewidth = 1.9, show.legend = FALSE) +
    geom_sf(data = bnd, aes(linetype = boundary, color = boundary),
            linewidth = 1.1, key_glyph = "boundary",
            show.legend = c(linetype = TRUE, color = TRUE, fill = FALSE)) +
    geom_point(data = lab_tgt, aes(x = x, y = y), color = "black", size = 1) +
    ggrepel::geom_label_repel(
      data = lab_tgt, aes(x = x, y = y, label = geo),
      color = "black", fill = alpha("white", 0.9), size = 3.8,
      fontface = "bold", label.size = 0.2, label.padding = unit(0.15, "lines"),
      box.padding = 0.9, point.padding = 0.2, min.segment.length = 0,
      segment.color = "black", segment.size = 0.4, seed = 1
    ) +
    coord_sf(
      xlim = c(bb["xmin"] - pad, bb["xmax"] + pad),
      ylim = c(bb["ymin"] - pad, bb["ymax"] + pad),
      crs = 3035, expand = FALSE
    ) +
    scale_fill_type() +
    scale_linetype_manual(name = NULL, values = line_types,
                          limits = names(line_types),
                          guide = guide_legend(order = 2)) +
    scale_color_manual(name = NULL, values = line_colors,
                       limits = names(line_colors),
                       guide = guide_legend(order = 2)) +
    theme_void() +
    theme(
      plot.title    = element_markdown(size = 14, hjust = 0.5, margin = margin(b = 3)),
      plot.subtitle = element_markdown(size = 10, hjust = 0.5, margin = margin(b = 5)),
      plot.margin   = margin(5, 5, 5, 5),
      panel.border  = element_rect(color = "grey60", fill = NA, linewidth = 0.4)
    ) +
    labs(
      title = paste0("<span style='color:", type_colors[[type]], "'>**", type,
                     "**</span>, ", from_version_year, " → ", to_version_year),
      subtitle = paste0(paste(from_codes, collapse = ", "), " → ",
                        paste(to_codes, collapse = ", "))
    )
}

# Merger: the districts of Göttingen and Osterode am Harz (Germany) become one
z1 <- plot_zoom("2013", "2016", c("DE915", "DE919"), c("DE91C"), "Merger")
# Split: the county of Viken (Norway) is divided in three
z2 <- plot_zoom("2021", "2024", c("NO082"), c("NO083", "NO084", "NO085"), "Split")
# Boundary shift: the region around Riga (Latvia) is divided among its neighbours
z3 <- plot_zoom("2021", "2024", c("LV003", "LV006", "LV007", "LV008"),
                c("LV00A", "LV00B", "LV00C"), "Boundary shift")

# Arrange: 3 rows of continental maps plus one row of zoomed examples
combined_plot <- (p1 | p2) / 
  (p3 | p4) / 
  (p5 | p6) /
  (z1 | z2 | z3) + 
  plot_layout(guides = "collect", heights = c(1, 1, 1, 0.55)) &  # one shared legend
  theme(legend.position = "bottom",
        legend.box = "vertical",
        legend.spacing.y = unit(0.1, "cm"),
        legend.text = element_text(size = 14),
        legend.key.width = unit(1.2, "cm"))


ggsave(
  filename = "figs/european_nuts_changes.png",
  plot = combined_plot,
  width = 12,      # inches
  height = 18.5,   # inches  
  dpi = 300,       # high resolution for publication
  bg = "white",    # white background
  device = "png"
)

