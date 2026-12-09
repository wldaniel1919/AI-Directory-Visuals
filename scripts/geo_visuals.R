# =============================================================================
# geo_visuals.R
#
# What it does:
#   Maps Colorado (fips 8) and Massachusetts (fips 25) public schools on top of
#   Census school district boundaries.
#     1. Static map per state (districts + school points), side by side, PNG.
#     2. District choropleth: number of schools inside each district polygon.
#     3. Interactive maplibre map with clustered school points + popups.
#
# Inputs:
#   - GEO_data (Urban Institute / NHGIS school geography, year 2023) already in
#     the R session, or Geographic_variables.parquet in the project folder.
#   - Census TIGER cartographic-boundary school districts via tigris (public,
#     no login). Cached locally because tigris_use_cache = TRUE.
#
# Outputs (all in output/maps/):
#   - schools_by_state.png          side-by-side static maps, 300 dpi
#   - district_school_counts.png    choropleth, 300 dpi
#   - schools_interactive.html      interactive map (+ schools_interactive_files/)
#   - schools_dropped.csv           rows with no usable coordinates (with reason)
#   - schools_no_district.csv       schools that fell in no district polygon
#
# How to run:
#   From the project folder: source("scripts/geo_visuals.R")
# =============================================================================

library(arrow)
library(dplyr)
library(sf)
library(tigris)
library(ggplot2)
library(patchwork)
library(viridis)
library(mapgl)
library(htmlwidgets)

options(tigris_use_cache = TRUE)

out_dir <- "output/maps"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)


# ---- 1. Get the school data -------------------------------------------------
# The prompt calls this crdc_dir. What is actually loaded is GEO_data (Urban's
# NHGIS geography file), which has the same columns we need. If it isn't in
# memory, read it from the parquet file so this script runs on its own.
if (!exists("GEO_data")) {
  GEO_data <- read_parquet("Geographic_variables.parquet")
}

crdc_dir <- GEO_data

# Keep just the columns we use. IDs stay as text (leading zeros matter).
crdc_dir <- crdc_dir |>
  select(fips, ncessch, leaid, school_name, latitude, longitude) |>
  mutate(
    ncessch = as.character(ncessch),
    leaid   = as.character(leaid),
    state   = if_else(fips == 8, "Colorado", "Massachusetts")
  )


# ---- 2. Drop rows with missing coordinates (and record them) ----------------
# Urban codes missing as -1 / -2 / -3. Real US latitudes are positive, so a
# latitude <= 0 is a missing code, not a location. Longitude is always negative
# in the US, so we only use latitude to catch codes.
crdc_dir <- crdc_dir |>
  mutate(
    drop_reason = case_when(
      is.na(latitude)  ~ "latitude missing",
      is.na(longitude) ~ "longitude missing",
      latitude <= 0    ~ "latitude is a missing code",
      TRUE             ~ NA_character_
    )
  )

schools_dropped <- crdc_dir |> filter(!is.na(drop_reason))
write.csv(schools_dropped, file.path(out_dir, "schools_dropped.csv"), row.names = FALSE)

schools_kept <- crdc_dir |> filter(is.na(drop_reason))

cat("Schools in:", nrow(crdc_dir),
    "| kept:", nrow(schools_kept),
    "| dropped (no coords):", nrow(schools_dropped), "\n")


# ---- 3. Convert to an sf object (WGS84, EPSG 4326) --------------------------
schools_sf <- st_as_sf(
  schools_kept,
  coords = c("longitude", "latitude"),
  crs = 4326,
  remove = FALSE
)


# ---- 4. Pull school district boundaries -------------------------------------
# Three district types. Some states have no elementary or secondary districts
# (Colorado is all unified), so a missing type is skipped instead of crashing.
# year = 2023 to match the school data year.
get_districts <- function(state_fips, district_type) {
  result <- tryCatch(
    school_districts(
      state = state_fips,
      type  = district_type,
      cb    = TRUE,
      year  = 2023,
      progress_bar = FALSE
    ),
    error = function(e) {
      message("No ", district_type, " districts for state ", state_fips, " (skipped)")
      NULL
    }
  )
  if (is.null(result)) {
    return(NULL)
  }
  result <- result |>
    mutate(district_type = district_type) |>
    select(GEOID, NAME, district_type, geometry)
  result
}

district_list <- list()
for (st in c("08", "25")) {
  for (ty in c("unified", "elementary", "secondary")) {
    one <- get_districts(st, ty)
    if (!is.null(one)) {
      one$state_fips <- st
      district_list[[paste(st, ty)]] <- one
    }
  }
}

districts <- bind_rows(district_list) |>
  st_transform(4326) |>
  mutate(state = if_else(state_fips == "08", "Colorado", "Massachusetts"))

print(table(districts$state, districts$district_type))


# ---- 5. Static map per state, side by side ---------------------------------
# Each state gets its own equal-area projection so shapes look right.
# Colorado: NAD83 / UTM 13N (26913). Massachusetts: NAD83 / MA Mainland (26986).
make_state_map <- function(state_name, crs_code) {
  d <- districts  |> filter(state == state_name) |> st_transform(crs_code)
  s <- schools_sf |> filter(state == state_name) |> st_transform(crs_code)

  ggplot() +
    geom_sf(data = d, fill = "grey95", color = "grey70", linewidth = 0.2) +
    geom_sf(data = s, color = "#2a6f97", size = 0.6, alpha = 0.7) +
    labs(
      title    = state_name,
      subtitle = paste0(format(nrow(s), big.mark = ","), " schools")
    ) +
    theme_void(base_size = 11) +
    theme(
      plot.title    = element_text(face = "bold"),
      plot.subtitle = element_text(color = "grey40")
    )
}

map_co <- make_state_map("Colorado", 26913)
map_ma <- make_state_map("Massachusetts", 26986)

combined <- map_co + map_ma +
  plot_annotation(
    title   = "Public schools and school district boundaries, 2023",
    caption = "Schools: Urban Institute / NHGIS (2023). Districts: Census TIGER cartographic boundaries (2023)."
  )

ggsave(
  file.path(out_dir, "schools_by_state.png"),
  combined,
  width = 12, height = 6, dpi = 300, bg = "white"
)


# ---- 6. Choropleth: schools per district (spatial join) --------------------
# Count the school points that fall inside each district polygon.
# Note: in Massachusetts, elementary and secondary (regional) districts overlap,
# so one school can sit inside both and is counted in each.
inside <- st_intersects(districts, schools_sf)
districts$n_schools <- lengths(inside)

# Schools that landed in no district polygon at all (kept, not silently lost)
school_hits <- st_intersects(schools_sf, districts)
schools_no_district <- schools_sf |>
  filter(lengths(school_hits) == 0) |>
  st_drop_geometry()
write.csv(schools_no_district, file.path(out_dir, "schools_no_district.csv"), row.names = FALSE)
cat("Schools not inside any district polygon:", nrow(schools_no_district), "\n")

make_choropleth <- function(state_name, crs_code) {
  d <- districts |> filter(state == state_name) |> st_transform(crs_code)

  ggplot(d) +
    geom_sf(aes(fill = n_schools), color = "white", linewidth = 0.15) +
    scale_fill_viridis_c(
      name   = "Schools",
      option = "viridis",
      trans  = "sqrt",
      limits = c(0, max(districts$n_schools)),
      breaks = c(1, 10, 50, 100, 200)
    ) +
    labs(title = state_name) +
    theme_void(base_size = 11) +
    theme(plot.title = element_text(face = "bold"))
}

# Same color limits in both panels, so one legend serves both states.
choro <- make_choropleth("Colorado", 26913) + make_choropleth("Massachusetts", 26986) +
  plot_layout(guides = "collect") +
  plot_annotation(
    title   = "Number of schools per school district, 2023",
    caption = "Count = school points inside each district polygon (square-root color scale). MA elementary and secondary districts overlap."
  )

ggsave(
  file.path(out_dir, "district_school_counts.png"),
  choro,
  width = 12, height = 6, dpi = 300, bg = "white"
)


# ---- 7. Interactive map (maplibre, clustered points, popups) ---------------
# Popup text: school name plus NCES school ID and district ID.
schools_sf <- schools_sf |>
  mutate(
    popup = paste0(
      "<strong>", school_name, "</strong><br>",
      "NCESSCH: ", ncessch, "<br>",
      "LEAID: ", leaid
    )
  )

interactive_map <- maplibre(bounds = schools_sf) |>
  add_line_layer(
    id         = "districts",
    source     = districts,
    line_color = "#888888",
    line_width = 0.5
  ) |>
  add_circle_layer(
    id                  = "schools",
    source              = schools_sf,
    circle_color        = "#2a6f97",
    circle_radius       = 5,
    circle_stroke_color = "#ffffff",
    circle_stroke_width = 1,
    popup               = "popup",
    cluster_options     = cluster_options(
      max_zoom     = 12,
      color_stops  = c("#9ecae1", "#4292c6", "#08519c"),
      count_stops  = c(0, 20, 100)
    )
  )

# selfcontained = FALSE avoids needing pandoc; supporting JS goes in a folder.
saveWidget(
  interactive_map,
  file.path(out_dir, "schools_interactive.html"),
  selfcontained = FALSE,
  libdir = "schools_interactive_files"
)

cat("Done. Files written to", out_dir, "\n")
