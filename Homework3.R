# Homework 3 — reproducible solution
# Parts 1–3. Run from a fresh R session; outputs are written to ./HW3_output.
# Spatial study region/facility choice: Chicago community areas and public libraries.
# Part 1C assumption: “smaller table” means diamonds with carat <= 2.0.

# ---- Setup ----
packages <- c("ggplot2", "dplyr", "tidyr", "readr", "sf", "stringr", "tibble")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing)
invisible(lapply(packages, library, character.only = TRUE))

out_dir <- "HW3_output"
dir.create(out_dir, showWarnings = FALSE)
dir.create(file.path(out_dir, "data", "raw"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(out_dir, "maps"), showWarnings = FALSE)

# ---- Problem 1, Part A: mpg plot ----
p_a <- ggplot(ggplot2::mpg, aes(x = displ, y = hwy, color = drv)) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE) +
  facet_grid(. ~ drv) +
  labs(x = "Engine displacement (litres)", y = "Highway fuel economy (mpg)",
       color = "Drive type") +
  theme_bw()
ggsave(file.path(out_dir, "p1_partA_mpg.png"), p_a, width = 9, height = 4.5, dpi = 300)

# Explanation: geom_smooth inherits color = drv, so it fits a separate linear
# model for each drv group. Faceting then displays each drive type in its own panel.

# ---- Problem 1, Part B: stacked counts and within-drive proportions ----
p_b_count <- ggplot(ggplot2::mpg, aes(x = drv, fill = factor(cyl))) +
  geom_bar() +
  labs(x = "Drive type", y = "Count", fill = "Cylinders") +
  theme_bw()
p_b_prop <- ggplot(ggplot2::mpg, aes(x = drv, fill = factor(cyl))) +
  geom_bar(position = "fill") +
  labs(x = "Drive type", y = "Proportion within drive type", fill = "Cylinders") +
  theme_bw()
ggsave(file.path(out_dir, "p1_partB_counts.png"), p_b_count, width = 5.5, height = 4.5, dpi = 300)
ggsave(file.path(out_dir, "p1_partB_proportions.png"), p_b_prop, width = 5.5, height = 4.5, dpi = 300)
# Explanation: position = "fill" scales each drive-type bar to 1. The equal
# heights show proportions, not equal sample sizes; the underlying counts differ.

# ---- Problem 1, Part C: carat histograms ----
# Explicit interpretation of “smaller table”: retain diamonds with carat <= 2.
diamonds_small <- ggplot2::diamonds %>% filter(carat <= 2)
part_c_retained <- nrow(diamonds_small)
part_c_excluded <- nrow(ggplot2::diamonds) - part_c_retained
write_csv(tibble(retained = part_c_retained, excluded = part_c_excluded,
                 rule = "carat <= 2.0"), file.path(out_dir, "p1_partC_record_counts.csv"))

p_fine <- ggplot(diamonds_small, aes(carat)) +
  geom_histogram(binwidth = 0.01, boundary = 0, closed = "right", color = "white", fill = "steelblue") +
  coord_cartesian(xlim = range(diamonds_small$carat)) +
  labs(title = "Carat distribution (bin width = 0.01)", x = "Carat", y = "Count") + theme_bw()
p_coarse <- ggplot(diamonds_small, aes(carat)) +
  geom_histogram(binwidth = 0.5, boundary = 0, closed = "right", color = "white", fill = "steelblue") +
  coord_cartesian(xlim = range(diamonds_small$carat)) +
  labs(title = "Carat distribution (bin width = 0.5)", x = "Carat", y = "Count") + theme_bw()
ggsave(file.path(out_dir, "p1_partC_fine.png"), p_fine, width = 7, height = 4.5, dpi = 300)
ggsave(file.path(out_dir, "p1_partC_coarse.png"), p_coarse, width = 7, height = 4.5, dpi = 300)
carat_exact_counts <- ggplot2::diamonds %>%
  filter(carat %in% c(0.99, 1.00)) %>% count(carat, name = "records") %>%
  complete(carat = c(0.99, 1.00), fill = list(records = 0))
write_csv(carat_exact_counts, file.path(out_dir, "p1_partC_exact_carat_counts.csv"))
# Explanation: the fine bins reveal narrow spikes/heaping near popular carat
# weights that the broad bins smooth over. Bins are right-closed as requested.

# ---- Problems 2 and 3: Chicago libraries and community areas ----
# Official Chicago Data Portal Socrata exports. Raw downloaded files are retained.
library_csv_url <- "https://data.cityofchicago.org/api/views/x8fc-8rcq/rows.csv?accessType=DOWNLOAD"
areas_geojson_url <- "https://data.cityofchicago.org/api/geospatial/igwz-8jzy?method=export&format=GeoJSON"
library_raw_file <- file.path(out_dir, "data", "raw", "chicago_libraries_raw.csv")
areas_raw_file <- file.path(out_dir, "data", "raw", "chicago_community_areas_raw.geojson")
download.file(library_csv_url, library_raw_file, mode = "wb", quiet = TRUE)
download.file(areas_geojson_url, areas_raw_file, mode = "wb", quiet = TRUE)

# Record source, access date, and the portal's stated source dataset identifiers.
write_csv(tibble(
  dataset = c("Libraries: locations, contact information, and usual hours", "Boundaries: Community Areas"),
  publisher = "City of Chicago Data Portal",
  dataset_id = c("x8fc-8rcq", "igwz-8jzy"),
  download_url = c(library_csv_url, areas_geojson_url),
  accessed = as.character(Sys.Date()),
  notes = c("CSV export; raw file retained unchanged", "GeoJSON export; raw file retained unchanged")
), file.path(out_dir, "data_sources.csv"))

# Convert longitude/latitude columns from the raw CSV to sf points; retain the
# source CSV unchanged. The coordinates are expected in longitude/latitude (EPSG:4326).
library_raw <- read_csv(library_raw_file, show_col_types = FALSE, name_repair = "unique")
# Robustly find longitude/latitude columns despite capitalization/spacing.
clean_names <- function(x) tolower(gsub("[^a-z0-9]", "", x))
raw_names_clean <- clean_names(names(library_raw))
lon_idx <- which(raw_names_clean %in% c("longitude", "lon", "xcoordinate", "x"))[1]
lat_idx <- which(raw_names_clean %in% c("latitude", "lat", "ycoordinate", "y"))[1]
num <- function(x) suppressWarnings(as.numeric(as.character(x)))
if (!is.na(lon_idx) && !is.na(lat_idx)) {
  lon_col <- names(library_raw)[lon_idx]
  lat_col <- names(library_raw)[lat_idx]
  library_raw[[lon_col]] <- num(library_raw[[lon_col]])
  library_raw[[lat_col]] <- num(library_raw[[lat_col]])
} else {
  # Socrata point columns can be exported as WKT, e.g. POINT (-87.6 41.8).
  loc_idx <- which(raw_names_clean %in% c("location", "coordinates", "thegeom"))[1]
  if (is.na(loc_idx)) stop("No longitude/latitude or point-location column found in library export.")
  loc_col <- names(library_raw)[loc_idx]
  loc_text <- as.character(library_raw[[loc_col]])
  xy <- stringr::str_match(loc_text, "POINT\\s*\\(\\s*(-?[0-9.]+)\\s+(-?[0-9.]+)\\s*\\)")
  if (all(is.na(xy[, 2:3]))) stop("Could not parse point coordinates; inspect the raw library CSV.")
  library_raw[["longitude_parsed"]] <- num(xy[, 2])
  library_raw[["latitude_parsed"]] <- num(xy[, 3])
  lon_col <- "longitude_parsed"
  lat_col <- "latitude_parsed"
}

# Stable IDs are assigned by raw row number. Facilities sharing coordinates are
# deliberately retained as separate records. Only unusable coordinate rows are removed.
name_candidates <- names(library_raw)[clean_names(names(library_raw)) %in% c("name", "locationname", "branchname", "libraryname")]
name_col <- if (length(name_candidates)) name_candidates[1] else NA_character_
site_data <- library_raw %>% mutate(source_row = row_number(),
  site_id = sprintf("LIB%04d", source_row),
  facility_name = if (!is.na(name_col)) as.character(.data[[name_col]]) else paste0("Library row ", source_row)) %>%
  mutate(facility_name = if_else(is.na(facility_name) | trimws(facility_name) == "", paste0("Unnamed library ", source_row), facility_name),
         coord_ok = is.finite(.data[[lon_col]]) & is.finite(.data[[lat_col]]) &
           .data[[lon_col]] >= -180 & .data[[lon_col]] <= 180 & .data[[lat_col]] >= -90 & .data[[lat_col]] <= 90)
write_csv(site_data %>% filter(!coord_ok) %>% select(source_row, site_id, facility_name, all_of(lon_col), all_of(lat_col)),
          file.path(out_dir, "data", "removed_invalid_coordinates.csv"))
site_clean <- site_data %>% filter(coord_ok)
if (nrow(site_clean) < 20) stop("Fewer than 20 usable library records; inspect source/export.")
sites_ll <- st_as_sf(site_clean, coords = c(lon_col, lat_col), crs = 4326, remove = FALSE)
# EPSG:26916 is NAD83 / UTM zone 16N; units are metres, suitable for buffers.
metric_crs <- 26916
sites_m <- st_transform(sites_ll, metric_crs)
names(sites_m)[names(sites_m) == "geometry"] <- "geometry"
st_write(sites_m, file.path(out_dir, "data", "sites_m.gpkg"), delete_dsn = TRUE, quiet = TRUE)
write_csv(st_drop_geometry(sites_m) %>% select(site_id, facility_name, source_row, all_of(lon_col), all_of(lat_col)),
          file.path(out_dir, "data", "cleaned_sites.csv"))

areas_raw <- st_read(areas_raw_file, quiet = TRUE)
# Identify community-area ID/name fields from typical portal schema.
area_nm <- names(areas_raw)[clean_names(names(areas_raw)) %in% c("community", "communityarea", "communityareaname", "area"]][1]
area_id <- names(areas_raw)[clean_names(names(areas_raw)) %in% c("area_numbe", "areanumber", "communityareaid", "areaid", "area_num")][1]
if (is.na(area_nm)) stop("Could not identify a community-area name column; inspect the downloaded GeoJSON.")
if (is.na(area_id)) area_id <- area_nm
areas <- areas_raw %>%
  mutate(district_name = as.character(.data[[area_nm]]), district_id = as.character(.data[[area_id]])) %>%
  st_make_valid() %>% st_transform(metric_crs)
areas <- areas[!st_is_empty(areas), ]
if (anyDuplicated(areas$district_id)) stop("Community-area IDs are not unique; check boundary source.")

# Problem 2: circular buffers and combined (union) coverage. Do not clip to the
# study boundary: union areas include any buffer area outside community-area polygons.
buf500_each <- st_buffer(sites_m, 500)
buf1000_each <- st_buffer(sites_m, 1000)
buf500_union <- st_union(st_geometry(buf500_each))
buf1000_union <- st_union(st_geometry(buf1000_each))
buffer_summary <- tibble(radius_m = c(500, 1000), union_area_km2 = c(
  as.numeric(st_area(buf500_union)) / 1e6,
  as.numeric(st_area(buf1000_union)) / 1e6))
write_csv(buffer_summary, file.path(out_dir, "buffer_summary.csv"))

areas_ll <- st_transform(areas, 4326)
sites_ll_plot <- st_transform(sites_m, 4326)
areas_plot <- ggplot() + geom_sf(data = areas_ll, fill = "grey97", color = "grey55", linewidth = 0.25) +
  geom_sf(data = sites_ll_plot, color = "#d73027", size = 1.4, alpha = 0.85) +
  labs(title = "Chicago public library locations", subtitle = paste(nrow(sites_m), "usable records"),
       caption = paste("Source: City of Chicago Data Portal; accessed", Sys.Date()), x = NULL, y = NULL) + theme_bw()
ggsave(file.path(out_dir, "maps", "p_sites.png"), areas_plot, width = 8, height = 7, dpi = 300)

buf500_ll <- st_transform(st_as_sf(st_sfc(buf500_union, crs = metric_crs)), 4326)
p_buffers <- ggplot() + geom_sf(data = areas_ll, fill = "grey97", color = "grey55", linewidth = 0.25) +
  geom_sf(data = buf500_ll, fill = "#2c7fb8", color = "#2c7fb8", alpha = 0.35) +
  geom_sf(data = sites_ll_plot, color = "#d73027", size = 1.2) +
  labs(title = "Combined 500-metre library buffer", subtitle = "Union of individual facility buffers; area is not clipped to boundary",
       caption = paste("Source: City of Chicago Data Portal; accessed", Sys.Date()), x = NULL, y = NULL) + theme_bw()
ggsave(file.path(out_dir, "maps", "p_buffers.png"), p_buffers, width = 8, height = 7, dpi = 300)

# Problem 3: count each site only when it matches exactly one community area.
# st_intersects is used to identify all matches; zero/multiple matches remain unassigned.
site_area_idx <- st_intersects(sites_m, areas)
match_n <- lengths(site_area_idx)
assigned_idx <- lapply(seq_along(site_area_idx), function(i) {
  if (match_n[i] == 1L) site_area_idx[[i]][1] else NA_integer_
})
assigned_idx <- unlist(assigned_idx, use.names = FALSE)
site_match_audit <- tibble(site_id = sites_m$site_id, facility_name = sites_m$facility_name,
  area_match_n = match_n,
  district_id = ifelse(match_n == 1L, areas$district_id[assigned_idx], NA_character_),
  district_name = ifelse(match_n == 1L, areas$district_name[assigned_idx], NA_character_),
  assignment_status = case_when(match_n == 0L ~ "zero areas", match_n == 1L ~ "exactly one area", TRUE ~ "multiple areas"))
write_csv(site_match_audit, file.path(out_dir, "site_match_audit.csv"))

counts <- site_match_audit %>% filter(area_match_n == 1L) %>% count(district_id, district_name, name = "facility_count")
district_counts <- areas %>% st_drop_geometry() %>% select(district_id, district_name) %>%
  left_join(counts, by = c("district_id", "district_name")) %>%
  mutate(facility_count = replace_na(facility_count, 0L))
district_counts$area_km2 <- as.numeric(st_area(areas)) / 1e6
district_counts <- district_counts %>% mutate(sites_per_km2 = facility_count / area_km2) %>%
  select(district_id, district_name, facility_count, area_km2, sites_per_km2)
write_csv(district_counts, file.path(out_dir, "district_counts.csv"))

areas_map <- areas %>% left_join(district_counts, by = c("district_id", "district_name")) %>% st_transform(4326)
p_count <- ggplot(areas_map) + geom_sf(aes(fill = facility_count), color = "white", linewidth = 0.25) +
  geom_sf_text(aes(label = district_name), size = 1.7, check_overlap = TRUE) +
  scale_fill_viridis_c(name = "Facilities", option = "C") +
  labs(title = "Chicago public libraries by community area", subtitle = "Only facilities matching exactly one area are counted",
       caption = paste("Source: City of Chicago Data Portal; accessed", Sys.Date()), x = NULL, y = NULL) + theme_bw()
p_density <- ggplot(areas_map) + geom_sf(aes(fill = sites_per_km2), color = "white", linewidth = 0.25) +
  geom_sf_text(aes(label = district_name), size = 1.7, check_overlap = TRUE) +
  scale_fill_viridis_c(name = "Facilities / km²", option = "C") +
  labs(title = "Library facility density by community area", subtitle = "Facility count divided by polygon area in km²",
       caption = paste("Source: City of Chicago Data Portal; accessed", Sys.Date()), x = NULL, y = NULL) + theme_bw()
ggsave(file.path(out_dir, "maps", "p_count.png"), p_count, width = 10, height = 8, dpi = 300)
ggsave(file.path(out_dir, "maps", "p_density.png"), p_density, width = 10, height = 8, dpi = 300)

# Compact run summary to support the written interpretation in the report.
summary_lines <- c(
  paste("Libraries: raw records =", nrow(library_raw), "; retained valid-coordinate records =", nrow(sites_m),
        "; removed for invalid/missing coordinates =", sum(!site_data$coord_ok)),
  paste("Spatial CRS:", st_crs(sites_m)$input, "(metres)"),
  paste("Site-area matches: zero =", sum(match_n == 0L), "; exactly one =", sum(match_n == 1L),
        "; multiple =", sum(match_n > 1L)),
  paste("Community areas:", nrow(areas), "; 500-m union km² =", round(buffer_summary$union_area_km2[1], 3),
        "; 1,000-m union km² =", round(buffer_summary$union_area_km2[2], 3)),
  paste("Highest facility-count area:", district_counts$district_name[which.max(district_counts$facility_count)],
        "(", max(district_counts$facility_count), ")"),
  paste("Highest facility-density area:", district_counts$district_name[which.max(district_counts$sites_per_km2)],
        "(", round(max(district_counts$sites_per_km2), 3), "facilities/km²)"),
  paste("Part 1C diamonds retained =", part_c_retained, "; excluded =", part_c_excluded)
)
writeLines(summary_lines, file.path(out_dir, "run_summary.txt"))
message("Done. Review plots, CSV tables, and run_summary.txt in ", normalizePath(out_dir))
