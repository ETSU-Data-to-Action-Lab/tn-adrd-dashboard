# Prepare ATI-defined Tennessee regional boundaries once, outside the dashboard.
# Run from the project root, after county_lookup.rds has been saved and
# the existing county dashboard has cached the 2024 Census county boundaries.

library(tidyverse)
library(sf)

county_lookup <- readRDS("data/processed/county_lookup.rds") |>
  transmute(county_fips = as.character(county_fips), region, rurality) |>
  filter(county_fips != "47999")

county_sf <- st_read("data/processed/tn_counties_2024.geojson", quiet = TRUE) |>
  mutate(county_fips = as.character(GEOID)) |>
  select(county_fips, geometry)

# One-time geographic preparation checks, not dashboard assertions.
stopifnot(
  nrow(county_lookup) == 95L,
  anyDuplicated(county_lookup$county_fips) == 0L,
  nrow(county_sf) == 95L,
  anyDuplicated(county_sf$county_fips) == 0L,
  setequal(county_sf$county_fips, county_lookup$county_fips),
  !anyNA(county_lookup$region),
  all(!county_lookup$region %in% c("All", "Unknown"))
)

# Join by FIPS. Dissolve internal county boundaries in a projected CRS.
# The 6 separately classified counties remain distinct regional units.
region_sf <- county_sf |>
  left_join(county_lookup, by = "county_fips") |>
  st_transform(5070) |>
  st_make_valid() |>
  group_by(region) |>
  summarise(n_counties = n_distinct(county_fips), do_union = TRUE,
            .groups = "drop") |>
  st_make_valid() |>
  st_transform(4326) |>
  arrange(region)

# Check the spatial crosswalk before saving; no claims data are aggregated.
stopifnot(nrow(region_sf) == 13L,
          sum(region_sf$n_counties) == 95L,
          all(st_is_valid(region_sf)),
          !any(st_is_empty(region_sf)))

st_write(region_sf, "data/processed/tn_regions_2024.geojson",
         driver = "GeoJSON", delete_dsn = TRUE, quiet = TRUE)

region_sf |>
  st_drop_geometry() |>
  print(n = Inf)
