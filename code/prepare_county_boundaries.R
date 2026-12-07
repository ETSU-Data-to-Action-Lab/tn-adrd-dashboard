# Download and prepare 2024 Census county boundaries for Tennessee.
# Run from the project root.
#
# Output:
#   data/processed/tn_counties_2024.geojson

library(tidyverse)
library(sf)
library(tigris)

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

options(tigris_use_cache = TRUE)

# Retrieve Census cartographic boundary data
tn_sf <- tigris::counties(
  state = "TN",
  cb = TRUE,
  year = 2024,
  resolution = "500k"
) |>
  st_transform(4326) |>
  select(GEOID, NAME, geometry)

# Validate county boundaries
stopifnot(
  nrow(tn_sf) == 95L,
  anyDuplicated(tn_sf$GEOID) == 0L,
  all(st_is_valid(tn_sf)),
  !any(st_is_empty(tn_sf))
)

# Save county boundaries
st_write(
  tn_sf,
  "data/processed/tn_counties_2024.geojson",
  driver = "GeoJSON",
  delete_dsn = TRUE,
  quiet = TRUE
)

cat("Saved geographic boundaries for", nrow(tn_sf), "counties.\n")