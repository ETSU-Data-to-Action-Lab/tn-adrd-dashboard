
# Prepare ATI ADRD prevalence and utilization data.
# Run from the project root.
#
# Outputs:
#   data/processed/adrd_prevalence_utilization.rds
#   data/processed/county_lookup.rds

library(tidyverse)
library(readxl)
library(janitor)

# -------------------------------------------------------------------
# 1. Configuration
# -------------------------------------------------------------------

file <- "data/raw/ATI_TDH_ADRDAnalysis_2024_20260504.xlsx"

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

# -------------------------------------------------------------------
# 2. Import source data
# -------------------------------------------------------------------

adrd <- read_excel(
  file,
  sheet = "ADRD Prevalence & Utilization",
  skip = 10,
  .name_repair = "unique"
) |>
  clean_names()

# -------------------------------------------------------------------
# 3. Clean variable names and aggregate category labels
# -------------------------------------------------------------------

adrd <- adrd |>
  rename(
    race = race_enhanced_by_rti_algorithm,
    person_years = number_of_person_years,
    er_visits = number_of_er_visits,
    stach_stays = number_of_stach_stays,
    hha_claims = number_of_hha_claims,
    hha_visits = number_of_hha_visits,
    irf_stays = number_of_irf_stays,
    snf_stays = number_of_snf_stays,
    hospice_stays = number_of_hospice_stays,
    hospice_days = number_of_hospice_days,
    palliative_claims = number_of_palliative_claims
  ) |>
  mutate(
    across(
      where(is.character),
      ~ str_replace(.x, "^>> ALL$", "All")
    )
  )

# -------------------------------------------------------------------
# 4. Extract county FIPS codes and clean county names
# -------------------------------------------------------------------

adrd <- adrd |>
  mutate(
    county_fips = str_extract(county, "(?<=\\()\\d{5}(?=\\))"),
    county = case_when(
      str_detect(county, "^\\(\\d{5}\\)") ~
        str_to_title(
          str_remove(county, "^\\(\\d{5}\\)\\s*")
        ),
      TRUE ~ county
    ),
    county = str_remove(
      county,
      regex(", TN$", ignore_case = TRUE)
    )
  ) |>
  relocate(county_fips, .after = county)

# -------------------------------------------------------------------
# 5. Validate published analytical strata
# -------------------------------------------------------------------

# Each combination of geographic and demographic dimensions should
# identify one published stratum.

duplicate_strata <- adrd |>
  count(
    region, county, rurality, sex,
    age, race, dual_status, adrd_status
  ) |>
  filter(n > 1)

stopifnot(nrow(duplicate_strata) == 0L)

# Missing values are retained.
# Published aggregate strata are not reconstructed or combined.

# -------------------------------------------------------------------
# 6. Construct county geographic lookup
# -------------------------------------------------------------------

county_geography <- adrd |>
  filter(!is.na(county_fips)) |>
  distinct(county_fips, county, region, rurality)

county_lookup <- county_geography |>
  filter(
    county_fips != "47999",
    region != "All",
    rurality != "All"
  ) |>
  arrange(county)

# FIPS 47999 represents unknown county geography.
# It is excluded from the geographic lookup but retained in adrd.

# -------------------------------------------------------------------
# 7. Validate county geographic lookup
# -------------------------------------------------------------------

stopifnot(
  nrow(county_lookup) == 95L,
  anyDuplicated(county_lookup$county_fips) == 0L,
  all(str_detect(county_lookup$county_fips, "^47\\d{3}$")),
  !anyNA(county_lookup$county),
  !anyNA(county_lookup$region),
  !anyNA(county_lookup$rurality),
  !any(county_lookup$region %in% c("All", "Unknown")),
  all(county_lookup$rurality %in% c(
    "Metro", "Nonmetro", "Small Rural"
  )),
  n_distinct(county_lookup$region) == 13L
)

# -------------------------------------------------------------------
# 8. Save processed data
# -------------------------------------------------------------------

saveRDS(
  adrd,
  "data/processed/adrd_prevalence_utilization.rds"
)

saveRDS(
  county_lookup,
  "data/processed/county_lookup.rds"
)

# -------------------------------------------------------------------
# 9. Preparation summary
# -------------------------------------------------------------------

cat("\nData preparation complete.\n\n")

cat("Analytical dataset:\n")
cat("  Rows:", nrow(adrd), "\n")
cat("  Columns:", ncol(adrd), "\n")

cat("\nCounty geographic lookup:\n")
cat("  Counties:", nrow(county_lookup), "\n")
cat("  Regional units:", n_distinct(county_lookup$region), "\n")

cat("\nCounties by rurality:\n")

county_lookup |>
  count(rurality) |>
  print()

cat("\nCounties by region:\n")

county_lookup |>
  count(region) |>
  print(n = Inf)

cat("\nMissing values by numerical measure:\n")

adrd |>
  summarise(
    across(where(is.numeric), ~ sum(is.na(.x)))
  ) |>
  pivot_longer(
    everything(),
    names_to = "measure",
    values_to = "n_missing"
  ) |>
  arrange(desc(n_missing)) |>
  print(n = Inf)
