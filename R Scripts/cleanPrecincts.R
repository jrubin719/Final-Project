#install.packages(c("sf","tidyverse","tidycensus","tigris","readxl"))

library(sf)
library(tidyverse)
library(tidycensus)
library(tigris)
library(readxl)

zip_dir <- "Data/precincts"

zip_files <- list.files(path = zip_dir, full.names = TRUE)

extract_root <- "Data/cleaned"

for (f in zip_files) {
  unzip(f, exdir = extract_root)
}

shape_files <- list.files(path = extract_root, pattern = "\\.shp$", full.names = TRUE, recursive = TRUE)

out <- list()
for (f in shape_files) {
  x <- st_read(f)
  x <- st_zm(x, drop = TRUE, what = "ZM")
  x <- st_make_valid(x)
  x <- st_transform(x, 5070)
  g <- st_geometry(x)
  d <- st_drop_geometry(x)
  d$YEAR <- as.integer(substr(basename(f), 4, 7))
  out[[f]] <- st_sf(d, geometry = g)
}

precincts <- bind_rows(out)

vote_cols <- grep("^G\\d{2}", names(precincts), value = TRUE, ignore.case = TRUE)

precincts2 <- precincts |>
  mutate(
    across(all_of(vote_cols), as.numeric),
    va_sen_15 = rowSums(across(starts_with("G15SOV")), na.rm = TRUE),
    del_15 = rowSums(across(starts_with("G15HOD")), na.rm = TRUE),
    
    pres_16 = rowSums(across(starts_with("G16PRE")), na.rm = TRUE),
    
    gov_17 = rowSums(across(starts_with("G17GOV")), na.rm = TRUE),
    ltg_17 = rowSums(across(starts_with("G17LTG")), na.rm = TRUE),
    atg_17 = rowSums(across(starts_with("G17ATG")), na.rm = TRUE),
    del_17 = rowSums(across(starts_with("G17HOD")), na.rm = TRUE),
    
    us_sen_18 = rowSums(across(starts_with("G18USS")), na.rm = TRUE),
    
    va_sen_19 = rowSums(across(starts_with("G19SOV")), na.rm = TRUE),
    del_19 = rowSums(across(starts_with("G19HOD")), na.rm = TRUE),
    
    pres_20 = rowSums(across(starts_with("G20PRE")), na.rm = TRUE),
    us_sen_20 = rowSums(across(starts_with("G20USS")), na.rm = TRUE),
    
    gov_21 = rowSums(across(starts_with("G21GOV")), na.rm = TRUE),
    ltg_21 = rowSums(across(starts_with("G21LTG")), na.rm = TRUE),
    atg_21 = rowSums(across(starts_with("G21ATG")), na.rm = TRUE)
  ) |>
  select(COUNTYFP, LOCALITY, PRECINCT, YEAR, 
         va_sen_15, del_15,
         pres_16,
         gov_17, ltg_17, atg_17, del_17, 
         us_sen_18, 
         va_sen_19, del_19,
         pres_20, us_sen_20,
         gov_21, ltg_21, atg_21
  )
  
precincts_clean <- precincts2 |>
  group_by(COUNTYFP, LOCALITY, PRECINCT, YEAR) |>
  summarize(
    across(
      c(va_sen_15, del_15,
        pres_16,
        gov_17, ltg_17, atg_17, del_17, 
        us_sen_18, 
        va_sen_19, del_19,
        pres_20, us_sen_20,
        gov_21, ltg_21, atg_21),
      ~ sum(.x, na.rm = TRUE)
    )
  ) |>
  ungroup() |>
  mutate(
    president = rowSums(across(starts_with("pres")), na.rm = TRUE),
    president = ifelse(YEAR %in% c(2016, 2020), president, NA_integer_),
    senate = rowSums(across(starts_with("us_sen")), na.rm = TRUE),
    senate = ifelse(YEAR %in% c(2018, 2020), senate, NA_integer_),
    governor = rowSums(across(starts_with("gov")), na.rm = TRUE),
    governor = ifelse(YEAR %in% c(2017, 2021), governor, NA_integer_),
    ltgovernor = rowSums(across(starts_with("ltg")), na.rm = TRUE),
    ltgovernor = ifelse(YEAR %in% c(2017, 2021), ltgovernor, NA_integer_),
    attorneygeneral = rowSums(across(starts_with("atg")), na.rm = TRUE),
    attorneygeneral = ifelse(YEAR %in% c(2017, 2021), attorneygeneral, NA_integer_),
    statesenate = rowSums(across(starts_with("va_sen")), na.rm = TRUE),
    statesenate = ifelse(YEAR %in% c(2015, 2019), statesenate, NA_integer_),
    delegate = rowSums(across(starts_with("del")), na.rm = TRUE),
    delegate = ifelse(YEAR %in% c(2015, 2017, 2019), delegate, NA_integer_),
    
    presidentyear = ifelse(YEAR %in% c(2016, 2020), 1, 0),
    senateyear = ifelse(YEAR %in% c(2018, 2020), 1, 0),
    governoryear = ifelse(YEAR %in% c(2017, 2021), 1, 0),
    statesenateyear = ifelse(YEAR %in% c(2015, 2019), 1, 0)
  ) |>
  group_by(COUNTYFP, LOCALITY, PRECINCT) |>
  mutate(
    PRECINCT_ID = cur_group_id(),
    PRECINCT_AREA_M2 = as.numeric(st_area(geometry))
  ) |>
  ungroup() |>
  select(PRECINCT_ID, COUNTYFP, LOCALITY, PRECINCT, PRECINCT_AREA_M2, YEAR, president, senate, 
         governor, ltgovernor, attorneygeneral, statesenate, delegate,
         presidentyear, senateyear, governoryear, statesenateyear)

precincts_clean <- st_cast(precincts_clean, "MULTIPOLYGON")

st_write(precincts_clean, "Data/precinct_data.shp", append = FALSE)
