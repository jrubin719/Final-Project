#install.packages(c("sf","tidyverse","tidycensus","tigris","readxl"))

library(sf)
library(tidyverse)
library(tidycensus)
library(tigris)
library(readxl)

acsdata <- read_sf("Data/acs_tract_data.shp")

acsdata <- acsdata |>
  rename(YEAR = year)

precincts_cleaned <- read_sf("Data/precinct_data.shp")
policysurvey <- read_csv("Data/policy_survey_cleaned.csv")

policysurvey <- policysurvey |>
  complete(year = full_seq(year, 1)) |>
  select(-c(`...1`, state, all_mail, early_voting)) |>
  mutate(
    mail_excuse_req = ifelse(year > 2019, 0, 1),
    early_voting_excuse_req = ifelse(year > 2018, 0, 1)
  ) |>
  rename(YEAR = year)

precincts_cleaned <- left_join(x = precincts_cleaned,
                               y = policysurvey,
                               by = "YEAR")

# Merge ACS tract and UF Election Lab precinct data 
precincts_cleaned <- st_make_valid(precincts_cleaned)
precincts_cleaned <- st_transform(precincts_cleaned, 5070)
acsdata <- st_make_valid(acsdata)
acsdata <- st_transform(acsdata, 5070)

acsdata$TRACT_AREA_M2 <- as.numeric(st_area(acsdata))

st_agr(acsdata) <- "aggregate"
st_agr(acsdata) <- c(
  GEOID = "identity",
  year = "identity",
  NAME = "identity",
  med_hh_inc = "constant",
  med_age = "constant",
  TRACT_AREA_M2 = "constant"
)

st_agr(precincts_cleaned) <- "aggregate"
st_agr(precincts_cleaned) <- c(
  PRECINCT_I = "identity",
  COUNTYF = "identity",
  LOCALIT = "identity",
  PRECINCT = "identity",
  YEAR = "identity",
  PRECINCT_A = "constant",
  prsdnty = "constant",
  senatyr = "constant",
  gvrnryr = "constant",
  sttsnty = "constant",
  mail_excuse_req = "constant",
  early_voting_excuse_req = "constant"
)

# Use st_intersection to get sliver of each tract within each precinct
result <- map_dfr(unique(precincts_cleaned$YEAR), \(y) {
  st_intersection(
    filter(precincts_cleaned, YEAR == y),
    filter(acsdata, YEAR == y) |> select(-YEAR)
  )
})

result <- result |>
  mutate(
    part_area = as.numeric(st_area(geometry)),
    part_share_of_tract = part_area / TRACT_AREA_M2,
    weight = pop * part_share_of_tract,
    hh_weight = hh * part_share_of_tract
  )

demographics <- st_drop_geometry(result) |>
  group_by(PRECINCT_I, YEAR) |>
  summarize(
    pop_est = sum(weight, na.rm = TRUE),
    hh_est = sum(hh_weight, na.rm = TRUE),
    
    pop_white_est = sum(white * part_share_of_tract, na.rm = TRUE),
    pop_black_est = sum(black * part_share_of_tract, na.rm = TRUE),
    pop_asian_est = sum(asian * part_share_of_tract, na.rm = TRUE),
    pop_hispanic_est = sum(hispanic * part_share_of_tract, na.rm = TRUE),
    
    bachelor_est = sum(bachelor * part_share_of_tract, na.rm = TRUE),
    master_est = sum(master * part_share_of_tract, na.rm = TRUE),
    prof_deg_est = sum(prof_deg * part_share_of_tract, na.rm = TRUE),
    phd_est = sum(phd * part_share_of_tract, na.rm = TRUE),
    pct_bach_plus = (bachelor_est + master_est + prof_deg_est + phd_est) / pop_est,
    
    no_car_est = sum(hh_no_car * part_share_of_tract, na.rm = TRUE),
    pct_hh_car = (hh_est - no_car_est) / hh_est,
    
    med_hh_inc_est = sum(med_hh_inc * hh_weight, na.rm = TRUE) / hh_est,
    med_age_est = sum(med_age * weight, na.rm = TRUE) / pop_est
  ) |>
  ungroup()

precincts_final <- left_join(x = precincts_cleaned,
                             y = demographics,
                             by = c("PRECINCT_I","YEAR"))

st_write(precincts_final, "Data/precinct_data_for_model.shp", append = FALSE)


