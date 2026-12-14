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

# CODE ADDED BY JUSTIN ------------------------

# pull shape file data in
all_data <- read_sf("Data/precinct_data_for_model.shp")

# transform into model data
unlagged_model_data <- all_data |>
  st_drop_geometry() |>
  mutate(
    # standardize names by lower-casing names and removing any other characters except for letters and numbers
    PRECINCT = str_remove_all(str_to_lower(PRECINCT), "[^a-z0-9]"),
    # outcome
    turnout = pmax(presdnt,senate,governr,ltgvrnr,attrnyg,statsnt,delegat, na.rm = TRUE),
    # calculating race variables as a percentage of population
    prc_wht = pp_wht_ / pop_est,
    prc_blc = pp_blc_ / pop_est,
    prc_sn_s = pp_sn_s / pop_est,
    prc_hsp = pp_hsp_ / pop_est,
    # election type categorical (so we only count the "most important" type of election each year)
    election_type = case_when(
      prsdnty == 1 ~ "President",
      gvrnryr == 1 ~ "Governor",
      senatyr == 1 ~ "Senate Midterm",
      sttsnty == 1 ~ "Legislative Only",
      TRUE ~ NA
    ),
    # percentage of households that don't own a car
    prc_hh_no_car = n_cr_st / hh_est,
    # population density
    density = pop_est / (PRECINCT_A / 1000000),
    # keys used for lagging
    idyear = paste(PRECINCT_I,YEAR, sep = "_"),
    nameyear = paste(PRECINCT,LOCALIT,YEAR, sep = "_"),
    idyear_plus_one = paste(PRECINCT_I,YEAR + 1, sep = "_"),
    nameyear_plus_one = paste(PRECINCT,LOCALIT,YEAR + 1, sep = "_")
  ) |>
  rename(mail_excuse = ml_xcs_, early = erly___, prc_ba = pct_bc_, med_hh_inc = md_hh__, med_age = md_g_st) |>
  select(PRECINCT_I,PRECINCT,LOCALIT,YEAR,turnout,election_type,PRECINCT_A,density,pop_est,hh_est,prc_wht,prc_blc,prc_sn_s,prc_hsp,mail_excuse,early,prc_ba,med_hh_inc,med_age,prc_hh_no_car,pct_hh_,idyear,nameyear,idyear_plus_one,nameyear_plus_one)

# now we have to lag variables so that it fits how we would use implementation data

# creating a data frame with only variables we want to lag
data_to_lag <- unlagged_model_data |>
  select(idyear_plus_one,nameyear_plus_one,
         prev_turnout = turnout,
         prev_election_type = election_type,
         prev_pop_est = pop_est,
         prev_hh_est = hh_est,
         prev_prc_wht = prc_wht,
         prev_prc_blc = prc_blc,
         prev_prc_sn_s = prc_sn_s,
         prev_prc_hsp = prc_hsp,
         prev_prc_ba = prc_ba,
         prev_med_hh_inc = med_hh_inc,
         prev_prc_hh_no_car = prc_hh_no_car,
         prev_pct_hh_ = pct_hh_,
         prev_med_age = med_age,
         prev_density = density
  )

# get rid of variables that we would not have for the year of any given prediction
unlagged_model_data <- unlagged_model_data |>
  select(idyear,nameyear,PRECINCT_I,PRECINCT,LOCALIT,YEAR,turnout,election_type,PRECINCT_A,mail_excuse,early)

# combining using the keys
model_data_id <- unlagged_model_data |>
  left_join(data_to_lag, by = c("idyear" = "idyear_plus_one")) |>
  select(-nameyear_plus_one)

id_matched <- model_data_id |> filter(!is.na(prev_turnout))
not_matched <- model_data_id |> filter(is.na(prev_turnout)) |> select(-starts_with("prev_"))

# match remaining by name

model_data_name <- not_matched |>
  left_join(data_to_lag, by = c("nameyear" = "nameyear_plus_one")) |>
  select(-idyear_plus_one)

# filter ones that matched, drop the rest (because they don't have a match that we can lag, which is a limitation)
name_matched <- model_data_name |> filter(!is.na(prev_turnout))

# combine different match types
model_data <- bind_rows(id_matched, name_matched) |> filter(YEAR >= 2016)


