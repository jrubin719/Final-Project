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

# drop geometry
all_data <- precincts_final |> st_drop_geometry()

# create un-lagged data
unlagged_model_data <- all_data |>
  mutate(
    PRECINCT = str_remove_all(str_to_lower(PRECINCT), "[^a-z0-9]"),
    turnout = pmax(presdnt,senate,governr,ltgvrnr,attrnyg,statsnt,delegat, na.rm = TRUE),
    prc_white = pop_white_est / pop_est,
    prc_black = pop_black_est / pop_est,
    prc_asian = pop_asian_est / pop_est,
    prc_hispanic = pop_hispanic_est / pop_est,
    election_type = case_when(
      prsdnty == 1 ~ "President",
      gvrnryr == 1 ~ "Governor",
      senatyr == 1 ~ "Senate Midterm",
      sttsnty == 1 ~ "Legislative Only",
      TRUE ~ NA
    ),
    density = pop_est / (PRECINCT_A / 1000000),
    idyear = paste(PRECINCT_I,YEAR, sep = "_"),
    nameyear = paste(PRECINCT,LOCALIT,YEAR, sep = "_"),
    idyear_plus_one = paste(PRECINCT_I,YEAR + 1, sep = "_"),
    nameyear_plus_one = paste(PRECINCT,LOCALIT,YEAR + 1, sep = "_")
  ) |>
  select(PRECINCT_I,PRECINCT,LOCALIT,YEAR,turnout,election_type,PRECINCT_A,density,pop_est,hh_est,prc_white,prc_black,prc_asian,prc_hispanic,mail_excuse_req,early_voting_excuse_req,pct_bach_plus,med_hh_inc_est,med_age_est,pct_hh_car,idyear,nameyear,idyear_plus_one,nameyear_plus_one)

# now we have to lag variables so that it fits how we would use implementation data

# creating a data frame with only variables we want to lag
data_to_lag <- unlagged_model_data |>
  select(idyear_plus_one,nameyear_plus_one,
         prev_turnout = turnout,
         prev_election_type = election_type,
         prev_pop_est = pop_est,
         prev_hh_est = hh_est,
         prev_prc_white = prc_white,
         prev_prc_black = prc_black,
         prev_prc_asian = prc_asian,
         prev_prc_hispanic = prc_hispanic,
         prev_pct_bach_plus = pct_bach_plus,
         prev_med_hh_inc_est = med_hh_inc_est,
         prev_pct_hh_car = pct_hh_car,
         prev_med_age_est = med_age_est,
         prev_density = density
  )

# get rid of variables that we would not have for the year of any given prediction
unlagged_model_data <- unlagged_model_data |>
  select(idyear,nameyear,PRECINCT_I,PRECINCT,LOCALIT,YEAR,turnout,election_type,PRECINCT_A,mail_excuse_req,early_voting_excuse_req)

# combining using the keys
model_data_id <- unlagged_model_data |>
  left_join(data_to_lag, by = c("idyear" = "idyear_plus_one"),) |>
  select(-nameyear_plus_one)

id_matched <- model_data_id |> filter(!is.na(prev_turnout))
not_matched <- model_data_id |> filter(is.na(prev_turnout)) |> select(-starts_with("prev_"))

# match remaining by name

model_data_name <- not_matched |>
  left_join(data_to_lag, by = c("nameyear" = "nameyear_plus_one")) |>
  select(-idyear_plus_one)

name_matched <- model_data_name |> filter(!is.na(prev_turnout))

model_data <- bind_rows(id_matched, name_matched) |> 
  filter(YEAR >= 2016) |>
  group_by(YEAR) |>
  mutate(
    prev_relative_turnout = prev_turnout / mean(prev_turnout)
  ) |>
  ungroup()

# join back geometry
precincts_final <- model_data |> 
  left_join(precincts_final |> select(PRECINCT_I,YEAR,geometry), by = c("PRECINCT_I","YEAR")) |>
  st_as_sf()

# export
st_write(precincts_final, "Data/precinct_data_for_model.shp", append = FALSE)
write.csv(model_data, "Data/precinct_data_for_model.csv", row.names = FALSE)
