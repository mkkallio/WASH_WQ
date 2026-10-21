library(terra)
library(sf)
library(tidyr)
library(ggplot2)
library(tictoc)
library(lubridate)
library(stringr)
library(dplyr)
library(patchwork)
library(XICOR)
library(countrycode)
options(scipen = 999)
source("R/functions.R")

#######################################################################
# CORRELATIONS AMONG ANNUAL MEAN RISK CLASSES

## PREPARE DATA
countries <- rnaturalearth::ne_countries() |>
  filter(admin != "Antarctica")

admin <- read_sf(
  "Data/polyg_wash_adm1_1990_2023_geomonly_simpl.gpkg"
) |>
  select(-id)
admin_data <- readr::read_csv("Data/wash_adm1_ratio_adjusted.csv") |>
  select(-contains("original"))


admin_lookup <- readr::read_csv("Data/adm1_global_lookup.csv") |>
  mutate(
    continent = countrycode(iso3, origin = "iso3c", destination = "continent")
  ) |>
  select(adm_id, continent)


organic_annual <- readr::read_csv("out/classmean_BOD_monthly.csv")[, -1] |>
  mutate(date = year(date)) |>
  group_by(date) |>
  summarise_all(mean, na.rm = TRUE) |>
  gather(adm_id, organic, -date) |>
  select(year = date, adm_id, organic) |>
  mutate(adm_id = as.numeric(adm_id))

pathogen_annual <- readr::read_csv("out/classmean_FC_monthly.csv")[, -1] |>
  mutate(date = year(date)) |>
  group_by(date) |>
  summarise_all(mean, na.rm = TRUE) |>
  gather(adm_id, pathogen, -date) |>
  select(year = date, adm_id, pathogen) |>
  mutate(adm_id = as.numeric(adm_id))

salinity_annual <- readr::read_csv("out/classmean_TDS_monthly.csv")[, -1] |>
  mutate(date = year(date)) |>
  group_by(date) |>
  summarise_all(mean, na.rm = TRUE) |>
  gather(adm_id, salinity, -date) |>
  select(year = date, adm_id, salinity) |>
  mutate(adm_id = as.numeric(adm_id))

wq_annual <- readr::read_csv("out/classmean_wq_monthly.csv")[, -1] |>
  mutate(date = year(date)) |>
  group_by(date) |>
  summarise_all(mean, na.rm = TRUE) |>
  gather(adm_id, wq, -date) |>
  select(year = date, adm_id, wq) |>
  mutate(adm_id = as.numeric(adm_id))

admin_data <- left_join(admin_data, organic_annual, by = c("adm_id", "year")) |>
  left_join(pathogen_annual, by = c("adm_id", "year")) |>
  left_join(salinity_annual, by = c("adm_id", "year")) |>
  left_join(wq_annual, by = c("adm_id", "year"))

# admin_data |> summarise_all(mean, na.rm = TRUE)

### COMPUTE CORRELATIONS
admin_cor <- admin_data |>
  group_by(adm_id) |>
  summarise(
    cor_op = cor_complete(organic, pathogen),
    cor_os = cor_complete(organic, salinity),
    cor_ps = cor_complete(pathogen, salinity),
    cor_owq = cor_complete(organic, wq),
    cor_pwq = cor_complete(pathogen, wq),
    cor_swq = cor_complete(salinity, wq)
  )

admin_xicor <- admin_data |>
  group_by(adm_id) |>
  summarise(
    cor_op = safe_xicor(organic, pathogen),
    cor_os = safe_xicor(organic, salinity),
    cor_po = safe_xicor(pathogen, organic),
    cor_ps = safe_xicor(pathogen, salinity),
    cor_so = safe_xicor(salinity, organic),
    cor_sp = safe_xicor(salinity, pathogen),
    cor_owq = safe_xicor(organic, wq),
    cor_pwq = safe_xicor(pathogen, wq),
    cor_swq = safe_xicor(salinity, wq),
    cor_wqo = safe_xicor(wq, organic),
    cor_wqp = safe_xicor(wq, pathogen),
    cor_wqs = safe_xicor(wq, salinity)
  )


# COMBINE DATA AND COMPUTE MEAN AND SD ACROSS ADMIN AREAS
# Pearson correlation is equal between (X,Y), (Y,X), but chatterjee's Xi correlation is not
# hence the missing values on Pearson correlation columns.
# o = organic
# p = pathogen
# s = salinity
# wq = combined water quality
# and therefore cor_op = correlation between organic and pathogen variables
tbl <- bind_rows(
  admin_cor |>
    select(-adm_id) |>
    summarise_all(mean, na.rm = TRUE),
  admin_cor |>
    select(-adm_id) |>
    summarise_all(sd, na.rm = TRUE),
  admin_xicor |>
    select(-adm_id) |>
    summarise_all(mean, na.rm = TRUE),
  admin_xicor |>
    select(-adm_id) |>
    summarise_all(sd, na.rm = TRUE)
) |>
  t() |>
  round(2)
colnames(tbl) <- c("Pearson mean", "Pearson sd", "Xi mean", "Xi sd")
write.csv(tbl, "out/cortable.csv")


##################################################################################
# CORRELATIONS AMONG MONTHLY POLLUTANT CONCENTRATIONS

### PREPARE
admin_data <- readr::read_csv("Data/wash_data/wash_adm1_ratio_adjusted.csv") |>
  select(-contains("original"))
# organic <- readr::read_csv("out/admin_BOD_monthly.csv")[, -1]
# pathogen <- readr::read_csv("out/admin_FC_monthly.csv")[, -1]
# salinity <- readr::read_csv("out/admin_TDS_monthly.csv")[, -1]
organic <- readr::read_csv("out/classmean_BOD_monthly.csv")[, -1]
pathogen <- readr::read_csv("out/classmean_FC_monthly.csv")[, -1]
salinity <- readr::read_csv("out/classmean_TDS_monthly.csv")[, -1]
wq <- readr::read_csv("out/classmean_wq_monthly.csv")[, -1]


# COMPUTE CORRELATIONS
n <- ncol(organic)
admin_cor <- lapply(2:n, \(i) {
  id <- names(organic)[i]
  tbl <- tibble(
    adm_id = id,
    cor_op = cor_complete(pull(organic, i), pull(pathogen, i)),
    cor_os = cor_complete(pull(organic, i), pull(salinity, i)),
    cor_ps = cor_complete(pull(pathogen, i), pull(salinity, i)),
    cor_owq = cor_complete(pull(organic, i), pull(wq, i)),
    cor_pwq = cor_complete(pull(pathogen, i), pull(wq, i)),
    cor_swq = cor_complete(pull(salinity, i), pull(wq, i)),
  )
  return(tbl)
}) |>
  data.table::rbindlist()

admin_xicor <- lapply(2:n, \(i) {
  id <- names(organic)[i]
  tbl <- tibble(
    adm_id = id,
    cor_op = safe_xicor(pull(organic, i), pull(pathogen, i)),
    cor_os = safe_xicor(pull(organic, i), pull(salinity, i)),
    cor_po = safe_xicor(pull(pathogen, i), pull(organic, i)),
    cor_ps = safe_xicor(pull(pathogen, i), pull(salinity, i)),
    cor_so = safe_xicor(pull(salinity, i), pull(organic, i)),
    cor_sp = safe_xicor(pull(salinity, i), pull(pathogen, i)),
    cor_owq = safe_xicor(pull(organic, i), pull(wq, i)),
    cor_pwq = safe_xicor(pull(pathogen, i), pull(wq, i)),
    cor_swq = safe_xicor(pull(salinity, i), pull(wq, i)),
    cor_wqo = safe_xicor(pull(wq, i), pull(organic, i)),
    cor_wqp = safe_xicor(pull(wq, i), pull(pathogen, i)),
    cor_wqs = safe_xicor(pull(wq, i), pull(salinity, i))
  )
  return(tbl)
}) |>
  data.table::rbindlist()


# COMBINE DATA AND COMPUTE MEAN AND SD ACROSS ADMIN AREAS
# Pearson correlation is equal between (X,Y), (Y,X), but chatterjee's Xi correlation is not
# hence the missing values on Pearson correlation columns.
# o = organic
# p = pathogen
# s = salinity
# wq = combined water quality
# and therefore cor_op = correlation between organic and pathogen variables
tbl <- bind_rows(
  admin_cor |>
    select(-adm_id) |>
    summarise_all(mean, na.rm = TRUE),
  admin_cor |>
    select(-adm_id) |>
    summarise_all(sd, na.rm = TRUE),
  admin_xicor |>
    select(-adm_id) |>
    summarise_all(mean, na.rm = TRUE),
  admin_xicor |>
    select(-adm_id) |>
    summarise_all(sd, na.rm = TRUE)
) |>
  t() |>
  round(2)
colnames(tbl) <- c("Pearson mean", "Pearson sd", "Xi mean", "Xi sd")
write.csv(tbl, "out/cortable2.csv")
