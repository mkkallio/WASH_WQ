library(sf)
library(tidyr)
library(ggplot2)
library(tictoc)
library(lubridate)
library(stringr)
library(EnvCpt)
library(dplyr)
library(patchwork)
library(countrycode)
options(scipen = 999)
source("R/functions.R")


# ----------------------------------------------------------------------------------------------------------
# ----------------------------------------------------------------------------------------------------------
# ----------------------------------------------------------------------------------------------------------
# Create change point data

# uncomment if needed to run again

# ----------------------------------------------------------------------------------------------------------
# organic
# ts <- readr::read_csv("data/admin_BOD_monthly.csv")[, -1] |>
#   filter(date >= as_date("1990-01-01"))

# tic()
# organic <- lapply(2:ncol(ts), \(i) {
#   # for (i in 2:ncol(ts)) {
#   adm_id <- names(ts)[i]
#   x <- pull(ts, i)

#   # x[is.na(x)] <- mean(x, na.rm=TRUE)
#   test <- all(is.na(x))
#   if (test) {
#     return(NULL)
#     # next
#   }

#   x <- impute_by_month_mean(x)

#   test <- any(is.na(x))
#   if (test) {
#     return(NULL)
#     # next
#   }
#   x2 <- as.vector(scale(x))
#   test <- any(is.na(x2))
#   if (test) {
#     tbl <- tibble(
#       var = "organic",
#       adm_id = adm_id,
#       type = "cp",
#       start = 1,
#       end = length(x),
#       mean = mean(x, na.rm = TRUE),
#       variance = 0,
#       slope = 0,
#       statistic = NA,
#       slope_pval = NA
#     )
#     return(tbl)
#     # next
#   }
#   x <- x2

#   cp <- EnvCpt::envcpt(
#     x,
#     models = "meancpt",
#     minseglen = 5 * 12,
#     verbose = FALSE
#   )$meancpt

#   slp <- trend::sens.slope(x)[1:3]

#   tbl <- slp |>
#     as_tibble() |>
#     mutate(
#       type = "full",
#       start = 1,
#       end = length(x),
#       mean = mean(x, na.rm = TRUE),
#       variance = sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE),
#       .before = 1
#     ) |>
#     setNames(c(
#       "type",
#       "start",
#       "end",
#       "mean",
#       "variance",
#       "slope",
#       "statistic",
#       "slope_pval"
#     ))

#   trends <- cp_trends(x, cp) |>
#     mutate(type = "cp", .before = 1) |>
#     rbind(tbl)

#   trends <- trends |>
#     mutate(var = "organic", adm_id = adm_id, .before = 1)

#   return(trends)
# }) |>
#   data.table::rbindlist() |>
#   as_tibble()
# toc()

# # ----------------------------------------------------------------------------------------------------------
# # pathogen
# ts <- readr::read_csv("data/admin_FC_monthly.csv")[, -1] |>
#   filter(date >= as_date("1990-01-01"))

# tic()
# pathogen <- lapply(2:ncol(ts), \(i) {
#   # for (i in 2:ncol(ts)) {
#   adm_id <- names(ts)[i]
#   x <- pull(ts, i)

#   # x[is.na(x)] <- mean(x, na.rm=TRUE)
#   test <- all(is.na(x))
#   if (test) {
#     return(NULL)
#     # next
#   }

#   x <- impute_by_month_mean(x)

#   test <- any(is.na(x))
#   if (test) {
#     return(NULL)
#     # next
#   }
#   x2 <- as.vector(scale(x))
#   test <- any(is.na(x2))
#   if (test) {
#     tbl <- tibble(
#       var = "pathogen",
#       adm_id = adm_id,
#       type = "cp",
#       start = 1,
#       end = length(x),
#       mean = mean(x, na.rm = TRUE),
#       variance = 0,
#       slope = 0,
#       statistic = NA,
#       slope_pval = NA
#     )
#     return(tbl)
#     # next
#   }
#   x <- x2

#   cp <- EnvCpt::envcpt(
#     x,
#     models = "meancpt",
#     minseglen = 5 * 12,
#     verbose = FALSE
#   )$meancpt

#   slp <- trend::sens.slope(x)[1:3]

#   tbl <- slp |>
#     as_tibble() |>
#     mutate(
#       type = "full",
#       start = 1,
#       end = length(x),
#       mean = mean(x, na.rm = TRUE),
#       variance = sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE),
#       .before = 1
#     ) |>
#     setNames(c(
#       "type",
#       "start",
#       "end",
#       "mean",
#       "variance",
#       "slope",
#       "statistic",
#       "slope_pval"
#     ))

#   trends <- cp_trends(x, cp) |>
#     mutate(type = "cp", .before = 1) |>
#     rbind(tbl)

#   trends <- trends |>
#     mutate(var = "pathogen", adm_id = adm_id, .before = 1)

#   return(trends)
# }) |>
#   data.table::rbindlist() |>
#   as_tibble()
# toc()

# # ----------------------------------------------------------------------------------------------------------
# # salinity
# ts <- readr::read_csv("data/admin_TDS_monthly.csv")[, -1] |>
#   filter(date >= as_date("1990-01-01"))

# tic()
# salinity <- lapply(2:ncol(ts), \(i) {
#   # for (i in 2:ncol(ts)) {
#   adm_id <- names(ts)[i]
#   x <- pull(ts, i)

#   # x[is.na(x)] <- mean(x, na.rm=TRUE)
#   test <- all(is.na(x))
#   if (test) {
#     return(NULL)
#     # next
#   }

#   x <- impute_by_month_mean(x)

#   test <- any(is.na(x))
#   if (test) {
#     return(NULL)
#     # next
#   }
#   x2 <- as.vector(scale(x))
#   test <- any(is.na(x2))
#   if (test) {
#     tbl <- tibble(
#       var = "salinity",
#       adm_id = adm_id,
#       type = "cp",
#       start = 1,
#       end = length(x),
#       mean = mean(x, na.rm = TRUE),
#       variance = 0,
#       slope = 0,
#       statistic = NA,
#       slope_pval = NA
#     )
#     return(tbl)
#     # next
#   }
#   x <- x2

#   cp <- EnvCpt::envcpt(
#     x,
#     models = "meancpt",
#     minseglen = 5 * 12,
#     verbose = FALSE
#   )$meancpt

#   slp <- trend::sens.slope(x)[1:3]

#   tbl <- slp |>
#     as_tibble() |>
#     mutate(
#       type = "full",
#       start = 1,
#       end = length(x),
#       mean = mean(x, na.rm = TRUE),
#       variance = sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE),
#       .before = 1
#     ) |>
#     setNames(c(
#       "type",
#       "start",
#       "end",
#       "mean",
#       "variance",
#       "slope",
#       "statistic",
#       "slope_pval"
#     ))

#   trends <- cp_trends(x, cp) |>
#     mutate(type = "cp", .before = 1) |>
#     rbind(tbl)

#   trends <- trends |>
#     mutate(var = "salinity", adm_id = adm_id, .before = 1)

#   return(trends)
# }) |>
#   data.table::rbindlist() |>
#   as_tibble()
# toc()

# data <- rbind(organic, pathogen, salinity)
# saveRDS(data, "data/cp_trends.RDS")

# ----------------------------------------------------------------------------------
# ----------------------------------------------------------------------------------
# ----------------------------------------------------------------------------------
# CREATE FIGURE4 and SUPPLEMENTARY FIGURE S5

# read data
countries <- rnaturalearth::ne_countries() |>
  filter(admin != "Antarctica")

admin <- read_sf(
  "Data/polyg_wash_adm1_1990_2023_geomonly_simpl.gpkg"
) |>
  select(-id)
admin_data <- readr::read_csv("Data/wash_adm1_ratio_adjusted.csv") |>
  select(-contains("original")) |>
  mutate(
    pop_ui = pop * Unimproved / 100,
    pop_sw = pop * Surface.water / 100,
    pop_uisw = pop_ui + pop_sw
  )
cpt <- readRDS("data/cp_trends.RDS")


# setup up trend change classes and colors
factor_levels <- c(
  "Accelerating +",
  "Constant +",
  "Decelerating +",
  "Sign change: - to +",
  "Worsening stopped",
  "Constant 0",
  "Improving stopped",
  "Sign change: + to -",
  "Decelerating -",
  "Constant -",
  "Accelerating -"
)

cols <- c(
  "#b2182b",
  "#d6604d",
  "#f4a582",
  "#9970ab",
  "#ffffbf",
  "grey90",
  "#b8e186",
  "#35978f",
  "#92c5de",
  "#4393c3",
  "#2166ac"
) |>
  setNames(factor_levels)

# plot Figure4
plotdata <- cpt |>
  ungroup() |>
  filter(
    type == "cp",
    # ind == "p75",
    var != "wq"
  ) |>
  group_by(adm_id, var) |>
  mutate(nseg = n()) |>
  mutate(
    slope_change = slope_change(
      slope,
      compare = "last",
      zero_tol = 0.02 / 12,
      rel_equal = 0.05
    ),
    slope_change = factor(
      slope_change,
      levels = factor_levels
    )
  ) |>
  filter(end == max(end)) |>
  # filter(!is.na(slope_change)) |>
  mutate(
    slope10 = ifelse(start > 360 - 120, FALSE, TRUE),
    slopedir = sign(slope),
    slopedir = case_when(
      slopedir == 1 ~ " +",
      slopedir == 0 ~ " 0",
      slopedir == -1 ~ " -"
    ),
    slope_change_10 = case_when(
      slope10 ~ paste0("Constant", slopedir),
      !slope10 ~ slope_change
    ),
    slope_change_10 = factor(
      slope_change_10,
      levels = factor_levels
    ),
    start = 1990 + floor(start / 12) #convert timestep to start year
  ) |>
  mutate(adm_id = as.integer(adm_id)) |>
  left_join(admin, by = "adm_id") |>
  st_as_sf()

# last detected change points
plast <- ggplot() +
  geom_sf(
    data = filter(plotdata, start != 1990),
    aes(fill = start),
    size = 0.05,
    color = "transparent"
  ) +
  geom_sf(data = countries, fill = "transparent", color = "grey80") +
  scale_fill_viridis_c(
    name = "Last detected\nchangepoint",
    begin = 0.1,
    end = 0.9
  ) +
  coord_sf(crs = 8857) +
  ggthemes::theme_map() +
  theme(legend.position = "bottom") +
  facet_wrap(~var, ncol = 1)

# plot change point over 2010-2019
psc <- ggplot() +
  geom_sf(
    data = plotdata,
    aes(fill = slope_change_10),
    size = 0.05,
    color = "transparent"
  ) +
  geom_sf(data = countries, fill = "transparent", color = "grey80") +
  scale_fill_manual(name = "Change in slope", values = cols) +
  coord_sf(crs = 8857) +
  ggthemes::theme_map() +
  facet_wrap(~var, ncol = 1)

p <- plast +
  psc +
  plot_layout(guides = "collect") &
  theme(legend.position = 'bottom')

ggsave(
  "figures/figure4.pdf",
  p,
  width = 180,
  height = 180,
  unit = "mm",
  dpi = 450
)

# number of change points
pcp <- ggplot() +
  geom_sf(
    data = plotdata |> mutate(nseg = ifelse(nseg == 1, NA, nseg)),
    aes(fill = nseg - 1),
    size = 0.05,
    color = "transparent"
  ) +
  geom_sf(data = countries, fill = "transparent", color = "grey80") +
  scale_fill_viridis_c(
    name = "N changepoints",
    begin = 0.1,
    end = 0.9,
    na.value = "grey90"
  ) +
  coord_sf(crs = 8857) +
  ggthemes::theme_map() +
  facet_wrap(~var, ncol = 2)

ggsave(
  "figures/supp_fig_s6.pdf",
  pcp,
  width = 180,
  height = 100,
  unit = "mm",
  dpi = 450
)

# slope change as a table
plotdata |>
  st_drop_geometry() |>
  left_join(filter(admin_data, year == 2019)) |>
  group_by(var, slope_change_10) |>
  summarise(pop_uisw = sum(pop_uisw)) |>
  mutate(pop_uisw = pop_uisw / 1e6) |>
  pivot_wider(names_from = var, values_from = pop_uisw) |>
  mutate(class = c(rep("worse", 4), rep("const", 3), rep("impr", 4))) |>
  print() |>
  group_by(class) |>
  summarise(
    organic = sum(organic),
    pathogen = sum(pathogen),
    salinity = sum(salinity)
  )

# ----------------------------------------------------------------------------
# PLOT SUPP FIG S6
admin_lookup <- readr::read_csv("Data/adm1_global_lookup.csv") |>
  mutate(
    continent = countrycode(iso3, origin = "iso3c", destination = "continent")
  ) |>
  select(adm_id, continent)

plotdata |>
  st_drop_geometry() |>
  left_join(admin_lookup, by = "adm_id") |>
  filter(!is.na(continent), !is.na(slope_change_10)) |>
  group_by(var, continent, slope_change_10) |>
  select(var, continent, slope_change_10) |>
  count() |>
  group_by(var, continent) |>
  mutate(np = n / sum(n)) |>
  ggplot() +
  geom_col(
    aes(continent, np, fill = slope_change_10, group = var),
    position = position_dodge2(),
    width = 0.6
  ) +
  facet_wrap(~var, ncol = 1) +
  scale_fill_manual(values = cols) +
  scale_y_continuous(labels = scales::percent) +
  theme_minimal() +
  theme(legend.position = "bottom") +
  labs(y = "Share of admin areas", x = "")


ggsave("figures/supp_fig_s7.pdf", width = 180, height = 140, units = "mm")


# ----------------------------------------------------------------------------
# check variation in ts
wq_classes <- readr::read_csv("Data/admin_monthly_wq.csv")[, -1]


# compute mean, standard deviation and coefficient of variation in wq_classes
wq_cv <- wq_classes |>
  group_by(adm_id, year) |>
  summarise_at(
    .vars = c(
      "pathogen_class",
      "organic_class",
      "salinity_class",
      "combined_class"
    ),
    .funs = c(mean, sd, cv),
    na.rm = FALSE
  ) |>
  gather(col, val, -adm_id, -year) |>
  mutate(
    var = word(col, 1, sep = "_"),
    fn = word(
      col,
      3,
      sep = "_"
    ),
    fn = case_when(
      fn == "fn1" ~ "mean",
      fn == "fn2" ~ "sd",
      fn == "fn3" ~ "cv"
    )
  ) |>
  select(-col) |>
  pivot_wider(names_from = fn, values_from = val)

# compute mean CVs
wq_cv_mean <- wq_cv |>
  left_join(
    wq_classes |> filter(year == 2019) |> select(adm_id, population),
    by = "adm_id"
  ) |>
  group_by(adm_id, var) |>
  summarise_all(mean)


wq_cv |>
  filter(var == "organic") |>
  summary()
wq_cv |>
  filter(var == "pathogen") |>
  summary()
wq_cv |>
  filter(var == "salinity") |>
  summary()
wq_cv |>
  filter(var == "combined") |>
  summary()
