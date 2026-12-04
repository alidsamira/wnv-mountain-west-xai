# =============================================================================
# 16_report_tables.R
# Recreates every table in the final report (Tables 1-8) from the files in
# output/. Run after scripts 11-14. Each table is printed and saved as a CSV
# in output/tables/.
# =============================================================================
library(readr)
library(dplyr)
library(tidyr)

dir_out <- "output"
dir_tab <- file.path(dir_out, "tables")
dir.create(dir_tab, showWarnings = FALSE, recursive = TRUE)

save_table <- function(tab, name) {
  cat("\n====", name, "====\n")
  print(as.data.frame(tab), row.names = FALSE)
  write_csv(tab, file.path(dir_tab, paste0(name, ".csv")))
}

model_names <- c(NB = "Regression (NB)", RF = "Random forest", XGB = "XGBoost")
state_names <- c(AZ = "Arizona", CO = "Colorado", ID = "Idaho", MT = "Montana",
                 NV = "Nevada", NM = "New Mexico", UT = "Utah", WY = "Wyoming")

# Readable names and groups for the predictors
var_info <- tribble(
  ~feature,                 ~Variable,                                ~Group,
  "lon",                    "Longitude (further east)",               "Location",
  "lat",                    "Latitude",                               "Location",
  "elev_pop_m",             "Elevation where people live",            "Location",
  "irrigated_share",        "Irrigated land (%)",                     "Land cover",
  "pasture_share",          "Pasture (%)",                            "Land cover",
  "crop_share",             "Cropland (%)",                           "Land cover",
  "developed_share",        "Developed land (%)",                     "Land cover",
  "water_share",            "Open water (%)",                         "Land cover",
  "wetland_share",          "Wetlands (%)",                           "Land cover",
  "ndvi_spring",            "Spring greenness (NDVI)",                "Vegetation",
  "ndvi_summer",            "Summer greenness (NDVI)",                "Vegetation",
  "ndvi_spring_anom",       "Spring greenness (NDVI) anomaly",        "Vegetation",
  "ndvi_summer_anom",       "Summer greenness (NDVI) anomaly",        "Vegetation",
  "tmean_summer_norm",      "Normal summer temperature",              "Weather",
  "tmean_summer_anom",      "Summer temperature anomaly",             "Weather",
  "tmean_summer_anom_lag1", "Summer temperature anomaly, last year",  "Weather",
  "tmean_spring_anom",      "Spring temperature anomaly",             "Weather",
  "tmean_spring_anom_lag1", "Spring temperature anomaly, last year",  "Weather",
  "ppt_summer_norm",        "Normal summer rainfall",                 "Weather",
  "ppt_summer_anom",        "Summer rainfall anomaly",                "Weather",
  "ppt_summer_anom_lag1",   "Summer rainfall anomaly, last year",     "Weather",
  "ppt_spring_norm",        "Normal spring rainfall",                 "Weather",
  "ppt_spring_anom",        "Spring rainfall anomaly",                "Weather",
  "ppt_spring_anom_lag1",   "Spring rainfall anomaly, last year",     "Weather"
)

# ---- Table 1. Data sources (descriptive, typed in) --------------------------
#t1 <- tribble(
#  ~Data,        ~Source,                                              ~`Used for`,
#  "WNV cases",  "CDC ArboNET, 2002-2025",                             "Severe cases per county and year (outcome)",
#  "Population", "US Census tract centers of population, 2000, 2010, 2020", "Yearly county population; weights for weather",
#  "Weather",    "NOAA GHCN-Daily, 2,703 stations",                    "Spring and summer temperature and rainfall",
#  "Vegetation", "NASA MODIS NDVI, monthly, 1 km",                     "Spring and summer greenness",
#  "Land cover", "USGS Annual NLCD, 30 m",                             "Shares of cropland, pasture, wetlands, developed land, water",
#  "Irrigation", "USDA Census of Agriculture, 2002-2022",              "Share of county that is irrigated",
#  "Location",   "County centers; AWS Terrain Tiles",                  "Latitude, longitude, elevation where people live"
#)
#save_table(t1, "table1_data_sources")

# ---- Table 2. Prediction error by test and model ----------------------------
t2 <- read_csv(file.path(dir_out, "model_metrics.csv"), show_col_types = FALSE) |>
  filter(counties == "all") |>
  select(scheme, model, RMSE_popw, RMSE, MAE) |>
  pivot_longer(c(RMSE_popw, RMSE, MAE), names_to = "Measure") |>
  mutate(value   = round(value, 2),
         model   = model_names[model],
         Test    = recode(scheme, temporal = "Temporal (2022-2025)",
                          spatial = "Spatial blocks", loyo = "Leave-one-year-out"),
         Test    = factor(Test, c("Temporal (2022-2025)", "Spatial blocks", "Leave-one-year-out")),
         Measure = recode(Measure, RMSE_popw = "RMSE, population-weighted"),
         Measure = factor(Measure, c("RMSE, population-weighted", "RMSE", "MAE"))) |>
  select(Test, Measure, model, value) |>
  pivot_wider(names_from = model, values_from = value) |>
  arrange(Test, Measure) |>
  select(Test, Measure, all_of(unname(model_names)))
save_table(t2, "table2_model_error")

# Large vs small counties (quoted in the text: about 1.6 vs 5.5)
size_err <- read_csv(file.path(dir_out, "model_metrics.csv"), show_col_types = FALSE) |>
  filter(scheme == "loyo", counties != "all") |>
  select(counties, model, RMSE) |> mutate(RMSE = round(RMSE, 2))
save_table(size_err, "text_error_large_vs_small")

# ---- Table 3. Rank of each surge year ---------------------------------------
ranks <- read_csv(file.path(dir_out, "surge_year_ranks.csv"), show_col_types = FALSE)
t3 <- ranks |>
  filter(year %in% c(2017, 2021, 2023, 2025)) |>
  select(year, model, obs_rank, pred_rank) |>
  pivot_wider(names_from = model, values_from = pred_rank) |>
  rename(Year = year, Observed = obs_rank) |>
  rename_with(~ model_names[.x], any_of(names(model_names))) |>
  arrange(Year)
save_table(t3, "table3_surge_year_ranks")

# 2021 observed vs predicted rate (quoted in the text)
rate_2021 <- ranks |> filter(year == 2021) |>
  select(model, obs_rate, pred_rate) |>
  mutate(across(c(obs_rate, pred_rate), ~ round(.x, 2)))
save_table(rate_2021, "text_2021_rates")

# ---- Table 4. Ten most important variables, with direction ------------------
shap_long <- read_csv(file.path(dir_out, "shap_long.csv"),
                      col_types = cols(fips = "c"))
direction <- shap_long |>
  group_by(feature) |>
  summarise(rho = cor(value, shap, method = "spearman", use = "complete.obs"))
# Direction: rank correlation between a variable and its SHAP value.
# Above 0.5 = clear, 0.25-0.5 = weak, below 0.25 either way = mixed.

imp <- read_csv(file.path(dir_out, "shap_importance.csv"), show_col_types = FALSE) |>
  left_join(var_info, by = "feature") |>
  left_join(direction, by = "feature") |>
  arrange(desc(mean_abs_shap))

t4 <- imp |>
  slice_head(n = 10) |>
  mutate(Rank = row_number(),
         `Mean |SHAP|` = round(mean_abs_shap, 3),
         `Higher value` = case_when(rho >  0.5 ~ "Raises risk",
                                    rho >= 0.25 ~ "Raises risk (weak)",
                                    rho < -0.5 ~ "Lowers risk",
                                    rho <= -0.25 ~ "Lowers risk (weak)",
                                    TRUE       ~ "Mixed")) |>
  select(Rank, Variable, Group, `Mean |SHAP|`, `Higher value`)
save_table(t4, "table4_top_variables")

# Share of total mean |SHAP| by group (quoted in the text: 40/28/23/9)
group_share <- imp |>
  group_by(Group) |>
  summarise(total = sum(mean_abs_shap)) |>
  mutate(`Share (%)` = round(100 * total / sum(total), 1)) |>
  arrange(desc(`Share (%)`))
save_table(group_share, "text_group_shares")

# ---- Table 5. Effect by state (SHAP slope per SD) ---------------------------
# Same method as script 13: standardise the variable over the whole region,
# then regress SHAP on it within each state.
slope_by_state <- function(var) {
  shap_long |>
    filter(feature == var) |>
    mutate(value_sd = as.numeric(scale(value))) |>
    group_by(state) |>
    summarise(slope = coef(lm(shap ~ value_sd))[2])
}
t5 <- slope_by_state("irrigated_share") |> rename(`Irrigated land` = slope) |>
  left_join(slope_by_state("tmean_summer_anom_lag1") |>
              rename(`Last year's summer temperature` = slope), by = "state") |>
  mutate(State = state_names[state],
         `Irrigated land` = round(`Irrigated land`, 2),
         `Last year's summer temperature` = round(`Last year's summer temperature`, 3)) |>
  select(State, `Irrigated land`, `Last year's summer temperature`) |>
  arrange(State)
save_table(t5, "table5_effect_by_state")

# Other variables quoted in the text (spring rainfall, this summer's heat, greenness)
other_slopes <- bind_rows(
  slope_by_state("ppt_spring_anom")   |> mutate(feature = "Spring rainfall anomaly"),
  slope_by_state("tmean_summer_anom") |> mutate(feature = "Summer temperature anomaly"),
  slope_by_state("ndvi_summer")       |> mutate(feature = "Summer greenness")) |>
  mutate(slope = round(slope, 3)) |>
  pivot_wider(names_from = feature, values_from = slope)
save_table(other_slopes, "text_other_state_slopes")

# ---- Table 6. Counties where land cover and irrigation add the most risk ----
t6 <- read_csv(file.path(dir_out, "top_irrigated_counties_shap.csv"),
               col_types = cols(fips = "c")) |>
  arrange(desc(landcover_shap)) |>
  slice_head(n = 10) |>
  transmute(County = county_name, State = state_names[state],
            `Added risk` = round(landcover_shap, 2))
save_table(t6, "table6_top_counties")

# ---- Table 7. SHAP vs LIME agreement ----------------------------------------
t7 <- read_csv(file.path(dir_out, "shap_lime_agreement.csv"), show_col_types = FALSE) |>
  transmute(County = case,
            `Rank correlation` = round(spearman_rho, 2),
            `Same sign` = paste0(round(100 * sign_agreement), "%"),
            `Shared top-5 variables` = paste(round(top5_overlap * 5), "of 5"))
save_table(t7, "table7_shap_lime_agreement")

# ---- Table 8. What explains Utah's surges -----------------------------------
t8 <- read_csv(file.path(dir_out, "utah_surge_attribution.csv"), show_col_types = FALSE) |>
  mutate(Group = recode(group, climate = "Weather",
                        `land cover` = "Land cover and irrigation",
                        `location / terrain` = "Location",
                        vegetation = "Vegetation"),
         share = paste0(round(100 * share_of_rise), "%")) |>
  select(Group, year, share) |>
  pivot_wider(names_from = year, values_from = share)
save_table(t8, "table8_utah_surges")

cat("\nAll tables saved in", dir_tab, "\n")
