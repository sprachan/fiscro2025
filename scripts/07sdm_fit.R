# DESCRIPTION ------------------------------------------------------------------
#>
#> This script fits a random forest for predicting Fish Crow occupancy
#> from environmental and land cover data. Model results are exported.
#>
# ------------------------------------------------------------------------------

# Packages and dependencies ----------------------------------------------------
library(ranger)
library(here)
library(dplyr)
library(ggplot2)

# Much code from: https://ebird.github.io/ebird-best-practices/envvar.html
source(here('scripts', '00functions.R'))

set.seed('100') # reproducible results between runs

plot_path <- here('outputs', 'figures')
# Load data --------------------------------------------------------------------
## eBird ----
ds <- arrow::open_dataset(here('data', 'parquet'))
point_df <- dplyr::mutate(ds, year = lubridate::year(observation_date)) |>
  dplyr::filter(state_code == 'US-ME',
                species_code == 'fiscro',
                lubridate::yday(observation_date) >= 105 & 
                  lubridate::yday(observation_date) <= 228,
                year <= 2024) |>
  dplyr::collect() |>
  dplyr::mutate(day_of_year = lubridate::yday(observation_date),
                effort_hours = duration_minutes / 60,
                # speed km/h
                effort_speed_kmph = effort_distance_km / effort_hours,
                # convert time to decimal hours since midnight
                hours_of_day = time_to_decimal(time_observations_started)) 
mean(point_df$species_observed) # 0.7% presences

## Covariates ----
landcov <- readRDS(here('data', 'processed', 'sdm', 
                        'landcover_percents.RData')) |>
  dplyr::mutate(year = as.numeric(year))
clim <- readRDS(here('data', 'processed', 'sdm',
                          'climate_localities.RData')) |>
  dplyr::mutate(year = as.numeric(year))

# Spatial subsample ------------------------------------------------------------
non_detects <- dplyr::filter(point_df, !species_observed)

non_detects_samp <- ebirdst::grid_sample_stratified(non_detects,
                                                    res = c(25000, 25000, 7),
                                                    sample_size_per_cell = 1,
                                                    case_control = FALSE)

combined_data <- rbind(point_df[point_df$species_observed == TRUE,],
                    non_detects_samp) |>
  dplyr::select(locality_id, species_observed, protocol_name,
                number_observers, year, day_of_year,
                hours_of_day, effort_hours, effort_speed_kmph) |>
  dplyr::left_join(landcov, by = dplyr::join_by(locality_id, year),
                   relationship = 'many-to-many') |>
  dplyr::left_join(clim, by = dplyr::join_by(locality_id, year),
                   relationship = 'many-to-many') |>
  dplyr::select(-locality_id)
mean(combined_data$species_observed) # now at ~14% presences

# Check colinearity
combined_data |>
  dplyr::select(-species_observed, -protocol_name) |>
  check_cors(method = 'square', order = 'AOE', 
             type = 'upper')

# potential co-linear variables:
#> tmin and swe (strong relationship)
#> water and forest; 
#> developed and forest
#> tmax and swe
#> tmin and tmax
#> developed and tmax
#> shrub and herbaceous
combined_data |>
  dplyr::select(tmin, swe, water, forest, developed, tmax, shrub,
                herbaceous) |>
  check_cors(method = 'number', order = 'AOE',
             type = 'upper')

# Drop SWE
combined_data |>
  dplyr::select(-species_observed, -swe, -protocol_name) |>
  check_cors(type = 'upper', method = 'number')

model_data <- combined_data |>
  dplyr::select(-swe) |>
  tidyr::drop_na()

train <- sample(c(TRUE, FALSE), nrow(model_data),
                       replace = TRUE, prob = c(0.8, 0.2))

saveRDS(cbind(model_data, train), here('outputs', 'model', 'model_input.RDS'))

# Run Model --------------------------------------------------------------------
rf <- ranger(formula = as.factor(species_observed) ~ .,
             data = model_data[train,],
             num.trees = 2000,
             mtry = 4,
             splitrule = 'hellinger',
             importance = 'permutation',
             probability = TRUE,
             replace = TRUE)

saveRDS(rf, here('outputs', 'model', 'rf_fit.RDS'))

train_predictions <- predict(rf, data = model_data[train,],
                             type = 'response')$predictions[,2]
test_predictions <- predict(rf, data = model_data[!train,],
                            type = 'response')$predictions[,2]

# Model Discrimination ---------------------------------------------------------
thresholds <- seq(0.01, 0.99, by = 0.01)
pr <- calc_pr(thresholds, preds = test_predictions, 
              obs = as.numeric(model_data$species_observed[!train]))
pr_curve <- ggplot(pr, aes(x = recall, y = precision, color = threshold))+
  geom_point(size = 2)+
  geom_line()+
  labs(x = 'Recall', y = 'Precision', color = 'Threshold')+
  scale_color_viridis_c(option = 'plasma', end = 0.9)+
  coord_equal(xlim = c(0, 1), ylim = c(0,1))+
  theme_custom()+
  theme(axis.text = element_text(size = 10),
        axis.title = element_text(size = 12),
        legend.title = element_text(size = 12))
ggsave(here(plot_path, 'prc.tif'),
       plot = pr_curve,
       width = 6,
       height = 6,
       dpi = 600)

aucs <- precrec::evalmod(mode = 'prcroc', scores = test_predictions, 
                 labels = as.numeric(model_data$species_observed[!train])) |>
  precrec::auc()
auc_pr <- aucs$aucs[aucs$curvetypes == 'PRC']

# from Boyd et al, 2013: https://pmc.ncbi.nlm.nih.gov/articles/PMC3858955/
p <- sum(model_data$species_observed[train])/length(model_data$species_observed[train])
min_auc_pr <- 1+((1-p)*log(1-p))/(p)
auc_pr_norm <- (auc_pr-min_auc_pr)/(1-min_auc_pr)

# Model Calibration ------------------------------------------------------------
# Calibrate with Platt Scaling and Visualize 
calib_df <- data.frame(obs = as.numeric(model_data$species_observed[train]),
                       preds = train_predictions) |>
  mutate(er_bin = cut(preds, breaks = seq(0, 1, by = 0.01), 
                      include.lowest = TRUE))
npos <- sum(calib_df$obs == 1)
nneg <- sum(calib_df$obs == 0)
calib_df$target_prob <- ifelse(calib_df$obs == 1,
                               (npos+1)/(npos+2),
                               1/(nneg+2)) # allows 1s and 0s to be attained
platt_model <- glm(target_prob ~ preds, data = calib_df, family = 'binomial')

saveRDS(platt_model, file = here('outputs', 'model', 'platt_model.RDS'))
calib_df$platt_preds <- predict(platt_model, type = 'response')

calib_plot <- calib_df |>
  summarize(.by = er_bin, n_lists = n(), 
            avg_pred = mean(preds), 
            avg_obs = mean(obs),
            avg_platt = mean(platt_preds),
            avg_scam = mean(scam_preds)) |>
  ggplot(aes(y = avg_obs))+
  geom_abline(slope = 1, intercept = 0, lty = 'dashed')+
  geom_point(aes(x = avg_pred, col = 'Uncalibrated'))+
  geom_point(aes(x = avg_platt, col = 'Platt-Scaled'))+
  geom_smooth(aes(x = avg_pred, col = 'Uncalibrated'), se = FALSE, 
              method = 'glm', method.args = list(family = 'binomial'))+
  geom_smooth(aes(x = avg_platt, col = 'Platt-Scaled'), se = FALSE)+
  coord_equal(xlim = c(0, 1), ylim = c(0,1))+
  theme_custom()+
  theme(axis.text = element_text(size = 10),
        axis.title = element_text(size = 12),
        legend.title = element_text(size = 12),
        legend.text = element_text(size = 10))+
  labs(x = 'Predicted Probability', y = 'Observed Frequency',
       color = 'Prediction Type')
ggsave(here(plot_path, 'calib_plot.tif'),
       height = 6,
       width = 6,
       units = 'in',
       dpi = 600)
  
# Get calibrated predictions
test_predictions_calib <- predict(platt_model,
                                  newdata = data.frame(preds = test_predictions),
                                  type = 'response')
  
# Model Evaluation -------------------------------------------------------------
mse_df <- data.frame(data = c('train', 'test', 'oob'),
                     mse = c(mean((calib_df$obs-calib_df$platt_preds)^2),
                             mean((as.numeric((model_data$species_observed[!train]))-
                                test_predictions_calib)^2),
                             rf$prediction.error)) |>
  mutate(rmse = sqrt(mse))

# Variable Importance ----------------------------------------------------------
var_importance <- data.frame(var = names(importance(rf)),
                             importance = unname(importance(rf))) |>
  dplyr::mutate(clean_var = stringr::str_replace_all(var, '_', ' ')) |>
  dplyr::arrange(importance) |>
  dplyr::mutate(clean_var = factor(clean_var, levels = clean_var, ordered = TRUE))
print(var_importance)

var_importance_plot <- ggplot(var_importance, 
                              aes(x = importance, 
                                  y = clean_var))+
  geom_col(fill = 'black')+
  theme_custom()+
  labs(x = 'Permutation Importance', y = 'Variable')+
  theme(axis.text = element_text(size = 10),
        axis.title = element_text(size = 12))
ggsave(here(plot_path, 'variable_importance.tif'),
       height = 6,
       width = 8,
       units = 'in',
       dpi = 600)

# Partial Dependence Plots -----------------------------------------------------
vars <- var_importance$var[-c(2)]
pds <- lapply(vars, \(x) calc_pd(x, rf, platt_model, model_data[train,])) |>
  bind_rows() |>
  left_join(var_importance, by = join_by(predictor == var)) 
pds <- pds |>
  arrange(desc(importance)) |>
  mutate(clean_var = stringr::str_to_title(clean_var),
         clean_var = factor(clean_var, levels = unique(clean_var), ordered = TRUE))
pd_plot <- ggplot(pds, aes(x = x, y = calib_pred))+
  geom_line()+
  geom_rug(alpha = 0.5, sides = 'b')+
  facet_wrap(facets = vars(clean_var), 
             scales = 'free_x', axes = 'all', nrow = 4)+
  theme_custom()+
  labs(y = 'Observation Frequency (calibrated)',
       x = 'Variable Value')+
  theme(strip.text = element_text(hjust = 0),
        axis.text = element_text(size = 8),
        axis.title = element_text(size = 12),
        strip.placement = 'outside')
ggsave(here(plot_path, 'pdp_all.tif'),
       pd_plot,
       width = 10,
       height = 10,
       units = 'in',
       dpi = 600)

pd_plot_intext <- pds |>
  dplyr::filter(predictor %in% c('developed', 'forest', 'tmin', 'tmax')) |>
  ggplot(aes(x = x, y = calib_pred))+
  geom_line()+
  geom_rug(alpha = 0.5, sides = 'b')+
  facet_wrap(facets = vars(clean_var), 
             scales = 'free_x', axes = 'all',nrow = 1)+
  theme_custom()+
  labs(y = 'Observation Frequency (calibrated)',
       x = 'Variable Value')+
  theme(strip.text = element_text(hjust = 0),
        axis.text = element_text(size = 8),
        axis.title = element_text(size = 12),
        strip.placement = 'outside')
ggsave(here(plot_path, 'pdp_intext.tif'),
       pd_plot_intext,
       width = 8,
       height = 3,
       units = 'in',
       dpi = 600)

# Output Model results ---------------------------------------------------------
model_results <- list(auc_pr = data.frame(auc_pr = auc_pr,
                                          min_auc_pr = min_auc_pr,
                                          auc_npr = auc_pr_norm),
                      mses = mse_df,
                      pds = pds,
                      var_imp = var_importance)
saveRDS(model_results, here('outputs', 'model', 'model_results.RData'))
