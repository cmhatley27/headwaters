# libraries and data ------------------------------------------------------
library(tidyverse)
library(ranger)
library(shapr)
library(future)
library(progressr)
source('scripts/functions/utilities.R')

jobname <- Sys.getenv('jobname')

slurm_cores = as.numeric(Sys.getenv('cores'))
print(paste('CPUs assigned by SLURM:',slurm_cores))
plan(multicore, workers = slurm_cores)

# metrics_sel <- c('Q95', 'Q5', 'HFD_mean', 'FlashinessIndex')
metrics_sel <- Sys.getenv('metrics_sel')
print(paste('Loading data for ',metrics_sel))
model_name <- metrics_sel

all_gage_info <- read_csv('data/gages/all_gage_info.csv')
metrics <- read_csv(paste0('data/gages/metrics/merged/metrics_window1.csv')) %>%
  select(!contains('error_str'))
preds_temporal <- read_csv(paste0('data/gages/predictors/pred_timeseries_window1.csv')) 
preds_static <- read_csv('data/gages/predictors/pred_statics.csv') %>%
  pivot_wider(id_cols = site_no, names_from = var, values_from = val)

shap_dir <- paste0('data/models/',model_name,'/shap/param_test')
if(!dir.exists(shap_dir)) dir.create(shap_dir, recursive = T)
if(!dir.exists(paste0(shap_dir,'/shaps'))) dir.create(paste0(shap_dir,'/shaps'))
if(!dir.exists(paste0(shap_dir,'/timing'))) dir.create(paste0(shap_dir,'/timing'))
if(!dir.exists(paste0(shap_dir,'/mse'))) dir.create(paste0(shap_dir,'/mse'))


preds_temporal_sel = c('precip_annual','pet_annual', 
                       'precip_annual_prev','pet_annual_prev',
                       'precip_jfm','pet_jfm', 
                       'precip_amj','pet_amj', 
                       'precip_jas','pet_jas', 
                       'precip_ond','pet_ond',
                       'si',
                       'swe_annual','max_swe','max_swe_day', 'zero_swe_day', 'swe_persistence', 'melt_duration',
                       'ag','developed','forest','grass')
preds_static_sel = c('drainage_area', 'elev', 'slope', 'twi',
                     'dist_index', 'water_use_mean', 'tile_pct', 'dam_storage',
                     'soil_perm', 'soil_depth', 'age')

dat <- left_join(metrics, preds_temporal) %>%
  left_join(., preds_static) %>%
  select(site_no, wateryear, all_of(c(metrics_sel, preds_temporal_sel, preds_static_sel))) %>%
  mutate(across(everything(), ~ifelse(is.infinite(.x) | is.nan(.x), NA, .x))) %>%
  filter(if_all(everything(), ~!is.na(.x))) %>%
  filter(!is.na(.data[[metrics_sel]]))

# train RF ----------------------------------------------------------------
print('Training RF model using best hyperparameters')
print(Sys.time())

train_dat <- select(dat, !c(site_no, wateryear)) %>%
  rename(obs = 1)

hyperparams <- read_csv(paste0('data/models/',model_name,'/training/cv_results.csv'))[1,]

set.seed(527)
rf_fit <- ranger(obs ~ ., data = train_dat,
                 num.trees = 700,
                 mtry = hyperparams$mtry,
                 min.node.size = hyperparams$min.node.size,
                 splitrule = hyperparams$splitrule,
                 verbose = T)
model_preds <- dat %>%
  mutate(metric = metrics_sel,
         pred = predict(rf_fit, train_dat)$predictions) %>%
  select(site_no, wateryear, metric, obs = all_of(metrics_sel), pred)
write_csv(model_preds, paste0('data/models/',model_name,'/training/final_preds.csv'))


# shaps -------------------------------------------------------------------

site_sel <- dat$site_no[1]

explain_dat <- filter(dat, site_no == site_sel) %>%
  select(!c(site_no, wateryear, all_of(metrics_sel)))
explain_info <- filter(dat, site_no == site_sel) %>%
  select(site_no, wateryear)

param_grid <- expand.grid(
  conv_thresh = c(0.05, 0.1),
  nmc = seq(100, 1000, by = 100)
)

for(p in 1:nrow(param_grid)){
  
  shap <- explain(model = rf_fit,
                  x_explain = explain_dat,
                  x_train = select(dat, !c(site_no, wateryear, all_of(metrics_sel))),
                  approach = 'empirical',
                  phi0 = mean(dat[[metrics_sel]]),
                  iterative = T,
                  iterative_args = list(
                    convergence_tol = param_grid$conv_thresh[p],
                    # fixed_n_coalitions_per_iter = 1000,
                    # max_iter = 10,
                    # n_coal_next_iter_factor_vec = seq(0.1, 1, by = 0.1)
                  ),
                  # max_n_coalitions = 1000,
                  n_MC_samples = param_grid$nmc[p],
                  # empirical.eta = param_grid$ncm_eta[p],
                  seed = 527,
                  verbose = c('basic', 'progress', 'convergence'))
  
  shaps <- as_tibble(shap$shapley_values_est) %>%
    mutate(metric = metrics_sel,
           conv_thresh = param_grid$conv_thresh[p],
           nmc = param_grid$nmc[p]) %>%
    cbind(explain_info)
  timing <- as_tibble(shap$timing$main_computation_timing_secs) %>%
    mutate(metric = metrics_sel,
           site_no = site_sel,
           conv_thresh = param_grid$conv_thresh[p],
           nmc = param_grid$nmc[p])
  mse <- as_tibble(shap$MSEv$MSEv_explicand$MSEv) %>%
    mutate(metric = metrics_sel,
           conv_thresh = param_grid$conv_thresh[p],
           nmc = param_grid$nmc[p]) %>%
    cbind(explain_info)
  
  write_csv(shaps, paste0(shap_dir,'/shaps/param_set_',p,'.csv'))
  write_csv(timing, paste0(shap_dir,'/timing/param_set_',p,'.csv'))
  write_csv(mse, paste0(shap_dir,'/mse/param_set_',p,'.csv'))
  
  print(paste('Param set',p,'done at',Sys.time()))
  print(paste0('(',p,'/',nrow(param_grid),')'))
}