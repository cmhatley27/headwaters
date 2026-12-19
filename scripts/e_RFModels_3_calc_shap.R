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

shap_dir <- paste0('data/models/',model_name,'/shap')
if(!dir.exists(shap_dir)) dir.create(shap_dir, recursive = T)
if(!dir.exists(paste0(shap_dir,'/shaps'))) dir.create(paste0(shap_dir,'/shaps'))
if(!dir.exists(paste0(shap_dir,'/shap_sd'))) dir.create(paste0(shap_dir,'/shap_sd'))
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
write_csv(model_preds, paste0('data/models/',model_name,'/predictions.csv'))


# shaps -------------------------------------------------------------------
require(shapr)
# progressr::handlers(global=TRUE)

sites_sel <- all_gage_info$site_no[all_gage_info$type != 'downstream_matched']
sites_sel <- sites_sel[sites_sel %in% dat$site_no]

for(s in seq_along(sites_sel)){
  site_sel = sites_sel[s]
  if(file.exists(paste0(shap_dir,'/shaps/',site_sel,'.csv'))){
    print(paste0('Skipping site #',site_sel,' since it has already been run'))
    next
  } else
    print(paste0('Starting site # ',site_sel,' at ',Sys.time()))
  
  explain_dat <- filter(dat, site_no == site_sel) %>%
    select(!c(site_no, wateryear, all_of(metrics_sel)))
  explain_info <- filter(dat, site_no == site_sel) %>%
    select(site_no, wateryear)
  
  shap <- explain(model = rf_fit,
                  x_explain = explain_dat,
                  x_train = select(dat, !c(site_no, wateryear, all_of(metrics_sel))),
                  approach = 'empirical',
                  phi0 = mean(dat[[metrics_sel]]),
                  iterative = T,
                  iterative_args = list(
                    convergence_tol = 0.1
                    # max_iter = 10,
                    # n_coal_next_iter_factor_vec = seq(0.1, 1, by = 0.1)
                  ),
                  # max_n_coalitions = 1000,
                  n_MC_samples = 500,
                  # empirical.eta = 0.68,
                  seed = 527,
                  verbose = c('basic', 'progress', 'convergence'))
  
  shaps <- as_tibble(shap$shapley_values_est) %>%
    mutate(metric = metrics_sel) %>%
    cbind(explain_info)
  shap_sds <- as_tibble(shap$shapley_values_sd) %>%
    mutate(metric = metrics_sel) %>%
    cbind(explain_info)
  timing <- as_tibble(shap$timing$main_computation_timing_secs) %>%
    mutate(metric = metrics_sel,
           site_no = site_sel)
  mse <- as_tibble(shap$MSEv$MSEv_explicand$MSEv) %>%
    mutate(metric = metrics_sel) %>%
    cbind(explain_info)
  
  write_csv(shaps, paste0(shap_dir,'/shaps/',site_sel,'.csv'))
  write_csv(shap_sds, paste0(shap_dir,'/shap_sd/',site_sel,'.csv'))
  write_csv(timing, paste0(shap_dir,'/timing/',site_sel,'.csv'))
  write_csv(mse, paste0(shap_dir,'/mse/',site_sel,'.csv'))
  
  print(paste('Site',site_sel,'done at',Sys.time()))
  print(paste0('(',s,'/',length(sites_sel),')'))
}