mean(read_csv('data/models/Q95/shap/orig/mse/01054200.csv')$value)
mean(read_csv('data/models/Q95/shap/iter/mse/01054200.csv')$value)
mean(read_csv('data/models/Q95/shap/iter2/mse/01054200.csv')$value)
mean(read_csv('data/models/Q95/shap/iter3/mse/01054200.csv')$value)

mean(read_csv('data/models/q95_annual_w3_emp/mse/01054200.csv')$value)


sum(read_csv('data/models/Q95/shap/orig/timing/01054200.csv')$total)
sum(read_csv('data/models/Q95/shap/iter/timing/01054200.csv')$total)
sum(read_csv('data/models/Q95/shap/iter2/timing/01054200.csv')$total)
sum(read_csv('data/models/Q95/shap/iter3/timing/01054200.csv')$total)


shapo <- read_csv('data/models/q95_annual_w3_emp/shaps/01054200.csv') %>%
  mutate(method = 'old') %>%
  select(!c(soil_awc))
shap <- read_csv('data/models/Q95/shap/orig/shaps/01054200.csv') %>%
  mutate(method = 'orig') %>%
  select(!c(soil_depth, dam_storage)) %>%
  select(colnames(shapo))
shap1 <- read_csv('data/models/Q95/shap/iter/shaps/01054200.csv') %>%
  mutate(method = 'iter') %>%
  select(!c(soil_depth, dam_storage)) %>%
  select(colnames(shapo))

shaps <- rbind(shapo, shap, shap1)
ggplot(shaps, aes(x = wateryear, y = developed, color = method)) +
  geom_line()

shaps_mean <- shaps %>%
  group_by(method) %>%
  summarise(across(!c(wateryear, site_no, metric, explain_id), mean)) %>%
  pivot_longer(!method, names_to = 'var', values_to = 'shap') %>%
  filter(var != 'none')
ggplot(shaps_mean, aes(y = fct_reorder(var, abs(shap)), x = abs(shap), fill = method)) +
  geom_col(position = 'dodge') +
  facet_wrap(vars(method))



mses <- read_csv(paste0('data/models/Q5/shap/param_test_2/mse/param_set_',1:20,'.csv')) %>%
  group_by(conv_thresh, nmc) %>%
  summarise(mse = mean(value))

ggplot(mses, aes(x = nmc, y = mse, color = factor(conv_thresh))) +
  geom_line()

timing <- read_csv(paste0('data/models/Q5/shap/param_test_2/timing/param_set_',1:20,'.csv')) %>%
  group_by(conv_thresh, nmc) %>%
  summarise(time = sum(total)/60)

ggplot(timing, aes(x = nmc, y = time, color = factor(conv_thresh))) +
  geom_line()


shaps <- read_csv(paste0('data/models/Q95/shap/param_test/shaps/param_set_',1:15,'.csv')) %>%
  group_by(conv_thresh, ncm_eta) %>%
  summarise(across(!c(explain_id, none, metric, wateryear, site_no), ~mean(abs(.x)))) %>%
  pivot_longer(!c(conv_thresh, ncm_eta), names_to = 'var', values_to = 'shap')

ggplot(shaps, aes(y = fct_reorder(var, shap), x = shap)) +
  geom_col()

shaps %>%
  group_by(conv_thresh, ncm_eta) %>%
  summarise(var1 = var[shap == max(shap)])



shap_trends <- read_csv(paste0('data/models/Q95/shap/param_test/shaps/param_set_',1:15,'.csv')) %>%
  group_by(conv_thresh, ncm_eta) %>%
  summarise(across(!c(explain_id, none, metric, wateryear, site_no), ~trendinator(.x)$sen)) %>%
  pivot_longer(!c(conv_thresh, ncm_eta), names_to = 'var', values_to = 'sen')

shap_trends %>%
  group_by(conv_thresh, ncm_eta) %>%
  summarise(var1 = var[sen == max(sen)])

ggplot(shap_trends, aes(y = fct_reorder(var, sen), x = sen)) +
  geom_col() +
  facet_wrap(vars(conv_thresh, ncm_eta))



orig <- read_csv('data/models/q95_annual_w3_emp/trends.csv') %>%
  filter(metric == 'Q95', site_no == '01054200', type == 'shap')

ggplot(orig, aes(y = fct_reorder(var, sen), x = sen)) +
  geom_col()
