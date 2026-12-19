library(trend)
shaps <- read_csv('data/models/FlashinessIndex/shaps.csv') %>%
  filter(site_no %in% hw_gage_info$site_no)
shaps_w <- pivot_wider(shaps, id_cols = c(site_no, wateryear), names_from = var, values_from = c(val, shap))

soil_perm_dist <- shaps %>%
  filter(var == 'soil_perm') %>%
  group_by(site_no) %>%
  summarise(sp = mean(val)) %>%
  arrange(sp) %>%
  mutate(pct = 1:nrow(.)/nrow(.))
ggplot(soil_perm_dist) +
  geom_histogram(aes(x = sp)) +
  geom_vline(xintercept = c(exp(0.21),exp(1.44)))
ggplot(soil_perm_dist, aes(x = sp, y = pct)) +
  geom_point() +
  geom_vline(xintercept = quantile(soil_perm_dist$sp, p = c(0.25,0.75)))

cut_points <- quantile(soil_perm_dist$sp, p = c(0,0.25,0.75,1))

ggplot(filter(shaps_w, val_precip_annual <= 2000), aes(x = val_precip_annual, y = shap_soil_perm, color = cut(val_soil_perm, cut_points, include.lowest = T))) +
  geom_point(alpha = 0.25) +
  geom_smooth(method = 'lm', se = F, size = 1) +
  scale_color_discrete()


soil_perm_dist <- shaps %>%
  filter(var == 'soil_perm') %>%
  group_by(site_no) %>%
  summarise(sp = mean(val)) %>%
  arrange(sp) %>%
  mutate(pct = 1:nrow(.)/nrow(.))
ggplot(soil_perm_dist) +
  geom_histogram(aes(x = sp)) +
  geom_vline(xintercept = c(exp(0.21),exp(1.44)))
ggplot(soil_perm_dist, aes(x = sp, y = pct)) +
  geom_point() +
  geom_vline(xintercept = c(exp(0.21),exp(1.44)))
  



shap_trends <- read_csv('data/models/FlashinessIndex/trends.csv') %>%
  filter(var == 'soil_perm', type == 'shap') %>%
  filter(site_no %in% hw_gage_info$site_no)

soil_perm_int <- shaps_w %>%
  group_by(site_no) %>%
  summarise(sp_val = mean(val_soil_perm),
            lm_m = summary(lm(shap_soil_perm~val_precip_annual))$coefficients[2,1]) %>%
  left_join(select(shap_trends, site_no, sp_shap = sen))

ggplot(soil_perm_int, aes(x = log(sp_val), y = lm_m)) +
  geom_point() +
  geom_smooth(method = 'lm')

