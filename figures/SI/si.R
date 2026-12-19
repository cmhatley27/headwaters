# common libraries and data -----------------------------------------------
library(tidyverse)
source('scripts/functions/utilities.R')
source('scripts/functions/load_gages.R')


# Land Cover and Reference Gages ------------------------------------------
lc <- read_csv('data/gages/predictors/pred_timeseries_window1.csv') %>%
  filter(site_no %in% all_gage_info$site_no[all_gage_info$order <= 3]) %>%
  group_by(site_no) %>%
  summarize(across(c(developed, ag, forest, grass), ~mean(.x, na.rm = T))) %>%
  pivot_longer(!site_no, names_to = 'class', values_to = 'pct') %>%
  group_by(class) %>%
  mutate(p = cume_dist(pct),
         class = factor(class, levels = c('developed', 'ag', 'forest', 'grass'),
                        labels = c('Developed', 'Agriculture', 'Forest', 'Grassland')))

ggplot(lc, aes(x = pct)) +
  geom_histogram() +
  ylab('Count') +
  xlab('% Coverage') +
  facet_wrap(vars(class))

lc_class <- group_by(lc, site_no) %>%
  summarise(class = class[pct == max(pct)]) %>%
  left_join(select(all_gage_info, site_no, ref)) %>%
  mutate(ref = factor(ref,
                      levels = c('Ref', 'Non-ref'),
                      labels = c('Yes', 'No')))

ggplot(lc_class, aes(x = class, alpha = ref)) +
  geom_bar(color = 'black') +
  xlab(NULL) +
  ylab('Count') +
  scale_alpha_discrete(name = 'Reference\nGage?') +
  theme(panel.border = element_blank(),
        axis.line = element_line(linewidth = 0.25),
        # legend.text = element_text(size = rel(0.8)),
        legend.key.size = unit(3,'mm'),
        legend.position = 'right')
ggsave('figures/si/lc_bars.png',
       height = 50, width = 100, units = 'mm')

table(lc_class$ref)
table(lc_class$class)/nrow(lc_class)


# shap parameter sensitivity ----------------------------------------------
metric_sel <- 'Q5'

mse_dir <- paste0('data/models/',metric_sel,'/shap/param_test/mse/')
mse <- read_csv(list.files(mse_dir, full.names = T)) %>%
  group_by(conv_thresh, nmc) %>%
  summarise(mse = mean(value))
timing_dir <- paste0('data/models/',metric_sel,'/shap/param_test/timing/')
timing <- read_csv(list.files(timing_dir, full.names = T)) %>%
  group_by(conv_thresh, nmc) %>%
  summarise(time = sum(total))

comb <- left_join(mse, timing) %>%
  pivot_longer(c(mse, time), names_to = 'var', values_to = 'val') %>%
  mutate(var_lab = ifelse(var == 'mse', 'MSE', 'Time [sec]'))

ggplot(comb, aes(x = nmc, y = val, color = factor(conv_thresh))) +
  geom_line() +
  geom_vline(xintercept = 500, lty = 'dashed') +
  scale_y_continuous(name = NULL) +
  scale_x_continuous(name = 'nMC') +
  scale_color_discrete(name = 'Convergence\nThreshold') +
  facet_wrap(vars(var_lab), scales = 'free_y')
ggsave('figures/si/shap_sensitivity.png',
       height = 2, width = 4, units = 'in')


# var correlations --------------------------------------------------------
library(corrplot)
source('scripts/functions/var_names.R')

metrics_sel <- c('Q95', 'Q5', 'HFD_mean', 'FlashinessIndex')
metric_trends <- read_csv('data/gages/metrics/trends/metrics_trends_window1.csv') %>%
  select(site_no, var, tau, sen, p) %>%
  filter(var %in% metrics_sel)

preds_sel <- c('precip_annual','precip_jfm','precip_amj','precip_jas','precip_ond',
               'pet_annual','pet_jfm','pet_amj','pet_jas','pet_ond',
               'si',
               'swe_annual','max_swe','max_swe_day', 'zero_swe_day', 'swe_persistence', 'melt_duration',
               'ag','developed','forest','grass')
pred_trends <- read_csv('data/gages/predictors/pred_trends_window1.csv') %>%
  select(site_no, var, tau, sen, p) %>%
  filter(var %in% preds_sel)

trends <- rbind(metric_trends, pred_trends) %>%
  select(site_no, var, tau) %>%
  filter(site_no %in% hw_gage_info$site_no) %>%
  pivot_wider(id_cols = site_no, names_from = var, values_from = tau) %>%
  select(!site_no) %>%
  select(c(all_of(metrics_sel), all_of(preds_sel)))
colnames(trends) <- c(labelinator(metrics_sel), labelinator(preds_sel, pred_labels))
cors <- cor(trends, method = 'spearman', use = 'pairwise.complete')

# png(filename = 'figures/si/trend_cors.png', 
#     width = 11, height = 11, units = 'in', 
#     res = 1000)
# corrplot(cors, method = 'number', tl.col = 'black', tl.cex = 1, number.cex = 1, cl.pos = 'n')
# dev.off()



# pred trend maps ---------------------------------------------------------
source('./scripts/functions/load_states.R')
source('scripts/functions/var_names.R')

# preds_sel <- unique(trends$var)
preds_sel <- c('ag', 'developed', 'grass', 'forest')
trends <- read_csv(paste0('./data/gages/predictors/pred_trends_window1.csv')) %>%
  filter(var %in% preds_sel)

plot_dat <- filter(trends, site_no %in% hw_gage_info$site_no) %>%
  left_join(select(all_gage_info, site_no, lat, lon)) %>%
  filter(!is.na(sen)) %>%
  mutate(sig = factor(sig_ar, levels = c('none', 'pos', 'neg'))) %>%
  st_as_sf(., coords = c('lon', 'lat'))
st_crs(plot_dat) <- 4326
plot_dat <- st_transform(plot_dat, 5070)

for(m in preds_sel){
  plot_dat_m <- filter(plot_dat, var == m) %>%
    arrange(abs(sen))
  scale_lims <- st_drop_geometry(plot_dat) %>%
    group_by(var) %>%
    summarise(lim1 = quantile(sen, 0.05),
              lim2 = quantile(sen, 0.95)) %>%
    filter(var == m)
  
  ggplot() +
    geom_sf(data = states) +
    geom_sf(data = plot_dat_m,
            aes(color = sen, shape = sig !='none'),
            fill = NA, size = 1) +
    scale_x_continuous(breaks = NULL) +
    scale_y_continuous(breaks = NULL) +
    scale_color_gradient2(limits = c(scale_lims$lim1, scale_lims$lim2),
                          oob = scales::squish,
                          # high = 'blue',
                          high = "#4575b4",
                          mid = "#ffffcf",
                          low = "#d73027",
                          # low = 'red',
                          name = 'Theil-Sen\nSlope') +
    scale_shape_manual(limits = c(T,F), values = c(19,21), guide = NULL) +
    ggtitle(paste(labelinator(m, pred_labels),'Trends')) +
    theme(panel.border = element_blank(),
          legend.position = 'right',
          legend.box.spacing = unit(-2,'mm'),
          legend.key.height = unit(7, 'mm'),
          legend.key.width = unit(3, 'mm'))
  ggsave(paste0('figures/si/pred_trend_maps/',m,'.png'),
         width = 76, height = 52.5, units = 'mm',
         dpi = 1000)
}


# soil permeability interactions ------------------------------------------
shaps <- read_csv('data/models/FlashinessIndex/shaps.csv') %>%
  filter(site_no %in% hw_gage_info$site_no)
shaps_w <- pivot_wider(shaps, id_cols = c(site_no, wateryear), names_from = var, values_from = c(val, shap))

soil_perm_dist <- shaps %>%
  filter(var == 'soil_perm') %>%
  group_by(site_no) %>%
  summarise(sp = mean(val)) %>%
  arrange(sp) %>%
  mutate(pct = 1:nrow(.)/nrow(.))
ggplot(soil_perm_dist, aes(x = sp)) +
  geom_histogram() +
  geom_vline(xintercept = quantile(soil_perm_dist$sp, p = c(0.25,0.75)), lty = 'dashed') +
  xlab('Soil Permeability [in/hr]') +
  ylab('Count')
ggsave('figures/si/soil_perm/hist.png',
       height = 1.25, width = 3, units = 'in', dpi = 1000)

ggplot(soil_perm_dist, aes(x = sp, y = pct)) +
  geom_line() +
  geom_vline(xintercept = quantile(soil_perm_dist$sp, p = c(0.25,0.75)), lty = 'dashed') +
  xlab('Soil Permeability [in/hr]') +
  ylab('Non-exceedance Probability')
ggsave('figures/si/soil_perm/cdf.png',
       height = 2.5, width = 2.5, units = 'in', dpi = 1000)

cut_points <- quantile(soil_perm_dist$sp, p = c(0,0.25,0.75,1))

ggplot(filter(shaps_w, val_precip_annual <= 2500), aes(x = val_precip_annual, y = shap_soil_perm, color = site_no)) + #cut(val_soil_perm, cut_points, include.lowest = T))) +
  geom_point(alpha = 0.25, size = 0.3) +
  geom_smooth(method = 'lm', se = F, size = 1) +
  xlab('Annual Precipitation [mm]') +
  ylab('Soil Perm.-Flashiness Index Shapley') +
  facet_wrap(vars(cut(val_soil_perm, cut_points, include.lowest = T))) +
  scale_color_discrete(guide = NULL)
  scale_color_discrete(name = 'Soil Permeability\nQuartile', labels = c('1st', '2nd-3rd', '4th'))
ggsave('figures/si/soil_perm/precip_interaction.png',
       height = 2.5, width = 5, units = 'in', dpi = 1000)

sites <- shaps_w %>%
  group_by(site_no) %>%
  summarise(sp_val = mean(val_soil_perm),
            sp_shap_mean = mean(shap_soil_perm),
            sp_shap_trend = summary(lm(shap_soil_perm~wateryear))$coefficients[2,1],
            sp_shap_interaction = summary(lm(shap_soil_perm~val_precip_annual))$coefficients[2,1],
            precip_shap_trend = summary(lm(shap_precip_annual~wateryear))$coefficients[2,1])

ggplot(sites, aes(x = sp_val, y = sp_shap_trend)) +
  geom_point() +
  geom_smooth(method = 'lm')
# drainage area -----------------------------------------------------------
connections <- filter(connections, ds_order >= 4)
connections_l <- pivot_longer(connections, c(headwater_id, downstream_id), names_to = 'type', values_to = 'site_no')
shaps <- read_csv('data/models/FlashinessIndex/shaps.csv') %>%
  filter(site_no %in% c(connections$headwater_id, connections$downstream_id))
shaps_w <- pivot_wider(shaps, id_cols = c(site_no, wateryear), names_from = var, values_from = c(val, shap)) %>%
  left_join(select(all_gage_info, site_no, order)) %>%
  left_join(select(connections_l, site_no, type, connection_id))

summary(all_gage_info$drainage_area[all_gage_info$order <= 3])
summary(all_gage_info$drainage_area[all_gage_info$order >= 4])

da_dist <- shaps %>%
  filter(var == 'drainage_area') %>%
  group_by(site_no) %>%
  summarise(da = mean(val)) %>%
  arrange(da) %>%
  mutate(pct = 1:nrow(.)/nrow(.))
ggplot(da_dist, aes(x = da)) +
  geom_histogram() +
  geom_vline(xintercept = quantile(da_dist$da, p = c(0.25,0.75)), lty = 'dashed') +
  xlab('Drainage Area [km2]') +
  ylab('Count')
ggsave('figures/si/soil_perm/hist.png',
       height = 1.25, width = 3, units = 'in', dpi = 1000)

ggplot(da_dist, aes(x = da, y = pct)) +
  geom_line() +
  geom_vline(xintercept = quantile(da_dist$da, p = c(0.25,0.75)), lty = 'dashed') +
  xlab('Soil Permeability [in/hr]') +
  ylab('Non-exceedance Probability')
ggsave('figures/si/soil_perm/cdf.png',
       height = 2.5, width = 2.5, units = 'in', dpi = 1000)

cut_points <- quantile(da_dist$da, p = c(0,0.5,1))

ggplot(filter(shaps_w), aes(x = val_developed, y = shap_drainage_area, color = factor(cut(val_drainage_area, cut_points)))) +
  geom_point(alpha = 0.25, size = 0.3) +
  geom_smooth(method = 'lm', se = F, size = 1) +
  xlab('Annual Precipitation [mm]') +
  ylab('D. Area-Flashiness Index Shapley')
  # scale_color_discrete(name = 'Soil Permeability\nQuartile', labels = c('1st', '2nd-3rd', '4th'))
ggsave('figures/si/soil_perm/precip_interaction.png',
       height = 2.5, width = 5, units = 'in', dpi = 1000)



# upstream-downstream pred trends -----------------------------------------
source('scripts/functions/var_names.R')

preds_sel <- c('precip_annual','developed', 'pet_annual','ag', 'swe_annual','forest')

pred_trends <- read_csv('data/gages/predictors/pred_trends_window1.csv') %>%
  select(site_no, var, sen)

connections <- filter(connections, ds_order >= 4)

cn_trends <- left_join(connections, rename(pred_trends, headwater_id = site_no, up = sen)) %>%
  left_join(rename(pred_trends, downstream_id = site_no, down = sen)) %>%
  filter(var %in% preds_sel) %>%
  mutate(var_name = factor(labelinator(var, pred_labels), levels = labelinator(preds_sel, pred_labels)))

cors <- cn_trends %>%
  group_by(var_name) %>%
  summarise(cor = cor(up,down, use = 'pairwise.complete', method = 'pearson'))

ggplot(filter(cn_trends, var %in% preds_sel), aes(x = up, y = down)) +
  geom_abline(slope = 1) +
  geom_point() +
  geom_text(data = cors, aes(label = paste0('r: ',round(cor, 3))),
            x = -Inf, y = Inf, hjust = -0.2, vjust = 2.5) +
  xlab('Upstream Trend') +
  ylab('Downstream Trend') +
  facet_wrap(vars(var_name), scales = 'free', ncol = 2)
ggsave('figures/si/connection_precip_lc_diffs.png',
       height = 150, width = 125, units = 'mm')

