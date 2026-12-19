
#CO '06712000' 2016
#IN '05536255'
#Konza '06879650'
site_no <- '06712000'
year <- 2016

dat <- read_csv(paste0('data/gages/q/',site_no,'.csv')) %>%
  filter(wateryear %in% year)
metrics <- read_csv(paste0('data/gages/metrics/loose/window_1/',site_no,'.csv')) %>%
  filter(wateryear %in% year)

q_width = 0.7
sig_width = 1.5
ggplot(dat, aes(x = date, y = q_norm)) +
  geom_line(linewidth = q_width) +
  geom_hline(yintercept = metrics$Q5, lty = 'dashed', color = 'firebrick',
             linewidth = sig_width) +
  geom_hline(yintercept = metrics$Q95, lty = 'dashed', color = 'steelblue',
             linewidth = sig_width) +
  geom_vline(xintercept = dat$date[1]+metrics$HFD_mean, lty = 'dashed', color = 'forestgreen',
             linewidth = sig_width) +
  scale_x_date(name = NULL, date_labels = '%b') +
  ylab('Q [mm]') +
  theme(text = element_text(size = 16))
ggsave('figures/example_timeseries/annual_sigs.png',
       height = 2.5, width = 5, units = 'in')  



# connection ts -----------------------------------------------------------
metric_sel <- 'Q95'
connection_sel <- 118

sites_sel <- c(connections$headwater_id[connections$connection_id == connection_sel],
               connections$downstream_id[connections$connection_id == connection_sel])

metrics <- read_csv(paste0('data/gages/metrics/merged/metrics_window1.csv')) %>%
  filter(site_no %in% sites_sel) %>%
  select(site_no, wateryear, all_of(metric_sel)) %>%
  rename(var = 3)
trends <- read_csv(paste0('data/gages/metrics/trends/metrics_trends_window1.csv')) %>%
  filter(site_no %in% sites_sel,
         var == metric_sel)

ggplot(metrics, aes(x = wateryear, y = var, color = site_no)) +
  geom_line(alpha = 0.5, linewidth = 0.8) +
  geom_abline(data = trends, aes(slope = sen, intercept = int, color = site_no), linewidth = 1, linetype = 'dashed') +
  scale_color_manual(values = c('firebrick', 'steelblue'), labels = c('Upstream', 'Downstream'),
                     name = NULL) +
  ylab('Q95 [mm]') +
  xlab(NULL) +
  theme(text = element_text(size = 16),
        legend.position = 'top')
ggsave('figures/example_timeseries/connection_ex.png',
       height = 3, width = 4.5, units = 'in') 



diff <- pivot_wider(metrics, id_cols = wateryear, names_from = site_no, values_from = var) %>%
  rename(up = 2, down = 3) %>%
  mutate(diff = up-down)
diff_trend <- trendinator(diff$diff) %>%
  mutate(int = median(diff$diff, na.rm = T)-(sen*median(diff$wateryear, na.rm = T)))

ggplot(diff, aes(x = wateryear, y = diff)) +
  geom_line(alpha = 0.66) +
  geom_abline(data = diff_trend, aes(slope = sen, intercept = int)) +
  ylab('Difference') +
  xlab(NULL) +
  theme(text = element_text(size = 16))
