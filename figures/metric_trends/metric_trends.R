# libraries and data ------------------------------------------------------
library(tidyverse)
library(sfdep)
source('./scripts/functions/utilities.R')
source('./scripts/functions/load_states.R')
source('scripts/functions/var_names.R')
source('scripts/functions/load_gages.R')
source('scripts/functions/site_sets.R')
# source('./scripts/Theme+Settings.R')

trends <- read_csv(paste0('./data/gages/metrics/trends/metrics_trends_window1.csv'))

sites_sel <- all_gage_info$site_no[all_gage_info$order <= 3]
sites_sel <- site_sets[['hw']]
site_label <- 'hw'

metrics_sel <- c('Q_mean', 'Q5', 'Q95', 'TotalRR', 
                 'Q_frequency_high_2', 'Q_frequency_noflow',
                 'Q_totalduration_high_2', 'Q_totalduration_noflow',
                 'HFD_mean', 'HFI_mean', 'peakQ_timing', 
                 'BFI', 'FlashinessIndex', 'FDC_slope',
                 'BaseflowRecessionK', 'Recession_a_Seasonality')
metrics_sel <- c('Q95', 'Q5', 'HFD_mean', 'FlashinessIndex')
metrics_labels <- labelinator(metrics_sel, metric_labels)

plot_dat <- filter(trends, site_no %in% sites_sel, var %in% metrics_sel) %>%
  mutate(var = factor(var, levels = rev(metrics_sel), labels = labelinator(rev(metrics_sel), metric_labels)),
         sig = factor(sig_ar2a, levels = c('none', 'pos', 'neg'))) %>%
  filter(!is.na(sig), !is.na(sen)) %>% 
  left_join(select(all_gage_info, site_no, lat, lon)) %>%
  st_as_sf(., coords = c('lon', 'lat'))
st_crs(plot_dat) <- 4326
plot_dat <- st_transform(plot_dat, 5070)

percents <- st_drop_geometry(plot_dat) %>%
  group_by(var) %>%
  summarise(n = n(),
            pos = sum(sig == 'pos')/n,
            neg = sum(sig == 'neg')/n,
            total = pos+neg) %>%
  mutate(across(c(pos, neg, total), ~round(.x, 2)))

n_sigs <- st_drop_geometry(plot_dat) %>% 
  filter(var %in% c('Q95', 'Q5', 'Half Flow Date', 'Flashiness Index')) %>%
  group_by(site_no) %>%
  summarise(n_sig = sum(sig != 'none')) %>%
  group_by(n_sig) %>%
  summarise(n= n())
ggplot(n_sigs, aes(x = n_sig, y = n)) +
  geom_col()

trends_w <- pivot_wider(trends, id_cols = site_no, names_from = var, values_from = tau) 
cor(trends_w$Q95, trends_w$Q5, use = 'pairwise.complete', method = 'spearman')

plot_dat %>%
  group_by(var) %>%
  summarise(trend = mean(abs(tau)))

metrics <- read_csv(paste0('./data/gages/metrics/merged/metrics_window1.csv')) %>%
  filter(site_no %in% sites_sel) %>%
  select(c(site_no, wateryear, all_of(metrics_sel)))
metrics %>%
  summarise(across(all_of(metrics_sel), ~mean(.x, na.rm = T)))
# maps --------------------------------------------------------------

for(m in metrics_sel){
  plot_dat_m <- filter(plot_dat, var == labelinator(m, metric_labels)) %>%
    arrange(abs(tau))
  scale_lims <- st_drop_geometry(plot_dat) %>%
    filter(var %in% c('Q95', 'Q5', 'Half Flow Date', 'Flashiness Index')) %>%
    group_by(var) %>%
    summarise(lim1 = quantile(tau, 0.01),
              lim2 = quantile(tau, 0.99))
  
  ggplot() +
    geom_sf(data = huc2s) +
    geom_sf(data = plot_dat_m,
            aes(color = tau, shape = sig != 'none'),
            fill = NA, size = 1.4) +
    scale_x_continuous(breaks = NULL) +
    scale_y_continuous(breaks = NULL) +
    scale_color_gradient2(limits = c(min(scale_lims$lim1), max(scale_lims$lim2)), #quantile(plot_dat_m$tau, c(0.01,0.99)
                          oob = scales::squish,
                          # high = 'blue',
                          high = "#4575b4",
                          mid = "#ffffcf",
                          low = "#d73027",
                          # low = 'red',
                          name = 'Kendall\'s \u03c4',
                          guide = NULL) +
    scale_shape_manual(limits = c(T,F), values = c(19,21), guide = NULL) +
    labs(title = labelinator(m, metric_labels)) +
    # labs(title = paste0(letters[which(metrics_sel == m)],'. ', labelinator(m, metric_labels))) +
    theme(text = element_text(size = 14),
          panel.border = element_blank(),
          legend.position = 'right',
          legend.box.spacing = unit(-2,'mm'),
          legend.key.height = unit(7, 'mm'),
          legend.key.width = unit(3, 'mm'))
    
  # ggsave(paste0('figures/metric_trends/maps/',m,'_',site_label,'.png'),
  #        width = 76, height = 52.5, units = 'mm',
  #        dpi = 1000)
  ggsave(paste0('figures/metric_trends/maps/',m,'_',site_label,'.png'),
         width = 4.5, height = 3, units = 'in',
         dpi = 1000)
}

ggplot() +
  geom_sf(data = plot_dat_m,
          aes(color = tau),
          fill = NA, size = 1) +
  scale_x_continuous(breaks = NULL) +
  scale_y_continuous(breaks = NULL) +
  scale_color_gradient2(limits = c(min(scale_lims$lim1), max(scale_lims$lim2)),
                        oob = scales::squish,
                        # high = 'blue',
                        high = "#4575b4",
                        mid = "#ffffcf",
                        low = "#d73027",
                        # low = 'red',
                        name = 'Mann-\nKendall \u03c4') +
  theme(text = element_text(size = 14),
        panel.border = element_blank(),
        legend.position = 'right',
        legend.box.spacing = unit(-2,'mm'),
        legend.key.height = unit(12, 'mm'),
        legend.key.width = unit(3, 'mm'))
ggsave(paste0('figures/metric_trends/maps/legend.png'),
       width = 14, height = 70, units = 'mm',
       dpi = 1000)
ggsave(paste0('figures/metric_trends/maps/legend.png'),
       width = 1, height = 5, units = 'in',
       dpi = 1000)

# plot hist ---------------------------------------------------------------
for(m in metrics_sel){
  plot_dat_m <- filter(plot_dat, var == labelinator(m, metric_labels))
  
  
  p <- ggplot(plot_dat_m, aes(x = sen, fill = sig)) +
    geom_histogram(color = 'black',
                   bins = 30,
                   boundary = 0,
                   linewidth = 0.15) +
    scale_fill_manual(limits = c('neg','none','pos'),
                      values = c('#d73027', 'grey90', '#4575b4'),
                      labels = c('Negative', 'None', 'Positive'),
                      name = 'Trend sig.') +
    xlim(quantile(plot_dat_m$sen, c(0.01,0.99))) +
    geom_vline(xintercept = 0, linewidth = 0.5) +
    xlab('Sen\'s Slope') +
    ylab('Count') +
    theme(panel.border = element_blank(),
          axis.line = element_line(color = 'black', linewidth = 0.25),
          legend.position = 'bottom',
          legend.box.spacing = unit(0.5,'mm'),
          legend.key.size = unit(2,'mm'))
  p
  ggsave(paste0('figures/metric_trends/hists/',m,'_',site_label,'.png'),
         plot = p,
         width = 70, height = 50, units = 'mm',
         dpi = 600)
}



# mini inset hists --------------------------------------------------------
for(m in metrics_sel){
  plot_dat_m <- filter(plot_dat, var == labelinator(m, metric_labels))
  break_extreme <- unname(round(quantile(abs(plot_dat_m$sen), 0.95),3))
  break_vals <- c(-1*break_extreme, 0, break_extreme)
  
  units <- case_when(
    m %in% c('Q95', 'Q5') ~ 'mm',
    m == 'HFD_mean' ~ 'days',
    m == 'FlashinessIndex' ~ '-'
  )

  ggplot(plot_dat_m, aes(x = sen, fill = sig)) +
    geom_histogram(color = 'black',
                   bins = 20,
                   boundary = 0,
                   linewidth = 0.15) +
    scale_fill_manual(values = c('grey90', '#4575b4', '#d73027'),
                      name = 'Trend Sig.', guide = NULL) +
    scale_y_continuous(breaks = c(0,50,100)) +
    scale_x_continuous(breaks = break_vals, limits = quantile(plot_dat_m$sen, c(0.01,0.99))) + #ifelse(m %in% c('Q5', 'FlashinessIndex'), 4, 5),
    geom_vline(xintercept = 0, linewidth = 0.5) +
    xlab('Theil-Sen Slope') +
    ylab(NULL) +
    theme(panel.border = element_blank(),
          axis.line = element_line(color = 'black', linewidth = 0.25),
          axis.text = element_text(size = rel(0.8)),
          axis.title = element_text(size = rel(0.9)))

  ggsave(paste0('figures/metric_trends/hists_mini/',m,'_',site_label,'.png'),
         width = 30, height = 18, units = 'mm', dpi = 1000)
}



# morans i ----------------------------------------------------------------

#calc morans i for different parameters
get_i <- function(x, nb_method, wt_method, k, a, t){
  if(nb_method == 'dist_band') nb <- st_dist_band(x$geometry)
  if(nb_method == 'knn') nb <- st_knn(x, k=k)
  if(wt_method == 'kern') nb <- include_self(nb)
  if(wt_method == 'kern') wt <- st_kernel_weights(nb, x$geometry, kernel = 'gaussian', threshold = t)
  if(wt_method == 'inv') wt <- st_inverse_distance(nb, x$geometry, alpha = a)
  moran <- global_moran(x$tau, nb, wt)[['I']]
  return(moran)
}

run_i <- function(dat, settings){
  for(m in 1:nrow(settings)){
    settings$i[m] <- get_i(filter(dat, var == settings$v[m]),
                     nb_method = settings$nb_method[m],
                     wt_method = settings$wt_method[m],
                     k = settings$k[m], 
                     a = settings$a[m],
                     t = settings$t[m])
  }
  return(settings)
}

kern_settings <- expand.grid(v = unique(plot_dat$var),
                  nb_method = c('dist_band'),
                  wt_method = c('kern'),
                  k = 1,
                  a = 1,
                  t = seq(10, 500, by = 10)*1000
                  )
kern_is <- run_i(plot_dat, kern_settings)


inv_settings <- expand.grid(v = unique(plot_dat$var),
                       nb_method = c('dist_band'),
                       wt_method = c('inv'),
                       k = 1,
                       a = seq(1,2, by = 0.02),
                       t = 1
                       )
inv_is <- run_i(plot_dat, inv_settings)


ggplot(kern_is, aes(x = t/1000, y = i, color = v)) +
  geom_vline(xintercept = 50, lty = 'dashed', color = 'grey30') +
  geom_line() +
  # geom_hline(data = filter(inv_is, a == 1.0), aes(yintercept = i, color = v), alpha = 0.5, lty = 'dashed') +
  xlab('Kernel bandwith [km]') +
  ylab('Global Moran\'s I') +
  scale_color_discrete(name = NULL, limits = c('Half Flow Date', 'Q95', 'Q5', 'Flashiness Index')) +
  ggtitle('Moran\'s I by Guassian kernel bandwidth')
ggsave(paste0('figures/SI/morans_gaussian_sens.png'),
       height = 2.25, width = 3, units = 'in')
 
ggplot(inv_is, aes(x = a, y = i, color = v)) +
  geom_line()


#show weight distribution
asdf <- filter(plot_dat, var == 'Q5')
# nb <- st_knn(asdf, k = 10)
nb <- st_dist_band(asdf$geometry)
nb <- include_self(nb)
dists <- unlist(st_nb_dists(asdf, nb))
wts_1 <- unlist(st_inverse_distance(nb, asdf$geometry, alpha = 1))
wts_15 <- unlist(st_inverse_distance(nb, asdf$geometry, alpha = 1.5))
wts_2 <- unlist(st_inverse_distance(nb, asdf$geometry, alpha = 2))
wts_kern <- unlist(st_kernel_weights(nb, asdf$geometry, kernel = 'gaussian', threshold = 50000))

comp <- data.frame(dists, wts_1, wts_15, wts_2, wts_kern) %>%
  mutate(across(c(wts_1, wts_2, wts_15, wts_kern), ~.x/sum(.x))) %>%
  pivot_longer(!dists, names_to = 'var', values_to = 'wt')

#cumulative weight distribution by distance
comp_arr_dist <- arrange(comp, dists) %>%
  mutate(wt_sum = cumsum(wt),
         wt_rank = rank(wt_sum),
         .by = var)

ggplot(filter(comp_arr_dist, var %in% c('wts_1', 'wts_kern')), aes(x = dists/1000, y= wt_sum, color = var)) +
  geom_line() +
  xlab('Distance [km]') +
  ylab('Cumulative Weight') +
  scale_color_discrete(name = 'Weighting Scheme', labels = c('Inverse distance', 'Gaussian kernel\n(50-km bw)')) +
  ggtitle('Weighting scheme cumulative weight by distance')
ggsave('figures/SI/morans_weighting.png',
       height = 2.25, width = 3, units = 'in')

#cumulative weight distribution by weight rank
comp_arr_rank <- arrange(comp, desc(wt)) %>%
  mutate(wt_sum = cumsum(wt),
         wt_rank = rank(wt_sum),
         .by = var)

ggplot(comp_arr_rank, aes(x = wt_rank/2, y = wt_sum, color = var)) +
  geom_line()
