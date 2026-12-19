library(tidyverse)

p_sigs <- function(p, date){
  dat <- data.frame(date, p) %>%
    mutate(year = year(date),
           month = month(date),
           season = case_when(
             month %in% 1:3 ~ 'winter',
             month %in% 4:6 ~ 'spring',
             month %in% 7:9 ~ 'summer',
             month %in% 10:12 ~ 'fall'
           )) %>%
    mutate(wet = p >= 1)
  
  ann_p <- dat %>%
    group_by(year) %>%
    summarise(ann_p = sum(p))
  
  winter_p <- dat %>%
    filter(season == 'winter') %>%
    group_by(year) %>%
    summarise(winter_p = sum(p))
  
  spring_p <- dat %>%
    filter(season == 'spring') %>%
    group_by(year) %>%
    summarise(spring_p = sum(p))
  
  summer_p <- dat %>%
    filter(season == 'summer') %>%
    group_by(year) %>%
    summarise(summer_p = sum(p))
  
  fall_p <- dat %>%
    filter(season == 'fall') %>%
    group_by(year) %>%
    summarise(fall_p = sum(p))
  
  n_wet <- dat %>%
    group_by(year) %>%
    summarise(n_wet = sum(wet))
  
  int_index <- dat %>%
    filter(wet) %>%
    group_by(year) %>%
    summarise(sii = mean(p))
  
  ssn_index <- dat %>%
    group_by(year, month) %>%
    summarise(p = sum(p)) %>%
    group_by(year) %>%
    mutate(annual_p = sum(p),
           index_component = abs(p-annual_p/12)) %>%
    summarise(ssn_index = sum(index_component)/sum(p))
  
  summer_cdd <- dat %>%
    filter(season == 'summer') %>%
    group_by(year) %>%
    mutate(run_id = consecutive_id(wet)) %>%
    filter(!wet) %>%
    group_by(year, run_id) %>%
    summarise(cdd = n()) %>%
    group_by(year) %>%
    summarise(cdd = max(cdd))
  
  n_1in <- dat %>%
    filter(p >= 25.4) %>%
    group_by(year) %>%
    summarise(n_1in = n())
  
  max_1d <- dat %>%
    group_by(year) %>%
    summarise(max_1d = max(p))
  
  max_5d <- dat %>%
    mutate(p5 = rollsum(p, 5, align = 'center', fill = NA)) %>%
    filter(!is.na(p5)) %>%
    group_by(year) %>%
    summarise(max_5d = max(p5))
  
  p99 <- quantile(dat$p, 0.99)
  
  n99 <- dat %>%
    filter(p >= p99) %>%
    group_by(year) %>%
    summarise(n99 = n())
  
  f99 <- dat %>%
    mutate(is_n99 = p >= p99) %>%
    group_by(year) %>%
    summarise(p_ann = sum(p),
              p_99 = sum(p[is_n99])) %>%
    mutate(f99 = p_99/p_ann) %>%
    select(year, f99)
  
  out <- list(ann_p, winter_p, spring_p, summer_p, fall_p, n_wet, int_index, ssn_index, summer_cdd, n_1in, max_1d, max_5d, n99, f99) %>%
    reduce(left_join, y = 'year')
  
  return(out)
}