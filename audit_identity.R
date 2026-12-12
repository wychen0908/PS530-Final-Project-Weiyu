suppressPackageStartupMessages({library(readr); library(dplyr)})
raw_identity <- read_csv('data/fdi_markets_2003_2020.csv',
  col_select=c(Year,`Source country`,`Investing company`,`Parent company`,Activity),
  col_types=cols(.default=col_character()),show_col_types=FALSE)
identity_base <- raw_identity %>%
  filter(as.integer(Year) %in% 2014:2019,
    `Source country` %in% c('China','Japan','South Korea'),
    Activity %in% c('Manufacturing','Research & Development','Sales, Marketing & Support')) %>%
  mutate(period=as.integer(Year)>=2017)
identity_counts <- bind_rows(lapply(c('Investing company','Parent company'),function(key){
  eligible_ids <- identity_base %>%
    group_by(across(all_of(c('Source country',key)))) %>%
    summarise(periods=n_distinct(period),.groups='drop') %>% filter(periods==2)
  identity_base %>% semi_join(eligible_ids,by=c('Source country',key)) %>%
    count(`Source country`,name='projects') %>% mutate(identifier=key)
}))
write_csv(identity_counts,'output/identity_counts.csv')
stopifnot(sum(identity_counts$projects[identity_counts$identifier=='Investing company'])==2570,
          sum(identity_counts$projects[identity_counts$identifier=='Parent company'])==4518)
