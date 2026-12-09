library(tidyverse)
library(rvest)

url <- 'https://en.wikipedia.org/wiki/FIFA_World_Cup_records_and_statistics'
page <- read_html(url)
tables <- page %>% html_nodes('table')

tournaments <- tables[[1]] %>%
  html_table(header = FALSE, fill = TRUE) %>%
  slice(-1) %>%
  select(Year = 1, Hosts = 2) %>%
  mutate(
    Year = str_extract(Year, '\\d{4}') %>% as.numeric(),
    Hosts = str_remove_all(Hosts, '\\[.*?\\]') %>% str_trim()
  ) %>%
  filter(!is.na(Year), Year <= 2026) %>%
  group_by(Year) %>%
  slice(1) %>%
  ungroup()

goals <- tables[[12]] %>%
  html_table(header = FALSE, fill = TRUE) %>%
  slice(-1) %>%
  select(Year = 1, Goals = 3) %>%
  mutate(
    Year = str_extract(Year, '\\d{4}') %>% as.numeric(),
    Goals = str_remove_all(Goals, '\\[.*?\\]') %>%
      str_remove_all(',') %>%
      str_extract('\\d+') %>%
      as.numeric()
  ) %>%
  filter(!is.na(Year), Year <= 2026) %>%
  group_by(Year) %>%
  slice(1) %>%
  ungroup()

attendance <- tables[[17]] %>%
  html_table(header = FALSE, fill = TRUE) %>%
  slice(-1 * 1:2) %>%
  select(Year = 1, Matches = 2, Totalattendance = 3) %>%
  mutate(
    Year = str_extract(Year, '\\d{4}') %>% as.numeric(),
    Matches = str_remove_all(Matches, '\\[.*?\\]') %>%
      str_remove_all(',') %>%
      str_extract('\\d+') %>%
      as.numeric(),
    Totalattendance = str_remove_all(Totalattendance, '\\[.*?\\]') %>%
      str_remove_all(',') %>%
      str_extract('\\d+') %>%
      as.numeric()
  ) %>%
  filter(!is.na(Year), Year <= 2026) %>%
  group_by(Year) %>%
  slice(1) %>%
  ungroup()

World_Cup <- tournaments %>%
  inner_join(goals, by = 'Year') %>%
  inner_join(attendance, by = 'Year') %>%
  mutate(
    Averageattendance = Totalattendance / Matches,
    WorldCup = paste(Year, Hosts) %>% str_remove_all('\\s+')
  ) %>%
  select(WorldCup, Matches, Goals, Totalattendance, Averageattendance)

usethis::use_data(World_Cup, overwrite = TRUE)
