# "Week 1: the Washington Post's Fatal Force data. Your task is to join the shootings and agencies
# files, giving credit to every agency involved. Then find which agency type's body-camera share
# changed most from 2015–17 to 2022–24..."

library(tidyverse)

agencies <- read.csv("data/fatal-police-shootings-agencies.csv")
shootingData <- read.csv("data/fatal-police-shootings-data.csv")

# Pivots shooting data longer to allow analysis on events with multiple agencies.
shootingDataLonger <- shootingData %>%
  tidyr::separate_longer_delim(cols = agency_ids, delim = ";") %>%
  mutate(agency_ids = as.numeric(agency_ids))

joinedData <- shootingDataLonger %>%
  left_join(agencies, by = join_by(x$agency_ids == y$id))

joinedData$id %>% n_distinct()

agenciesCam <- joinedData %>%
  select(id, date, body_camera, type, name.y) %>%
  rename(agency_name = name.y) %>%
  mutate(
    body_camera = case_when(
      body_camera == "True" ~ TRUE,
      body_camera == "False" ~ FALSE
    ),
    type = replace_values(type, "" ~ "sheriff") # One joint sheriff's office lacks a code. Since it is comprised solely of sheriff's offices, I'm encoding it as a sheriff.
  ) %>%
  filter_out(if_any(everything(), is.na))

camPercent <- function(x, group, timeCol, dates) {
  if (length(dates) != 2) {
    stop("Invalid length of dates. Must have a start and end date")
  }

  t1 <- as.Date(dates[1])
  t2 <- as.Date(dates[2])

  x %>%
    filter(between(as.Date({{ timeCol }}), t1, t2)) %>%
    group_by({{ group }}) %>%
    summarize(averageBodCamUsage = mean(body_camera))
}

camRate15_17 <- camPercent(
  agenciesCam,
  type,
  date,
  c('2015-01-01', '2017-12-31')
)
camRate15_17

camRate22_24 <- camPercent(
  agenciesCam,
  type,
  date,
  c('2022-01-01', '2024-12-31')
)
camRate22_24

percentPointChanges <- camRate22_24 %>%
  left_join(camRate15_17, by = join_by(type), suffix = c('.22_24', '.15_17'))

percentPointChanges <- camRate22_24[, 2] - camRate15_17[, 2]

percentPointChanges$type <- camRate22_24$type
percentPointChanges <- percentPointChanges %>% select(type, averageBodCamUsage)
percentPointChanges
