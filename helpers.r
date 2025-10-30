library(tidyverse)
library(lubridate)

obs_recommend <- function(p_vec, Kmax = 2L, buffer = 0.5){
  EA <- sum(p_vec, na.rm = TRUE)
  k  <- round(EA - buffer)
  k  <- max(0L, min(as.integer(Kmax), as.integer(k)))
  k
}

add_slot_keys <- function(df){
  df %>%
    mutate(
      appt_day  = as_date(appt_time),
      appt_hour = hour(appt_time),
      dow       = wday(appt_time, label = TRUE, week_start = 1)
    )
}

weekify <- function(df, start_date){
  start_date <- as_date(start_date)
  end_date   <- start_date + days(6)
  df %>% filter(as_date(appt_time) >= start_date,
                as_date(appt_time) <= end_date)
}

load_model <- function(model_path = "model_artifact.rds",
                       thr_path   = "threshold.rds"){
  list(
    model = readRDS(model_path),
    thr   = readRDS(thr_path)
  )
}

