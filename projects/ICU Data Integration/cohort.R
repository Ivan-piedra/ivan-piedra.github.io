# Adult ICU cohort · adapted from our UCLA 203B team’s BigQuery workflow
library(tidyverse)
library(dbplyr)
library(bigrquery)
library(DBI)
library(lubridate)
source("connect.R")
output <- Sys.getenv("ICU_PRIVATE_DIR")
if (!nzchar(output) || !dir.exists(output)) stop("Set ICU_PRIVATE_DIR to a private directory")
con_bq <- get_bq_connection()
build <- function(con_bq) {
  icustays_tble <- tbl(con_bq, "icustays")
  admissions_tble <- tbl(con_bq, "admissions")
  patients_tble <- tbl(con_bq, "patients")

  labevents_tble <- tbl(con_bq, "labevents") |>
    inner_join(
      icustays_tble |>
        select(subject_id, hadm_id, stay_id, intime),
      by = c("subject_id", "hadm_id")
    ) |>
    filter(
      itemid %in% c(
        50862L, 50912L, 50971L, 50983L, 50902L,
        50882L, 51221L, 51301L, 50931L
      ),
      !is.na(storetime),
      !is.na(valuenum),
      storetime <= intime
    ) |>
    group_by(subject_id, hadm_id, stay_id, itemid) |>
    slice_max(order_by = storetime, n = 1, with_ties = FALSE) |>
    ungroup() |>
    group_by(subject_id, hadm_id, stay_id) |>
    summarise(
      albumin = max(
        if_else(itemid == 50862L, valuenum, NA_real_), 
        na.rm = TRUE
      ),
      creatinine = max(
        if_else(itemid == 50912L, valuenum, NA_real_), 
        na.rm = TRUE
      ),
      potassium = max(
        if_else(itemid == 50971L, valuenum, NA_real_), 
        na.rm = TRUE
      ),
      sodium = max(
        if_else(itemid == 50983L, valuenum, NA_real_), 
        na.rm = TRUE
      ),
      chloride = max(
        if_else(itemid == 50902L, valuenum, NA_real_), 
        na.rm = TRUE
      ),
      bicarbonate = max(
        if_else(itemid == 50882L, valuenum, NA_real_), 
        na.rm = TRUE
      ),
      hematocrit = max(
        if_else(itemid == 51221L, valuenum, NA_real_), 
        na.rm = TRUE
      ),
      wbc = max(
        if_else(itemid == 51301L, valuenum, NA_real_), 
        na.rm = TRUE
      ),
      glucose = max(
        if_else(itemid == 50931L, valuenum, NA_real_), 
        na.rm = TRUE
      ),
      .groups = "drop"
    )

  chartevents_tble <- tbl(con_bq, "chartevents") |>
    inner_join(
      icustays_tble |>
        select(subject_id, hadm_id, stay_id, intime, outtime),
      by = c("subject_id", "hadm_id", "stay_id")
    ) |>
    filter(
      itemid %in% c(220045L, 220179L, 220180L, 223761L, 220210L),
      !is.na(storetime),
      !is.na(valuenum),
      storetime >= intime,
      storetime <= outtime
    ) |>
    group_by(subject_id, hadm_id, stay_id, itemid, storetime) |>
    summarise(
      valuenum = mean(valuenum, na.rm = TRUE),
      .groups = "drop"
    ) |>
    group_by(subject_id, hadm_id, stay_id, itemid) |>
    slice_min(order_by = storetime, n = 1, with_ties = FALSE) |>
    ungroup() |>
    group_by(subject_id, hadm_id, stay_id) |>
    summarise(
      heart_rate = max(
        if_else(itemid == 220045L, valuenum, NA_real_), 
        na.rm = TRUE
      ),
      nbp_sys = max(
        if_else(itemid == 220179L, valuenum, NA_real_), 
        na.rm = TRUE
      ),
      nbp_dia = max(
        if_else(itemid == 220180L, valuenum, NA_real_), 
        na.rm = TRUE
      ),
      temp_f = max(
        if_else(itemid == 223761L, valuenum, NA_real_), 
        na.rm = TRUE
      ),
      resp_rate = max(
        if_else(itemid == 220210L, valuenum, NA_real_), 
        na.rm = TRUE
      ),
      .groups = "drop"
    )

  mimic_icu_cohort <- icustays_tble |>
    left_join(
      admissions_tble,
      by = c("subject_id", "hadm_id")
    ) |>
    left_join(
      patients_tble,
      by = "subject_id"
    ) |>
    mutate(
      age_intime = anchor_age + lubridate::year(intime) - anchor_year
    ) |>
    filter(!is.na(age_intime), age_intime >= 18) |>
    left_join(
      labevents_tble,
      by = c("subject_id", "hadm_id", "stay_id")
    ) |>
    left_join(
      chartevents_tble,
      by = c("subject_id", "hadm_id", "stay_id")
    ) |>
    collect() |>
    arrange(subject_id, hadm_id, stay_id)

  mimic_icu_cohort <- mimic_icu_cohort |>
    mutate(
      first_careunit = forcats::fct_lump_n(first_careunit, n = 4),
      last_careunit = forcats::fct_lump_n(last_careunit, n = 4),
      admission_type = forcats::fct_lump_n(admission_type, n = 4),
      admission_location = forcats::fct_lump_n(admission_location, n = 4),
      discharge_location = forcats::fct_lump_n(discharge_location, n = 4),
      race = forcats::fct_collapse(
        race,
        ASIAN = c("ASIAN", "ASIAN - ASIAN INDIAN", "ASIAN - CHINESE",
                  "ASIAN - KOREAN", "ASIAN - SOUTH EAST ASIAN"),
        BLACK = c("BLACK/AFRICAN", "BLACK/AFRICAN AMERICAN",
                  "BLACK/CAPE VERDEAN", "BLACK/CARIBBEAN ISLAND"),
        HISPANIC = c("HISPANIC OR LATINO", 
                     "HISPANIC/LATINO - CENTRAL AMERICAN",
                     "HISPANIC/LATINO - COLUMBIAN", 
                     "HISPANIC/LATINO - CUBAN",
                     "HISPANIC/LATINO - DOMINICAN", 
                     "HISPANIC/LATINO - GUATEMALAN",
                     "HISPANIC/LATINO - HONDURAN", 
                     "HISPANIC/LATINO - MEXICAN",
                     "HISPANIC/LATINO - PUERTO RICAN", 
                     "HISPANIC/LATINO - SALVADORAN"),
        WHITE = c("WHITE", "WHITE - BRAZILIAN", 
                  "WHITE - EASTERN EUROPEAN",
                  "WHITE - OTHER EUROPEAN", 
                  "WHITE - RUSSIAN"
        ),
        Other = c(
          "AMERICAN INDIAN/ALASKA NATIVE",
          "MULTIPLE RACE/ETHNICITY",
          "NATIVE HAWAIIAN OR OTHER PACIFIC ISLANDER",
          "OTHER",
          "PATIENT DECLINED TO ANSWER",
          "PORTUGUESE",
          "SOUTH AMERICAN",
          "UNABLE TO OBTAIN",
          "UNKNOWN"
        )
      ),
      los_long = los >= 2
    )

  stopifnot(!anyDuplicated(mimic_icu_cohort$stay_id))
  mimic_icu_cohort
}
cohort <- tryCatch(build(con_bq), finally = DBI::dbDisconnect(con_bq))
readr::write_rds(cohort, file.path(output, "mimic_icu_cohort.rds"), compress = "gz")
