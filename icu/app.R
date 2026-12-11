library(shiny)
library(tidyverse)
library(readr)
library(DBI)
library(bigrquery)
library(dbplyr)

# Global setup

source("connect.R")
cohort_path <- file.path(Sys.getenv("ICU_PRIVATE_DIR"), "mimic_icu_cohort.rds")
if (!nzchar(Sys.getenv("ICU_PRIVATE_DIR")) || !file.exists(cohort_path))
  stop("Build the cohort and set ICU_PRIVATE_DIR before launching the app.")
mimic_icu_cohort <- readr::read_rds(cohort_path)

# cohort explorer

demographic_vars <- c(
  "race", "insurance", "marital_status", "gender", "age_intime"
)

lab_vars <- c(
  "albumin", "creatinine", "potassium", "sodium", "chloride",
  "bicarbonate", "hematocrit", "wbc", "glucose"
)

vital_vars <- c(
  "heart_rate", "nbp_sys", "nbp_dia", "temp_f", "resp_rate"
)

icu_vars <- c(
  "first_careunit", "last_careunit", "admission_type",
  "admission_location", "discharge_location", "los", "los_long"
)

all_vars <- c(demographic_vars, icu_vars, lab_vars, vital_vars)

make_numeric_summary <- function(df, var) {
  tibble(
    statistic = c(
      "n", "missing", "mean", "sd", "median", "Q1", "Q3", "min", "max"
    ),
    value = c(
      sum(!is.na(df[[var]])),
      sum(is.na(df[[var]])),
      mean(df[[var]], na.rm = TRUE),
      sd(df[[var]], na.rm = TRUE),
      median(df[[var]], na.rm = TRUE),
      quantile(df[[var]], 0.25, na.rm = TRUE),
      quantile(df[[var]], 0.75, na.rm = TRUE),
      min(df[[var]], na.rm = TRUE),
      max(df[[var]], na.rm = TRUE)
    )
  )
}

make_categorical_summary <- function(df, var) {
  df |>
    count(.data[[var]], sort = TRUE, name = "n") |>
    mutate(percent = round(100 * n / sum(n), 1)) |>
    rename(level = 1)
}

format_datetime_cols <- function(df, cols) {
  cols_exist <- intersect(cols, names(df))

  df |>
    mutate(
      across(
        all_of(cols_exist),
        ~ ifelse(
          is.na(.x),
          NA_character_,
          format(.x, "%Y-%m-%d %H:%M:%S", tz = "UTC")
        )
      )
    )
}


# patient explorer


get_patient_data <- function(subject_id_input) {
  con_bq <- get_bq_connection()
  on.exit(DBI::dbDisconnect(con_bq), add = TRUE)

  patients_df <- tbl(con_bq, "patients") |>
    filter(subject_id == subject_id_input) |>
    collect()

  admissions_df <- tbl(con_bq, "admissions") |>
    filter(subject_id == subject_id_input) |>
    arrange(admittime) |>
    collect() |>
    mutate(
      admittime = as.POSIXct(admittime, tz = "UTC"),
      dischtime = as.POSIXct(dischtime, tz = "UTC"),
      deathtime = as.POSIXct(deathtime, tz = "UTC"),
      edregtime = as.POSIXct(edregtime, tz = "UTC"),
      edouttime = as.POSIXct(edouttime, tz = "UTC")
    )

  transfers_df <- tbl(con_bq, "transfers") |>
    filter(subject_id == subject_id_input) |>
    arrange(intime) |>
    collect() |>
    mutate(
      intime = as.POSIXct(intime, tz = "UTC"),
      outtime = as.POSIXct(outtime, tz = "UTC")
    )

  procedures_df <- tbl(con_bq, "procedures_icd") |>
    filter(subject_id == subject_id_input) |>
    left_join(
      tbl(con_bq, "d_icd_procedures"),
      by = c("icd_code", "icd_version")
    ) |>
    collect()

  diagnoses_df <- tbl(con_bq, "diagnoses_icd") |>
    filter(subject_id == subject_id_input) |>
    left_join(
      tbl(con_bq, "d_icd_diagnoses"),
      by = c("icd_code", "icd_version")
    ) |>
    collect()

  icustays_df <- tbl(con_bq, "icustays") |>
    filter(subject_id == subject_id_input) |>
    arrange(intime) |>
    collect() |>
    mutate(
      intime = as.POSIXct(intime, tz = "UTC"),
      outtime = as.POSIXct(outtime, tz = "UTC")
    )

  labevents_df <- tbl(con_bq, "labevents") |>
    filter(subject_id == subject_id_input) |>
    select(subject_id, charttime) |>
    collect()

  vital_itemids <- c(220045L, 220179L, 220180L, 223761L, 220210L)

  vitals_df <- tbl(con_bq, "chartevents") |>
    filter(
      subject_id == subject_id_input,
      itemid %in% vital_itemids,
      !is.na(storetime),
      !is.na(valuenum)
    ) |>
    select(subject_id, hadm_id, stay_id, itemid, storetime, valuenum) |>
    collect()

  list(
    patients = patients_df,
    admissions = admissions_df,
    transfers = transfers_df,
    procedures = procedures_df,
    diagnoses = diagnoses_df,
    icustays = icustays_df,
    labevents = labevents_df,
    vitals = vitals_df
  )
}

make_patient_title <- function(patient_data) {
  pt <- patient_data$patients
  adm <- patient_data$admissions

  if (nrow(pt) == 0) {
    return(list(title = "No patient record found.", subtitle = ""))
  }

  first_admit_time <- suppressWarnings(min(adm$admittime, na.rm = TRUE))
  first_admit_year <- lubridate::year(first_admit_time)

  age_first_admit <- pt$anchor_age[1] + (first_admit_year - pt$anchor_year[1])

  race_first <- if (nrow(adm) > 0 && "race" %in% names(adm)) {
    adm |>
      slice_min(admittime, with_ties = FALSE) |>
      pull(race)
  } else {
    NA_character_
  }

  title_txt <- sprintf(
    "subject_id %s | %s | age at first admit ≈ %s | %s",
    pt$subject_id[1], pt$gender[1], age_first_admit, race_first
  )

  dx_top3 <- patient_data$diagnoses |>
    count(long_title, sort = TRUE) |>
    filter(!is.na(long_title)) |>
    slice_head(n = 3) |>
    pull(long_title)

  subtitle_txt <- paste(dx_top3, collapse = "\n")

  list(title = title_txt, subtitle = subtitle_txt)
}

make_adt_plot <- function(patient_data) {
  title_info <- make_patient_title(patient_data)

  transfers_df <- patient_data$transfers |>
    mutate(
      careunit = coalesce(careunit, "Unknown")
    ) |>
    filter(!is.na(intime), !is.na(outtime)) |>
    mutate(
      is_icu = stringr::str_detect(
        stringr::str_to_upper(careunit),
        "ICU|CCU|MICU|SICU|TSICU|CSRU|NICU"
      ),
      y_type = factor("ADT", levels = c("Procedure", "Lab", "ADT"))
    )

  validate(
    need(nrow(transfers_df) > 0, "No transfer / ADT data available for this patient.")
  )

  labevents_df <- patient_data$labevents |>
    mutate(
      charttime = as.POSIXct(charttime, tz = "UTC")
    ) |>
    filter(!is.na(charttime)) |>
    mutate(
      y_type = factor("Lab", levels = c("Procedure", "Lab", "ADT"))
    )

  procedures_df <- patient_data$procedures |>
    mutate(
      chartdate = as.POSIXct(chartdate, tz = "UTC"),
      proc_name = coalesce(long_title, icd_code)
    ) |>
    filter(!is.na(chartdate)) |>
    count(proc_name, sort = TRUE) |>
    slice_head(n = 6) |>
    pull(proc_name) |>
    (\(top6) {
      patient_data$procedures |>
        mutate(
          chartdate = as.POSIXct(chartdate, tz = "UTC"),
          proc_name = coalesce(long_title, icd_code)
        ) |>
        filter(!is.na(chartdate), proc_name %in% top6) |>
        mutate(
          proc_name = forcats::fct_infreq(proc_name),
          y_type = factor("Procedure", levels = c("Procedure", "Lab", "ADT"))
        )
    })()

  proc_levels <- levels(procedures_df$proc_name)

  shape_vals <- setNames(
    c(16, 17, 15, 18, 8, 4)[seq_along(proc_levels)],
    proc_levels
  )

  ggplot() +
    geom_segment(
      data = transfers_df,
      aes(
        x = intime,
        xend = outtime,
        y = y_type,
        yend = y_type,
        color = careunit,
        linewidth = is_icu
      ),
      lineend = "butt"
    ) +
    geom_point(
      data = labevents_df,
      aes(x = charttime, y = y_type),
      shape = 3,
      alpha = 0.7
    ) +
    geom_point(
      data = procedures_df,
      aes(x = chartdate, y = y_type, shape = proc_name),
      size = 2,
      alpha = 0.9
    ) +
    scale_linewidth_manual(
      values = c(`FALSE` = 0.8, `TRUE` = 2)
    ) +
    scale_shape_manual(
      values = shape_vals,
      drop = FALSE,
      labels = function(x) stringr::str_wrap(x, width = 28)
    ) +
    labs(
      title = title_info$title,
      subtitle = title_info$subtitle,
      x = "Calendar time",
      y = NULL,
      color = "Care unit",
      shape = "Procedure (top 6)"
    ) +
    guides(
      linewidth = "none",
      color = guide_legend(nrow = 2, byrow = TRUE),
      shape = guide_legend(nrow = 2, byrow = TRUE)
    ) +
    theme_bw() +
    theme(
      legend.position = "bottom",
      legend.box = "vertical",
      legend.text = element_text(size = 9)
    )
}

make_vitals_plot <- function(patient_data) {
  vital_map <- tibble(
    itemid = c(220045L, 220179L, 220180L, 223761L, 220210L),
    abbr = c("HR", "NBPs", "NBPd", "Temp", "RR")
  )

  icu_sid <- patient_data$icustays |>
    select(subject_id, stay_id, intime, outtime) |>
    arrange(intime)

  vitals_sid <- patient_data$vitals |>
    mutate(
      charttime = as.POSIXct(storetime, tz = "UTC")
    ) |>
    filter(!is.na(charttime), !is.na(valuenum)) |>
    left_join(vital_map, by = "itemid") |>
    inner_join(icu_sid, by = c("subject_id", "stay_id")) |>
    filter(charttime >= intime, charttime <= outtime) |>
    mutate(
      abbr = factor(abbr, levels = c("HR", "NBPd", "NBPs", "RR", "Temp")),
      stay_id = factor(stay_id)
    )

  validate(
    need(nrow(vitals_sid) > 0, "No ICU vital data available for this patient.")
  )

  ggplot(vitals_sid, aes(x = charttime, y = valuenum)) +
    geom_line(aes(color = abbr), linewidth = 0.6) +
    geom_point(aes(color = abbr), size = 1.2) +
    facet_grid(abbr ~ stay_id, scales = "free_y") +
    labs(
      title = sprintf(
        "Patient %s ICU stays - Vitals",
        unique(vitals_sid$subject_id)[1]
      ),
      x = NULL,
      y = NULL,
      color = NULL
    ) +
    theme_bw() +
    theme(
      legend.position = "none",
      strip.background = element_rect(fill = "grey80"),
      strip.text = element_text(face = "bold")
    )
}


# UI

ui <- fluidPage(
  titlePanel("MIMIC-IV ICU Cohort Explorer"),

  tabsetPanel(
    tabPanel(
      "Cohort Explorer",
      sidebarLayout(
        sidebarPanel(
          h4("Explore cohort variables"),
          selectInput(
            "var_select",
            "Choose a variable",
            choices = all_vars,
            selected = "race"
          ),
          checkboxInput(
            "stratify_los_long",
            "Stratify by los_long",
            value = FALSE
          )
        ),
        mainPanel(
          h4("Graphical summary"),
          plotOutput("cohort_plot", height = "420px"),
          br(),
          h4("Numerical summary"),
          tableOutput("cohort_summary")
        )
      )
    ),

    tabPanel(
      "Patient Explorer",
      sidebarLayout(
        sidebarPanel(
          h4("Dynamic query from BigQuery"),
          numericInput(
            "subject_id",
            "Enter subject_id",
            value = NA_real_,
            min = 1,
            step = 1
          ),
          helpText("Changing subject_id may take about 20 seconds.")
        ),
        mainPanel(
          h4("ADT history"),
          plotOutput("adt_plot", height = "650px"),
          br(),
          h4("ICU stay vitals"),
          plotOutput("vitals_plot", height = "700px"),
          br(),
          h4("Admissions table"),
          tableOutput("admissions_table"),
          br(),
          h4("ICU stays table"),
          tableOutput("icustays_table"),
          br(),
          h4("Transfers table"),
          tableOutput("transfers_table")
        )
      )
    )
  )
)

# Server

server <- function(input, output, session) {

  output$cohort_plot <- renderPlot({
    v <- input$var_select

    validate(
      need(v %in% names(mimic_icu_cohort), "Selected variable not found.")
    )

    df <- mimic_icu_cohort

    if (isTRUE(input$stratify_los_long)) {
      if (is.numeric(df[[v]])) {
        ggplot(df, aes(x = .data[[v]], fill = los_long)) +
          geom_histogram(bins = 30, alpha = 0.6, position = "identity") +
          theme_bw() +
          labs(
            x = v,
            y = "Count",
            fill = "los_long"
          )
      } else {
        ggplot(df, aes(x = .data[[v]], fill = los_long)) +
          geom_bar(position = "dodge") +
          theme_bw() +
          labs(
            x = v,
            y = "Count",
            fill = "los_long"
          ) +
          theme(axis.text.x = element_text(angle = 45, hjust = 1))
      }
    } else {
      if (is.numeric(df[[v]])) {
        ggplot(df, aes(x = .data[[v]])) +
          geom_histogram(bins = 30) +
          theme_bw() +
          labs(x = v, y = "Count")
      } else {
        ggplot(df, aes(x = .data[[v]])) +
          geom_bar() +
          theme_bw() +
          labs(x = v, y = "Count") +
          theme(axis.text.x = element_text(angle = 45, hjust = 1))
      }
    }
  })

  output$cohort_summary <- renderTable({
    v <- input$var_select

    validate(
      need(v %in% names(mimic_icu_cohort), "Selected variable not found.")
    )

    if (is.numeric(mimic_icu_cohort[[v]])) {
      make_numeric_summary(mimic_icu_cohort, v)
    } else {
      make_categorical_summary(mimic_icu_cohort, v)
    }
  })

  patient_data <- reactive({
    sid <- as.integer(input$subject_id)

    validate(
      need(!is.na(sid), "Please enter a valid integer subject_id.")
    )

    tryCatch(
      get_patient_data(sid),
      error = function(e) {
        showNotification(
          paste("Query failed:", e$message),
          type = "error",
          duration = 8
        )
        NULL
      }
    )
  })

  output$adt_plot <- renderPlot({
    req(patient_data())
    make_adt_plot(patient_data())
  })

  output$vitals_plot <- renderPlot({
    req(patient_data())
    make_vitals_plot(patient_data())
  })

  output$admissions_table <- renderTable({
    req(patient_data())

    format_datetime_cols(
      patient_data()$admissions,
      c("admittime", "dischtime", "deathtime", "edregtime", "edouttime")
    )
  })

  output$icustays_table <- renderTable({
    req(patient_data())

    format_datetime_cols(
      patient_data()$icustays,
      c("intime", "outtime")
    )
  })

  output$transfers_table <- renderTable({
    req(patient_data())

    format_datetime_cols(
      patient_data()$transfers,
      c("intime", "outtime")
    )
  })
}

shinyApp(ui = ui, server = server)