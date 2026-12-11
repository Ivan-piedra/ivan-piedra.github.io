library(shiny)
library(tidyverse)
library(DT)
library(plotly)
library(yardstick)
library(scales)

`%||%` <- function(x, y) {
    if (is.null(x)) y else x
}

find_data_dir <- function() {
  dest <- Sys.getenv("AKI_PRIVATE_DIR")
  if (!nzchar(dest) || !dir.exists(dest)) stop("Set AKI_PRIVATE_DIR before starting the app.")
  dest
}

read_rds_if_exists <- function(path) {
    if (file.exists(path)) readRDS(path) else NULL
}

pick_first <- function(data, candidates) {
    if (is.null(data)) return(NULL)
    out <- candidates[candidates %in% names(data)][1]
    if (length(out) == 0 || is.na(out)) return(NULL)
    out
}

safe_label <- function(x, fallback = "N/A") {
    if (is.null(x) || length(x) == 0 || all(is.na(x))) return(fallback)
    as.character(x[[1]])
}

to_aki_display <- function(x) {
    dplyr::case_when(
        x %in% c(1, "1", "yes", "Yes", "YES", TRUE) ~ "AKI",
        x %in% c(0, "0", "no", "No", "NO", FALSE) ~ "No AKI",
        TRUE ~ as.character(x)
    )
}

to_yes_no <- function(x) {
    dplyr::case_when(
        x %in% c(1, "1", "yes", "Yes", "YES", TRUE, "AKI") ~ "yes",
        x %in% c(0, "0", "no", "No", "NO", FALSE, "No AKI") ~ "no",
        TRUE ~ as.character(x)
    )
}

make_info_box <- function(title, value, color = "#f8f9fa") {
    div(
        style = paste(
            "background:", color, ";",
            "border-radius: 10px;",
            "padding: 16px;",
            "margin-bottom: 12px;",
            "border: 1px solid #dee2e6;"
        ),
        div(style = "font-size: 14px; color: #555;", title),
        div(style = "font-size: 24px; font-weight: 700;", value)
    )
}

data_dir <- find_data_dir()

cohort_flow <- read_rds_if_exists(file.path(data_dir, "cohort_flow.rds"))
cohort <- read_rds_if_exists(file.path(data_dir, "mimic_icu_cohort.rds"))
model_performance <- read_rds_if_exists(file.path(data_dir, "model_performance.rds"))
model_predictions <- read_rds_if_exists(file.path(data_dir, "model_predictions.rds"))
variable_importance <- read_rds_if_exists(file.path(data_dir, "variable_importance.rds"))
calibration_data <- read_rds_if_exists(file.path(data_dir, "calibration_data.rds"))
patient_trajectory <- read_rds_if_exists(file.path(data_dir, "patient_trajectory.rds"))

if (is.null(cohort)) {
    stop("Missing required file: mimic_icu_cohort.rds")
}

cohort <- tibble::as_tibble(cohort)
if (!is.null(cohort_flow)) cohort_flow <- tibble::as_tibble(cohort_flow)
if (!is.null(model_performance)) model_performance <- tibble::as_tibble(model_performance)
if (!is.null(model_predictions)) model_predictions <- tibble::as_tibble(model_predictions)
if (!is.null(variable_importance)) variable_importance <- tibble::as_tibble(variable_importance)
if (!is.null(calibration_data)) calibration_data <- tibble::as_tibble(calibration_data)
if (!is.null(patient_trajectory)) patient_trajectory <- tibble::as_tibble(patient_trajectory)

# identify columns
cohort_stay_col <- pick_first(cohort, c("stay_id", "icustay_id"))
subject_col <- pick_first(cohort, c("subject_id", "patient_id"))
aki_col <- pick_first(cohort, c("aki_24_72", "aki_label", "aki", "outcome"))
age_col <- pick_first(cohort, c("age_icu", "age", "age_at_intime"))
gender_col <- pick_first(cohort, c("gender", "sex"))
careunit_col <- pick_first(cohort, c("first_careunit", "careunit", "first_wardid"))
race_col <- pick_first(cohort, c("race"))
insurance_col <- pick_first(cohort, c("insurance"))
marital_col <- pick_first(cohort, c("marital_status"))

pred_prob_col <- if (!is.null(model_predictions)) {
    pick_first(model_predictions, c(".pred_yes", "pred", "pred_prob", "prob", "risk"))
} else {
    NULL
}

pred_truth_col <- if (!is.null(model_predictions)) {
    pick_first(model_predictions, c("aki_24_72", "aki_label", "aki", "outcome"))
} else {
    NULL
}

model_col <- if (!is.null(model_predictions)) {
    pick_first(model_predictions, c("model", "model_name"))
} else {
    NULL
}

vip_model_col <- if (!is.null(variable_importance)) {
    pick_first(variable_importance, c("model", "model_name"))
} else {
    NULL
}

vip_feature_col <- if (!is.null(variable_importance)) {
    pick_first(variable_importance, c("feature", "feature_label", "Feature"))
} else {
    NULL
}

vip_score_col <- if (!is.null(variable_importance)) {
    pick_first(variable_importance, c("importance", "Gain"))
} else {
    NULL
}

cal_model_col <- if (!is.null(calibration_data)) {
    pick_first(calibration_data, c("model", "model_name"))
} else {
    NULL
}

cal_mean_pred_col <- if (!is.null(calibration_data)) {
    pick_first(calibration_data, c("mean_pred"))
} else {
    NULL
}

cal_obs_rate_col <- if (!is.null(calibration_data)) {
    pick_first(calibration_data, c("obs_rate"))
} else {
    NULL
}

traj_stay_col <- if (!is.null(patient_trajectory)) {
    pick_first(patient_trajectory, c("stay_id", "icustay_id"))
} else {
    NULL
}

traj_time_col <- if (!is.null(patient_trajectory)) {
    pick_first(patient_trajectory, c("charttime", "time", "event_time", "recorded_time"))
} else {
    NULL
}

traj_value_col <- if (!is.null(patient_trajectory)) {
    pick_first(patient_trajectory, c("valuenum", "value", "measurement_value"))
} else {
    NULL
}

traj_feature_col <- if (!is.null(patient_trajectory)) {
    pick_first(patient_trajectory, c("variable", "feature", "measure"))
} else {
    NULL
}

cohort <- cohort |>
    dplyr::mutate(
        aki_display = if (!is.null(aki_col)) {
            to_aki_display(.data[[aki_col]])
        } else {
            NA_character_
        }
    )

model_choices <- if (!is.null(model_predictions) && !is.null(model_col)) {
    model_predictions |>
        dplyr::pull(.data[[model_col]]) |>
        as.character() |>
        unique() |>
        sort()
} else if (!is.null(model_performance) && "model" %in% names(model_performance)) {
    model_performance |>
        dplyr::pull(model) |>
        as.character() |>
        unique() |>
        sort()
} else {
    c("Logistic Regression", "Random Forest", "XGBoost")
}

numeric_summary_candidates <- c(
    "age_icu",
    "value_mean_heart_rate",
    "value_mean_mbp",
    "value_mean_wbc",
    "value_mean_bun",
    "value_mean_sbp",
    "value_mean_resp_rate"
)

summary_plot_choices <- numeric_summary_candidates[
    numeric_summary_candidates %in% names(cohort)
]

if (length(summary_plot_choices) == 0) {
    summary_plot_choices <- names(cohort)[vapply(cohort, is.numeric, logical(1))]
    summary_plot_choices <- setdiff(summary_plot_choices, c(cohort_stay_col, subject_col))
    summary_plot_choices <- summary_plot_choices[seq_len(min(8, length(summary_plot_choices)))]
}

# Tab 2 option A: keep only top 30 stays with most trajectory rows
traj_stay_choices <- if (!is.null(patient_trajectory) && !is.null(traj_stay_col)) {
    patient_trajectory |>
        dplyr::count(.data[[traj_stay_col]], name = "n_rows") |>
        dplyr::arrange(dplyr::desc(n_rows)) |>
        dplyr::slice_head(n = 30) |>
        dplyr::pull(.data[[traj_stay_col]]) |>
        as.character()
} else {
    character(0)
}

ui <- shiny::navbarPage(
    title = "MIMIC-IV AKI Prediction App",
    
    shiny::tabPanel(
        "Cohort Explorer",
        shiny::sidebarLayout(
            shiny::sidebarPanel(
                if (!is.null(gender_col)) {
                    shiny::selectInput(
                        "gender", "Gender",
                        choices = c(
                            "All",
                            sort(unique(stats::na.omit(as.character(cohort[[gender_col]]))))
                        ),
                        selected = "All"
                    )
                },
                if (!is.null(careunit_col)) {
                    shiny::selectInput(
                        "careunit", "First care unit",
                        choices = c(
                            "All",
                            sort(unique(stats::na.omit(as.character(cohort[[careunit_col]]))))
                        ),
                        selected = "All"
                    )
                },
                shiny::selectInput(
                    "aki_filter", "AKI outcome",
                    choices = c("All", "AKI", "No AKI"),
                    selected = "All"
                ),
                if (!is.null(age_col) && is.numeric(cohort[[age_col]])) {
                    shiny::sliderInput(
                        "age_range", "Age range",
                        min = floor(min(cohort[[age_col]], na.rm = TRUE)),
                        max = ceiling(max(cohort[[age_col]], na.rm = TRUE)),
                        value = c(
                            floor(min(cohort[[age_col]], na.rm = TRUE)),
                            ceiling(max(cohort[[age_col]], na.rm = TRUE))
                        )
                    )
                },
                if (length(summary_plot_choices) > 0) {
                    shiny::selectInput(
                        "summary_var", "Continuous variable",
                        choices = summary_plot_choices,
                        selected = summary_plot_choices[1]
                    )
                }
            ),
            shiny::mainPanel(
                shiny::fluidRow(
                    shiny::column(4, shiny::uiOutput("n_stays_box")),
                    shiny::column(4, shiny::uiOutput("n_aki_box")),
                    shiny::column(4, shiny::uiOutput("aki_rate_box"))
                ),
                shiny::br(),
                shiny::fluidRow(
                    shiny::column(6, plotly::plotlyOutput("aki_bar_plot", height = "320px")),
                    shiny::column(6, plotly::plotlyOutput("summary_hist_plot", height = "320px"))
                ),
                shiny::br(),
                if (!is.null(cohort_flow)) {
                    shiny::tagList(
                        shiny::h4("Cohort Flow"),
                        DT::DTOutput("cohort_flow_table"),
                        shiny::br()
                    )
                },
                shiny::h4("Filtered Cohort"),
                DT::DTOutput("cohort_table")
            )
        )
    ),
    
    shiny::tabPanel(
        "Patient Trajectory",
        shiny::sidebarLayout(
            shiny::sidebarPanel(
                shiny::selectInput(
                    "selected_stay",
                    "Example ICU stay",
                    choices = traj_stay_choices,
                    selected = if (length(traj_stay_choices) > 0) traj_stay_choices[1] else NULL
                ),
                shiny::selectInput(
                    "selected_measure",
                    "Measurement",
                    choices = character(0)
                )
            ),
            shiny::mainPanel(
                shiny::h4("Stay Summary"),
                DT::DTOutput("patient_info_table"),
                shiny::br(),
                shiny::h4("ICU Window Overview"),
                plotly::plotlyOutput("timeline_plot", height = "240px"),
                shiny::br(),
                shiny::h4("Measurement Trajectory"),
                shiny::uiOutput("trajectory_note"),
                plotly::plotlyOutput("traj_plot", height = "380px")
            )
        )
    ),
    
    shiny::tabPanel(
        "ML App",
        shiny::sidebarLayout(
            shiny::sidebarPanel(
                shiny::selectInput(
                    "model_name",
                    "Highlight model",
                    choices = model_choices,
                    selected = model_choices[1]
                )
            ),
            shiny::mainPanel(
                shiny::fluidRow(
                    shiny::column(4, shiny::uiOutput("best_model_box")),
                    shiny::column(4, shiny::uiOutput("best_auc_box")),
                    shiny::column(4, shiny::uiOutput("n_models_box"))
                ),
                shiny::br(),
                shiny::h4("Model Performance"),
                DT::DTOutput("performance_table"),
                shiny::br(),
                shiny::fluidRow(
                    shiny::column(6, shiny::plotOutput("roc_plot", height = "340px")),
                    shiny::column(6, shiny::plotOutput("pr_plot", height = "340px"))
                ),
                shiny::br(),
                shiny::fluidRow(
                    shiny::column(12, shiny::plotOutput("calibration_plot", height = "360px"))
                ),
                shiny::br(),
                shiny::h4("Variable Importance"),
                shiny::plotOutput("vip_plot", height = "420px"),
                shiny::uiOutput("vip_note")
            )
        )
    )
)

server <- function(input, output, session) {
    
    # cohort explorer
    filtered_cohort <- shiny::reactive({
        dat <- cohort
        
        if (!is.null(gender_col) && !is.null(input$gender) && input$gender != "All") {
            dat <- dat |> dplyr::filter(.data[[gender_col]] == input$gender)
        }
        
        if (!is.null(careunit_col) && !is.null(input$careunit) && input$careunit != "All") {
            dat <- dat |> dplyr::filter(.data[[careunit_col]] == input$careunit)
        }
        
        if (!is.null(input$aki_filter) && input$aki_filter != "All") {
            dat <- dat |> dplyr::filter(aki_display == input$aki_filter)
        }
        
        if (!is.null(age_col) && !is.null(input$age_range)) {
            dat <- dat |>
                dplyr::filter(
                    .data[[age_col]] >= input$age_range[1],
                    .data[[age_col]] <= input$age_range[2]
                )
        }
        
        dat
    })
    
    output$n_stays_box <- shiny::renderUI({
        dat <- filtered_cohort()
        make_info_box(
            "Filtered ICU stays",
            format(nrow(dat), big.mark = ","),
            "#eaf4ff"
        )
    })
    
    output$n_aki_box <- shiny::renderUI({
        dat <- filtered_cohort()
        n_aki <- sum(dat$aki_display == "AKI", na.rm = TRUE)
        make_info_box(
            "AKI cases",
            format(n_aki, big.mark = ","),
            "#fff4e5"
        )
    })
    
    output$aki_rate_box <- shiny::renderUI({
        dat <- filtered_cohort()
        rate <- mean(dat$aki_display == "AKI", na.rm = TRUE)
        make_info_box(
            "AKI prevalence",
            scales::percent(rate, accuracy = 0.1),
            "#e9f7ef"
        )
    })
    
    output$aki_bar_plot <- plotly::renderPlotly({
        dat <- filtered_cohort() |>
            dplyr::count(aki_display)
        
        shiny::validate(
            shiny::need(nrow(dat) > 0, "No data available for the current filter.")
        )
        
        p <- ggplot2::ggplot(
            dat,
            ggplot2::aes(
                x = aki_display,
                y = n,
                text = paste0(aki_display, ": ", n)
            )
        ) +
            ggplot2::geom_col() +
            ggplot2::labs(
                x = NULL,
                y = "Count",
                title = "AKI Outcome Distribution"
            ) +
            ggplot2::theme_bw() +
            ggplot2::theme(
                plot.title = ggplot2::element_text(hjust = 0.5, face = "bold")
            )
        
        plotly::ggplotly(p, tooltip = "text")
    })
    
    output$summary_hist_plot <- plotly::renderPlotly({
        shiny::req(length(summary_plot_choices) > 0, input$summary_var)
        
        dat <- filtered_cohort() |>
            dplyr::filter(!is.na(.data[[input$summary_var]]))
        
        shiny::validate(
            shiny::need(nrow(dat) > 0, "No non-missing values available for this variable.")
        )
        
        p <- ggplot2::ggplot(dat, ggplot2::aes(x = .data[[input$summary_var]])) +
            ggplot2::geom_histogram(bins = 30) +
            ggplot2::labs(
                x = input$summary_var,
                y = "Count",
                title = paste("Distribution of", input$summary_var)
            ) +
            ggplot2::theme_bw() +
            ggplot2::theme(
                plot.title = ggplot2::element_text(hjust = 0.5, face = "bold")
            )
        
        plotly::ggplotly(p)
    })
    
    output$cohort_flow_table <- DT::renderDT({
        shiny::req(!is.null(cohort_flow))
        
        DT::datatable(
            cohort_flow,
            rownames = FALSE,
            options = list(pageLength = 10, scrollX = TRUE)
        )
    })
    
    output$cohort_table <- DT::renderDT({
        dat <- filtered_cohort()
        
        keep_cols <- c(
            cohort_stay_col, subject_col, age_col, gender_col, race_col,
            insurance_col, marital_col, careunit_col, aki_col
        )
        keep_cols <- keep_cols[!is.null(keep_cols)]
        keep_cols <- unique(c(
            keep_cols,
            summary_plot_choices[seq_len(min(4, length(summary_plot_choices)))]
        ))
        
        DT::datatable(
            dat |> dplyr::select(dplyr::any_of(keep_cols)),
            rownames = FALSE,
            options = list(pageLength = 10, scrollX = TRUE)
        )
    })
    
    # patient trajectory
    shiny::observe({
        if (is.null(patient_trajectory) ||
            is.null(traj_stay_col) ||
            is.null(traj_feature_col) ||
            is.null(input$selected_stay)) {
            shiny::updateSelectInput(session, "selected_measure", choices = character(0))
            return()
        }
        
        available_measures <- patient_trajectory |>
            dplyr::filter(
                as.character(.data[[traj_stay_col]]) == as.character(input$selected_stay)
            ) |>
            dplyr::pull(.data[[traj_feature_col]]) |>
            as.character() |>
            unique() |>
            sort()
        
        shiny::updateSelectInput(
            session,
            "selected_measure",
            choices = available_measures,
            selected = if (length(available_measures) > 0) available_measures[1] else NULL
        )
    })
    
    selected_stay_row <- shiny::reactive({
        shiny::req(!is.null(cohort_stay_col), input$selected_stay)
        
        cohort |>
            dplyr::filter(
                as.character(.data[[cohort_stay_col]]) == as.character(input$selected_stay)
            ) |>
            dplyr::slice(1)
    })
    
    output$patient_info_table <- DT::renderDT({
        shiny::req(input$selected_stay)
        
        dat <- NULL
        if (!is.null(cohort_stay_col) &&
            as.character(input$selected_stay) %in% as.character(cohort[[cohort_stay_col]])) {
            dat <- selected_stay_row()
        }
        
        if (is.null(dat) || nrow(dat) == 0) {
            dat <- tibble::tibble(
                note = "Selected stay is present in patient_trajectory but not in mimic_icu_cohort."
            )
        }
        
        keep_cols <- c(
            cohort_stay_col, subject_col, age_col, gender_col,
            race_col, insurance_col, marital_col, careunit_col, aki_col
        )
        
        DT::datatable(
            dat |> dplyr::select(dplyr::any_of(keep_cols), dplyr::everything()),
            rownames = FALSE,
            options = list(dom = "t", scrollX = TRUE)
        )
    })
    
    output$timeline_plot <- plotly::renderPlotly({
        shiny::req(input$selected_stay)
        
        timeline_df <- tibble::tibble(
            window = factor(
                c("Prediction window", "Outcome window"),
                levels = c("Prediction window", "Outcome window")
            ),
            start = c(0, 24),
            end = c(24, 72)
        )
        
        p <- ggplot2::ggplot(timeline_df) +
            ggplot2::geom_segment(
                ggplot2::aes(
                    x = start,
                    xend = end,
                    y = window,
                    yend = window,
                    text = paste0(window, ": ", start, " to ", end, " hours")
                ),
                linewidth = 8
            ) +
            ggplot2::scale_x_continuous(breaks = c(0, 24, 48, 72)) +
            ggplot2::labs(
                title = paste("ICU Timeline for Stay", input$selected_stay),
                x = "Hours from ICU admission",
                y = NULL
            ) +
            ggplot2::theme_bw() +
            ggplot2::theme(
                plot.title = ggplot2::element_text(hjust = 0.5, face = "bold")
            )
        
        plotly::ggplotly(p, tooltip = "text")
    })
    
    output$trajectory_note <- shiny::renderUI({
        if (is.null(patient_trajectory)) {
            return(
                div(
                    class = "alert alert-info",
                    "patient_trajectory.rds was not found. The trajectory plot is unavailable."
                )
            )
        }
        
        if (!is.null(traj_stay_col) &&
            !is.null(traj_feature_col) &&
            !is.null(input$selected_stay) &&
            !is.null(input$selected_measure)) {
            n_match <- patient_trajectory |>
                dplyr::filter(
                    as.character(.data[[traj_stay_col]]) == as.character(input$selected_stay),
                    as.character(.data[[traj_feature_col]]) == as.character(input$selected_measure)
                ) |>
                nrow()
            
            if (n_match == 0) {
                return(
                    div(
                        class = "alert alert-warning",
                        "This stay / measurement combination has no trajectory rows."
                    )
                )
            }
        }
        
        NULL
    })
    
    output$traj_plot <- plotly::renderPlotly({
        if (is.null(patient_trajectory)) {
            p <- ggplot2::ggplot() +
                ggplot2::annotate(
                    "text", x = 1, y = 1,
                    label = "No patient trajectory file detected",
                    size = 6
                ) +
                ggplot2::theme_void()
            return(plotly::ggplotly(p))
        }
        
        shiny::req(
            !is.null(traj_stay_col),
            !is.null(traj_time_col),
            !is.null(traj_value_col),
            !is.null(traj_feature_col),
            input$selected_stay,
            input$selected_measure
        )
        
        dat <- patient_trajectory |>
            dplyr::filter(
                as.character(.data[[traj_stay_col]]) == as.character(input$selected_stay),
                as.character(.data[[traj_feature_col]]) == as.character(input$selected_measure)
            ) |>
            dplyr::mutate(
                .time_num = suppressWarnings(as.POSIXct(.data[[traj_time_col]], tz = "UTC")),
                .value_num = suppressWarnings(as.numeric(.data[[traj_value_col]]))
            ) |>
            dplyr::filter(!is.na(.time_num), !is.na(.value_num)) |>
            dplyr::arrange(.time_num)
        
        if (nrow(dat) == 0) {
            p <- ggplot2::ggplot() +
                ggplot2::annotate(
                    "text", x = 1, y = 1,
                    label = "No trajectory data for this stay / measurement",
                    size = 6
                ) +
                ggplot2::theme_void()
            return(plotly::ggplotly(p))
        }
        
        p <- ggplot2::ggplot(
            dat,
            ggplot2::aes(
                x = .time_num,
                y = .value_num,
                text = paste0(
                    "Time: ", .time_num,
                    "<br>Value: ", round(.value_num, 3)
                )
            )
        ) +
            ggplot2::geom_line(linewidth = 0.9) +
            ggplot2::geom_point(size = 1.8) +
            ggplot2::labs(
                title = paste(input$selected_measure, "trajectory"),
                x = "Chart time",
                y = "Recorded value"
            ) +
            ggplot2::theme_bw() +
            ggplot2::theme(
                plot.title = ggplot2::element_text(hjust = 0.5, face = "bold")
            )
        
        plotly::ggplotly(p, tooltip = "text")
    })
    
    # ML app
    perf_model_col <- if (!is.null(model_performance)) {
        pick_first(model_performance, c("model", "model_name"))
    } else {
        NULL
    }
    
    roc_auc_col <- if (!is.null(model_performance)) {
        pick_first(model_performance, c("roc_auc", "auc", "roc"))
    } else {
        NULL
    }
    
    output$best_model_box <- shiny::renderUI({
        if (is.null(model_performance) || is.null(perf_model_col) || is.null(roc_auc_col)) {
            return(make_info_box("Best ROC AUC model", "N/A", "#eaf4ff"))
        }
        
        dat <- model_performance |>
            dplyr::mutate(roc_auc_num = suppressWarnings(as.numeric(.data[[roc_auc_col]]))) |>
            dplyr::filter(!is.na(roc_auc_num)) |>
            dplyr::slice_max(order_by = roc_auc_num, n = 1, with_ties = FALSE)
        
        make_info_box(
            "Best ROC AUC model",
            safe_label(dat[[perf_model_col]]),
            "#eaf4ff"
        )
    })
    
    output$best_auc_box <- shiny::renderUI({
        if (is.null(model_performance) || is.null(roc_auc_col)) {
            return(make_info_box("Best ROC AUC", "N/A", "#fff4e5"))
        }
        
        dat <- model_performance |>
            dplyr::mutate(roc_auc_num = suppressWarnings(as.numeric(.data[[roc_auc_col]]))) |>
            dplyr::filter(!is.na(roc_auc_num)) |>
            dplyr::slice_max(order_by = roc_auc_num, n = 1, with_ties = FALSE)
        
        auc_text <- if (nrow(dat) > 0) sprintf("%.3f", dat$roc_auc_num[1]) else "N/A"
        make_info_box("Best ROC AUC", auc_text, "#fff4e5")
    })
    
    output$n_models_box <- shiny::renderUI({
        n_models <- length(model_choices)
        make_info_box("Models compared", as.character(n_models), "#e9f7ef")
    })
    
    output$performance_table <- DT::renderDT({
        shiny::req(!is.null(model_performance))
        
        dat <- model_performance
        if (!is.null(perf_model_col) && !is.null(input$model_name)) {
            dat <- dat |>
                dplyr::mutate(.highlight = .data[[perf_model_col]] == input$model_name) |>
                dplyr::arrange(dplyr::desc(.highlight)) |>
                dplyr::select(-.highlight)
        }
        
        DT::datatable(
            dat,
            rownames = FALSE,
            options = list(pageLength = 10, scrollX = TRUE)
        )
    })
    
    output$roc_plot <- shiny::renderPlot({
        shiny::req(!is.null(model_predictions), !is.null(model_col),
                   !is.null(pred_prob_col), !is.null(pred_truth_col))
        
        roc_input <- model_predictions |>
            dplyr::mutate(
                truth_eval = factor(
                    to_yes_no(.data[[pred_truth_col]]),
                    levels = c("no", "yes")
                ),
                model_display = as.character(.data[[model_col]]),
                pred_prob_num = suppressWarnings(as.numeric(.data[[pred_prob_col]]))
            ) |>
            dplyr::filter(!is.na(pred_prob_num), truth_eval %in% c("no", "yes"))
        
        shiny::validate(
            shiny::need(nrow(roc_input) > 0, "No valid prediction rows available for ROC plot.")
        )
        
        roc_df <- roc_input |>
            dplyr::group_by(model_display) |>
            yardstick::roc_curve(truth = truth_eval, pred_prob_num, event_level = "second") |>
            dplyr::ungroup()
        
        ggplot2::ggplot(
            roc_df,
            ggplot2::aes(
                x = 1 - specificity,
                y = sensitivity,
                color = model_display,
                linetype = model_display,
                linewidth = ifelse(model_display == input$model_name, 1.2, 0.8)
            )
        ) +
            ggplot2::geom_abline(
                slope = 1, intercept = 0,
                linetype = "dashed", linewidth = 0.7
            ) +
            ggplot2::geom_line(show.legend = TRUE) +
            ggplot2::scale_linewidth_identity() +
            ggplot2::labs(
                title = "ROC Curves",
                x = "False Positive Rate",
                y = "True Positive Rate",
                color = NULL,
                linetype = NULL
            ) +
            ggplot2::theme_bw() +
            ggplot2::theme(
                plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"),
                legend.position = "bottom"
            )
    })
    
    output$pr_plot <- shiny::renderPlot({
        shiny::req(!is.null(model_predictions), !is.null(model_col),
                   !is.null(pred_prob_col), !is.null(pred_truth_col))
        
        pr_input <- model_predictions |>
            dplyr::mutate(
                truth_eval = factor(
                    to_yes_no(.data[[pred_truth_col]]),
                    levels = c("no", "yes")
                ),
                model_display = as.character(.data[[model_col]]),
                pred_prob_num = suppressWarnings(as.numeric(.data[[pred_prob_col]]))
            ) |>
            dplyr::filter(!is.na(pred_prob_num), truth_eval %in% c("no", "yes"))
        
        shiny::validate(
            shiny::need(nrow(pr_input) > 0, "No valid prediction rows available for PR plot.")
        )
        
        pr_df <- pr_input |>
            dplyr::group_by(model_display) |>
            yardstick::pr_curve(truth = truth_eval, pred_prob_num, event_level = "second") |>
            dplyr::ungroup()
        
        positive_rate <- mean(pr_input$truth_eval == "yes", na.rm = TRUE)
        
        ggplot2::ggplot(
            pr_df,
            ggplot2::aes(
                x = recall,
                y = precision,
                color = model_display,
                linetype = model_display,
                linewidth = ifelse(model_display == input$model_name, 1.2, 0.8)
            )
        ) +
            ggplot2::geom_hline(
                yintercept = positive_rate,
                linetype = "dashed",
                linewidth = 0.7,
                color = "black"
            ) +
            ggplot2::geom_path(show.legend = TRUE) +
            ggplot2::scale_linewidth_identity() +
            ggplot2::labs(
                title = "Precision-Recall Curves",
                x = "Recall",
                y = "Precision",
                color = NULL,
                linetype = NULL
            ) +
            ggplot2::theme_bw() +
            ggplot2::theme(
                plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"),
                legend.position = "bottom"
            )
    })
    
    output$calibration_plot <- shiny::renderPlot({
        shiny::req(!is.null(calibration_data),
                   !is.null(cal_model_col),
                   !is.null(cal_mean_pred_col),
                   !is.null(cal_obs_rate_col))
        
        dat <- calibration_data |>
            dplyr::mutate(
                model_display = as.character(.data[[cal_model_col]]),
                mean_pred_num = suppressWarnings(as.numeric(.data[[cal_mean_pred_col]])),
                obs_rate_num = suppressWarnings(as.numeric(.data[[cal_obs_rate_col]]))
            ) |>
            dplyr::filter(!is.na(mean_pred_num), !is.na(obs_rate_num))
        
        shiny::validate(
            shiny::need(nrow(dat) > 0, "No valid calibration data available.")
        )
        
        ggplot2::ggplot(
            dat,
            ggplot2::aes(
                x = mean_pred_num,
                y = obs_rate_num,
                color = model_display,
                linetype = model_display,
                linewidth = ifelse(model_display == input$model_name, 1.2, 0.8)
            )
        ) +
            ggplot2::geom_abline(
                slope = 1, intercept = 0,
                linetype = "dashed",
                linewidth = 0.7,
                color = "black"
            ) +
            ggplot2::geom_point(size = 2) +
            ggplot2::geom_line(show.legend = TRUE) +
            ggplot2::scale_linewidth_identity() +
            ggplot2::labs(
                title = "Calibration Plot",
                x = "Mean Predicted Probability",
                y = "Observed Event Rate",
                color = NULL,
                linetype = NULL
            ) +
            ggplot2::theme_bw() +
            ggplot2::theme(
                plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"),
                legend.position = "bottom"
            )
    })
    
    output$vip_plot <- shiny::renderPlot({
        shiny::req(!is.null(variable_importance),
                   !is.null(vip_model_col),
                   !is.null(vip_feature_col),
                   !is.null(vip_score_col))
        
        dat <- variable_importance |>
            dplyr::mutate(
                model_display = as.character(.data[[vip_model_col]]),
                score_num = suppressWarnings(as.numeric(.data[[vip_score_col]]))
            ) |>
            dplyr::filter(!is.na(score_num))
        
        shiny::validate(
            shiny::need(nrow(dat) > 0, "No valid variable importance data available.")
        )
        
        dat_selected <- dat |>
            dplyr::filter(model_display == input$model_name)
        
        if (nrow(dat_selected) > 0) {
            dat_top <- dat_selected |>
                dplyr::slice_max(order_by = score_num, n = 15, with_ties = FALSE)
            
            ggplot2::ggplot(
                dat_top,
                ggplot2::aes(
                    x = stats::reorder(.data[[vip_feature_col]], score_num),
                    y = score_num
                )
            ) +
                ggplot2::geom_col() +
                ggplot2::coord_flip() +
                ggplot2::labs(
                    title = paste("Top Features -", input$model_name),
                    x = NULL,
                    y = "Importance"
                ) +
                ggplot2::theme_bw() +
                ggplot2::theme(
                    plot.title = ggplot2::element_text(hjust = 0.5, face = "bold")
                )
        } else {
            dat_top_all <- dat |>
                dplyr::group_by(model_display) |>
                dplyr::slice_max(order_by = score_num, n = 15, with_ties = FALSE) |>
                dplyr::ungroup()
            
            ggplot2::ggplot(
                dat_top_all,
                ggplot2::aes(
                    x = stats::reorder(.data[[vip_feature_col]], score_num),
                    y = score_num
                )
            ) +
                ggplot2::geom_col() +
                ggplot2::coord_flip() +
                ggplot2::facet_wrap(~ model_display, scales = "free_y") +
                ggplot2::labs(
                    title = "Top Variable Importance Features",
                    x = NULL,
                    y = "Importance"
                ) +
                ggplot2::theme_bw() +
                ggplot2::theme(
                    plot.title = ggplot2::element_text(hjust = 0.5, face = "bold")
                )
        }
    })
    
    output$vip_note <- shiny::renderUI({
        if (is.null(variable_importance)) {
            return(div(
                class = "alert alert-info",
                "variable_importance.rds was not found."
            ))
        }
        
        if (is.null(vip_model_col) || is.null(vip_feature_col) || is.null(vip_score_col)) {
            return(div(
                class = "alert alert-info",
                "Variable importance file exists, but required columns were not detected."
            ))
        }
        
        dat <- variable_importance |>
            dplyr::mutate(
                model_display = as.character(.data[[vip_model_col]]),
                score_num = suppressWarnings(as.numeric(.data[[vip_score_col]]))
            ) |>
            dplyr::filter(!is.na(score_num))
        
        if (nrow(dat |> dplyr::filter(model_display == input$model_name)) == 0) {
            div(
                class = "alert alert-info",
                paste(
                    "No variable importance is available for", input$model_name,
                    "- showing all available variable importance panels instead."
                )
            )
        } else {
            NULL
        }
    })
}

shiny::shinyApp(ui, server)