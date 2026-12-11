# First-day AKI prediction · UCLA 203B / 212A · team coursework
# Adapted from our local analysis version. Run only inside an authorized workspace.
root <- Sys.getenv("MIMIC_ROOT")
out <- Sys.getenv("AKI_PRIVATE_DIR")
stopifnot(nzchar(root), dir.exists(root), nzchar(out), dir.exists(out))
root <- normalizePath(root)
out <- normalizePath(out)
setwd(out)

library(tidyverse)
library(lubridate)
library(arrow)
library(tidymodels)
library(xgboost)
library(yardstick)

theme_set(theme_bw(base_size = 13))
tidymodels_prefer()

summarize_first24_features <- function(data, feature_map) {
  data %>%
    inner_join(feature_map, by = "itemid") %>%
    group_by(subject_id, stay_id, feature) %>%
    summarise(
      value_min = min(valuenum, na.rm = TRUE),
      value_max = max(valuenum, na.rm = TRUE),
      value_mean = mean(valuenum, na.rm = TRUE),
      value_n = n(),
      .groups = "drop"
    ) %>%
    pivot_wider(
      names_from = feature,
      values_from = c(value_min, value_max, value_mean, value_n),
      names_sep = "_"
    )
}

make_predictions <- function(fit, new_data, truth = aki_24_72) {
  predict(fit, new_data = new_data, type = "prob") %>%
    bind_cols(
      predict(fit, new_data = new_data, type = "class"),
      new_data %>% select({{ truth }})
    )
}

collect_test_metrics <- function(pred_df, model_name, truth = aki_24_72, event_level = "first") {
  bind_rows(
    accuracy(pred_df, truth = {{ truth }}, estimate = .pred_class),
    roc_auc(pred_df, truth = {{ truth }}, .pred_yes, event_level = event_level),
    pr_auc(pred_df, truth = {{ truth }}, .pred_yes, event_level = event_level)
  ) %>%
    mutate(model = model_name)
}

# labevents.csv.gz -> parquet
if (!dir.exists("labevents_pq")) {
  message("Creating labevents_pq ...")
  
  labevents_ds <- open_csv_dataset(
    file.path(root, "hosp/labevents.csv.gz"),
    convert_options = csv_convert_options(
      check_utf8 = FALSE
    )
  )
  
  write_dataset(
    labevents_ds,
    path = "labevents_pq",
    format = "parquet"
  )
} else {
  message("labevents_pq already exists; skipping.")
}

# chartevents.csv.gz -> parquet
if (!dir.exists("chartevents_pq")) {
  message("Creating chartevents_pq ...")
  
  chartevents_ds <- open_csv_dataset(
    file.path(root, "icu/chartevents.csv.gz"),
    convert_options = csv_convert_options(
      check_utf8 = FALSE
    )
  )
  
  write_dataset(
    chartevents_ds,
    path = "chartevents_pq",
    format = "parquet"
  )
} else {
  message("chartevents_pq already exists; skipping.")
}

labevents <- open_dataset("labevents_pq")
chartevents <- open_dataset("chartevents_pq")

icustays <- read_csv(file.path(root, "icu/icustays.csv.gz"))
admissions <- read_csv(file.path(root, "hosp/admissions.csv.gz"))
patients <- read_csv(file.path(root, "hosp/patients.csv.gz"))

# First ICU stay per patient
icu_first <- icustays %>%
  arrange(subject_id, intime) %>%
  group_by(subject_id) %>%
  slice(1) %>%
  ungroup()

# Merge patient and hospital admission information
icu_eligible <- icu_first %>%
  left_join(
    admissions %>%
      transmute(subject_id, hadm_id, admittime, dischtime),
    by = c("subject_id", "hadm_id")
  ) %>%
  left_join(
    patients %>%
      transmute(subject_id, anchor_age, anchor_year),
    by = "subject_id"
  ) %>%
  mutate(
    age_icu = anchor_age + year(intime) - anchor_year
  ) %>%
  filter(age_icu >= 18) %>%
  filter(los >= 3)

cohort_windows <- icu_eligible %>%
  mutate(
    pred_start = intime,
    pred_end = intime + hours(24),
    outcome_start = intime + hours(24),
    outcome_end = intime + hours(72)
  )

# Serum creatinine itemid in MIMIC-IV chemistry
creatinine_itemids <- c(50912)

# Pull serum creatinine records only
scr_raw <- labevents %>%
  filter(itemid %in% creatinine_itemids) %>%
  select(subject_id, charttime, valuenum) %>%
  collect() %>%
  mutate(
    valuenum = as.numeric(valuenum)
  ) %>%
  filter(!is.na(charttime), !is.na(valuenum))

# Link creatinine measurements to each ICU stay using subject_id
# and admission-/ICU-relative time windows
scr_joined <- cohort_windows %>%
  select(
    subject_id, hadm_id, stay_id,
    admittime, dischtime, intime, outtime,
    pred_end, outcome_start, outcome_end
  ) %>%
  inner_join(scr_raw, by = "subject_id") %>%
  filter(
    charttime >= admittime,
    charttime < outcome_end,
    is.na(dischtime) | charttime <= dischtime
  ) %>%
  mutate(
    hours_from_icu = as.numeric(difftime(charttime, intime, units = "hours")),
    period = case_when(
      charttime < intime ~ "pre_icu",
      charttime >= intime & charttime < pred_end ~ "first_24h",
      charttime >= outcome_start & charttime < outcome_end ~ "future_24_72h",
      TRUE ~ "other"
    )
  ) %>%
  filter(period %in% c("pre_icu", "first_24h", "future_24_72h"))

# Construct stay-level creatinine summaries
scr_summary <- scr_joined %>%
  group_by(subject_id, stay_id) %>%
  summarise(
    pre_icu_max = suppressWarnings(
      max(valuenum[period == "pre_icu"], na.rm = TRUE)
    ),
    first24_min = suppressWarnings(
      min(valuenum[period == "first_24h"], na.rm = TRUE)
    ),
    first24_max = suppressWarnings(
      max(valuenum[period == "first_24h"], na.rm = TRUE)
    ),
    future_max = suppressWarnings(
      max(valuenum[period == "future_24_72h"], na.rm = TRUE)
    ),
    n_pre_icu = sum(period == "pre_icu"),
    n_first24 = sum(period == "first_24h"),
    n_future = sum(period == "future_24_72h"),
    .groups = "drop"
  ) %>%
  mutate(
    pre_icu_max = if_else(is.infinite(pre_icu_max), NA_real_, pre_icu_max),
    first24_min = if_else(is.infinite(first24_min), NA_real_, first24_min),
    first24_max = if_else(is.infinite(first24_max), NA_real_, first24_max),
    future_max = if_else(is.infinite(future_max), NA_real_, future_max)
  )

# Apply the operational AKI definition
cohort_labeled <- cohort_windows %>%
  left_join(scr_summary, by = c("subject_id", "stay_id")) %>%
  mutate(
    has_reference_scr = !is.na(first24_min),
    has_future_scr = n_future > 0,
    aki_pre_icu = if_else(
      !is.na(pre_icu_max) & !is.na(first24_min) &
        (pre_icu_max - first24_min >= 0.3 |
           pre_icu_max / first24_min >= 1.5),
      1L, 0L
    ),
    aki_first24 = if_else(
      !is.na(first24_max) & !is.na(first24_min) &
        (first24_max - first24_min >= 0.3 |
           first24_max / first24_min >= 1.5),
      1L, 0L
    ),
    early_aki = if_else(aki_pre_icu == 1L | aki_first24 == 1L, 1L, 0L),
    aki_24_72 = if_else(
      !is.na(future_max) & !is.na(first24_min) &
        (future_max - first24_min >= 0.3 |
           future_max / first24_min >= 1.5),
      1L, 0L,
      missing = NA_integer_
    )
  )

analytic_cohort <- cohort_labeled %>%
  filter(has_reference_scr) %>%
  filter(has_future_scr) %>%
  filter(early_aki == 0) %>%
  filter(!is.na(aki_24_72))

cohort_flow <- tibble(
  step = c(
    "First ICU stay per patient",
    "Adult ICU stays with LOS >= 72 hours",
    "Exclude missing first-24-hour reference creatinine",
    "Exclude missing 24-72-hour creatinine measurement",
    "Exclude pre-ICU or first-24-hour AKI",
    "Final analytic cohort"
  ),
  n = c(
    nrow(icu_first),
    nrow(icu_eligible),
    sum(cohort_labeled$has_reference_scr, na.rm = TRUE),
    sum(cohort_labeled$has_reference_scr &
          cohort_labeled$has_future_scr, na.rm = TRUE),
    sum(cohort_labeled$has_reference_scr &
          cohort_labeled$has_future_scr &
          cohort_labeled$early_aki == 0, na.rm = TRUE),
    nrow(analytic_cohort)
  )
)

cohort_flow

# Add baseline demographic and admission-level predictors
analytic_cohort <- analytic_cohort %>%
  left_join(
    admissions %>%
      select(subject_id, hadm_id, insurance, marital_status, race),
    by = c("subject_id", "hadm_id")
  ) %>%
  left_join(
    patients %>%
      select(subject_id, gender),
    by = "subject_id"
  )

# Common vital sign itemids in MIMIC-IV chartevents
vital_item_map <- tribble(
  ~feature,       ~itemid,
  "heart_rate",   220045,
  "sbp",          220179,
  "dbp",          220180,
  "mbp",          220181,
  "resp_rate",    220210,
  "temperature",  223761,
  "spo2",         220277
)

# Selected first-24h laboratory candidate predictors
lab_item_map <- tribble(
  ~feature,       ~itemid,
  "hemoglobin",   51222,
  "platelet",     51265,
  "wbc",          51301,
  "sodium",       50983,
  "potassium",    50971,
  "chloride",     50902,
  "bicarbonate",  50882,
  "bun",          51006,
  "glucose",      50931
)

stay_windows_24h <- analytic_cohort %>%
  select(subject_id, stay_id, intime, pred_end)

chartevents_24h <- chartevents %>%
  filter(itemid %in% vital_item_map$itemid) %>%
  select(subject_id, charttime, itemid, valuenum) %>%
  collect() %>%
  mutate(valuenum = as.numeric(valuenum)) %>%
  filter(!is.na(charttime), !is.na(valuenum)) %>%
  inner_join(stay_windows_24h, by = "subject_id") %>%
  filter(charttime >= intime, charttime < pred_end)

labevents_24h <- labevents %>%
  filter(itemid %in% lab_item_map$itemid) %>%
  select(subject_id, charttime, itemid, valuenum) %>%
  collect() %>%
  mutate(valuenum = as.numeric(valuenum)) %>%
  filter(!is.na(charttime), !is.na(valuenum)) %>%
  inner_join(stay_windows_24h, by = "subject_id") %>%
  filter(charttime >= intime, charttime < pred_end)

vital_features <- summarize_first24_features(chartevents_24h, vital_item_map)
lab_features <- summarize_first24_features(labevents_24h, lab_item_map)

# Assemble the stay-level feature table
model_data <- analytic_cohort %>%
  left_join(vital_features, by = c("subject_id", "stay_id")) %>%
  left_join(lab_features, by = c("subject_id", "stay_id"))

model_df <- model_data %>%
  select(
    -subject_id,
    -hadm_id,
    -stay_id,
    -intime,
    -outtime,
    -admittime,
    -dischtime,
    -pred_start,
    -pred_end,
    -outcome_start,
    -outcome_end,
    -pre_icu_max,
    -first24_min,
    -first24_max,
    -future_max,
    -n_pre_icu,
    -n_first24,
    -n_future,
    -has_reference_scr,
    -has_future_scr,
    -aki_pre_icu,
    -aki_first24,
    -early_aki,
    -last_careunit,
    -anchor_age,
    -anchor_year,
    -los
  ) %>%
  mutate(
    aki_24_72 = factor(
      if_else(aki_24_72 == 1, "yes", "no"),
      levels = c("yes", "no")
    )
  )

stopifnot(!anyDuplicated(model_data$stay_id),
          !any(grepl("creatinine|future|_scr|^aki_(pre|first)|^los$|outtime|dischtime",
                      names(model_df))))
# Follow the preprocessing order in the submitted report.
# Train-test split and cross-validation objects used below
set.seed(203)

data_split <- initial_split(model_df, prop = 0.8, strata = aki_24_72)
train_data <- training(data_split)
test_data  <- testing(data_split)

set.seed(203)
folds <- vfold_cv(train_data, v = 5, strata = aki_24_72)

# Common preprocessing recipe
aki_recipe <- recipe(aki_24_72 ~ ., data = train_data) %>%
  step_zv(all_predictors()) %>%
  step_novel(all_nominal_predictors()) %>%
  step_unknown(all_nominal_predictors()) %>%
  step_other(all_nominal_predictors(), threshold = 0.01) %>%
  step_impute_median(all_numeric_predictors()) %>%
  step_corr(all_numeric_predictors(), threshold = 0.9) %>%
  step_dummy(all_nominal_predictors())

log_spec <- logistic_reg() %>%
  set_engine("glm") %>%
  set_mode("classification")

log_wf <- workflow() %>%
  add_recipe(aki_recipe) %>%
  add_model(log_spec)

final_log_fit <- fit(log_wf, data = train_data)

rf_spec <- rand_forest(
  trees = 500,
  mtry = tune(),
  min_n = tune()
) %>%
  set_engine("ranger", importance = "impurity") %>%
  set_mode("classification")

rf_wf <- workflow() %>%
  add_recipe(aki_recipe) %>%
  add_model(rf_spec)

# Tuning
rf_grid <- grid_regular(
  mtry(range = c(5L, 20L)),
  min_n(range = c(5L, 30L)),
  levels = 4
)

rf_res <- tune_grid(
  rf_wf,
  resamples = folds,
  grid = rf_grid,
  metrics = metric_set(accuracy, roc_auc, pr_auc)
)

best_rf <- select_best(rf_res, metric = "roc_auc")

final_rf_wf <- finalize_workflow(rf_wf, best_rf)
final_rf_fit <- fit(final_rf_wf, data = train_data)

best_rf

# Define XGBoost model specification
xgb_spec <- boost_tree(
  trees = 500,
  tree_depth = tune(),
  learn_rate = tune(),
  min_n = tune()
) %>%
  set_engine("xgboost", nthread = 1, verbose = 0) %>%
  set_mode("classification")

xgb_wf <- workflow() %>%
  add_recipe(aki_recipe) %>%
  add_model(xgb_spec)

# Tuning
xgb_grid <- tibble::tibble(
  tree_depth = c(3L, 4L, 5L, 6L),
  learn_rate = c(0.01, 0.02, 0.05, 0.10),
  min_n = c(5L, 13L, 21L, 30L)
)

xgb_res <- tune_grid(
  xgb_wf,
  resamples = folds,
  grid = xgb_grid,
  metrics = metric_set(accuracy, roc_auc, pr_auc),
  control = control_grid(
    save_pred = FALSE,
    verbose = TRUE,
    allow_par = FALSE
  )
)

best_xgb <- select_best(xgb_res, metric = "roc_auc")

final_xgb_wf <- finalize_workflow(xgb_wf, best_xgb)
final_xgb_fit <- fit(final_xgb_wf, data = train_data)

best_xgb

log_test_pred <- make_predictions(final_log_fit, test_data)
rf_test_pred  <- make_predictions(final_rf_fit, test_data)
xgb_test_pred <- make_predictions(final_xgb_fit, test_data)

# Compute performance metrics for each model
final_test_results <- bind_rows(
  collect_test_metrics(log_test_pred, "Logistic Regression"),
  collect_test_metrics(rf_test_pred, "Random Forest"),
  collect_test_metrics(xgb_test_pred, "XGBoost")
) %>%
  select(model, .metric, .estimate) %>%
  pivot_wider(names_from = .metric, values_from = .estimate)

final_test_results

model_predictions <- bind_rows(
  mutate(log_test_pred, model = "Logistic Regression"),
  mutate(rf_test_pred, model = "Random Forest"),
  mutate(xgb_test_pred, model = "XGBoost")
)
saveRDS(model_data, "mimic_icu_cohort.rds")
saveRDS(cohort_flow, "cohort_flow.rds")
saveRDS(final_test_results, "model_performance.rds")
saveRDS(model_predictions, "model_predictions.rds")
