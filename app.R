rm(list = ls())
gc()

# ============================================================
# MODEL IX PATIENT HAZARD ALERT DASHBOARD
# First prototype: empirical alert bands based on the cohort
# distribution at a user-selected LOS horizon.
# ============================================================

required_packages <- c(
  "shiny", "shinyWidgets", "dplyr", "tidyr",
  "ggplot2", "plotly", "DT"
)

missing_packages <- required_packages[!vapply(
  required_packages,
  requireNamespace,
  quietly = TRUE,
  FUN.VALUE = logical(1)
)]

if (length(missing_packages) > 0) {
  stop(
    "Please install the following packages before running the app: ",
    paste(missing_packages, collapse = ", ")
  )
}

library(shiny)
library(shinyWidgets)
library(dplyr)
library(tidyr)
library(ggplot2)
library(plotly)
library(DT)

# ============================================================
# FILES
# Keep these files in the same directory as app.R
# ============================================================

app_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)

test_file    <- file.path(app_dir, "test.rds")
model_ix_file <- file.path(app_dir, "df_resultados.rds")

required_files <- c(test_file, model_ix_file)
missing_files <- required_files[!file.exists(required_files)]

if (length(missing_files) > 0) {
  stop(
    "The following required files were not found:\n",
    paste(missing_files, collapse = "\n")
  )
}

test <- readRDS(test_file)
model_ix <- readRDS(model_ix_file)

required_model_columns <- c(
  "id_pat", "time", "lower", "resultado", "upper"
)

missing_model_columns <- setdiff(
  required_model_columns,
  names(model_ix)
)

if (length(missing_model_columns) > 0) {
  stop(
    "df_resultados.rds is missing the following columns: ",
    paste(missing_model_columns, collapse = ", ")
  )
}

# ============================================================
# DATA PREPARATION
# ============================================================

model_ix <- model_ix %>%
  mutate(
    id_pat = as.numeric(id_pat),
    los_days = as.numeric(time) * 365.25,
    hazard = exp(resultado),
    hazard_lower = exp(lower),
    hazard_upper = exp(upper)
  ) %>%
  filter(
    is.finite(id_pat),
    is.finite(los_days),
    is.finite(hazard),
    is.finite(hazard_lower),
    is.finite(hazard_upper)
  )

test_info <- tibble(
  id_pat = suppressWarnings(as.numeric(rownames(test))),
  Y1 = test$Y1,
  Y2 = test$Y2
)

if (anyNA(test_info$id_pat)) {
  test_info$id_pat <- seq_len(nrow(test))
}

patient_info <- test_info %>%
  mutate(
    observed_outcome = case_when(
      Y1 == 1 ~ "Death",
      Y1 == 0 ~ "Discharge",
      TRUE ~ "Unknown"
    ),
    severity = case_when(
      Y2 == 1 ~ "High severity",
      Y2 == 0 ~ "Low severity",
      TRUE ~ "Unknown"
    )
  ) %>%
  semi_join(
    model_ix %>% distinct(id_pat),
    by = "id_pat"
  )

available_horizons <- c(1, 3, 7, 14, 21, 30, 45, 60)

nearest_prediction <- function(data, horizon_days) {
  data %>%
    group_by(id_pat) %>%
    slice_min(
      order_by = abs(los_days - horizon_days),
      n = 1,
      with_ties = FALSE
    ) %>%
    ungroup()
}

assign_alert <- function(hazard_value, thresholds) {
  case_when(
    hazard_value >= thresholds[["p95"]] ~ "Red",
    hazard_value >= thresholds[["p90"]] ~ "Orange",
    hazard_value >= thresholds[["p75"]] ~ "Yellow",
    hazard_value >= thresholds[["p50"]] ~ "Green",
    TRUE ~ "Blue"
  )
}

alert_levels <- c("Red", "Orange", "Yellow", "Green", "Blue")

alert_colors <- c(
  "Red" = "#C62828",
  "Orange" = "#EF6C00",
  "Yellow" = "#F9A825",
  "Green" = "#2E7D32",
  "Blue" = "#1565C0"
)

alert_backgrounds <- c(
  "Red" = "#FFEBEE",
  "Orange" = "#FFF3E0",
  "Yellow" = "#FFFDE7",
  "Green" = "#E8F5E9",
  "Blue" = "#E3F2FD"
)

# ============================================================
# UI
# ============================================================

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body {
        background: #f4f6f9;
        color: #243447;
        font-family: 'Helvetica Neue', Arial, sans-serif;
      }

      .container-fluid {
        padding: 24px 32px;
      }

      .dashboard-header {
        margin-bottom: 22px;
      }

      .dashboard-title {
        margin: 0;
        font-size: 30px;
        font-weight: 800;
        color: #1f2d3d;
      }

      .dashboard-subtitle {
        margin-top: 7px;
        color: #687684;
        font-size: 15px;
      }

      .control-panel,
      .content-panel {
        background: white;
        border: 1px solid #e2e7ed;
        border-radius: 16px;
        padding: 20px;
        box-shadow: 0 4px 16px rgba(31,45,61,0.07);
        margin-bottom: 20px;
      }

      .control-panel {
        position: sticky;
        top: 15px;
      }

      .section-label {
        text-transform: uppercase;
        letter-spacing: 0.08em;
        font-size: 12px;
        font-weight: 800;
        color: #748190;
        margin-bottom: 14px;
      }

      .panel-title {
        font-size: 18px;
        font-weight: 750;
        margin-top: 0;
        margin-bottom: 15px;
        color: #243447;
      }

      .hazard-panel-header {
        display: flex;
        align-items: flex-end;
        justify-content: space-between;
        gap: 18px;
        flex-wrap: wrap;
        margin-bottom: 12px;
      }

      .hazard-panel-header .panel-title {
        margin-bottom: 5px;
      }

      .patient-selector-inline {
        display: flex;
        align-items: flex-end;
        gap: 10px;
        flex-wrap: wrap;
      }

      .patient-selector-inline .form-group {
        margin-bottom: 0;
      }

      .patient-selector-inline .control-label {
        font-size: 13px;
        margin-bottom: 5px;
      }

      .patient-selector-inline input {
        width: 150px;
      }

      .patient-selector-inline .btn {
        min-width: 135px;
        height: 38px;
      }

      .alert-card {
        border-radius: 14px;
        padding: 16px 18px;
        min-height: 112px;
        margin-bottom: 18px;
        border-left: 7px solid;
        box-shadow: 0 3px 12px rgba(31,45,61,0.08);
      }

      .alert-card-label {
        font-size: 12px;
        text-transform: uppercase;
        letter-spacing: 0.08em;
        font-weight: 800;
        margin-bottom: 7px;
      }

      .alert-card-value {
        font-size: 31px;
        line-height: 1;
        font-weight: 850;
        margin-bottom: 7px;
      }

      .alert-card-detail {
        color: #5f6d79;
        font-size: 12px;
      }

      .alert-red {
        background: #FFEBEE;
        border-left-color: #C62828;
      }

      .alert-orange {
        background: #FFF3E0;
        border-left-color: #EF6C00;
      }

      .alert-yellow {
        background: #FFFDE7;
        border-left-color: #F9A825;
      }

      .alert-green {
        background: #E8F5E9;
        border-left-color: #2E7D32;
      }

      .alert-blue {
        background: #E3F2FD;
        border-left-color: #1565C0;
      }

      .method-note {
        font-size: 12px;
        line-height: 1.45;
        color: #6c7986;
        background: #f7f9fb;
        border-radius: 10px;
        padding: 12px;
        margin-top: 15px;
      }

      table.dataTable thead th {
        background: #243447;
        color: white;
      }

      .selected-patient-box {
        display: inline-block;
        padding: 8px 12px;
        border-radius: 9px;
        background: #eef2f6;
        font-weight: 700;
        margin-bottom: 12px;
      }

      label {
        font-weight: 700;
      }

      .form-control,
      .btn,
      .dropdown-toggle {
        border-radius: 9px !important;
      }

      .app-footer {
        margin-top: 24px;
        padding: 17px 20px;
        background: #162536;
        color: #d7dde5;
        border-radius: 14px 14px 0 0;
        font-size: 16px;
        text-align: center;
      }

      .app-footer a {
        color: #9ec3ff;
        text-decoration: none;
        margin-left: 8px;
        margin-right: 8px;
      }

      .app-footer a:hover {
        color: #ffffff;
        text-decoration: underline;
      }

      .top-rank {
        font-weight: 800;
        color: #243B53;
      }

      .panel-subtitle {
        color: #6B7C93;
        margin-top: -4px;
        margin-bottom: 14px;
        font-size: 14px;
      }

      @media (max-width: 900px) {
        .hazard-panel-header {
          align-items: stretch;
        }

        .patient-selector-inline {
          width: 100%;
        }

        .patient-selector-inline .form-group {
          flex: 1 1 180px;
        }

        .patient-selector-inline input {
          width: 100%;
        }

        .patient-selector-inline .btn {
          flex: 1 1 150px;
        }
      }
    ")),
    tags$script(
      HTML("
        Shiny.addCustomMessageHandler('hazardCards', function(x) {
          const values = {
            'hazard-card-red-value': x.red_value,
            'hazard-card-red-detail': x.red_detail,
            'hazard-card-orange-value': x.orange_value,
            'hazard-card-orange-detail': x.orange_detail,
            'hazard-card-yellow-value': x.yellow_value,
            'hazard-card-yellow-detail': x.yellow_detail,
            'hazard-card-green-value': x.green_value,
            'hazard-card-green-detail': x.green_detail,
            'hazard-card-blue-value': x.blue_value,
            'hazard-card-blue-detail': x.blue_detail,
            'hazard-card-total-value': x.total_value,
            'hazard-card-total-detail': x.total_detail
          };

          Object.keys(values).forEach(function(id) {
            const element = document.getElementById(id);
            if (element) {
              element.textContent = values[id];
            }
          });
        });
      ")
    )
  ),

  div(
    class = "dashboard-header",
    h1("Real-Time Patient Hazard Monitoring", class = "dashboard-title"),
    p(
      "Real-time patient monitoring using posterior hazard predictions across length of stay.",
      class = "dashboard-subtitle"
    )
  ),

  fluidRow(
    column(
      width = 3,
      div(
        class = "control-panel",
        div("Alert settings", class = "section-label"),

        selectInput(
          "horizon_days",
          "LOS horizon",
          choices = setNames(
            available_horizons,
            paste0(available_horizons, " days")
          ),
          selected = 7
        ),

        selectInput(
          "severity_filter",
          "Disease severity",
          choices = c("All", "High severity", "Low severity"),
          selected = "All"
        ),

        pickerInput(
          inputId = "alert_filter",
          label = "Alert levels",
          choices = alert_levels,
          selected = alert_levels,
          multiple = TRUE,
          options = pickerOptions(
            actionsBox = TRUE,
            selectedTextFormat = "count > 3"
          )
        ),

        div(
          class = "method-note",
          strong("Prototype rule: "),
          "alerts use posterior hazard predictions and information available during ",
          "the hospitalization. They are empirical and relative to the cohort at the ",
          "selected LOS horizon, and are not yet validated clinical triage categories."
        )
      )
    ),

    column(
      width = 9,

      fluidRow(
        column(
          2,
          div(
            class = "alert-card alert-red",
            div("Critical", class = "alert-card-label"),
            
            div(
              id = "hazard-card-red-value",
              class = "alert-card-value",
              "0"
            ),
            div(
              id = "hazard-card-red-detail",
              class = "alert-card-detail",
              "0.0% of patients"
            )
          )
        ),
        column(
          2,
          div(
            class = "alert-card alert-orange",
            div("Very high", class = "alert-card-label"),
            
            div(
              id = "hazard-card-orange-value",
              class = "alert-card-value",
              "0"
            ),
            div(
              id = "hazard-card-orange-detail",
              class = "alert-card-detail",
              "0.0% of patients"
            )
          )
        ),
        column(
          2,
          div(
            class = "alert-card alert-yellow",
            div("High", class = "alert-card-label"),
            
            div(
              id = "hazard-card-yellow-value",
              class = "alert-card-value",
              "0"
            ),
            div(
              id = "hazard-card-yellow-detail",
              class = "alert-card-detail",
              "0.0% of patients"
            )
          )
        ),
        column(
          2,
          div(
            class = "alert-card alert-green",
            div("Moderate", class = "alert-card-label"),
            
            div(
              id = "hazard-card-green-value",
              class = "alert-card-value",
              "0"
            ),
            div(
              id = "hazard-card-green-detail",
              class = "alert-card-detail",
              "0.0% of patients"
            )
          )
        ),
        column(
          2,
          div(
            class = "alert-card alert-blue",
            div("Lower", class = "alert-card-label"),
            
            div(
              id = "hazard-card-blue-value",
              class = "alert-card-value",
              "0"
            ),
            div(
              id = "hazard-card-blue-detail",
              class = "alert-card-detail",
              "0.0% of patients"
            )
          )
        ),
        column(
          2,
          div(
            class = "alert-card",
            style = "background:#FFFFFF; border-left-color:#455A64;",
            div("Total evaluated", class = "alert-card-label"),
            
            div(
              id = "hazard-card-total-value",
              class = "alert-card-value",
              "0"
            ),
            div(
              id = "hazard-card-total-detail",
              class = "alert-card-detail",
              "Waiting for filters"
            )
          )
        )
      ),

      div(
        class = "content-panel",
        h3("Prioritized patient alerts", class = "panel-title"),
        DTOutput("alert_table")
      ),

      div(
        class = "content-panel",
        div(
          class = "hazard-panel-header",
          div(
            h3(
              "Selected patient posterior hazard trajectory",
              class = "panel-title"
            ),
            div(
              "Select a patient from the table or enter an ID.",
              class = "panel-subtitle"
            )
          ),
          div(
            class = "patient-selector-inline",
            numericInput(
              inputId = "patient_id_input",
              label = "Patient ID",
              value = NA,
              min = 1,
              step = 1
            ),
            actionButton(
              inputId = "load_patient",
              label = "Load patient",
              icon = icon("search")
            )
          )
        ),
        uiOutput("selected_patient_summary"),
        plotlyOutput("patient_hazard_plot", height = "520px")
      ),

      div(
        class = "content-panel",
        h3("Hazard distribution at the selected horizon", class = "panel-title"),
        plotlyOutput("hazard_distribution_plot", height = "430px")
      ),

      div(
        class = "content-panel",
        h3("Alert classification rules", class = "panel-title"),
        DTOutput("threshold_table")
      )
    )
  ),

  tags$footer(
    class = "app-footer",
    HTML(
      "© 2026 Felipe Barletta | All Rights Reserved |
       <a href='https://www.linkedin.com/in/felipe-emanoel-barletta-mendes-b54914b2/'
          target='_blank' rel='noopener noreferrer'>
         LinkedIn
       </a> |
       <a href='https://github.com/'
          target='_blank' rel='noopener noreferrer'>
         GitHub
       </a>"
    )
  )
)

# ============================================================
# SERVER
# ============================================================

server <- function(input, output, session) {

  active_horizon <- reactive({
    req(input$horizon_days)
    as.numeric(input$horizon_days)
  })

  horizon_predictions <- reactive({
    horizon <- active_horizon()

    pred <- nearest_prediction(model_ix, horizon) %>%
      left_join(patient_info, by = "id_pat")

    thresholds <- quantile(
      pred$hazard,
      probs = c(0.50, 0.75, 0.90, 0.95),
      na.rm = TRUE,
      names = FALSE
    )

    names(thresholds) <- c("p50", "p75", "p90", "p95")

    pred %>%
      mutate(
        Alert = assign_alert(hazard, thresholds),
        Alert = factor(Alert, levels = alert_levels),
        percentile = rank(hazard, ties.method = "average") / n() * 100,
        horizon_difference = abs(los_days - horizon)
      ) %>%
      arrange(Alert, desc(hazard))
  })

  card_population <- reactive({
    req(input$severity_filter)

    dat <- horizon_predictions()

    if (!identical(input$severity_filter, "All")) {
      dat <- dat %>%
        filter(severity == input$severity_filter)
    }

    dat
  })

  filtered_alerts <- reactive({
    dat <- horizon_predictions()

    if (!identical(input$severity_filter, "All")) {
      dat <- dat %>%
        filter(severity == input$severity_filter)
    }

    selected_alerts <- input$alert_filter

    if (is.null(selected_alerts)) {
      selected_alerts <- alert_levels
    }

    if (length(selected_alerts) > 0L) {
      dat <- dat %>%
        filter(as.character(Alert) %in% selected_alerts)
    } else {
      dat <- dat[0, , drop = FALSE]
    }

    dat
  })

  alert_counts <- reactive({
    req(
      input$horizon_days,
      input$severity_filter
    )

    dat <- card_population()

    counts <- table(
      factor(
        as.character(dat$Alert),
        levels = alert_levels
      )
    )

    stats::setNames(
      as.integer(counts),
      alert_levels
    )
  })

  observe({
    req(
      input$horizon_days,
      input$severity_filter
    )

    counts <- alert_counts()
    total <- sum(counts)

    get_value <- function(level) {
      value <- as.integer(counts[[level]])
      if (length(value) == 0L || is.na(value)) 0L else value
    }

    get_percentage <- function(level) {
      value <- get_value(level)
      if (total > 0L) 100 * value / total else 0
    }

    session$sendCustomMessage(
      "hazardCards",
      list(
        red_value = paste(format(get_value("Red"), big.mark = ","), "patients"),
        red_detail = sprintf(
          "%.1f%% of patients",
          get_percentage("Red")
        ),
        orange_value = paste(
          format(get_value("Orange"), big.mark = ","),
          "patients"
        ),
        orange_detail = sprintf(
          "%.1f%% of patients",
          get_percentage("Orange")
        ),
        yellow_value = paste(
          format(get_value("Yellow"), big.mark = ","),
          "patients"
        ),
        yellow_detail = sprintf(
          "%.1f%% of patients",
          get_percentage("Yellow")
        ),
        green_value = paste(
          format(get_value("Green"), big.mark = ","),
          "patients"
        ),
        green_detail = sprintf(
          "%.1f%% of patients",
          get_percentage("Green")
        ),
        blue_value = paste(
          format(get_value("Blue"), big.mark = ","),
          "patients"
        ),
        blue_detail = sprintf(
          "%.1f%% of patients",
          get_percentage("Blue")
        ),
        total_value = paste(format(total, big.mark = ","), "patients"),
        total_detail = paste0(
          "At approximately ",
          as.numeric(input$horizon_days),
          " LOS days"
        )
      )
    )
  })

  selected_patient_id <- reactiveVal(NULL)

  observeEvent(input$load_patient, {
    req(input$patient_id_input)

    patient_id <- suppressWarnings(as.numeric(input$patient_id_input))

    validate(
      need(
        is.finite(patient_id),
        "Enter a valid numeric patient ID."
      )
    )

    available_ids <- model_ix %>%
      distinct(id_pat) %>%
      pull(id_pat)

    if (!patient_id %in% available_ids) {
      showNotification(
        paste("Patient", patient_id, "was not found in Model IX predictions."),
        type = "error",
        duration = 5
      )
      return()
    }

    selected_patient_id(patient_id)
  })


  output$alert_table <- renderDT({
    dat <- filtered_alerts()

    validate(
      need(
        nrow(dat) > 0,
        "No patients match the selected filters."
      )
    )

    table_dat <- dat %>%
      transmute(
        Patient = as.character(id_pat),
        Alert = as.character(Alert),
        `Predicted hazard` = round(as.numeric(hazard), 5),
        `95% CrI lower` = round(as.numeric(hazard_lower), 5),
        `95% CrI upper` = round(as.numeric(hazard_upper), 5),
        Percentile = round(as.numeric(percentile), 1),
        `Prediction LOS (days)` = round(as.numeric(los_days), 1),
        Severity = as.character(severity)
      ) %>%
      as.data.frame()

    DT::datatable(
      table_dat,
      rownames = FALSE,
      selection = "single",
      filter = "top",
      options = list(
        pageLength = 12,
        scrollX = TRUE,
        searchDelay = 250,
        order = list(list(2, "desc"))
      )
    ) %>%
      DT::formatStyle(
        "Alert",
        target = "row",
        backgroundColor = DT::styleEqual(
          alert_levels,
          unname(alert_backgrounds[alert_levels])
        ),
        borderLeft = DT::styleEqual(
          alert_levels,
          paste0("6px solid ", unname(alert_colors[alert_levels]))
        )
      ) %>%
      DT::formatStyle(
        "Alert",
        fontWeight = "bold",
        color = DT::styleEqual(
          alert_levels,
          unname(alert_colors[alert_levels])
        )
      )
  })

  observeEvent(input$alert_table_rows_selected, {
    row_index <- input$alert_table_rows_selected
    dat <- filtered_alerts()

    if (
      length(row_index) == 1L &&
      row_index >= 1L &&
      row_index <= nrow(dat)
    ) {
      patient_id <- as.numeric(dat$id_pat[[row_index]])

      updateNumericInput(
        session,
        inputId = "patient_id_input",
        value = patient_id
      )

      selected_patient_id(patient_id)
    }
  })

  selected_patient_alert <- eventReactive(
    list(
      selected_patient_id(),
      input$horizon_days
    ),
    {
      req(
        selected_patient_id(),
        input$horizon_days
      )

      current_horizon <- as.numeric(input$horizon_days)

      nearest_prediction(
        model_ix %>%
          filter(id_pat == selected_patient_id()),
        current_horizon
      ) %>%
        left_join(patient_info, by = "id_pat") %>%
        mutate(
          Alert = assign_alert(
            hazard,
            {
              all_predictions <- nearest_prediction(
                model_ix,
                current_horizon
              )

              thresholds <- quantile(
                all_predictions$hazard,
                probs = c(0.50, 0.75, 0.90, 0.95),
                na.rm = TRUE,
                names = FALSE
              )

              stats::setNames(
                thresholds,
                c("p50", "p75", "p90", "p95")
              )
            }
          ),
          Alert = factor(
            Alert,
            levels = alert_levels
          ),
          percentile = {
            all_predictions <- nearest_prediction(
              model_ix,
              current_horizon
            )

            mean(
              all_predictions$hazard <= hazard[[1]],
              na.rm = TRUE
            ) * 100
          }
        ) %>%
        slice_head(n = 1)
    },
    ignoreInit = FALSE
  )

  selected_patient_curve <- reactive({
    req(selected_patient_id())

    model_ix %>%
      filter(id_pat == selected_patient_id()) %>%
      arrange(los_days) %>%
      distinct(los_days, .keep_all = TRUE)
  })

  cohort_reference_curve <- reactive({
    horizon <- active_horizon()

    dat <- model_ix %>%
      left_join(patient_info, by = "id_pat") %>%
      filter(
        is.finite(los_days),
        is.finite(hazard),
        los_days >= 0,
        los_days <= horizon
      )

    if (!identical(input$severity_filter, "All")) {
      dat <- dat %>%
        filter(severity == input$severity_filter)
    }

    validate(
      need(
        nrow(dat) >= 10,
        "There are not enough cohort predictions to estimate a reference curve."
      )
    )

    # Aggregate nearby LOS values into a stable empirical posterior profile.
    n_bins <- min(40L, max(8L, floor(sqrt(nrow(dat)))))

    breaks <- unique(
      quantile(
        dat$los_days,
        probs = seq(0, 1, length.out = n_bins + 1L),
        na.rm = TRUE
      )
    )

    validate(
      need(
        length(breaks) >= 3L,
        "There is insufficient LOS variation to estimate a reference curve."
      )
    )

    dat %>%
      mutate(
        los_bin = cut(
          los_days,
          breaks = breaks,
          include.lowest = TRUE,
          ordered_result = TRUE
        )
      ) %>%
      filter(!is.na(los_bin)) %>%
      group_by(los_bin) %>%
      summarise(
        los_days = median(los_days, na.rm = TRUE),
        hazard = median(hazard, na.rm = TRUE),
        hazard_lower = median(hazard_lower, na.rm = TRUE),
        hazard_upper = median(hazard_upper, na.rm = TRUE),
        n = n(),
        .groups = "drop"
      ) %>%
      filter(n >= 3L) %>%
      arrange(los_days)
  })

  selected_profile_curve <- reactive({
    req(selected_patient_id())

    patient_now <- selected_patient_alert()

    validate(
      need(
        nrow(patient_now) > 0,
        "No patient profile is available."
      )
    )

    patient_los <- as.numeric(patient_now$los_days[[1]])
    selected_horizon <- as.numeric(input$horizon_days)
    selected_severity <- patient_now$severity[[1]]

    profile_data <- model_ix %>%
      left_join(patient_info, by = "id_pat") %>%
      filter(
        severity == selected_severity,
        is.finite(los_days),
        is.finite(hazard),
        is.finite(hazard_lower),
        is.finite(hazard_upper),
        los_days >= 0,
        los_days <= selected_horizon
      )

    validate(
      need(
        nrow(profile_data) >= 10,
        "There are not enough predictions for this patient profile."
      )
    )

    # Aggregate the Model IX posterior predictions at each observed LOS.
    profile_summary <- profile_data %>%
      group_by(los_days) %>%
      summarise(
        hazard = median(hazard, na.rm = TRUE),
        hazard_lower = median(hazard_lower, na.rm = TRUE),
        hazard_upper = median(hazard_upper, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      arrange(los_days) %>%
      filter(
        is.finite(los_days),
        is.finite(hazard),
        is.finite(hazard_lower),
        is.finite(hazard_upper)
      )

    validate(
      need(
        nrow(profile_summary) >= 2,
        "There is insufficient LOS variation to estimate the curve."
      )
    )

    # Add LOS = 0 by extending the earliest posterior estimate when needed.
    if (min(profile_summary$los_days) > 0) {
      profile_summary <- bind_rows(
        profile_summary %>% slice_head(n = 1) %>% mutate(los_days = 0),
        profile_summary
      )
    }

    grid <- seq(0, patient_los, length.out = 140)

    interpolate_curve <- function(x, y, xout) {
      keep <- is.finite(x) & is.finite(y)
      x <- x[keep]
      y <- y[keep]

      ord <- order(x)
      x <- x[ord]
      y <- y[ord]

      unique_index <- !duplicated(x)
      x <- x[unique_index]
      y <- y[unique_index]

      if (length(x) >= 4L) {
        stats::spline(
          x = x,
          y = y,
          xout = xout,
          method = "natural"
        )$y
      } else {
        stats::approx(
          x = x,
          y = y,
          xout = xout,
          method = "linear",
          rule = 2
        )$y
      }
    }

    curve <- tibble(
      los_days = grid,
      hazard = interpolate_curve(
        profile_summary$los_days,
        profile_summary$hazard,
        grid
      ),
      hazard_lower = interpolate_curve(
        profile_summary$los_days,
        profile_summary$hazard_lower,
        grid
      ),
      hazard_upper = interpolate_curve(
        profile_summary$los_days,
        profile_summary$hazard_upper,
        grid
      )
    ) %>%
      filter(
        is.finite(hazard),
        is.finite(hazard_lower),
        is.finite(hazard_upper)
      ) %>%
      mutate(
        hazard_lower = pmin(hazard_lower, hazard),
        hazard_upper = pmax(hazard_upper, hazard)
      )

    validate(
      need(
        nrow(curve) >= 2,
        "The Model IX curve could not be estimated."
      )
    )

    # Patient-specific calibration:
    # retain the smooth temporal shape of the Model IX profile, but force
    # the posterior mean and 95% CrI to coincide with the selected patient's
    # prediction at the patient's actual LOS.
    calibration_point <- curve %>%
      slice_min(
        order_by = abs(los_days - patient_los),
        n = 1,
        with_ties = FALSE
      )

    patient_hazard <- as.numeric(patient_now$hazard[[1]])
    patient_lower <- as.numeric(patient_now$hazard_lower[[1]])
    patient_upper <- as.numeric(patient_now$hazard_upper[[1]])

    validate(
      need(
        all(
          is.finite(c(
            patient_hazard,
            patient_lower,
            patient_upper,
            calibration_point$hazard[[1]],
            calibration_point$hazard_lower[[1]],
            calibration_point$hazard_upper[[1]]
          ))
        ),
        "The patient-specific calibration values are not finite."
      ),
      need(
        all(
          c(
            calibration_point$hazard[[1]],
            calibration_point$hazard_lower[[1]],
            calibration_point$hazard_upper[[1]]
          ) > 0
        ),
        "The profile endpoint must be positive for hazard calibration."
      )
    )

    scale_mean <- patient_hazard / calibration_point$hazard[[1]]
    scale_lower <- patient_lower / calibration_point$hazard_lower[[1]]
    scale_upper <- patient_upper / calibration_point$hazard_upper[[1]]

    curve <- curve %>%
      mutate(
        hazard = hazard * scale_mean,
        hazard_lower = hazard_lower * scale_lower,
        hazard_upper = hazard_upper * scale_upper,
        hazard_lower = pmin(hazard_lower, hazard),
        hazard_upper = pmax(hazard_upper, hazard)
      )

    # Guarantee exact agreement at the patient's actual prediction LOS,
    # while allowing the curve to continue to the selected horizon.
    patient_row <- which.min(abs(curve$los_days - patient_los))
    curve$los_days[[patient_row]] <- patient_los
    curve$hazard[[patient_row]] <- patient_hazard
    curve$hazard_lower[[patient_row]] <- patient_lower
    curve$hazard_upper[[patient_row]] <- patient_upper

    curve %>%
      arrange(los_days)
  })

  output$selected_patient_summary <- renderUI({
    validate(
      need(
        !is.null(selected_patient_id()),
        "Enter a patient ID or click a row in the table."
      )
    )

    info <- selected_patient_alert()

    validate(
      need(nrow(info) > 0, "No alert information is available.")
    )

    level <- as.character(info$Alert[[1]])

    div(
      class = "selected-patient-box",
      style = paste0(
        "border-left:6px solid ", alert_colors[[level]], ";"
      ),
      paste0(
        "Patient ", info$id_pat[[1]],
        " | Alert: ", level,
        " | Hazard: ", signif(info$hazard[[1]], 4),
        " | Prediction LOS: ", round(info$los_days[[1]], 1), " days",
        " | Selected horizon: ", as.numeric(input$horizon_days), " days",
        " | Percentile: ", round(info$percentile[[1]], 1),
        " | ", info$severity[[1]]
      )
    )
  })

  output$patient_hazard_plot <- renderPlotly({
    validate(
      need(
        !is.null(selected_patient_id()),
        paste0(
          "Enter a patient ID and click Load patient, ",
          "or click a row in the table."
        )
      )
    )

    curve <- selected_profile_curve()
    alert_info <- selected_patient_alert()

    validate(
      need(nrow(alert_info) > 0, "No alert information is available."),
      need(nrow(curve) >= 2, "No Model IX curve is available.")
    )

    level <- as.character(alert_info$Alert[[1]])
    patient_los <- as.numeric(alert_info$los_days[[1]])
    selected_horizon <- as.numeric(input$horizon_days)

    patient_point <- tibble(
      los_days = patient_los,
      hazard = as.numeric(alert_info$hazard[[1]])
    )

    p <- ggplot(curve, aes(x = los_days, y = hazard)) +
      geom_ribbon(
        aes(ymin = hazard_lower, ymax = hazard_upper),
        fill = "#B5B5B5",
        alpha = 0.20
      ) +
      geom_line(
        aes(y = hazard_lower),
        linetype = "dashed",
        linewidth = 0.75,
        color = "#555555"
      ) +
      geom_line(
        aes(y = hazard_upper),
        linetype = "dashed",
        linewidth = 0.75,
        color = "#555555"
      ) +
      geom_line(
        linewidth = 1.35,
        color = "#111111",
        lineend = "round"
      ) +
      geom_vline(
        xintercept = selected_horizon,
        linetype = "dashed",
        linewidth = 0.80,
        color = "#111111"
      ) +
      geom_vline(
        xintercept = patient_los,
        linetype = "dotted",
        linewidth = 0.70,
        color = alert_colors[[level]]
      ) +
      geom_point(
        data = patient_point,
        aes(x = los_days, y = hazard),
        inherit.aes = FALSE,
        size = 4.2,
        color = alert_colors[[level]]
      ) +
      annotate(
        "text",
        x = patient_los,
        y = patient_point$hazard,
        label = paste0(
          "Patient ", alert_info$id_pat[[1]],
          "
LOS = ", round(patient_los, 1), " days"
        ),
        hjust = 1.05,
        vjust = -0.55,
        size = 3.3
      ) +
      scale_x_continuous(
        limits = c(0, patient_los),
        expand = expansion(mult = c(0.01, 0.03))
      ) +
      labs(
        x = "Length of stay (days)",
        y = "Posterior predicted hazard",
        subtitle = paste0(
          "Patient-calibrated hazard profile — ",
          tolower(alert_info$severity[[1]]),
          "; posterior mean and 95% CrI"
        )
      ) +
      theme_minimal(base_size = 13) +
      theme(
        panel.grid.minor = element_blank(),
        axis.title = element_text(face = "bold"),
        plot.subtitle = element_text(color = "#5F6D79")
      )

    plotly::ggplotly(p, tooltip = c("x", "y")) %>%
      plotly::config(displaylogo = FALSE)
  })

  output$hazard_distribution_plot <- renderPlotly({
    req(input$horizon_days)

    current_horizon <- as.numeric(input$horizon_days)
    pred <- horizon_predictions()

    validate(
      need(
        nrow(pred) > 0,
        "No hazard predictions are available at this horizon."
      )
    )

    thresholds <- quantile(
      pred$hazard,
      probs = c(0.50, 0.75, 0.90, 0.95, 0.99),
      na.rm = TRUE,
      names = FALSE
    )

    threshold_df <- tibble(
      percentile = c("P50", "P75", "P90", "P95", "P99"),
      hazard = as.numeric(thresholds)
    )

    # Recompute the selected patient's prediction from the SAME
    # horizon-specific dataset used by the density plot.
    selected_now <- NULL

    if (!is.null(selected_patient_id())) {
      selected_now <- pred %>%
        filter(id_pat == selected_patient_id()) %>%
        slice_head(n = 1)
    }

    p <- ggplot(
      pred,
      aes(x = hazard)
    ) +
      geom_histogram(
        aes(y = after_stat(density)),
        bins = 45,
        fill = "#D9E2EC",
        color = "white",
        linewidth = 0.25
      ) +
      geom_density(
        linewidth = 1.05,
        color = "#243B53"
      ) +
      geom_vline(
        data = threshold_df,
        aes(xintercept = hazard),
        linetype = "dashed",
        linewidth = 0.55,
        color = "#7B8794"
      )

    if (!is.null(selected_now) && nrow(selected_now) > 0) {
      patient_id <- as.numeric(selected_now$id_pat[[1]])
      patient_hazard <- as.numeric(selected_now$hazard[[1]])
      patient_percentile <- as.numeric(selected_now$percentile[[1]])
      patient_level <- as.character(selected_now$Alert[[1]])

      validate(
        need(
          is.finite(patient_hazard),
          "The selected patient's hazard is not available."
        )
      )

      patient_marker <- tibble(
        hazard = patient_hazard,
        density = 0
      )

      p <- p +
        geom_vline(
          xintercept = patient_hazard,
          linewidth = 1.25,
          color = alert_colors[[patient_level]]
        ) +
        geom_point(
          data = patient_marker,
          aes(x = hazard, y = density),
          inherit.aes = FALSE,
          size = 3.8,
          color = alert_colors[[patient_level]]
        ) +
        annotate(
          "text",
          x = patient_hazard,
          y = Inf,
          label = paste0(
            "Patient ", patient_id,
            "
Hazard = ", signif(patient_hazard, 5),
            "
Percentile = ", round(patient_percentile, 1)
          ),
          hjust = -0.05,
          vjust = 1.15,
          size = 3.5,
          color = alert_colors[[patient_level]]
        )
    }

    p <- p +
      labs(
        x = "Posterior predicted hazard",
        y = "Density",
        subtitle = paste0(
          "Cohort distribution at the ",
          current_horizon,
          "-day LOS horizon"
        )
      ) +
      theme_minimal(base_size = 13) +
      theme(
        panel.grid.minor = element_blank(),
        axis.title = element_text(face = "bold")
      )

    distribution_source <- paste0(
      "hazard_distribution_",
      ifelse(
        is.null(selected_patient_id()),
        "none",
        selected_patient_id()
      ),
      "_horizon_",
      current_horizon,
      "_",
      as.integer(Sys.time())
    )

    ggplotly(
      p,
      tooltip = c("x", "y"),
      source = distribution_source
    )
  })

  output$threshold_table <- renderDT({
    pred <- horizon_predictions()

    thresholds <- quantile(
      pred$hazard,
      probs = c(0.50, 0.75, 0.90, 0.95),
      na.rm = TRUE,
      names = FALSE
    )

    threshold_df <- tibble(
      `Alert level` = c(
        "Blue",
        "Green",
        "Yellow",
        "Orange",
        "Red"
      ),
      `Interpretation` = c(
        "Lower predicted hazard",
        "Moderate predicted hazard",
        "High predicted hazard",
        "Very high predicted hazard",
        "Critical predicted hazard"
      ),
      `Empirical rule` = c(
        "Below the 50th percentile",
        "50th to below the 75th percentile",
        "75th to below the 90th percentile",
        "90th to below the 95th percentile",
        "95th percentile or higher"
      ),
      `Hazard interval` = c(
        paste0("< ", signif(thresholds[[1]], 5)),
        paste0(
          signif(thresholds[[1]], 5),
          " to < ",
          signif(thresholds[[2]], 5)
        ),
        paste0(
          signif(thresholds[[2]], 5),
          " to < ",
          signif(thresholds[[3]], 5)
        ),
        paste0(
          signif(thresholds[[3]], 5),
          " to < ",
          signif(thresholds[[4]], 5)
        ),
        paste0("≥ ", signif(thresholds[[4]], 5))
      )
    )

    DT::datatable(
      threshold_df,
      rownames = FALSE,
      options = list(
        dom = "t",
        ordering = FALSE,
        pageLength = 5
      )
    ) %>%
      DT::formatStyle(
        "Alert level",
        fontWeight = "bold",
        color = DT::styleEqual(
          alert_levels,
          unname(alert_colors[alert_levels])
        )
      ) %>%
      DT::formatStyle(
        "Alert level",
        target = "row",
        backgroundColor = DT::styleEqual(
          alert_levels,
          unname(alert_backgrounds[alert_levels])
        ),
        borderLeft = DT::styleEqual(
          alert_levels,
          paste0(
            "6px solid ",
            unname(alert_colors[alert_levels])
          )
        )
      )
  })
}

shinyApp(ui, server)
