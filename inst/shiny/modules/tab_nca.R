#' Module handling NCA analysis pipeline.
#'
#' @details
#' Handles raw data processing into `PKNCA` objects, runs the NCA analysis and displays
#' results in various formats.
#' 1. `pknca_data` object is created with the help of `PKNCA` package.
#' 2. With `nca_setup.R` and `slope_selector.R` modules, starting settings are gathered and applied
#'    to the `pknca_data`, creating `processed_data` object.
#' 3. `processed_data` is then used to calculate `res_nca` (the actual results of the analysis),
#'    when the user is happy with the settings.
#' 4. Results and other data object are passed to various sub-modules for further post-processing
#'    and display, including modules like `nca_results.R`, `parameter_datasets.R`,
#'    `descriptive_statistics.R` and `additional_analysis.R`
#'
#' @param id Module ID.
#' @param pknca_data Reactive PKNCAdata object from the data tab.
#' @param extra_group_vars Reactive with additional grouping variable names.
#' @param settings_override Reactive with uploaded settings list (or NULL).
#' @param auto_replay_ready ReactiveVal that signals when auto-replay
#'   data processing is complete and NCA can be auto-triggered.
#'
#' @returns List with `res_nca` and `processed_pknca_data` reactives.
tab_nca_ui <- function(id) {
  ns <- NS(id)

  navset_card_pill(
    id = ns("nca_navset"),
    nav_panel(
      "Setup",
      fluid = TRUE,
      actionButton(
        inputId = ns("run_nca"),
        label = "Run NCA",
        icon = icon("play"),
        class = "btn btn-primary",
        width = "100%"
      ),
      nca_setup_ui(ns("nca_setup")),
    ),
    #' Results
    nav_panel(
      "Results", fluid = TRUE,
      div(
        class = "nca-run-container",
        div(
          id = ns("nca_run_overlay"),
          class = "nca-run-overlay",
          "Run NCA first"
        ),
        div(
          style = "position: relative;",
          navset_pill_list(
            widths = c(2, 10),
            nca_results_ui(ns("nca_results")),
            nav_panel(
              "Slopes Information",
              navset_pill(
                nav_panel("Slopes Results", card(reactable_ui(ns("slope_results")),
                                                 class = "border-0 shadow-none")),
                nav_panel("Manual Adjustments", reactable_ui(ns("manual_slopes"))),
              )
            ),
            nav_panel(
              "Descriptive Statistics", descriptive_statistics_ui(ns("descriptive_stats"))
            ),
            nav_panel("Parameter Datasets", parameter_datasets_ui(ns("parameter_datasets"))),
            nav_panel("Parameter Plots", parameter_plots_ui(ns("parameter_plots"))),
            nav_panel(
              "ADPP Exclusions",
              parameter_exclusions_ui(ns("parameter_exclusions"))
            )
          )
        )
      )
    ),
    #' Additional analysis
    nav_panel(
      "Additional Analysis",
      additional_analysis_ui(ns("non_nca"))
    )
  )
}

# .apply_param_exclusions is defined in inst/shiny/functions/utils-exclusions.R

.validate_nca_run <- function(general_settings, processed_pknca_data,
                              auto_nca_running, session) {
  required_selections <- list(
    analyte = general_settings$analyte(),
    specimen = general_settings$pcspec(),
    profile = general_settings$profile()
  )
  missing_selections <- names(required_selections)[vapply(
    required_selections,
    function(selection) is.null(selection) || length(selection) == 0,
    logical(1)
  )]

  if (length(missing_selections) > 0) {
    showNotification(
      paste0(
        "Select at least one ",
        paste(missing_selections, collapse = ", "),
        " before running NCA."
      ),
      type = "error", duration = NULL
    )
    return(NULL)
  }

  pknca_data <- processed_pknca_data()
  req(pknca_data)

  if (nrow(pknca_data$intervals) == 0) {
    log_error("No valid NCA intervals available")
    if (auto_nca_running()) {
      auto_nca_running(FALSE)
      session$userData$auto_replay_active <- FALSE
      shiny::removeModal()
      showNotification(
        paste(
          "Session restored but NCA could not be auto-run:",
          "no valid intervals are available for the current data and settings.",
          "Please adjust settings and run NCA manually."
        ),
        type = "warning", duration = 10
      )
    } else {
      showNotification(
        paste(
          "NCA cannot run because no valid intervals are available",
          "for the current data and settings.",
          "Review selections, filters, and parameter settings."
        ),
        type = "error", duration = NULL
      )
    }
    return(NULL)
  }

  interval_logicals <- vapply(pknca_data$intervals, is.logical, logical(1))
  if (all(!unlist(pknca_data$intervals[interval_logicals]))) {
    log_error("Invalid parameters")
    if (auto_nca_running()) {
      auto_nca_running(FALSE)
      session$userData$auto_replay_active <- FALSE
      shiny::removeModal()
      showNotification(
        paste(
          "Session restored but NCA could not be auto-run:",
          "no suitable parameters for this dataset.",
          "Please adjust settings and run NCA manually."
        ),
        type = "warning", duration = 10
      )
    } else {
      showNotification(
        paste(
          "No suitable parameters selected for NCA calculation.",
          "Please go back and select parameters suitable for the data."
        ),
        type = "error", duration = NULL
      )
    }
    return(NULL)
  }

  pknca_data
}

tab_nca_server <- function(id, pknca_data, extra_group_vars, settings_override,
                           auto_replay_ready) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    #' Setup session-wide object for storing data units. Units can be edited by the user on
    #' various steps of the workflow (pre- and post-NCA calculation) and the whole application
    #' should respect the units, regardless of location.
    session$userData$units_table <- reactiveVal(NULL)

    adnca_data <- reactive(pknca_data()$conc$data)

    # #' NCA Setup module
    nca_setup <- nca_setup_server(
      "nca_setup",
      adnca_data,
      pknca_data,
      extra_group_vars,
      settings_override
    )

    processed_pknca_data <- nca_setup$processed_pknca_data
    settings <- nca_setup$settings
    general_settings <- nca_setup$general_settings

    ratio_table <- nca_setup$ratio_table
    slope_rules <- nca_setup$slope_rules

    # This will be saved in the results zip folder
    session$userData$settings <- settings
    session$userData$ratio_table <- ratio_table
    session$userData$slope_rules <- slope_rules

    reactable_server("manual_slopes",
                     reactive(slope_rules()),
                     columns = NULL)

    # Auto-replay: trigger NCA run once settings are applied and data is ready.
    # Debounces processed_pknca_data to wait for the full settings cascade
    # (analyte → pcspec → profile → parameters → data object) to settle.
    auto_nca_pending <- reactiveVal(FALSE)
    auto_nca_running <- reactiveVal(FALSE)
    pknca_data_debounced <- processed_pknca_data %>% debounce(1000)

    observeEvent(auto_replay_ready(), {
      req(auto_replay_ready())
      target <- session$userData$auto_replay_target_tab %||% ""
      nca_ran <- isTRUE(session$userData$auto_replay_nca_ran)
      if (target == "nca" && nca_ran) {
        auto_nca_pending(TRUE)
        # Safety: if NCA auto-run doesn't trigger within 10s, dismiss popup
        shinyjs::delay(10000, {
          if (auto_nca_pending()) {
            auto_nca_pending(FALSE)
            session$userData$auto_replay_active <- FALSE
            shiny::removeModal()
            log_warn("Auto-replay: NCA auto-run timed out.")
            showNotification(
              "Session restored but NCA could not be auto-run. Please run NCA manually.",
              type = "warning", duration = 10
            )
          }
        })
      }
    })

    # Trigger NCA once the debounced data object has settled.
    observeEvent(pknca_data_debounced(), {
      if (!auto_nca_pending()) return()
      auto_nca_pending(FALSE)
      log_info("Auto-replay: triggering NCA calculation.")
      auto_nca_running(TRUE)
      shinyjs::click("run_nca")
    })

    #' Triggers NCA analysis, creating res_nca reactive
    res_nca <- reactive({
      processed_data <- .validate_nca_run(
        general_settings,
        processed_pknca_data,
        auto_nca_running,
        session
      )
      if (is.null(processed_data)) return(NULL)

      if (!auto_nca_running()) {
        loading_popup("Calculating NCA results...")
      }

      log_info("Calculating NCA results...")

      tryCatch({
        # Create env for storing PKNCA run warnings, so that warning messages can be appended
        # from within warning handler without bleeding to global env.
        pknca_warn_env <- new.env()
        pknca_warn_env$warnings <- c()

        # Update units table
        processed_pknca_data <- processed_data
        # Seed the session units table from the (already simplified) data-derived
        # units the first time NCA runs, so automatic changes such as volume unit
        # simplification are captured for export/R-script even when the user never
        # opens the Units modal. isolate() avoids creating a reactive dependency
        # (res_nca both reads and writes units_table).
        if (is.null(isolate(session$userData$units_table()))) {
          isolate(session$userData$units_table(processed_pknca_data$units))
        }
        custom_units <- isolate(session$userData$units_table())
        by_cols <- intersect(names(processed_pknca_data$units), names(custom_units))
        by_cols <- setdiff(by_cols, c("PPSTRESU", "conversion_factor"))
        processed_pknca_data$units <- rows_update(
          processed_pknca_data$units,
          custom_units,
          by = by_cols,
          unmatched = "ignore"
        )

        #' Calculate results
        res <- withCallingHandlers({
          processed_pknca_data %>%
            # Check if there are exclusions that contains a filled reason
            aNCA:::check_valid_pknca_data() %>%
            # Perform PKNCA parameter calculations
            PKNCA_calculate_nca(
              blq_rule = settings()$data_imputation$blq_imputation_rule
            ) %>%
            # Apply standard CDISC names
            mutate(
              PPTESTCD = translate_terms(PPTESTCD, "PKNCA", "PPTESTCD")
            ) %>%
            # Apply flag rules to mark results in the `exclude` column
            PKNCA_hl_rules_exclusion(
              rules = isolate(settings()$flags) %>%
                purrr::keep(\(x) x$is.checked) %>%
                purrr::map(\(x) x$threshold)
            ) %>%
            # Add parameter ratio calculations
            calculate_table_ratios(ratio_table = ratio_table()) %>%
            # Keep only parameters requested by the user
            remove_pp_not_requested()
        },
        warning = function(w) {
          parsed <- .parse_pknca_warning(w)
          if (!is.null(parsed)) {
            log_warn("Warning during NCA calculation: {conditionMessage(w)}")
            pknca_warn_env$warnings <- append(pknca_warn_env$warnings, parsed)
          }
          invokeRestart("muffleWarning")
        })

        # Display unique warnings thrown by PKNCA run.
        purrr::walk(unique(pknca_warn_env$warnings), function(w) {
          w_message <- paste0("PKNCA run produced a warning: ", w)
          log_warn(w_message)
          showNotification(w_message, type = "warning", duration = 5)
        })

        updateTabsetPanel(session, "nca_navset", selected = "Results")

        log_success("NCA results calculated.")

        res
      }, error = function(e) {
        log_error("Error calculating NCA results:\n{conditionMessage(e)}")
        showNotification(.parse_pknca_error(e), type = "error", duration = NULL)
        NULL
      }, finally = {
        if (auto_nca_running()) {
          auto_nca_running(FALSE)
          session$userData$auto_replay_active <- FALSE
          # Dismiss the "Restoring session..." popup
          shiny::removeModal()
          log_success("Auto-replay: session restored with NCA results.")
        } else {
          # Delay the removal of loading modal to give it enough time to render
          later::later(~shiny::removeModal(session = session), delay = 0.5)
        }
      })
    }) %>%
      bindEvent(input$run_nca)

    # Hide "Run NCA first" overlay when Run NCA is clicked
    observe({
      shinyjs::hide(id = "nca_run_overlay")
    }) %>%
      bindEvent(input$run_nca)

    observe({
      req(res_nca())
      session$userData$final_units <- res_nca()$data$units
      session$userData$nca_ran <- TRUE
    })

    # Parameter exclusions: users can exclude individual PK parameter rows
    # from summary tables and mean plots. Excluded rows get PPSUMXF = "Y" in ADPP.
    param_excl_rows <- parameter_exclusions_server(
      "parameter_exclusions", res_nca
    )

    res_nca_excl <- reactive({
      req(res_nca())
      .apply_param_exclusions(res_nca(), param_excl_rows())
    })

    res_nca_tagged <- reactive(res_nca_excl()$tagged)
    res_nca_filtered <- reactive(res_nca_excl()$filtered)

    #' Show slopes results
    pivoted_slopes <- reactive({
      req(res_nca())
      pivot_wider_pknca_results(res_nca()) %>%
        select(
          any_of(c("USUBJID", "ATPTREF", "PARAM", "PCSPEC")),
          starts_with("LAMZ"),
          starts_with("lambda.z"),
          starts_with("R2ADJ"),
          "Exclude"
        )
    })

    reactable_server(
      "slope_results",
      pivoted_slopes,
      defaultPageSize = 10,
      pageSizeOptions = reactive(c(10, 25, 50, nrow(pivoted_slopes()))),
      download_buttons = c("csv", "xlsx"),
      file_name = function() paste0("NCA_Slope_Results_", Sys.Date())
    )

    #' Prepares and displays the pivoted NCA results
    nca_results_server(
      "nca_results", processed_pknca_data, res_nca, settings, ratio_table, extra_group_vars
    )

    #' Descriptive statistics module (uses filtered results)
    descriptive_statistics_server("descriptive_stats", res_nca_filtered, extra_group_vars)

    #' Additional analysis module
    additional_analysis_server("non_nca", processed_pknca_data, extra_group_vars)

    #' Parameter datasets module
    cdisc <- parameter_datasets_server(
      "parameter_datasets", res_nca_tagged, extra_group_vars, settings
    )

    #' Parameter plots module
    #' res_nca: base results for picker initialization (stable across exclusion changes)
    #' res_nca_tagged: tagged results with .pp_excl markers for the show-excluded toggle
    parameter_plots_server("parameter_plots", res_nca, res_nca_tagged)

    # return results for use in other modules
    list(
      res_nca = res_nca,
      processed_pknca_data = processed_pknca_data,
      adpp = reactive(cdisc()$adpp)
    )
  })
}

#'
#' Parses error from results calculation pipeline into a html-formatted message ready
#' to be displayed in the interface.
#'
#' @param e Error object.
#' @returns String with html-formatted error message.
.parse_pknca_error <- function(e) {
  if (inherits(e, "ratio_code_conflict")) return(conditionMessage(e))
  msg <- conditionMessage(e)

  if (grepl("pk.calc.", msg)) {
    # Handle errors from PKNCA package.
    param_of_error <- gsub(".*'pk\\.calc\\.(.*)'.*", "\\1", msg)
    msg <- paste0(
      "Problem in calculation of NCA parameter: ",
      param_of_error,
      "<br><br>", msg,
      "<br><br>If the error is unexpected, please report a bug."
    )

  } else if (grepl("^No reason provided", msg)) {
    # Handle no reason provided erros from the calculation function.
    msg <- msg

  } else {
    # Handle unknown error
    msg <- paste0(
      "Unknown error detected when calculating NCA results,",
      " please inspect the logs and report a bug."
    )
  }

  HTML(gsub("\\\n", "<br>", msg))
}

.parse_pknca_warning <- function(w) {
  msg <- conditionMessage(w)

  # Ignore all warnings that are irrelevant for the user
  irrelevant_regex_warnings <- c(
    "No intervals for data$",
    "^Too few points for half-life"
  )
  if (grepl(paste(irrelevant_regex_warnings, collapse = "|"), msg)) {
    return(NULL)
  }

  # Warning about FREXINT, RCAMINT for non-urine (partial intervals)
  # TODO: At some point these parameters may only be made available for urine data,
  # so this warning may need to be rephrased or removed.
  if (grepl("Units are provided for some but not all parameters; missing for: ae", msg)) {
    msg <- paste0(
      "Urine Parameters (FREXINT, RCAMINT) calculated for non-urine samples ",
      "will return NA values and units"
    )
  }

  HTML(gsub("\\\n", "<br>", msg))
}
