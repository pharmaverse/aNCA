# Tests for TLG option Shiny modules: numeric, text, select
# Uses shiny::testServer() for server-side reactive logic.

# Source all required module files
local({
  library(shiny)
  library(shinyWidgets)
  shiny_dir <- system.file("shiny", package = "aNCA")
  source(
    file.path(shiny_dir, "modules", "tab_tlg", "tlg_option_numeric.R"),
    local = TRUE
  )
  source(
    file.path(shiny_dir, "modules", "tab_tlg", "tlg_option_text.R"),
    local = TRUE
  )
  source(
    file.path(shiny_dir, "modules", "tab_tlg", "tlg_option_select.R"),
    local = TRUE
  )
},
envir = parent.env(environment()))

# ---------------------------------------------------------------------------
# tlg_option_numeric
# ---------------------------------------------------------------------------

describe("tlg_option_numeric_ui", {
  it("returns a numericInput tag with the given default value", {
    opt_def <- list(label = "My Num", default = 42)
    ui   <- tlg_option_numeric_ui("test-numeric", opt_def, data = NULL)
    html <- as.character(ui)
    expect_true(grepl("numeric", html, ignore.case = TRUE))
    expect_true(grepl("42",      html))
  })

  it("falls back to extracting label from id when label is NULL", {
    opt_def <- list(label = NULL, default = 0)
    ui   <- tlg_option_numeric_ui("module-myvar", opt_def, data = NULL)
    html <- as.character(ui)
    expect_true(grepl("myvar", html))
  })
})

describe("tlg_option_numeric_server", {
  it("returns the current numeric input value as a reactive", {
    opt_def       <- list(label = "Num", default = 5)
    reset_trigger <- shiny::reactive(0)

    shiny::testServer(
      tlg_option_numeric_server,
      args = list(
        opt_def       = opt_def,
        data          = shiny::reactive(NULL),
        reset_trigger = reset_trigger
      ),
      {
        session$setInputs(numeric = 10)
        expect_equal(session$getReturned()(), 10)
      }
    )
  })

  it("resets without error when reset_trigger fires", {
    opt_def       <- list(label = "Num", default = 7)
    trigger_count <- shiny::reactiveVal(0)
    reset_trigger <- shiny::reactive(trigger_count())

    expect_no_error(
      shiny::testServer(
        tlg_option_numeric_server,
        args = list(
          opt_def       = opt_def,
          data          = shiny::reactive(NULL),
          reset_trigger = reset_trigger
        ),
        {
          session$setInputs(numeric = 99)
          trigger_count(1)
          session$flushReact()
        }
      )
    )
  })
})

# ---------------------------------------------------------------------------
# tlg_option_text
# ---------------------------------------------------------------------------

describe("tlg_option_text_ui", {
  it("returns a textInput tag with the given default value", {
    opt_def <- list(label = "My Text", default = "hello")
    ui   <- tlg_option_text_ui("test-text", opt_def, data = NULL)
    html <- as.character(ui)
    expect_true(grepl("text",  html, ignore.case = TRUE))
    expect_true(grepl("hello", html))
  })

  it("falls back to extracting label from id when label is NULL", {
    opt_def <- list(label = NULL, default = "")
    ui   <- tlg_option_text_ui("module-myvar", opt_def, data = NULL)
    html <- as.character(ui)
    expect_true(grepl("myvar", html))
  })
})

describe("tlg_option_text_server", {
  it("returns the current text input value as a reactive", {
    opt_def       <- list(label = "Text", default = "default_val")
    reset_trigger <- shiny::reactive(0)

    shiny::testServer(
      tlg_option_text_server,
      args = list(
        opt_def       = opt_def,
        data          = shiny::reactive(NULL),
        reset_trigger = reset_trigger
      ),
      {
        session$setInputs(text = "custom_value")
        expect_equal(session$getReturned()(), "custom_value")
      }
    )
  })

  it("resets without error when reset_trigger fires", {
    opt_def       <- list(label = "Text", default = "orig")
    trigger_count <- shiny::reactiveVal(0)
    reset_trigger <- shiny::reactive(trigger_count())

    expect_no_error(
      shiny::testServer(
        tlg_option_text_server,
        args = list(
          opt_def       = opt_def,
          data          = shiny::reactive(NULL),
          reset_trigger = reset_trigger
        ),
        {
          session$setInputs(text = "changed")
          trigger_count(1)
          session$flushReact()
        }
      )
    )
  })
})

# ---------------------------------------------------------------------------
# tlg_option_select
# ---------------------------------------------------------------------------

describe("tlg_option_select_ui", {
  it("shows the empty-selection label without adding a bulk-select choice", {
    df <- shiny::reactive(data.frame(PARAM = c("Cmax", "AUC", "Cmax")))
    opt_def <- list(choices = "$PARAM", placeholder = "All parameters", multiple = TRUE)
    html <- as.character(shiny::isolate(tlg_option_select_ui("m-param_filter", opt_def, df)))

    expect_match(html, 'data-none-selected-text="All parameters"', fixed = TRUE)
    expect_match(html, 'data-actions-box="true"', fixed = TRUE)
    expect_match(html, '<option value="Cmax">Cmax</option>', fixed = TRUE)
    expect_match(html, '<option value="AUC">AUC</option>', fixed = TRUE)
    expect_false(grepl('<option value=""', html, fixed = TRUE))
    expect_false(grepl(" selected[ =>]", html))
  })

  it("offers no raw parameters when no analyte ratios are configured", {
    df <- shiny::reactive(data.frame(PPCAT = "Drug", PARAM = "Cmax", AVAL = 5))
    opt_def <- list(
      choices = "$PARAM", ratio_type = "analyte",
      placeholder = "All parameters", multiple = TRUE
    )
    html <- as.character(shiny::isolate(tlg_option_select_ui("m-param_filter", opt_def, df)))
    expect_match(html, 'data-none-selected-text="All parameters"')
    expect_false(grepl('<option value=""', html, fixed = TRUE))
    expect_false(grepl('value="Cmax"', html, fixed = TRUE))
  })

  it("returns a searchable single picker with a blank choice", {
    opt_def <- list(
      label    = "Select",
      choices  = c("A", "B", "C"),
      default  = NULL,
      multiple = FALSE
    )
    ui   <- tlg_option_select_ui("test-sel", opt_def, data = NULL)
    html <- as.character(ui)
    expect_true(grepl("A", html))
    expect_true(grepl("B", html))
    expect_true(grepl("C", html))
    expect_match(html, "selectpicker")
    expect_match(html, 'data-live-search="true"', fixed = TRUE)
    expect_match(html, 'data-actions-box="false"', fixed = TRUE)
    expect_match(html, '<option value=""', fixed = TRUE)
  })

  it("offers bulk actions and a count without a blank multi-select choice", {
    opt_def <- list(choices = LETTERS[1:5], multiple = TRUE)
    ui <- shiny::isolate(tlg_option_select_ui(
      "test-sel", opt_def, data = shiny::reactive(data.frame())
    ))
    html <- as.character(ui)
    expect_match(html, 'data-live-search="true"', fixed = TRUE)
    expect_match(html, 'data-actions-box="true"', fixed = TRUE)
    expect_match(html, 'data-selected-text-format="count &gt; 3"', fixed = TRUE)
    expect_false(grepl('<option value=""', html, fixed = TRUE))
    expect_false(grepl(" selected[ =>]", html))
  })

  it("keeps readable statistic labels and their submitted values", {
    opt_def <- list(choices = ".stats", default = "GeoMean", multiple = TRUE)
    html <- as.character(shiny::isolate(tlg_option_select_ui(
      "test-sel", opt_def, data = shiny::reactive(data.frame())
    )))
    expect_match(html, '<option value="GeoMean" selected>Geometric Mean</option>', fixed = TRUE)
    expect_match(html, '<option value="CV_pct">CV%</option>', fixed = TRUE)
    expect_match(html, '<option value="n_blq">Number BLQ</option>', fixed = TRUE)
  })

  it("resolves grouping and urine choices in the picker", {
    sample_data <- shiny::reactive(data.frame(
      SEX = c("F", "M"), PCSPEC = c("SERUM", "URINE"), AVALU = "ng/mL"
    ))
    for (token in c(".groupcols", ".urinespecs")) {
      opt_def <- list(choices = token, default = ".all", multiple = TRUE)
      html <- as.character(shiny::isolate(tlg_option_select_ui(
        "test-sel", opt_def, data = sample_data
      )))
      if (token == ".groupcols") {
        expect_match(html, '<option value="SEX" selected>SEX</option>', fixed = TRUE)
        expect_match(html, '<option value="PCSPEC" selected>PCSPEC</option>', fixed = TRUE)
        expect_false(grepl("AVALU", html, fixed = TRUE))
      } else {
        expect_match(html, '<option value="URINE" selected>URINE</option>', fixed = TRUE)
        expect_false(grepl("SERUM", html, fixed = TRUE))
      }
    }
  })

  it("keeps zero as a selectable default from a numeric data column", {
    sample_data <- shiny::reactive(data.frame(NFRLT = c(0, 1, NA)))
    for (multiple in c(FALSE, TRUE)) {
      opt_def <- list(choices = "$NFRLT", default = 0, multiple = multiple)
      html <- as.character(shiny::isolate(tlg_option_select_ui(
        "test-sel", opt_def, data = sample_data
      )))
      expect_match(html, '<option value="0" selected>0</option>', fixed = TRUE)
      expect_match(html, '<option value="1">1</option>', fixed = TRUE)
      expect_false(grepl('value="NA"', html, fixed = TRUE))
    }
  })

  it("pre-selects the default value when provided", {
    opt_def <- list(
      label    = "Select",
      choices  = c("A", "B"),
      default  = "B",
      multiple = FALSE
    )
    ui   <- tlg_option_select_ui("test-sel", opt_def, data = NULL)
    html <- as.character(ui)
    expect_match(html, '<option value="B" selected>B</option>', fixed = TRUE)
  })

  it("selects all choices when default is '.all'", {
    opt_def <- list(
      label    = "Select",
      choices  = c("X", "Y"),
      default  = ".all",
      multiple = TRUE
    )
    ui   <- tlg_option_select_ui("test-sel", opt_def, data = NULL)
    html <- as.character(ui)
    expect_match(html, '<option value="X" selected>X</option>', fixed = TRUE)
    expect_match(html, '<option value="Y" selected>Y</option>', fixed = TRUE)
  })

  it("selects the PKNCA grouping vars present in the data when default is '.pknca_groups'", {
    sample_data <- shiny::reactive(
      list(conc = list(data = data.frame(TRT01A = "a", PARAM = "b", AVAL = 1)))
    )
    opt_def <- list(
      label    = "Stratify",
      choices  = ".colnames",
      default  = ".pknca_groups",
      multiple = TRUE
    )
    ui <- shiny::isolate(
      tlg_option_select_ui(
        "m-strat_var", opt_def, data = sample_data,
        grouping_vars = shiny::reactive(c("TRT01A", "PARAM", "NOTINDATA"))
      )
    )
    html <- as.character(ui)
    # Grouping vars present in the data are pre-selected...
    expect_true(grepl('value="TRT01A" selected', html))
    expect_true(grepl('value="PARAM" selected', html))
    # ...a non-grouping data column is offered but NOT selected...
    expect_true(grepl('value="AVAL"', html))
    expect_false(grepl('value="AVAL" selected', html))
    # ...and a grouping var absent from the data is not offered at all.
    expect_false(grepl("NOTINDATA", html))
  })

  it("falls back to nothing selected for '.pknca_groups' when no groups are available", {
    sample_data <- shiny::reactive(
      list(conc = list(data = data.frame(TRT01A = "a", AVAL = 1)))
    )
    opt_def <- list(
      label = "Stratify", choices = ".colnames",
      default = ".pknca_groups", multiple = TRUE
    )
    ui <- shiny::isolate(
      tlg_option_select_ui("m-strat_var", opt_def, data = sample_data)
    )
    html <- as.character(ui)
    expect_false(grepl(" selected[ =>]", html))
  })

  it("derives choices from column names when choices is '.colnames'", {
    sample_data <- shiny::reactive(
      list(conc = list(data = data.frame(COL1 = 1, COL2 = 2)))
    )
    opt_def <- list(
      label    = "Select",
      choices  = ".colnames",
      default  = NULL,
      multiple = FALSE
    )
    # data() is called in UI; must run inside an isolate context
    ui   <- shiny::isolate(
      tlg_option_select_ui("test-sel", opt_def, data = sample_data)
    )
    html <- as.character(ui)
    expect_true(grepl("COL1", html))
    expect_true(grepl("COL2", html))
  })

  it("offers the derived ratio columns as well as the data's own for '.ratiocols'", {
    # RATIO is produced inside filter_ratio_rows(), so `.colnames` cannot see it and
    # a user who changed the split could not put it back.
    sample_data <- shiny::reactive(
      list(conc = list(data = data.frame(PPCAT = "DrugA", PPSPEC = "SERUM")))
    )
    opt_def <- list(
      label = "Select", choices = ".ratiocols", default = NULL, multiple = TRUE
    )
    html <- as.character(shiny::isolate(
      tlg_option_select_ui("test-sel", opt_def, data = sample_data)
    ))
    expect_true(grepl("RATIO", html))
    expect_true(grepl("RATIOREF", html))
    expect_true(grepl("PPCAT", html))
  })

  it("offers only ratio parameters for '.ratioparams'", {
    # A non-ratio parameter can only ever produce an empty table on these entries.
    sample_data <- shiny::reactive(list(conc = list(data = data.frame(
      PARAM    = c("Max Conc", "Metabolite Ratio for Max Conc", "AUC to Last"),
      PPANMETH = c(NA, "CMAX TO CMAX [PARAM: DrugA]", NA),
      stringsAsFactors = FALSE
    ))))
    opt_def <- list(
      label = "Select", choices = ".ratioparams", default = NULL, multiple = TRUE
    )
    html <- as.character(shiny::isolate(
      tlg_option_select_ui("test-sel", opt_def, data = sample_data)
    ))
    # Anchored on the option tag: "Metabolite Ratio for Max Conc" itself ends with
    # "Max Conc", so a bare substring test would never fail.
    expect_true(grepl(">Metabolite Ratio for Max Conc<", html))
    expect_false(grepl(">Max Conc<", html))
    expect_false(grepl(">AUC to Last<", html))
  })

  it("offers no treatment-only ratio parameter to a metabolite/parent entry", {
    # `.ratioparams` serves the M/P entries, which render only the analyte family.
    # A parameter that exists solely as a treatment ratio is exactly as empty
    # there as a non-ratio one.
    sample_data <- shiny::reactive(list(conc = list(data = data.frame(
      PARAM    = c("Metabolite Ratio for AUClast", "Treatment Ratio for Max Conc"),
      PPANMETH = c("AUCLST TO AUCLST [PARAM: DrugA]", "CMAX TO CMAX [TRT01A: 10mg]"),
      stringsAsFactors = FALSE
    ))))
    opt_def <- list(
      label = "Select", choices = ".ratioparams", default = NULL, multiple = TRUE
    )
    html <- as.character(shiny::isolate(
      tlg_option_select_ui("test-sel", opt_def, data = sample_data)
    ))
    expect_true(grepl(">Metabolite Ratio for AUClast<", html))
    expect_false(grepl(">Treatment Ratio for Max Conc<", html))
  })

  it("distinguishes a custom comparison from an annotated method in the sidebar", {
    data <- data.frame(
      PARAM = c("Configured", "Cmax"), PHASEID = "B", source = "raw",
      PPANMETH = c("CMAX TO CMAX [PHASEID: A]", "From dose TO last sample [source: nominal]")
    )
    expect_identical(.ratio_param_values(data, "other"), "Configured")
  })

  it("offers no ratio parameters when the data has no PPANMETH", {
    sample_data <- shiny::reactive(
      list(conc = list(data = data.frame(PARAM = "Max Conc")))
    )
    opt_def <- list(
      label = "Select", choices = ".ratioparams", default = NULL, multiple = TRUE
    )
    html <- as.character(shiny::isolate(
      tlg_option_select_ui("test-sel", opt_def, data = sample_data)
    ))
    expect_false(grepl("Max Conc", html))
  })

  it("derives choices from a data column when choices starts with '$'", {
    sample_data <- shiny::reactive(
      list(conc = list(data = data.frame(GRP = c("G1", "G2", "G1"))))
    )
    opt_def <- list(
      label    = "Select",
      choices  = "$GRP",
      default  = NULL,
      multiple = FALSE
    )
    ui   <- shiny::isolate(
      tlg_option_select_ui("test-sel", opt_def, data = sample_data)
    )
    html <- as.character(ui)
    expect_true(grepl("G1", html))
    expect_true(grepl("G2", html))
  })

  it("derives choices from a tibble column, not the column name", {
    # `[` on a tibble returns a one-column tibble, which would make the picker label the
    # option with the column name instead of its values.
    sample_data <- shiny::reactive(
      list(conc = list(data = dplyr::tibble(PPSPEC = c("SERUM", "URINE", "SERUM"))))
    )
    opt_def <- list(label = "Select", choices = "$PPSPEC", default = NULL, multiple = TRUE)
    ui   <- shiny::isolate(
      tlg_option_select_ui("test-sel", opt_def, data = sample_data)
    )
    html <- as.character(ui)
    expect_true(grepl("SERUM", html))
    expect_true(grepl("URINE", html))
    expect_false(grepl("PPSPEC", html))
  })

  it("derives a single-value choice list without leaking the column name", {
    sample_data <- shiny::reactive(
      list(conc = list(data = dplyr::tibble(PPSPEC = c("SERUM", "SERUM"))))
    )
    opt_def <- list(label = "Select", choices = "$PPSPEC", default = NULL, multiple = TRUE)
    ui   <- shiny::isolate(
      tlg_option_select_ui("test-sel", opt_def, data = sample_data)
    )
    html <- as.character(ui)
    expect_true(grepl("SERUM", html))
    expect_false(grepl("PPSPEC", html))
  })

  it("returns no choices when the '$' column is absent from the data", {
    sample_data <- shiny::reactive(
      list(conc = list(data = data.frame(OTHER = c("A", "B"))))
    )
    opt_def <- list(label = "Select", choices = "$PPSPEC", default = NULL, multiple = TRUE)
    expect_no_error(
      ui <- shiny::isolate(
        tlg_option_select_ui("test-sel", opt_def, data = sample_data)
      )
    )
    expect_false(grepl("PPSPEC", as.character(ui)))
  })

  it("drops NA values from '$' column choices", {
    sample_data <- shiny::reactive(
      list(conc = list(data = data.frame(GRP = c("G1", NA, "G2"))))
    )
    opt_def <- list(label = "Select", choices = "$GRP", default = NULL, multiple = TRUE)
    ui   <- shiny::isolate(
      tlg_option_select_ui("test-sel", opt_def, data = sample_data)
    )
    html <- as.character(ui)
    expect_true(grepl("G1", html))
    expect_true(grepl("G2", html))
    expect_false(grepl(">NA<", html))
  })

  it("falls back to extracting label from id when label is NULL", {
    opt_def <- list(label = NULL, choices = c("A"), default = NULL,
                    multiple = FALSE)
    ui   <- tlg_option_select_ui("module-myvar", opt_def, data = NULL)
    html <- as.character(ui)
    expect_true(grepl("myvar", html))
  })
})

describe("tlg_option_select_server", {
  it("returns the selected value as a reactive", {
    opt_def       <- list(
      label    = "Sel",
      choices  = c("A", "B"),
      default  = NULL,
      multiple = FALSE
    )
    reset_trigger <- shiny::reactive(0)

    shiny::testServer(
      tlg_option_select_server,
      args = list(
        opt_def       = opt_def,
        data          = shiny::reactive(NULL),
        reset_trigger = reset_trigger
      ),
      {
        session$setInputs(select = "B")
        expect_equal(session$getReturned()(), "B")
      }
    )
  })

  it("returns empty string when nothing is selected", {
    opt_def       <- list(
      label    = "Sel",
      choices  = c("A", "B"),
      default  = NULL,
      multiple = FALSE
    )
    reset_trigger <- shiny::reactive(0)

    shiny::testServer(
      tlg_option_select_server,
      args = list(
        opt_def       = opt_def,
        data          = shiny::reactive(NULL),
        reset_trigger = reset_trigger
      ),
      {
        session$setInputs(select = "")
        expect_equal(session$getReturned()(), "")
      }
    )
  })

  it("coerces an empty multi-select (NULL input) to \"\" so rendering is not blocked", {
    # A `multiple` pickerInput with nothing selected reports input$select = NULL.
    # If the server passed that NULL through, tlg_module_server's is-null guard
    # would return NULL and blank the whole table.  It must return "" instead.
    opt_def       <- list(
      label    = "Stats",
      choices  = c("n", "Mean"),
      default  = NULL,
      multiple = TRUE
    )
    reset_trigger <- shiny::reactive(0)

    shiny::testServer(
      tlg_option_select_server,
      args = list(
        opt_def       = opt_def,
        data          = shiny::reactive(NULL),
        reset_trigger = reset_trigger
      ),
      {
        session$setInputs(select = NULL)
        expect_equal(session$getReturned()(), "")
      }
    )
  })

  it("resets without error when reset_trigger fires", {
    opt_def       <- list(
      label    = "Sel",
      choices  = c("A", "B"),
      default  = "A",
      multiple = FALSE
    )
    trigger_count <- shiny::reactiveVal(0)
    reset_trigger <- shiny::reactive(trigger_count())

    expect_no_error(
      shiny::testServer(
        tlg_option_select_server,
        args = list(
          opt_def       = opt_def,
          data          = shiny::reactive(NULL),
          reset_trigger = reset_trigger
        ),
        {
          session$setInputs(select = "B")
          trigger_count(1)
          session$flushReact()
        }
      )
    )
  })
})

describe(".sensible_group_cols", {
  df <- data.frame(
    USUBJID = paste0("S", 1:20),                        # high cardinality
    SEX     = rep(c("M", "F"), 10),                     # categorical, 2 levels
    RACE    = rep(c("W", "B", "A", "O", "W"), 4),       # categorical, 4 levels
    AVAL    = seq_len(20) + 0.5,                         # continuous numeric
    DOSEA   = rep(c(5, 10, 20), length.out = 20),        # low-cardinality numeric
    ROUTE   = "IV",                                      # single level
    AMOUNTU = c("mg", rep(NA, 19)),                      # only one real level
    BLANK   = "",                                        # all blank
    stringsAsFactors = FALSE
  )

  it("keeps categorical and low-cardinality columns", {
    cols <- .sensible_group_cols(df)
    expect_true(all(c("SEX", "RACE", "DOSEA") %in% cols))
  })

  it("excludes identifiers, continuous, single-level and blank columns", {
    cols <- .sensible_group_cols(df)
    expect_false(any(c("USUBJID", "AVAL", "ROUTE", "AMOUNTU", "BLANK") %in% cols))
  })

  it("respects the max_levels cap", {
    expect_false("RACE" %in% .sensible_group_cols(df, max_levels = 3))
    expect_true("SEX" %in% .sensible_group_cols(df, max_levels = 3))
  })
})

describe(".urine_spec_values", {
  it("keeps only urine specimens, matched case-insensitively", {
    df <- data.frame(PCSPEC = c("SERUM", "URINE", "PLASMA", "urine"))
    expect_equal(.urine_spec_values(df), c("URINE", "urine"))
  })

  it("keeps non-standard urine labels so they remain selectable", {
    df <- data.frame(PCSPEC = c("SERUM", "Urine - void"))
    expect_equal(.urine_spec_values(df), "Urine - void")
  })

  it("reads PPSPEC when the dataset is ADPP rather than ADNCA", {
    expect_equal(.urine_spec_values(data.frame(PPSPEC = c("SERUM", "URINE"))), "URINE")
  })

  it("returns nothing when the study has no urine specimens", {
    expect_length(.urine_spec_values(data.frame(PCSPEC = c("SERUM", "PLASMA"))), 0)
  })

  it("returns nothing when there is no specimen column at all", {
    expect_length(.urine_spec_values(data.frame(AVAL = 1)), 0)
  })

  it("ignores NA specimen values", {
    expect_equal(.urine_spec_values(data.frame(PCSPEC = c(NA, "URINE"))), "URINE")
  })
})

describe("tlg_option_select_server: catalog reset after remount", {
  for (default in c(".all", ".pknca_groups", "")) {
    it(paste("restores the declared", shQuote(default), "default"), {
      updates <- list()
      testthat::local_mocked_bindings(
        updatePickerInput = function(session, input_id, ...) { # nolint: object_name_linter.
          updates[[length(updates) + 1L]] <<- list(...)$selected
        },
        .package = "shinyWidgets"
      )
      trigger <- shiny::reactiveVal(0L)
      shiny::testServer(
        tlg_option_select_server,
        args = list(
          opt_def = list(type = "select", choices = ".colnames", default = default),
          data = shiny::reactive(data.frame(NFRLT = 1, AVAL = 2)),
          reset_trigger = trigger,
          grouping_vars = shiny::reactive(c("NFRLT", "absent"))
        ),
        {
          session$setInputs(select = "AVAL")
          trigger(1L)
          session$flushReact()
          expected <- switch(default, .all = c("NFRLT", "AVAL"), .pknca_groups = "NFRLT", "")
          expect_identical(tail(updates, 1)[[1]], expected)
        }
      )
    })
  }
})
