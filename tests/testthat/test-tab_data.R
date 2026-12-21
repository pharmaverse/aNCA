local({
  library(shiny)
  library(logger)
  env <- new.env(parent = environment())
  source(system.file("shiny/modules/tab_data.R", package = "aNCA"), local = env)
  env$loading_popup <- function(...) NULL

  describe("restoring TLG sessions that use CDISC results", {
    it("waits for imported filters and requests NCA once for the filtered records", {
      # Exercise both modules, replacing the result panels and the browser click.
      source(system.file("shiny/modules/tab_nca.R", package = "aNCA"), local = env)
      env$nca_setup_server <- function(id, data, adnca_data, ...) {
        list(processed_pknca_data = adnca_data)
      }
      for (panel in c(
        "reactable_server", "parameter_exclusions_server", "nca_results_server",
        "descriptive_statistics_server", "additional_analysis_server",
        "parameter_datasets_server", "parameter_plots_server"
      )) env[[panel]] <- function(...) NULL

      clicks <- character()
      local_mocked_bindings(click = function(id) clicks <<- c(clicks, id), .package = "shinyjs")
      probe <- function(id) {
        moduleServer(id, function(input, output, session) {
          settings <- reactiveVal(NULL)
          rows <- reactiveVal(NULL)
          step <- reactiveVal("filtering")
          data <- reactive(list(conc = list(data = rows())))
          ready <- env$.setup_auto_replay(
            list(settings_override = settings), reactiveVal(FALSE), step,
            reactiveVal(0), rows, data, session
          )
          env$tab_nca_server("nca", data, reactive(NULL), settings, ready)
        })
      }

      testServer(probe, {
        session$flushReact()
        settings(list(
          mapping = list(AVAL = "AVAL"), tab = "tlg", nca_ran = TRUE,
          filters = list(list(column = "PCSPEC", condition = "==", value = "SERUM"))
        ))
        session$flushReact()
        rows(data.frame(PCSPEC = c("SERUM", "URINE"), AVAL = c(0.733, 8)))
        session$flushReact()
        session$elapse(1500)
        expect_false(ready())
        expect_length(clicks, 0L)
        rows(data.frame(PCSPEC = "SERUM", AVAL = 0.733))
        session$flushReact()
        expect_true(ready())
        expect_identical(step(), "preview")
        expect_identical(data()$conc$data$AVAL, 0.733)
        session$elapse(1500)
        expect_identical(clicks, "run_nca")
        rows(data.frame(PCSPEC = "SERUM", AVAL = 2.097))
        session$flushReact()
        session$elapse(1500)
        expect_identical(clicks, "run_nca")
      })
    })

    it("restores unfiltered TLG results when mapping updates navigation after processing", {
      testServer(function(input, output, session) {
        settings <- reactiveVal(NULL)
        rows <- reactiveVal(NULL)
        data <- reactiveVal(NULL)
        step <- reactiveVal("upload")
        ready <- env$.setup_auto_replay(
          list(settings_override = settings), reactiveVal(FALSE), step,
          reactiveVal(0), rows, data, session
        )
      }, {
        session$flushReact()
        settings(list(mapping = list(AVAL = "AVAL"), tab = "tlg", nca_ran = TRUE))
        session$flushReact()
        expect_false(ready())
        rows(data.frame(AVAL = c(0.733, 8)))
        session$flushReact()
        expect_identical(step(), "preview")
        # The mapping observer can navigate back to Filtering before NCA sees the data.
        step("filtering")
        data(list(conc = rows()))
        session$flushReact()
        expect_true(ready())
      })
    })

    it("requests calculation only for saved results on the NCA or TLG tab", {
      testServer(function(input, output, session) {
        restore <- function(tab, ran = NULL) {
          env$.start_auto_replay(
            list(tab = tab, nca_ran = ran), reactiveVal(FALSE), reactiveVal("upload"),
            reactiveVal(0), session
          )
          session$userData$auto_replay_run_nca
        }
      }, {
        expect_true(restore("nca", TRUE))
        expect_true(restore("tlg", TRUE))
        expect_false(restore("tlg", FALSE))
        expect_false(restore("tlg"))
        expect_false(restore("exploration", TRUE))
        expect_false(restore("data", TRUE))
      })
    })
  })

  describe("repeated session restore completion", {
    it("signals every completed restore and resets readiness while restoring", {
      state <- new.env()
      state$completed <- 0L
      probe <- function(id) {
        moduleServer(id, function(input, output, session) {
          settings <- reactiveVal(NULL)
          data <- reactiveVal(NULL)
          replay <- reactiveVal(FALSE)
          ready <- env$.setup_auto_replay(
            list(settings_override = settings), replay, reactiveVal("upload"),
            reactiveVal(0), reactive(NULL), data, session
          )
          observeEvent(ready(), {
            req(ready())
            state$completed <- state$completed + 1L
          })
        })
      }
      testServer(probe, {
        session$flushReact()
        for (i in 1:3) {
          settings(list(mapping = list(AVAL = "AVAL"), tab = "nca", version = i))
          session$flushReact()
          expect_false(ready())
          expect_true(replay())
          expect_identical(state$completed, i - 1L)
          data(list(version = i))
          session$flushReact()
          expect_true(ready())
          expect_false(replay())
          expect_identical(state$completed, i)
        }
        expect_false(session$isClosed())
      })
    })
  })
})
