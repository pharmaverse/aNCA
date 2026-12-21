local({
  library(shiny)
  source(system.file("shiny/modules/tab_nca.R", package = "aNCA"), local = TRUE)
}, envir = parent.env(environment()))

describe("NCA run requests", {
  server <- function(input, output, session) {
    data <- reactiveVal(5)
    settings <- reactiveVal(NULL)
    settled <- reactiveVal(TRUE)
    ready <- reactiveVal(FALSE)
    processed <- reactiveVal(5)
    session$userData$auto_replay_target_tab <- "nca"
    session$userData$auto_replay_nca_ran <- TRUE
    request <- .nca_run_request(
      reactive(input$run), data, settings, ready, settled, processed, session
    )
    result <- reactive({
      if (!is.null(request())) processed()
    }) %>% bindEvent(request(), ignoreNULL = FALSE)
    runs <- reactiveVal(0L)
    observeEvent(result(), runs(runs() + 1L))
  }

  it("invalidates cached results on restore and dataset replacement", {
    testServer(server, {
      session$flushReact()
      expect_null(result())
      session$setInputs(run = 1)
      expect_equal(result(), 5)
      settings(list(method = "linear"))
      session$flushReact()
      expect_null(result())
      session$setInputs(run = 2)
      expect_equal(result(), 5)
      data(12)
      session$flushReact()
      expect_null(result())
      expect_equal(runs(), 2L)
    })
  })

  it("waits for current settings and parameter updates on each replay without a button click", {
    testServer(server, {
      session$flushReact()
      for (value in c(12, 24)) {
        ready(FALSE)
        settings(list(version = value))
        settled(FALSE)
        session$flushReact()
        data(value)
        ready(TRUE)
        session$flushReact()
        session$elapse(1200)
        expect_null(result())
        settled(TRUE)
        session$flushReact()
        session$elapse(600)
        processed(value)
        session$flushReact()
        session$elapse(600)
        expect_null(result())
        session$elapse(500)
        expect_equal(result(), value)
        expect_null(input$run)
        processed(99)
        session$flushReact()
        session$elapse(1200)
        expect_equal(result(), value)
      }
      expect_equal(runs(), 2L)
    })
  })

  it("leaves legacy settings without an NCA run manual and cancels superseded replays", {
    testServer(server, {
      session$flushReact()
      session$userData$auto_replay_nca_ran <- NULL
      ready(TRUE)
      session$flushReact()
      session$elapse(1500)
      expect_null(result())
      ready(FALSE)
      session$flushReact()
      session$userData$auto_replay_nca_ran <- TRUE
      ready(TRUE)
      session$flushReact()
      session$elapse(500)
      ready(FALSE)
      session$flushReact()
      session$elapse(1500)
      expect_null(result())
      session$setInputs(run = 1)
      expect_equal(result(), 5)
      expect_equal(runs(), 1L)
    })
  })
})
