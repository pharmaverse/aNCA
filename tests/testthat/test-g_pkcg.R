adnca <- FIXTURE_CONC_DATA %>%
  filter(USUBJID %in% unique(USUBJID)[1:3]) %>%
  mutate(USUBJID = as.character(USUBJID),
         DOSNOP = as.character(ATPTREF),
         TRT01A = "Dummy Treatment")

attr(adnca$USUBJID, "label") <- "Subject ID"
attr(adnca$AVAL, "label") <- "Analysis value"

get_x_breaks <- function(plot) {
  breaks <- ggplot2::ggplot_build(plot)$layout$panel_params[[1]]$x$get_breaks()
  breaks[!is.na(breaks)]
}

expect_pkcg_panels <- function(plot, y_at_ten) {
  expect_s3_class(plot, "ggplot")
  built <- ggplot2::ggplot_build(plot)
  layout <- built$layout$layout
  expect_equal(nrow(layout), length(y_at_ten))
  if (length(y_at_ten) == 2L) {
    expect_equal(as.character(layout$view), c("Linear view", "Semilogarithmic view (Log10)"))
  }
  # An identity scale leaves 10 as-is, while log10 maps it to 1.
  expect_equal(
    vapply(built$layout$panel_scales_y, function(scale) scale$transform(10), numeric(1)),
    y_at_ten
  )

  geoms <- vapply(plot$layers, function(layer) class(layer$geom)[1], character(1))
  expect_true("GeomLine" %in% geoms)
  expect_true("GeomPoint" %in% geoms)
  points <- built$data[[match("GeomPoint", geoms)]]
  visible <- is.finite(points$x) & is.finite(points$y)
  expect_setequal(points$PANEL[visible], layout$PANEL)
}

expect_nominal_dose_colors <- function(plot) {
  expect_equal(plot$labels$colour, "Nominal Dose")
  expect_identical(rlang::as_name(plot$mapping$colour), "DOSNOP")
  points <- ggplot2::layer_data(plot, 2)
  expect_length(unique(points$colour), 2)
}

describe("pkcg01", {
  it("generates valid ggplots with LIN scale", {
    plots_lin <- pkcg01(adnca, scale = "LIN", plotly = FALSE)
    expect_equal(length(plots_lin), 3)
    expect_length(names(plots_lin), length(plots_lin))
    expect_true(all(nzchar(names(plots_lin))))
    for (plot in plots_lin) expect_pkcg_panels(plot, 10)
  })

  it("generates plotly plots with LIN scale", {
    plotlys_lin <- pkcg01(adnca, scale = "LIN", plotly = TRUE)
    expect_equal(length(plotlys_lin), 3)
    expect_true(inherits(plotlys_lin[[1]], "plotly"))
  })

  it("keeps fewer x-axis breaks when the time labels are long", {
    # A dense hourly profile, then the same profile shifted to a later dose so its labels
    # grow from "23" to "142.917". The spacing and the range are identical, so any
    # difference in the breaks kept is down to how wide the labels render.
    times <- 0:47
    dense <- adnca %>%
      slice(rep(1, length(times))) %>%
      mutate(NFRLT = times, AFRLT = times, AVAL = seq_along(times))
    late <- dense %>%
      mutate(NFRLT = NFRLT + 119.917, AFRLT = AFRLT + 119.917)

    short_breaks <- get_x_breaks(pkcg01(dense, scale = "LIN", plotly = FALSE)[[1]])
    long_breaks <- get_x_breaks(pkcg01(late, scale = "LIN", plotly = FALSE)[[1]])

    expect_lt(length(long_breaks), length(short_breaks))
  })

  it("generates valid ggplots with LOG scale", {
    plots_log <- pkcg01(adnca, scale = "LOG", plotly = FALSE)
    expect_equal(length(plots_log), 3)

    for (plot in plots_log) expect_pkcg_panels(plot, 1)
  })

  it("generates plotly plots with LOG scale", {
    plotlys_log <- pkcg01(adnca, scale = "LOG", plotly = TRUE)
    expect_equal(length(plotlys_log), 3)
    expect_true(inherits(plotlys_log[[1]], "plotly"))
  })

  it("generates valid ggplots with SBS scale", {
    skip_if_not_installed("ggh4x")
    plots_sbs <- pkcg01(adnca, scale = "SBS", plotly = FALSE)
    expect_equal(length(plots_sbs), 3)

    for (plot in plots_sbs) expect_pkcg_panels(plot, c(10, 1))
  })

  it("generates plotly plots with SBS scale", {
    skip_if_not_installed("ggh4x")
    plotlys_sbs <- pkcg01(adnca, scale = "SBS", plotly = TRUE)
    expect_equal(length(plotlys_sbs), 3)
    expect_true(inherits(plotlys_sbs[[1]], "plotly"))
  })

  it("generates plots with custom labels for LIN scale", {
    plots_lin <- pkcg01(
      adnca,
      scale = "LIN",
      xlab = "Custom X Label",
      ylab = "Custom Y Label",
      title = "Custom Title",
      subtitle = "Custom Subtitle",
      footnote = "Custom Footnote",
      plotly = FALSE
    )
    plot <- plots_lin[[1]]
    expect_equal(plot$labels$x, "Custom X Label")
    expect_equal(plot$labels$y, "Custom Y Label")
    expect_equal(plot$labels$title, "Custom Title")
    expect_equal(plot$labels$subtitle, "Custom Subtitle")
    expect_equal(plot$labels$caption, "Custom Footnote")
  })

  it("generates plots with custom multiple colors for LIN scale", {
    plots_lin_colors <- pkcg01(
      adnca,
      scale = "LIN",
      xlab = "Custom X Label",
      ylab = "Custom Y Label",
      title = "Custom Title",
      subtitle = "Custom Subtitle",
      footnote = "Custom Footnote",
      plotly = FALSE,
      color_var = "DOSNOP",
      color_var_label  = "Nominal Dose" # discuss this with G.R
    )
    plot_lin_colors <- plots_lin_colors[[2]]
    expect_nominal_dose_colors(plot_lin_colors)
  })

  it("returns error if missing ggh4x package for SBS scale", {
    # Temporarily mock requireNamespace to simulate ggh4x not being available
    testthat::with_mocked_bindings(
      code = {
        expect_error(
          pkcg01(adnca, scale = "SBS", plotly = FALSE),
          "Side-by-side view requires `ggh4x` package, please install it with"
        )
      },
      `requireNamespace` = function(pkg, quietly = FALSE) {
        if (pkg == "ggh4x") FALSE else TRUE
      },
      .package = "base"
    )
  })
  it("returns error if missing scales package for SBS scale", {
    # Temporarily mock requireNamespace to simulate ggh4x not being available
    testthat::with_mocked_bindings(
      code = {
        expect_error(
          pkcg01(adnca, scale = "SBS", plotly = FALSE),
          "Side-by-side view requires `scales` package, please install it with"
        )
      },
      `requireNamespace` = function(pkg, quietly = FALSE) {
        if (pkg == "scales") FALSE else TRUE
      },
      .package = "base"
    )
  })
})

describe("g_pkcg01_lin", {
  it("generates plot with linear scale", {
    plot_lin <- g_pkcg01_lin(adnca, plotly = FALSE)[[1]]
    expect_equal(plot_lin$labels$y, "Analysis value [ng/mL]")
    expect_pkcg_panels(plot_lin, 10)
  })
})

describe("g_pkcg01_log", {
  it("generates plot with log scale", {
    plot_log <- g_pkcg01_log(adnca, plotly = FALSE)[[1]]
    expect_equal(plot_log$labels$y, "Analysis value [ng/mL]")
    expect_pkcg_panels(plot_log, 1)
  })
})

describe("summary-exclusion scoping (#1438)", {
  # Flag every record of one subject for summary exclusion.
  flagged <- adnca
  flagged$PKSUMXF <- ""
  excluded_subj <- unique(flagged$USUBJID)[1]
  flagged$PKSUMXF[flagged$USUBJID == excluded_subj] <- "Y"

  it("individual plots (g_pkcg01) keep summary-excluded subjects", {
    baseline <- g_pkcg01_lin(adnca, plotly = FALSE)
    with_flag <- g_pkcg01_lin(flagged, plotly = FALSE)
    # One plot per subject; flagging must not drop the subject's plot (the bug
    # this fixes removed it). id_plot names end in ".<USUBJID>".
    expect_equal(length(with_flag), length(baseline))
    expect_true(any(grepl(paste0("\\.", excluded_subj, "$"), names(with_flag))))
  })

  it("mean plots (g_pkcg03) drop summary-excluded records", {
    # DOSNOP/DOSEA grouping: with only one subject flagged the mean plot still
    # renders, but the flagged subject's rows must not reach the summary. Assert
    # via the underlying filter so the check is independent of plot internals.
    kept <- filter_summary_excluded(flagged, flag = "PKSUMXF")
    expect_false(any(kept$USUBJID == excluded_subj))
    expect_true(all(adnca$USUBJID %in% unique(c(kept$USUBJID, excluded_subj))))
  })
})

# Shared exclusion fixture: one flagged concentration per subject, between included points.
shape_profile <- adnca %>%
  filter(USUBJID == "1") %>%
  mutate(AVAL = AVAL + 1, PKSUMXF = c("", "Y", NA, "N", ""))
shape_data <- bind_rows(shape_profile, mutate(shape_profile, USUBJID = "2", AVAL = AVAL * 2))
included_shapes <- mutate(shape_data, PKSUMXF = "")
shape_note <- "Crosses mark concentrations excluded from summary tables and mean plots."
shape_variants <- c(
  "g_pkcg01_lin", "g_pkcg01_log", "g_pkcg01_sbs",
  "g_pkcg02_lin", "g_pkcg02_log", "g_pkcg02_sbs"
)

describe("concentration exclusion shapes in static plots (#1534)", {
  for (variant in shape_variants) {
    it(paste(variant, "changes only excluded point shapes in static plots"), {
      if (grepl("sbs$", variant)) skip_if_not_installed("ggh4x")
      fn <- get(variant)
      baseline <- fn(included_shapes, plotly = FALSE, color_var = "USUBJID")
      plots <- fn(shape_data, plotly = FALSE, color_var = "USUBJID", footnote = "Custom note")

      expect_equal(names(plots), names(baseline))
      for (i in seq_along(plots)) {
        built <- ggplot2::ggplot_build(plots[[i]])
        original <- ggplot2::ggplot_build(baseline[[i]])
        points <- built$data[[2]]
        expect_equal(nrow(points), nrow(original$data[[2]]))
        expect_equal(as.numeric(points$shape), ifelse(points$x == 1, 4, 19))
        expect_equal(built$data[[1]], original$data[[1]])
        expect_equal(points[, setdiff(names(points), "shape")],
                     original$data[[2]][, setdiff(names(points), "shape")])
        expect_equal(plots[[i]]$labels$caption, paste("Custom note", shape_note, sep = "\n"))
        expect_equal(plots[[i]]$theme$legend.position, baseline[[i]]$theme$legend.position)
      }
    })
  }
})

describe("concentration exclusion shapes in interactive plots (#1534)", {
  for (variant in shape_variants) {
    it(paste(variant, "preserves Plotly traces and exported shapes"), {
      if (grepl("sbs$", variant)) skip_if_not_installed("ggh4x")
      fn <- get(variant)
      baseline <- fn(included_shapes, color_var = "USUBJID")
      widgets <- fn(shape_data, color_var = "USUBJID", footnote = "Custom note")

      # Apart from the marker symbols, traces must retain their coordinates,
      # colors, line groups, legend entries, and hover text exactly.
      without_symbols <- function(traces) {
        lapply(traces, function(trace) {
          trace$marker$symbol <- NULL
          trace
        })
      }
      for (i in seq_along(widgets)) {
        traces <- widgets[[i]]$x$data
        expect_equal(without_symbols(traces), without_symbols(baseline[[i]]$x$data))
        marker_traces <- Filter(function(trace) grepl("markers", trace$mode), traces)
        expect_gt(length(marker_traces), 0)
        for (trace in marker_traces) {
          expect_equal(trace$marker$symbol, ifelse(trace$x == 1, "x-thin-open", "circle"))
        }
        rendered <- plotly::plotly_build(widgets[[i]])
        annotations <- vapply(rendered$x$layout$annotations,
                              function(annotation) annotation$text, character(1))
        expect_true(paste("Custom note", shape_note, sep = "<br>") %in% annotations)

        exported <- attr(widgets[[i]], "ggplot")
        points <- ggplot2::ggplot_build(exported)$data[[2]]
        expect_equal(as.numeric(points$shape), ifelse(points$x == 1, 4, 19))
        expect_equal(exported$labels$caption, paste("Custom note", shape_note, sep = "\n"))
      }
    })
  }
})


describe("concentration plot footer space (#1536)", {
  for (variant in shape_variants) {
    it(paste(variant, "keeps footnotes inside the widget and above the color legend"), {
      if (grepl("sbs$", variant)) skip_if_not_installed("ggh4x")
      fn <- get(variant)
      for (note in list(NULL, "Custom note", "Line 1\nLine 2<br/>Line 3<br>Line 4")) {
        widget <- fn(shape_data, color_var = "USUBJID", footnote = note)[[1]]
        layout <- plotly::plotly_build(widget)$x$layout
        footer <- Filter(function(x) grepl(shape_note, x$text, fixed = TRUE),
                         layout$annotations)[[1]]
        lines <- length(strsplit(footer$text, "\n|<br\\s*/?>")[[1]])
        panel_height <- layout$height - layout$margin$t - layout$margin$b
        # Coordinates below the panel, in pixels: leave room for ticks and axis title,
        # then the full note, then the legend. Increasing notes must not shrink the panel.
        footer_top <- -footer$y * panel_height - footer$yshift
        footer_bottom <- footer_top + lines * 20
        legend_top <- -layout$legend$y * panel_height
        expect_equal(footer$xanchor, "left")
        expect_equal(footer$yanchor, "top")
        expect_gte(footer_top, 60)
        expect_lt(footer_bottom, legend_top)
        expect_lt(legend_top, layout$margin$b)
        expect_gte(panel_height, 400)
        expect_equal(widget$height, layout$height)
        # SBS facet labels survive adding a footer.
        if (grepl("sbs$", variant)) {
          texts <- vapply(layout$annotations, `[[`, character(1), "text")
          expect_true(all(c("Linear view", "Semilogarithmic view (Log10)") %in% texts))
        }
      }
    })
  }
})

describe("concentration exclusion shape flag handling", {
  it("keeps normal points and footnotes when flags are missing or not Y", {
    unflagged <- shape_data
    unflagged$PKSUMXF <- NULL
    # Supplemental flags and exclusion reasons must not select concentration shapes.
    unflagged$PPSUMXF <- "Y"
    unflagged$PKSUM1RS <- "Other reason"
    not_excluded <- mutate(shape_data, PKSUMXF = rep(c("", NA, "N", "", NA), 2))
    for (fn in list(pkcg01, pkcg02)) {
      for (data in list(unflagged, not_excluded)) {
        plots <- fn(data, plotly = FALSE, footnote = "Custom note")
        for (plot in plots) {
          points <- ggplot2::ggplot_build(plot)$data[[2]]
          expect_true(all(points$shape == 19))
          expect_equal(plot$labels$caption, "Custom note")
        }
      }
    }
  })

  it("marks an entirely excluded profile without removing any points", {
    flagged <- mutate(shape_data, PKSUMXF = "Y")
    for (fn in list(pkcg01, pkcg02)) {
      plots <- fn(flagged, plotly = FALSE)
      expect_equal(sum(vapply(plots, function(plot) nrow(plot$data), integer(1))),
                   nrow(flagged))
      for (plot in plots) {
        points <- ggplot2::ggplot_build(plot)$data[[2]]
        expect_true(all(points$shape == 4))
        expect_equal(plot$labels$caption, shape_note)
      }
    }
  })
})

describe("concentration exclusion annotations", {
  it("adds the explanation per plot even when the first group has no exclusions", {
    later_group <- included_shapes
    later_group$PKSUMXF[later_group$USUBJID == "2"] <- "Y"
    for (fn in list(pkcg01, pkcg02)) {
      for (interactive in c(FALSE, TRUE)) {
        plots <- fn(later_group, plotly = interactive, plotgroup_vars = "USUBJID",
                    color_var = "TRT01A", footnote = "Subject $USUBJID")
        for (i in seq_along(plots)) {
          plot <- if (interactive) attr(plots[[i]], "ggplot") else plots[[i]]
          points <- ggplot2::ggplot_build(plot)$data[[2]]
          expect_true(all(points$shape == if (i == 1) 19 else 4))
          expected <- if (i == 1) "Subject 1" else paste("Subject 2", shape_note, sep = "\n")
          expect_equal(plot$labels$caption, expected)
        }
      }
    }
  })
})

describe("concentration exclusions in summary outputs", {
  it("still omits excluded concentrations from mean plots and summary tables", {
    data <- mutate(
      bind_rows(shape_data, mutate(shape_profile, USUBJID = "3")),
      DOSEA = 100,
      PKSUMXF = ifelse(USUBJID == "2" & AFRLT == 1, "Y", ""),
      AVAL = ifelse(PKSUMXF == "Y", 999, AVAL),
      AVALC = as.character(AVAL)
    )
    mean_plot <- pkcg03(data, plotly = FALSE)[[1]]
    mean_row <- mean_plot$data[mean_plot$data$NFRLT == 1, ]
    expect_equal(mean_row$n, 2)
    expect_equal(mean_row$mean, 2)
    expect_equal(mean_plot$labels$caption, "")

    summary <- t_pkct01(data)[[1]]
    summary_row <- summary[summary$NFRLT == 1, ]
    expect_equal(summary_row$n, 2)
    expect_equal(summary_row$Mean, 2)
  })
})

describe("pkcg02", {
  it("generates valid ggplots with LIN scale", {
    combined_plots_lin <- pkcg02(
      adnca,
      scale = "LIN",
      plotly = FALSE,
      color = "USUBJID",
      color_var_label =  attr(adnca$USUBJID, "label")
    )
    expect_equal(length(combined_plots_lin), 2)
    expect_length(names(combined_plots_lin), length(combined_plots_lin))
    expect_true(all(nzchar(names(combined_plots_lin))))
    for (plot in combined_plots_lin) expect_pkcg_panels(plot, 10)
  })

  #Confirms that the first element in the list is a valid Plotly object
  # ensuring that the plot was generated using the Plotly library.
  it("generates plotly plots with LIN scale", {
    combined_plotlys_lin <- pkcg02(adnca, scale = "LIN", plotly = TRUE)
    expect_equal(length(combined_plotlys_lin), 2)
    expect_true(inherits(combined_plotlys_lin[[1]], "plotly"))
  })

  it("generates valid ggplots with LOG scale", {
    combined_plots_log <- pkcg02(
      adnca,
      scale = "LOG",
      plotly = FALSE,
      color = "USUBJID",
      color_var_label =  attr(adnca$USUBJID, "label")
    )
    expect_equal(length(combined_plots_log), 2)
    for (plot in combined_plots_log) expect_pkcg_panels(plot, 1)
  })

  it("generates plotly plots with LOG scale", {
    combined_plotlys_log <- pkcg02(adnca, scale = "LOG", plotly = TRUE)
    expect_equal(length(combined_plotlys_log), 2)
    expect_true(inherits(combined_plotlys_log[[1]], "plotly"))
  })

  it("generates valid ggplots with SBS scale", {
    skip_if_not_installed("ggh4x")
    combined_plots_sbs <- pkcg02(adnca, scale = "SBS", plotly = FALSE)
    expect_equal(length(combined_plots_sbs), 2)
    for (plot in combined_plots_sbs) expect_pkcg_panels(plot, c(10, 1))
  })

  it("generates plotly plots with SBS scale", {
    skip_if_not_installed("ggh4x")
    combined_plotlys_sbs <- pkcg02(adnca, scale = "SBS", plotly = TRUE)
    expect_equal(length(combined_plotlys_sbs), 2)
    expect_true(inherits(combined_plotlys_sbs[[1]], "plotly"))
  })

  it("generates plots with custom labels for LIN scale", {
    combined_plots_lin <- pkcg02(
      adnca,
      scale = "LIN",
      xlab = "Custom X Label",
      ylab = "Custom Y Label",
      title = "Custom Title",
      subtitle = "Custom Subtitle",
      footnote = "Custom Footnote",
      plotly = FALSE
    )
    plot <- combined_plots_lin[[1]]

    expect_equal(plot$labels$x, "Custom X Label")
    expect_equal(plot$labels$y, "Custom Y Label")
    expect_equal(plot$labels$title, "Custom Title")
    expect_equal(plot$labels$subtitle, "Custom Subtitle")
    expect_equal(plot$labels$caption, "Custom Footnote")
  })

  it("generates plots with custom groups and legend for LIN scale", {
    combined_plots_lin_colors <- pkcg02(
      adnca,
      scale = "LIN",
      xlab = "Custom X Label",
      ylab = "Custom Y Label",
      title = "Custom Title",
      subtitle = "Custom Subtitle",
      footnote = "Custom Footnote",
      plotly = FALSE,
      color_var = "DOSNOP",
      color_var_label = "Nominal Dose"
    )

    combined_plots_lin_colors <- combined_plots_lin_colors[[1]]
    expect_nominal_dose_colors(combined_plots_lin_colors)
  })


  it("returns error if missing ggh4x package for SBS scale", {
    # Temporarily mock requireNamespace to simulate ggh4x not being available
    testthat::with_mocked_bindings(
      code = {
        expect_error(
          pkcg02(adnca, scale = "SBS", plotly = FALSE),
          "Side-by-side view requires `ggh4x` package, please install it with"
        )
      },
      `requireNamespace` = function(pkg, quietly = FALSE) {
        if (pkg == "ggh4x") FALSE else TRUE
      },
      .package = "base"
    )
  })

  it("returns error if missing scales package for SBS scale", {
    # Temporarily mock requireNamespace to simulate ggh4x not being available
    testthat::with_mocked_bindings(
      code = {
        expect_error(
          pkcg02(adnca, scale = "SBS", plotly = FALSE),
          "Side-by-side view requires `scales` package, please install it with"
        )
      },
      `requireNamespace` = function(pkg, quietly = FALSE) {
        if (pkg == "scales") FALSE else TRUE
      },
      .package = "base"
    )
  })
})

describe("g_pkcg02_lin", {
  it("generates plot with linear scale", {
    g_pkcg02_lin <- g_pkcg02_lin(adnca,
                                 plotly = FALSE,
                                 color = "USUBJID",
                                 color_var_label =  attr(adnca$USUBJID, "label"))[[1]]
    expect_equal(g_pkcg02_lin$labels$y, "Analysis value [ng/mL]"
    )
    expect_pkcg_panels(g_pkcg02_lin, 10)
  })
})

describe("g_pkcg02_log", {
  it("generates plot with log scale", {
    g_pkcg02_log <- g_pkcg02_log(adnca,
                                 plotly = FALSE,
                                 color = "USUBJID",
                                 color_var_label =  attr(adnca$USUBJID, "label"))[[1]]
    expect_equal(g_pkcg02_log$labels$y, "Analysis value [ng/mL]")
    expect_pkcg_panels(g_pkcg02_log, 1)
  })
})

adpc1 <- FIXTURE_CONC_DATA %>%
  filter(USUBJID %in% unique(USUBJID)) %>%
  mutate(USUBJID = as.character(USUBJID),
         DOSNO = as.character(ATPTREF),
         TRT01A = "Dummy Treatment",
         AVALC = as.character(AVAL),
         AVALC = ifelse(NFRLT == 0.0 & DOSNO == 1, "BLQ", AVALC),
         DOSEA = ifelse(USUBJID %in% c("3", "4", "5", "7", "8"), 50, 100))

attr(adpc1$USUBJID, "label") <- "Subject ID"
attr(adpc1$AVAL, "label") <- "Analysis value"


describe("pkcg03", {
  it("generates valid ggplots with LIN scale", {
    mean_lin <- pkcg03(adpc1, scale = "LIN", plotly = FALSE)
    expect_equal(length(mean_lin), 1)
    expect_pkcg_panels(mean_lin[[1]], 10)
  })

  it("generates plotly plots with LIN scale", {
    plotlys_meanlin <- pkcg03(adpc1, scale = "LIN", plotly = TRUE)
    expect_equal(length(plotlys_meanlin), 1)
    expect_true(inherits(plotlys_meanlin[[1]], "plotly"))
  })


  it("generates valid ggplots with LOG scale", {
    mean_log <- pkcg03(adpc1, scale = "LOG", plotly = FALSE)
    expect_equal(length(mean_log), 1)
    expect_pkcg_panels(mean_log[[1]], 1)
  })



  it("generates plotly plots with LOG scale", {
    plotlys_meanlog <- pkcg03(adpc1, scale = "LOG", plotly = TRUE)
    expect_equal(length(plotlys_meanlog), 1)
    expect_true(inherits(plotlys_meanlog[[1]], "plotly"))
  })

  it("generates valid ggplots with SBS scale", {
    skip_if_not_installed("ggh4x")
    mean_sbs <- pkcg03(adpc1, scale = "SBS", plotly = FALSE)
    expect_equal(length(mean_sbs), 1)
    expect_pkcg_panels(mean_sbs[[1]], c(10, 1))
  })

  it("generates plotly plots with SBS scale", {
    skip_if_not_installed("ggh4x")
    plotlys_meansbs <- pkcg03(adpc1, scale = "SBS", plotly = TRUE)
    expect_equal(length(plotlys_meansbs), 1)
    expect_true(inherits(plotlys_meansbs[[1]], "plotly"))

  })

  it("generates plots with custom labels for LIN scale", {
    plots_meanlin <- pkcg03(
      adpc1,
      scale = "LIN",
      xlab = "Custom X Label",
      ylab = "Custom Y Label",
      title = "Custom Title",
      subtitle = "Custom Subtitle",
      footnote = "Custom Footnote",
      plotly = FALSE
    )
    plot <- plots_meanlin[[1]]
    expect_equal(plot$labels$x, "Custom X Label")
    expect_equal(plot$labels$y, "Custom Y Label")
    expect_equal(plot$labels$title, "Custom Title")
    expect_equal(plot$labels$subtitle, "Custom Subtitle")
    expect_equal(plot$labels$caption, "Custom Footnote")
  })

  it("generates plots with 'Mean_se' summary method", {
    plots_mean_se <- pkcg03(adpc1, summary_method = "Mean_se", plotly = FALSE)
    expect_true(length(plots_mean_se) > 0)
    plot <- plots_mean_se[[1]]
    errorbar <- ggplot2::layer_data(plot, 3)
    expect_equal(errorbar$ymin, plot$data$mean - plot$data$se)
    expect_equal(errorbar$ymax, plot$data$mean + plot$data$se)
    expect_true(any(errorbar$ymax > errorbar$ymin))
  })

  it("generates plot if AVALC column not available", {
    adpc1_no_avalc <- adpc1 %>% select(-AVALC)
    plots <- pkcg03(adpc1_no_avalc, plotly = FALSE)
    expect_true(length(plots) > 0)
    points <- ggplot2::layer_data(plots[[1]], 1)
    expect_setequal(points$x, seq(0.5, 9.5, by = 1))
    expect_true(any(is.finite(points$y)))
  })

  it("correctly filters BLQ timepoints if > 50% are BLQ", {
    adpc1_blq <- adpc1 %>%
      mutate(AVALC = ifelse(NFRLT == 0.5, "BLQ", AVALC))

    plots <- pkcg03(adpc1_blq, plotly = FALSE)
    p <- plots[[1]]

    # Check that timepoints >= 12 are not present in the plot data
    plot_data <- ggplot2::ggplot_build(p)$data[[1]]
    expect_true(all(plot_data$NFRLT != 0.5))

  })

  it("returns error if missing ggh4x package for SBS scale", {
    # Temporarily mock requireNamespace to simulate ggh4x not being available
    testthat::with_mocked_bindings(
      code = {
        expect_error(
          pkcg03(adpc1, scale = "SBS", plotly = FALSE),
          "Side-by-side view requires `ggh4x` package, please install it with"
        )
      },
      `requireNamespace` = function(pkg, quietly = FALSE) {
        if (pkg == "ggh4x")
          FALSE
        else
          TRUE
      },
      .package = "base"
    )
  })

  it("returns error for invalid summary_method", {
    expect_error(
      pkcg03(adpc1, summary_method = "NonExistentMethod", plotly = FALSE),
      "Invalid summary_method. Choose from:"
    )
  })

  it("returns error for invalid whiskers_lwr_upr option", {
    expect_error(
      pkcg03(adpc1, summary_method = "Mean_sdi", whiskers_lwr_upr = "Invalid"),
      "Invalid whiskers_lwr_upr. Choose from: 'Both', 'Upper', 'Lower'."
    )
  })

  it("correctly selects whiskers for 'Upper' option", {
    plots <- pkcg03(adpc1, summary_method = "Mean_sdi", whiskers_lwr_upr = "Upper", plotly = FALSE)
    p <- plots[[1]]

    layer_errorbar <- Find(function(l) inherits(l$geom, "GeomErrorbar"), p$layers)
    expect_equal(rlang::eval_tidy(layer_errorbar$mapping$ymin, p$data), p$data$mean)
    expect_equal(rlang::eval_tidy(layer_errorbar$mapping$ymax, p$data), p$data$mean_sdi_upr)
  })

  it("correctly selects whiskers for 'Lower' option", {
    plots <- pkcg03(adpc1, summary_method = "Mean_sdi", whiskers_lwr_upr = "Lower", plotly = FALSE)
    p <- plots[[1]]

    layer_errorbar <- Find(function(l) inherits(l$geom, "GeomErrorbar"), p$layers)
    expect_equal(rlang::eval_tidy(layer_errorbar$mapping$ymin, p$data), p$data$mean_sdi_lwr)
    expect_equal(rlang::eval_tidy(layer_errorbar$mapping$ymax, p$data), p$data$mean)
  })

  it("renders visible one-sided error bars (ymin != ymax)", {
    plots_upper <- pkcg03(adpc1, summary_method = "Mean_sdi",
                          whiskers_lwr_upr = "Upper", plotly = FALSE)
    plots_lower <- pkcg03(adpc1, summary_method = "Mean_sdi",
                          whiskers_lwr_upr = "Lower", plotly = FALSE)

    build_upper <- ggplot2::ggplot_build(plots_upper[[1]])
    build_lower <- ggplot2::ggplot_build(plots_lower[[1]])

    # Find the errorbar layer data
    eb_upper <- Find(function(d) "ymin" %in% names(d), build_upper$data)
    eb_lower <- Find(function(d) "ymin" %in% names(d), build_lower$data)

    # Error bars must have non-zero height
    expect_true(any(eb_upper$ymin != eb_upper$ymax))
    expect_true(any(eb_lower$ymin != eb_lower$ymax))
  })

  it("returns error if missing scales package for SBS scale", {
    # Temporarily mock requireNamespace to simulate ggh4x not being available
    testthat::with_mocked_bindings(
      code = {
        expect_error(
          pkcg03(adpc1, scale = "SBS", plotly = FALSE),
          "Side-by-side view requires `scales` package, please install it with"
        )
      },
      `requireNamespace` = function(pkg, quietly = FALSE) {
        if (pkg == "scales")
          FALSE
        else
          TRUE
      },
      .package = "base"
    )
  })

})

describe("g_pkcg03_lin", {
  it("generates plot with linear scale", {
    meanplot_lin <- g_pkcg03_lin(adpc1, plotly = FALSE)[[1]]
    expect_equal(meanplot_lin$labels$y, "Analysis value [ng/mL]")
    expect_pkcg_panels(meanplot_lin, 10)
  })

})
describe("g_pkcg03_log", {
  it("generates plot with log scale", {
    meanplot_log <- g_pkcg03_log(adpc1, plotly = FALSE)[[1]]
    expect_equal(meanplot_log$labels$y, "Analysis value [ng/mL]")
    expect_pkcg_panels(meanplot_log, 1)
  })

})

# The bulk TLG export writes graphs as PNG (issue #1344).  A plotly widget cannot be
# rasterised without a headless browser, so the concentration plot builders stash the
# ggplot they were built from on the returned object.  `layout()` rebuilds a plotly object
# and drops attributes set before it, so this also guards the ordering of that attachment.

describe("plotly outputs carry their source ggplot for export", {
  it("attaches the ggplot for every pkcg01 scale", {
    for (sc in c("LIN", "LOG", "SBS")) {
      if (sc == "SBS") skip_if_not_installed("ggh4x")
      plots <- pkcg01(adnca, scale = sc, plotly = TRUE)
      expect_s3_class(attr(plots[[1]], "ggplot"), "ggplot")
      expect_true(all(vapply(plots, function(p) isFALSE(attr(p, "tlg_group_header")), logical(1))))
      expect_true(all(nzchar(names(plots))))
      expect_length(names(plots), length(plots))
    }
  })

  it("attaches the ggplot for every pkcg02 scale", {
    for (sc in c("LIN", "LOG", "SBS")) {
      if (sc == "SBS") skip_if_not_installed("ggh4x")
      plots <- pkcg02(adnca, scale = sc, plotly = TRUE)
      expect_s3_class(attr(plots[[1]], "ggplot"), "ggplot")
      expect_true(all(vapply(plots, function(p) isFALSE(attr(p, "tlg_group_header")), logical(1))))
      expect_true(all(nzchar(names(plots))))
      expect_length(names(plots), length(plots))
    }
  })

  it("attaches the ggplot for every pkcg03 scale", {
    for (sc in c("LIN", "LOG", "SBS")) {
      if (sc == "SBS") skip_if_not_installed("ggh4x")
      p <- pkcg03(adpc1, scale = sc, plotly = TRUE)[[1]]
      expect_s3_class(attr(p, "ggplot"), "ggplot")
      expect_null(attr(p, "tlg_group_header"))
    }
  })

  it("log-scales the stashed ggplot, which the plotly path applies via layout()", {
    # On the plotly path the log axis comes from layout(), leaving the ggplot linear; it is
    # scaled explicitly so the exported PNG matches the widget.  LIN has no y scale added.
    has_y_scale <- function(gg) {
      any(vapply(gg$scales$scales, function(s) "y" %in% s$aesthetics, logical(1)))
    }
    expect_true(has_y_scale(attr(pkcg01(adnca, scale = "LOG", plotly = TRUE)[[1]], "ggplot")))
    expect_false(has_y_scale(attr(pkcg01(adnca, scale = "LIN", plotly = TRUE)[[1]], "ggplot")))
  })

  it("leaves non-plotly output as a bare ggplot with no attribute", {
    p <- pkcg01(adnca, scale = "LIN", plotly = FALSE)[[1]]
    expect_s3_class(p, "ggplot")
    expect_null(attr(p, "ggplot"))
  })
})

# The plot lists were named from `adnca`, but `id_plot` is only created on the grouped
# copy, so setNames() received NULL and silently dropped every name.  The TLG export then
# had no split key to work with and numbered the files 1..n (#1344).
describe("pkcg plot list names", {
  it("names pkcg01 output by plot group, not by position", {
    plots <- pkcg01(adnca, scale = "LIN", plotly = FALSE)
    expect_false(is.null(names(plots)))
    expect_equal(length(names(plots)), length(plots))
    expect_true(all(nzchar(names(plots))))
    expect_false(any(grepl("^[0-9]+$", names(plots))))
  })

  it("names pkcg02 output by plot group, not by position", {
    plots <- pkcg02(adnca, scale = "LIN", plotly = FALSE)
    expect_false(is.null(names(plots)))
    expect_true(all(nzchar(names(plots))))
    expect_false(any(grepl("^[0-9]+$", names(plots))))
  })

  it("names carry the grouping values, so exported files are distinguishable", {
    plots <- pkcg01(adnca, scale = "LIN", plotly = FALSE)
    # Names are interaction() levels over the plot grouping vars, e.g.
    # "extravascular.SERUM.A.1" -- the subject is the trailing component.
    expect_equal(length(unique(names(plots))), length(plots))
    subjects <- unique(as.character(adnca$USUBJID))
    expect_true(all(vapply(
      names(plots),
      function(nm) any(vapply(subjects, function(s) endsWith(nm, paste0(".", s)), logical(1))),
      logical(1)
    )))
  })
})

# The plotly path sets title/subtitle/footnote with layout() on the widget, so the ggplot
# stashed for PNG/PDF export had none of them and the downloaded image did not match what
# the user saw on screen (#1344).
describe("stashed ggplot labelling", {
  it("carries the title and subtitle onto the ggplot the export renders", {
    gg <- attr(pkcg01(adnca, scale = "LIN", plotly = TRUE)[[1]], "ggplot")
    expect_match(gg$labels$title, "PK Concentration-Time Profile")
    expect_match(gg$labels$subtitle, "Treatment Group:")
    expect_match(gg$labels$subtitle, "Subject ID:")
  })

  it("carries the footnote across as the caption", {
    p <- pkcg01(adnca, scale = "LIN", plotly = TRUE, footnote = "BLQ set to zero")[[1]]
    expect_equal(attr(p, "ggplot")$labels$caption, "BLQ set to zero")
  })

  it("converts plotly line breaks so the tag is not drawn literally", {
    gg <- attr(pkcg01(adnca, scale = "LIN", plotly = TRUE)[[1]], "ggplot")
    expect_false(grepl("<br", gg$labels$subtitle, fixed = TRUE))
    expect_match(gg$labels$subtitle, "\n")
  })

  it("labels pkcg02 and pkcg03 the same way", {
    # pkcg03 groups by DOSEA, which only the adpc1 fixture carries.
    for (p in list(pkcg02(adnca, scale = "LIN", plotly = TRUE)[[1]],
                   pkcg03(adpc1, scale = "LIN", plotly = TRUE)[[1]])) {
      gg <- attr(p, "ggplot")
      expect_s3_class(gg, "ggplot")
      expect_true(nzchar(gg$labels$title))
    }
  })

  it("drops the plotly-only margin so the export has no empty band above the title", {
    # pkcg01/02 widen the margin to clear room for plotly's overlaid title; ggplot lays out
    # its own, so carrying that margin into the PNG just adds whitespace.
    gg <- attr(pkcg01(adnca, scale = "LIN", plotly = TRUE)[[1]], "ggplot")
    expect_equal(as.numeric(gg$theme$plot.margin), rep(5.5, 4))
  })

  it("leaves the non-plotly path alone", {
    p <- pkcg01(adnca, scale = "LIN", plotly = FALSE)[[1]]
    expect_match(p$labels$title, "PK Concentration-Time Profile")
    expect_null(attr(p, "ggplot"))
  })
})
describe("Concentration plots: explicit empty split selection", {
  it("renders one combined individual plot without changing the concentration values", {
    for (render in list(g_pkcg01_lin, g_pkcg02_lin)) {
      plots <- render(adnca, plotgroup_vars = character(), plotly = FALSE)
      expect_length(plots, 1L)
      expect_s3_class(plots[[1]], "ggplot")
      expect_gt(nrow(plots[[1]]$data), 0L)
      expect_true(all(plots[[1]]$data$AVAL %in% adnca$AVAL))
      expect_equal(plots[[1]]$labels$subtitle, "Treatment Group: Dummy Treatment (N=3)")
    }
  })

  it("renders one combined mean plot with the expected timepoint averages", {
    mean_data <- mutate(adnca, DOSEA = 100, AVALC = as.character(AVAL))
    plots <- g_pkcg03_lin(mean_data, plotgroup_vars = character(), plotly = FALSE)
    expect_length(plots, 1L)
    expect_s3_class(plots[[1]], "ggplot")
    expected <- tapply(mean_data$AVAL, mean_data$NFRLT, mean)
    expect_equal(plots[[1]]$data$mean,
                 as.numeric(expected[as.character(plots[[1]]$data$NFRLT)]))
    expect_equal(plots[[1]]$labels$subtitle, "")
  })
})

describe("pkcg03: logarithmic error-bar coordinates", {
  it("truncates only log display coordinates and explains the floor without changing statistics", {
    conc <- FIXTURE_CONC_DATA[rep(1, 9), ]
    conc$DOSEA <- 1
    conc$USUBJID <- rep(c("A", "B", "C"), 3)
    conc$NFRLT <- rep(1:3, each = 3)
    conc$AVAL <- c(0, 0, 3, 0, 0, 0, 1, 1, 1)
    expected_mean <- c(1, 0, 1)
    expected_lower <- c(1 - sqrt(3), 0, 1)
    for (scale in c("LIN", "LOG", "SBS")) {
      if (scale == "SBS") skip_if_not_installed("ggh4x")
      for (interactive in c(FALSE, TRUE)) {
        result <- pkcg03(conc, scale = scale, plotly = interactive, footnote = "Custom note")[[1]]
        plot <- if (interactive) attr(result, "ggplot") else result
        stats <- plot$data
        expect_equal(stats$mean, rep(expected_mean, if (scale == "SBS") 2 else 1))
        expect_equal(stats$mean_sdi_lwr, rep(expected_lower, if (scale == "SBS") 2 else 1))
        log_rows <- if (scale == "SBS") {
          stats$view == "Semilogarithmic view (Log10)"
        } else {
          rep(scale == "LOG", nrow(stats))
        }
        expect_equal(stats$.plot_lower[!log_rows], stats$mean_sdi_lwr[!log_rows])
        expect_equal(stats$.plot_lower[log_rows], pmax(stats$mean_sdi_lwr[log_rows], 0.001))
        expect_equal(stats$.plot_upper[log_rows], pmax(stats$mean_sdi_upr[log_rows], 0.001))
        expect_equal(stats$.plot_mid[log_rows], pmax(stats$mean[log_rows], 0.001))
        expect_warning(ggplot2::ggplotGrob(plot), NA)
        expect_match(plot$labels$caption, "Custom note", fixed = TRUE)
        expect_identical(grepl("truncated at 0.001", plot$labels$caption), scale != "LIN")
      }
    }
  })

  it("respects upper-only whiskers without warning about an unused negative bound", {
    conc <- FIXTURE_CONC_DATA[rep(1, 3), ]
    conc$DOSEA <- 1
    conc$USUBJID <- c("A", "B", "C")
    conc$NFRLT <- 1
    conc$AVAL <- c(0, 0, 3)
    plot <- pkcg03(conc, scale = "LOG", plotly = FALSE, whiskers_lwr_upr = "Upper")[[1]]
    expect_equal(plot$data$.plot_lower, 1)
    expect_equal(plot$data$.plot_upper, 1 + sqrt(3))
    expect_equal(plot$data$mean_sdi_lwr, 1 - sqrt(3))
    expect_false(grepl("truncated", plot$labels$caption))
  })
})

describe("Concentration profile boundaries", {
  profiles <- FIXTURE_CONC_DATA[rep(1, 4), ]
  profiles$USUBJID <- rep(c("A", "B"), each = 2)
  profiles$TRT01A <- "Same arm"
  profiles$DOSEA <- 100
  profiles$AFRLT <- profiles$NFRLT <- rep(1:2, 2)
  profiles$AVAL <- c(5, 6, 12, 14)

  it("keeps separate subject lines within shared panels and static exports", {
    for (groups in list(character(), "TRT01A")) {
      plots <- pkcg01(profiles, plotgroup_vars = groups, color_var = "TRT01A")
      expect_length(plots, 1L)
      lines <- ggplot2::layer_data(attr(plots[[1]], "ggplot"), 1)
      expect_equal(unname(split(lines$y, lines$group)), list(c(5, 6), c(12, 14)))
      traces <- plotly::plotly_build(plots[[1]])$x$data
      paths <- Filter(function(trace) identical(trace$mode, "lines"), traces)
      y <- unlist(lapply(paths, function(trace) c(NA_real_, trace$y)))
      expect_equal(unname(split(y[!is.na(y)], cumsum(is.na(y))[!is.na(y)])),
                   list(c(5, 6), c(12, 14)))
    }
  })

  it("keeps the same colored dose profiles in the widget and its static export", {
    doses <- transform(profiles, USUBJID = "A", ATPTREF = rep(c("Dose 1", "Dose 2"), each = 2))
    for (render in list(pkcg01, pkcg02)) {
      graph <- render(doses, color_var = "ATPTREF", plotgroup_vars = character())[[1]]
      paths <- ggplot2::layer_data(attr(graph, "ggplot"), 1)
      expected <- list(c(5, 6), c(12, 14))
      expect_equal(unname(split(paths$y, paths$group)), expected)
      traces <- plotly::plotly_build(graph)$x$data
      lines <- Filter(function(trace) grepl("lines", trace$mode), traces)
      expect_equal(lapply(lines, function(trace) as.numeric(trace$y)), expected)
    }
  })

  it("separates each incompatible measurement before computing means", {
    for (key in c("PARAM", "PARAMCD", "PCSPEC", "CONCU", "RRLTU")) {
      first <- profiles
      first$PARAMCD <- "TEST"
      first$CONCU <- "ng/mL"
      other <- first
      other[[key]] <- if (key == "CONCU") "\u00b5g/mL" else "other"
      other$AVAL <- 100 * first$AVAL
      for (groups in list(character(), "TRT01A")) {
        plots <- pkcg03(rbind(first, other), plotgroup_vars = groups,
                        yvar_unit = "CONCU", plotly = FALSE)
        expect_length(plots, 2L)
        expect_equal(plots[[1]]$data$mean, c(8.5, 10))
        expect_equal(plots[[2]]$data$mean, c(850, 1000))
      }
    }
  })

  it("labels each plot with its own concentration unit", {
    other <- transform(profiles, PARAM = "B", AVALU = "\u00b5g/mL", AVAL = AVAL * 100)
    for (render in list(pkcg01, pkcg02, pkcg03)) {
      plots <- render(rbind(profiles, other), plotgroup_vars = character(), plotly = FALSE)
      expect_length(plots, 2L)
      expect_match(plots[[1]]$labels$y, "[ng/mL]", fixed = TRUE)
      expect_match(plots[[2]]$labels$y, "[\u00b5g/mL]", fixed = TRUE)
    }
  })
})
