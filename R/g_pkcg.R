#' Wrapper around aNCA::pkcg01() function. Calls the function with `LIN` scale argument.
#' @param data Data to be passed into the plotting function.
#' @param ...  Any other parameters to be passed into the plotting function.
#' @returns ggplot2 object for pkcg01.
#' @export
g_pkcg01_lin <- function(data, ...) {
  pkcg01(adnca = data, scale = "LIN", ...)
}

#' Wrapper around aNCA::pkcg01() function. Calls the function with `LOG` scale argument.
#' @param data Data to be passed into the plotting function.
#' @param ...  Any other parameters to be passed into the plotting function.
#' @returns ggplot2 object for pkcg01.
#' @export
g_pkcg01_log <- function(data, ...) {
  pkcg01(adnca = data, scale = "LOG", ...)
}

#' Wrapper around aNCA::pkcg01() function. Calls the function with `SBS` scale argument.
#' @param data Data to be passed into the plotting function.
#' @param ...  Any other parameters to be passed into the plotting function.
#' @returns ggplot2 object for pkcg01.
#' @export
g_pkcg01_sbs <- function(data, ...) {
  pkcg01(adnca = data, scale = "SBS", ...)
}

#' Generate PK Concentration-Time Profile Plots
#'
#' This function generates a list of ggplots for PK concentration-time profiles.
#' Records flagged with `PKSUMXF == "Y"` remain visible as crosses; other records
#' retain circular points. A footnote explains the crosses in plots containing
#' flagged records, including interactive plots and static exports.
#'
#' @param adnca            A data frame containing the data.
#' @param xvar            A character string of the variable name for the x-axis.
#' @param yvar            A character string of the variable name for the y-axis.
#' @param xvar_unit       A character string of the unit for the x-axis variable.
#' @param yvar_unit       A character string of the unit for the y-axis variable.
#' @param color_var       Optional color variable. Each subject and color combination
#'   is drawn as a separate line.
#' @param color_var_label A character string of the color label.
#' @param xbreaks_var     A character string of the x-axis breaks.
#' @param xbreaks_mindist A numeric value for `xbreak_mindist`.
#' @param xmin            A numeric value for the minimum x-axis limit.
#' @param xmax            A numeric value for the maximum x-axis limit.
#' @param ymin            A numeric value for the minimum y-axis limit.
#' @param ymax            A numeric value for the maximum y-axis limit.
#' @param xlab            Character for x-axis label. Defaults: `xvar` label & `xvar_unit`.
#' @param ylab            Character for y-axis label. Defaults: `yvar` label & `yvar_unit`.
#' @param title           Character for plot title.
#' @param subtitle        Character for plot subtitle.
#' @param footnote        A character string of a manual footnote for the plot.
#' @param plotgroup_vars Columns for separate panels. Distinct analytes, specimens
#'   and axis units remain separate even when this selection is empty.
#' @param plotgroup_names A character vector of the grouping variable names.
#' @param scale           Scale for the Y axis, either "LIN" or "LOG".
#' @param studyid         A character string specifying the study ID variable.
#' @param trt_var         A character string specifying the treatment variable.
#' @param plotly          Logical indicating whether to return plotly objects. Defaults to TRUE.
#' @returns A list of ggplot or plotly objects for each unique group.
#' @importFrom dplyr mutate across rowwise ungroup group_by n
#' @importFrom ggplot2 aes scale_x_continuous labs
#' @importFrom stats setNames
#' @importFrom plotly ggplotly layout
#'
#' @examples
#' adnca <- adnca_example
#' adnca <- subset(adnca, adnca$USUBJID %in% unique(adnca$USUBJID)[c(1, 2)])
#' attr(adnca[["AFRLT"]], "label") <- "Actual time from first dose"
#' attr(adnca[["AVAL"]], "label") <- "Analysis val"
#'
#' plots_lin <- pkcg01(adnca = adnca, xmax = 1, scale = "LIN")
#'
#' @export
#' @author Gerardo Rodriguez
pkcg01 <- function(
  adnca = data(),
  xvar = "AFRLT",
  yvar = "AVAL",
  xvar_unit = "RRLTU",
  yvar_unit = "AVALU",
  color_var = NULL,
  color_var_label = NULL,
  xbreaks_var = "NFRLT",
  xbreaks_mindist = 0.5,
  xmin = NA,
  xmax = NA,
  ymin = NA,
  ymax = NA,
  xlab = paste0("!", xvar, " [$", xvar_unit, "]"),
  ylab = paste0("!", yvar, " [$", yvar_unit, "]"),
  title = NULL,
  subtitle = NULL,
  footnote = NULL,
  # Inputs to split-by/seggregate plots
  plotgroup_vars = c("ROUTE", "PCSPEC", "PARAM", "USUBJID"),
  # TODO(mateusz): Refactor when label attributes are implemented.
  plotgroup_names = list(
    "ROUTE" = "Route",
    "PCSPEC" = "Specimen",
    "PARAM" = "Analyte",
    "USUBJID" = "Subject ID"
  ),

  # Specific inputs (needs metadata specification),
  scale = c("LIN", "LOG", "SBS")[1],
  studyid = "STUDYID",
  trt_var = "TRT01A",
  plotly = TRUE
) {
  xmin <- as.numeric(xmin)
  xmax <- as.numeric(xmax)
  ymin <- as.numeric(ymin)
  ymax <- as.numeric(ymax)

  # Ensure color_var is interpreted as a factor
  if (!is.null(color_var)) {
    adnca[[color_var]] <- as.factor(adnca[[color_var]])
  }

  # save col labels, as further adnca tranformations cause them to be lost #
  plotgroup_vars <- .pkcg_groups(adnca, plotgroup_vars, xvar_unit, yvar_unit)
  adnca_grouped <- adnca %>%
    mutate(across(all_of(plotgroup_vars), as.character)) %>%
    dplyr::mutate(id_plot = .tlg_group_ids(!!!syms(plotgroup_vars))) %>%
    filter(!is.na(id_plot))

  # reapply col labels to grouped data and make sure all variables are labeled #
  old_labels <- c(formatters::var_labels(adnca), id_plot = NA)
  formatters::var_labels(adnca_grouped) <- ifelse(!is.na(old_labels),
                                                  old_labels,
                                                  names(adnca_grouped))

  # Construct the reference ggplot object
  plot_data <- adnca_grouped %>% filter(id_plot == id_plot[1])

  plot <- ggplot2::ggplot(
    data = plot_data,
    mapping = aes(
      x = .data[[xvar]],
      y = .data[[yvar]],
      group = .data[["USUBJID"]]
    )
  ) +
    ggplot2::geom_line(linewidth = 0.4) +
    .pkcg_points(adnca_grouped) +
    ggplot2::theme_bw()

  # Provide limits and additional potential future aesthetic customizations
  plot <- plot +
    theme(
      plot.title = element_text(family = "sans", size = 14, color = "black"),
      plot.subtitle = element_text(family = "sans", size = 11, color = "black")
    ) +
    coord_cartesian(xlim = c(xmin, xmax), ylim = c(ymin, ymax))


  # Add color when specified
  if (!is.null(color_var)) {
    plot <- plot +
      .pkcg_color_mapping(color_var) +
      theme(legend.position = "none")

    # Add color legend only when necessary
    if (length(unique(adnca[[color_var]])) > 1) {

      # Make sure the variable is interpreted as a factor
      adnca[[color_var]] <- as.factor(adnca[[color_var]])

      # Add to the plot the color_var and color_var_label
      plot <- plot +
        labs(color = if (!is.null(color_var_label)) color_var_label else color_var) +
        theme(legend.position = "bottom")
    }
  }

  if (scale == "LOG") {
    adnca_grouped[[yvar]] <- ifelse(
      adnca_grouped[[yvar]] < 1e-3,
      yes = 1e-3, no = adnca_grouped[[yvar]]
    )

    if (!plotly) {
      suppressMessages(
        plot <- plot +
          scale_y_continuous(
            transform = "log10",
            labels = function(x) ifelse(x == 1e-3, yes = 0, no = x)
          )
      )
    }
  }

  if (scale == "SBS") {
    if (!requireNamespace("ggh4x", quietly = FALSE))
      stop(
        "Side-by-side view requires `ggh4x` package, please install it with ",
        "`install.packages('ggh4x')`"
      )
    if (!requireNamespace("scales", quietly = FALSE))
      stop(
        "Side-by-side view requires `scales` package, please install it with ",
        "`install.packages('scales')`"
      )

    # Create SBS version of data and plot
    adnca_grouped <- bind_rows(
      adnca_grouped %>% dplyr::mutate(view = "Linear view"),
      adnca_grouped %>% dplyr::mutate(view = "Semilogarithmic view (Log10)")
    ) %>%
      dplyr::mutate(
        !!sym(yvar) := ifelse(
          !!sym(yvar) < 1e-3 & view == "Semilogarithmic view (Log10)",
          yes = 1e-3, no = !!sym(yvar)
        )
      )

    plot <- plot +
      facet_wrap(~ view, scales = "free_y") +
      ggh4x::scale_y_facet(
        view == "Semilogarithmic view (Log10)",
        trans  = "log10",
        labels = function(x) ifelse(x == 1e-3, yes = 0, no = x)
      )
  }

  # Replace the default x scale with custom breaks. This comes after the side-by-side
  # faceting so the breaks are filtered against the panel that actually gets drawn, which
  # means the template data has to be refreshed first: that branch adds a `view` column
  # The log floor can strip the analysis label used by per-panel annotations.
  attr(adnca_grouped[[yvar]], "label") <- attr(plot_data[[yvar]], "label")
  plot_data <- adnca_grouped %>% dplyr::filter(id_plot == id_plot[1])
  plot$data <- plot_data
  plot <- add_filtered_x_scale(plot, plot_data[[xbreaks_var]], xbreaks_mindist)

  # Create the list of plots for each unique group
  plots <- lapply(unique(adnca_grouped[["id_plot"]]), function(id_val) {
    plot_data <- adnca_grouped %>% dplyr::filter(id_plot == id_val)

    title <- generate_title(plot_data, title, scale, studyid)
    subtitle <- generate_subtitle(plot_data, subtitle, trt_var, plotgroup_vars, plotgroup_names)

    title_text <- paste0(title, "<br>", "<sup>", subtitle, "</sup>")

    plot$data <- plot_data
    plot <- plot + labs(
      x = paste0(parse_annotation(plot_data, xlab), collapse = ","),
      y = paste0(parse_annotation(plot_data, ylab), collapse = ",")
    )

    footnote <- {
      if (is.null(footnote)) {
        ""
      } else {
        parse_annotation(plot_data, footnote)
      }
    }
    footnote <- .pkcg_exclusion_footnote(plot_data, footnote, plotly)
    if (plotly) {

      gg_plot <- plot
      plotly_plot <- .pkcg_plotly(gg_plot, title_text, footnote)

      if (scale == "LOG") {
        plotly_plot <- plotly_plot %>%
          layout(yaxis = list(
            type = "log",
            autorange = TRUE,
            tickformat = "~r"
          ))
        # The ggplot is left unscaled on the plotly path (the log axis is applied by
        # layout() above), so scale it here to keep the exported image faithful to the
        # widget.  Same transform and floor labeller as the non-plotly branch.
        suppressMessages(
          gg_plot <- gg_plot +
            scale_y_continuous(
              transform = "log10",
              labels = function(x) ifelse(x == 1e-3, yes = 0, no = x)
            )
        )
      }

      # Attached last: layout() rebuilds the object and would drop these attributes.
      # The plot's annotations replace the Shiny split-key heading, not its export name.
      structure(
        .with_ggplot(plotly_plot, .label_stashed_ggplot(gg_plot, title, subtitle, footnote)),
        tlg_group_header = FALSE
      )
    } else {
      plot +
        labs(
          title = title,
          subtitle = subtitle,
          caption = footnote
        )
    }
  })
  # `id_plot` is created on `adnca_grouped`, not on `adnca` -- naming from the latter
  # returned NULL, which silently stripped the names and left the export numbering the
  # files 1..n instead of using the group (#1344).
  plots %>%
    setNames(unique(adnca_grouped[["id_plot"]]))
}

# Explicit line groups override ggplot's default grouping by discrete color.
# Keep missing colors as their own level within each subject.
.pkcg_color_mapping <- function(color_var) {
  aes(
    color = !!sym(color_var),
    group = interaction(.data[["USUBJID"]], addNA(.data[[color_var]]), drop = TRUE)
  )
}

# Supplement optional panel splits before filtering timepoints or computing statistics.
# Use the configured axis unit columns, including for non-default x/y variables.
.pkcg_groups <- function(data, panels, x_unit, y_unit) {
  keys <- intersect(c("PARAM", "PARAMCD", "PCSPEC", x_unit, y_unit), names(data))
  for (key in keys) {
    if (n_distinct(data[[key]]) > 1L) {
      if (anyNA(data[[key]])) {
        stop("Cannot separate concentration profiles with missing values in ", key, ".")
      }
      panels <- union(panels, key)
    }
  }
  panels
}

#' Reserve separate space for axes, footnotes and the color legend.
#'
#' Pixel offsets keep the footnote clear of the x-axis at any panel height. The
#' widget grows with each footnote line, including the summary-exclusion note.
#' Plotly can expand the bottom margin further when the color legend wraps.
#'
#' @param plot Source ggplot.
#' @param title_text Parsed title and subtitle, with HTML line breaks.
#' @param footnote Parsed footnote, including any exclusion explanation.
#' @returns A Plotly widget with room for its annotations and legend.
#' @importFrom plotly ggplotly layout
#' @noRd
.pkcg_plotly <- function(plot, title_text, footnote) {
  line_count <- function(text) length(strsplit(text, "\\n|<br\\s*/?>")[[1]])
  note_height <- 20 * line_count(footnote)
  top <- 60 + 20 * line_count(title_text)
  bottom <- 100 + note_height
  panel_height <- 400

  ggplotly(
    plot,
    tooltip = c("x", "y"),
    # Retain ggplot's filtered breaks, including the selected X ticks column.
    dynamicTicks = FALSE,
    height = panel_height + top + bottom
  ) %>%
    layout(
      title = list(text = title_text, y = 1, yanchor = "top", pad = list(t = 30)),
      margin = list(t = top, b = bottom, l = 75, r = 20),
      annotations = list(
        x = 0, y = 0, xref = "paper", yref = "paper",
        xanchor = "left", yanchor = "top", yshift = -60,
        text = footnote, showarrow = FALSE, align = "left",
        font = list(size = 12)
      ),
      legend = list(
        x = 0, xanchor = "left", yanchor = "top",
        y = -(70 + note_height) / panel_height
      )
    )
}

#' Draw concentration points without changing line groups or color legends.
#'
#' Identity shapes stay within the existing Plotly traces. A discrete shape scale
#' would split those traces and add exclusion categories to the color legend.
#'
#' @param data Concentration data for the plot family.
#' @returns A point layer with crosses for summary-excluded concentrations.
#' @importFrom ggplot2 aes geom_point
#' @noRd
.pkcg_points <- function(data) {
  if (!any(data[["PKSUMXF"]] %in% "Y")) {
    return(geom_point(size = 2))
  }
  geom_point(
    aes(shape = I(ifelse(.data[["PKSUMXF"]] %in% "Y", 4, 19))),
    size = 2
  )
}

#' Explain exclusion shapes only on plots containing excluded records.
#'
#' @param data Concentration data for one plot.
#' @param footnote Parsed user footnote, or an empty string.
#' @param plotly Whether the footnote will be rendered as HTML.
#' @returns The footnote with an exclusion explanation when needed.
#' @noRd
.pkcg_exclusion_footnote <- function(data, footnote, plotly) {
  if (!any(data[["PKSUMXF"]] %in% "Y")) {
    return(footnote)
  }
  note <- "Crosses mark concentrations excluded from summary tables and mean plots."
  paste(c(footnote[nzchar(footnote)], note), collapse = if (plotly) "<br>" else "\n")
}

# Helper Function for Title Generation
generate_title <- function(plot_data, title, scale, studyid) {
  if (is.null(title)) {
    paste0(
      "Plot of PK Concentration-Time Profile ",
      dplyr::case_when(
        scale == "LIN" ~ "linear",
        scale == "LOG" ~ "logarithmic",
        TRUE ~ "linear and logarithmic"
      ),
      " scale, by Cohort: ", unique(plot_data[[studyid]])
    )
  } else {
    parse_annotation(plot_data, title)
  }
}

# "N" in a plot subtitle conventionally means the number of subjects, not the number of
# records; `nrow()` overcounts whenever a subject contributes several samples. Falls back to
# the row count when the data carries no subject column.
.subject_count <- function(plot_data) {
  if ("USUBJID" %in% names(plot_data)) {
    dplyr::n_distinct(plot_data$USUBJID)
  } else {
    nrow(plot_data)
  }
}

# Readable label for each grouping variable, falling back to the variable name when
# `plotgroup_names` has no entry for it. Indexing the list directly would drop unknown
# variables, leaving fewer labels than values and silently mislabelling the subtitle.
.plotgroup_labels <- function(plotgroup_vars, plotgroup_names) {
  vapply(
    plotgroup_vars,
    function(var) if (is.null(plotgroup_names[[var]])) var else plotgroup_names[[var]],
    character(1),
    USE.NAMES = FALSE
  )
}

# Helper Function for Subtitle Generation
generate_subtitle <- function(plot_data, subtitle, trt_var, plotgroup_vars, plotgroup_names) {
  if (is.null(subtitle)) {
    paste0(
      # Collapse rather than interpolate: a plot group spanning more than one treatment
      # would otherwise vectorise the whole subtitle, which plotly renders as no title.
      "Treatment Group: ", paste(unique(plot_data[[trt_var]]), collapse = ", "),
      " (N=", .subject_count(plot_data), ")",
      if (length(plotgroup_vars)) {
        paste0("<br>", generate_subtitle_mean(
          plot_data, NULL, plotgroup_vars, plotgroup_names
        ))
      }
    )
  } else {
    parse_annotation(plot_data, subtitle)
  }
}
#' Wrapper around aNCA::pkcg02() function. Calls the function with `LIN` scale argument.
#' @param data Data to be passed into the plotting function.
#' @param ...  Any other parameters to be passed into the plotting function.
#' @returns ggplot2 object for pkcg02.
#' @export
g_pkcg02_lin <- function(data, ...) {
  pkcg02(adnca = data, scale = "LIN", ...)
}

#' Wrapper around aNCA::pkcg02() function. Calls the function with `LOG` scale argument.
#' @param data Data to be passed into the plotting function.
#' @param ...  Any other parameters to be passed into the plotting function.
#' @returns ggplot2 object for pkcg02.
#' @export
g_pkcg02_log <- function(data, ...) {
  pkcg02(adnca = data, scale = "LOG", ...)
}

#' Wrapper around aNCA::pkcg02() function. Calls the function with `SBS` scale argument.
#' @param data Data to be passed into the plotting function.
#' @param ...  Any other parameters to be passed into the plotting function.
#' @returns ggplot2 object for pkcg02.
#' @export
g_pkcg02_sbs <- function(data, ...) {
  pkcg02(adnca = data, scale = "SBS", ...)
}

#' Generate Combined PK Concentration-Time Profile Plot by Cohort
#'
#' This function generates a list of plotly objects PK concentration-time profiles by group.
#' Records flagged with `PKSUMXF == "Y"` remain visible as crosses; other records
#' retain circular points. A footnote explains the crosses in plots containing
#' flagged records, including interactive plots and static exports.
#'
#' @param adnca            A data frame containing the data.
#' @param xvar            A character string of the variable name for the x-axis.
#' @param yvar            A character string of the variable name for the y-axis.
#' @param xvar_unit       A character string of the unit for the x-axis variable.
#' @param yvar_unit       A character string of the unit for the y-axis variable.
#' @param color_var       Optional color variable. Each subject and color combination
#'   is drawn as a separate line.
#' @param color_var_label A character string of the color label.
#' @param xbreaks_var     A character string of the x-axis breaks.
#' @param xbreaks_mindist A numeric value for `xbreak_mindist`.
#' @param xmin            A numeric value for the minimum x-axis limit.
#' @param xmax            A numeric value for the maximum x-axis limit.
#' @param ymin            A numeric value for the minimum y-axis limit.
#' @param ymax            A numeric value for the maximum y-axis limit.
#' @param xlab            Character for x-axis label. Defaults: `xvar` label & `xvar_unit`.
#' @param ylab            Character for y-axis label. Defaults: `yvar` label & `yvar_unit`.
#' @param title           Character for plot title.
#' @param subtitle        Character for plot subtitle.
#' @param footnote        A character string of a manual footnote for the plot.
#' @param plotgroup_vars Columns for separate panels. Distinct analytes, specimens
#'   and axis units remain separate even when this selection is empty.
#' @param plotgroup_names A character vector of the grouping variable names.
#' @param scale           Scale for the Y axis, either "LIN" or "LOG".
#' @param studyid         A character string specifying the study ID variable.
#' @param trt_var         A character string specifying the treatment variable.
#' @param plotly          Logical indicating whether to return plotly objects. Defaults to TRUE.
#' @returns A list of ggplot or plotly objects for each unique group.
#' @importFrom dplyr mutate across rowwise ungroup group_by n
#' @importFrom ggplot2 aes scale_x_continuous labs
#' @importFrom stats setNames

#' @examples
#' # Select one dose profile for two subjects in the same cohort.
#' adnca <- subset(
#'   adnca_example,
#'   USUBJID %in% c("S1-01", "S1-03") & PCSPEC == "SERUM" &
#'     PARAM == "DrugA" & ATPTREF == "DOSE 1"
#' )
#' attr(adnca[["AFRLT"]], "label") <- "Actual time from first dose"
#' attr(adnca[["AVAL"]], "label") <- "Analysis value"
#'
#' plots <- pkcg02(adnca)
#' plots_log <- pkcg02(adnca, scale = "LOG")
#' # In an interactive session, display the first plot with plots[[1]].
#'
#' @export
#' @author Kezia Kobana
pkcg02 <- function(
  adnca = data(),
  xvar = "AFRLT",
  yvar = "AVAL",
  xvar_unit = "RRLTU",
  yvar_unit = "AVALU",
  color_var = NULL,
  color_var_label = NULL,
  xbreaks_var = "NFRLT",
  xbreaks_mindist = 0.5,
  xmin = NA,
  xmax = NA,
  ymin = NA,
  ymax = NA,
  xlab = paste0("!", xvar, " [$", xvar_unit, "]"),
  ylab = paste0("!", yvar, " [$", yvar_unit, "]"),
  title = NULL,
  subtitle = NULL,
  footnote = NULL,
  plotgroup_vars = c("ROUTE", "PCSPEC", "PARAM", "TRT01A"),
  plotgroup_names = list(
    "ROUTE" = "Route",
    "PCSPEC" = "Specimen",
    "PARAM" = "Analyte",
    "TRT01A" = "Treatment",
    "USUBJID" = "Subject ID"
  ),
  scale = c("LIN", "LOG", "SBS")[1],
  studyid = "STUDYID",
  trt_var = "TRT01A",
  plotly = TRUE
) {

  xmin <- as.numeric(xmin)
  xmax <- as.numeric(xmax)
  ymin <- as.numeric(ymin)
  ymax <- as.numeric(ymax)

  # Ensure color_var is interpreted as a factor
  if (!is.null(color_var)) {
    adnca[[color_var]] <- as.factor(adnca[[color_var]])
  }

  # save col labels, as further adnca tranformations cause them to be lost #
  plotgroup_vars <- .pkcg_groups(adnca, plotgroup_vars, xvar_unit, yvar_unit)
  adnca_grouped <- adnca %>%
    mutate(across(all_of(plotgroup_vars), as.character)) %>%
    dplyr::mutate(id_plot = .tlg_group_ids(!!!syms(plotgroup_vars)))

  # reapply col labels to grouped data and make sure all variables are labeled #
  old_labels <- c(formatters::var_labels(adnca), id_plot = NA)
  formatters::var_labels(adnca_grouped) <- ifelse(!is.na(old_labels),
                                                  old_labels,
                                                  names(adnca_grouped))

  # Construct the reference ggplot object
  plot_data <- adnca_grouped %>% filter(id_plot == id_plot[1])

  plot <- ggplot2::ggplot(
    data = plot_data,
    mapping = ggplot2::aes(
      x = .data[[xvar]],
      y = .data[[yvar]],
      group = .data[["USUBJID"]],
      colour = .data[["USUBJID"]]
    )
  ) +
    ggplot2::geom_line(linewidth = 0.4) +
    .pkcg_points(adnca_grouped) +
    ggplot2::theme_bw()

  # Provide limits and additional potential future aesthetic customizations
  plot <- plot +
    ggplot2::theme(
      plot.title = ggplot2::element_text(family = "sans", size = 14, color = "black"),
      plot.subtitle = ggplot2::element_text(family = "sans", size = 11, color = "black")
    ) +
    ggplot2::coord_cartesian(xlim = c(xmin, xmax), ylim = c(ymin, ymax))



  # Add color when specified
  if (!is.null(color_var)) {
    plot <- plot +
      .pkcg_color_mapping(color_var) +
      ggplot2::theme(legend.position = "none")

    # Make sure the variable is interpreted as a factor
    adnca[[color_var]] <- as.factor(adnca[[color_var]])

    # Add to the plot the color_var and color_var_label
    plot <- plot +
      ggplot2::labs(color = if (!is.null(color_var_label)) color_var_label else color_var) +
      ggplot2::theme(legend.position = "bottom")
  }

  if (scale == "LOG") {
    adnca_grouped[[yvar]] <- ifelse(
      adnca_grouped[[yvar]] < 1e-3,
      yes = 1e-3, no = adnca_grouped[[yvar]]
    )

    if (!plotly) {
      suppressMessages(
        plot <- plot +
          scale_y_continuous(
            transform = "log10",
            labels = function(x) ifelse(x == 1e-3, yes = 0, no = x)
          )
      )
    }
  }

  if (scale == "SBS") {
    if (!requireNamespace("ggh4x", quietly = FALSE))
      stop(
        "Side-by-side view requires `ggh4x` package, please install it with ",
        "`install.packages('ggh4x')`"
      )
    if (!requireNamespace("scales", quietly = FALSE))
      stop(
        "Side-by-side view requires `scales` package, please install it with ",
        "`install.packages('scales')`"
      )

    # Create SBS version of data and plot
    adnca_grouped <- bind_rows(
      adnca_grouped %>% dplyr::mutate(view = "Linear view"),
      adnca_grouped %>% dplyr::mutate(view = "Semilogarithmic view (Log10)")
    ) %>%
      dplyr::mutate(
        !!sym(yvar) := ifelse(
          !!sym(yvar) < 1e-3 & view == "Semilogarithmic view (Log10)",
          yes = 1e-3, no = !!sym(yvar)
        )
      )

    plot <- plot +
      facet_wrap(~ view, scales = "free_y") +
      ggh4x::scale_y_facet(
        view == "Semilogarithmic view (Log10)",
        trans  = "log10",
        labels = function(x) ifelse(x == 1e-3, yes = 0, no = x)
      )
  }

  # Replace the default x scale with custom breaks. This comes after the side-by-side
  # faceting so the breaks are filtered against the panel that actually gets drawn, which
  # means the template data has to be refreshed first: that branch adds a `view` column
  # The log floor can strip the analysis label used by per-panel annotations.
  attr(adnca_grouped[[yvar]], "label") <- attr(plot_data[[yvar]], "label")
  plot_data <- adnca_grouped %>% dplyr::filter(id_plot == id_plot[1])
  plot$data <- plot_data
  plot <- add_filtered_x_scale(plot, plot_data[[xbreaks_var]], xbreaks_mindist)

  # Create the list of plots for each unique group
  plots <- lapply(unique(adnca_grouped[["id_plot"]]), function(id_val) {
    plot_data <- adnca_grouped %>% dplyr::filter(id_plot == id_val)

    title <- generate_title(plot_data, title, scale, studyid)
    subtitle <- generate_subtitle(plot_data, subtitle, trt_var, plotgroup_vars, plotgroup_names)

    title_text <- paste0(title, "<br>", "<sup>", subtitle, "</sup>")

    plot$data <- plot_data
    plot <- plot + labs(
      x = paste0(parse_annotation(plot_data, xlab), collapse = ","),
      y = paste0(parse_annotation(plot_data, ylab), collapse = ",")
    )

    footnote <- {
      if (is.null(footnote)) {
        ""
      } else {
        parse_annotation(plot_data, footnote)
      }
    }
    footnote <- .pkcg_exclusion_footnote(plot_data, footnote, plotly)
    if (plotly) {
      suppressWarnings({
        gg_plot <- plot
        plotly_plot <- .pkcg_plotly(gg_plot, title_text, footnote)

        if (scale == "LOG") {
          plotly_plot <- plotly_plot %>%
            layout(yaxis = list(
              type = "log",
              autorange = TRUE,
              tickformat = "~r"
            ))
          # See the pkcg01 branch: the ggplot is unscaled on the plotly path, so scale it
          # here to keep the exported image faithful to the widget.
          suppressMessages(
            gg_plot <- gg_plot +
              scale_y_continuous(
                transform = "log10",
                labels = function(x) ifelse(x == 1e-3, yes = 0, no = x)
              )
          )
        }

        # See pkcg01: preserve export names but omit the redundant Shiny group heading.
        structure(
          .with_ggplot(plotly_plot, .label_stashed_ggplot(gg_plot, title, subtitle, footnote)),
          tlg_group_header = FALSE
        )
      })
    } else {
      plot +
        labs(
          title = title,
          subtitle = subtitle,
          caption = footnote
        )
    }
  })
  # See the note in g_pkcg01(): the names come from `adnca_grouped`, which is where
  # `id_plot` is created (#1344).
  plots %>%
    setNames(unique(adnca_grouped[["id_plot"]]))

}

#' Wrapper around aNCA::pkcg03() function. Calls the function with `LIN` scale argument.
#' @param data Data to be passed into the plotting function.
#' @param ...  Any other parameters to be passed into the plotting function.
#' @returns ggplot2 object for pkcg03.
#' @export
g_pkcg03_lin <- function(data, ...) {
  pkcg03(adnca = data, scale = "LIN", ...)
}

#' Wrapper around aNCA::pkcg03() function. Calls the function with `LOG` scale argument.
#' @param data Data to be passed into the plotting function.
#' @param ...  Any other parameters to be passed into the plotting function.
#' @returns ggplot2 object for pkcg03.
#' @export
g_pkcg03_log <- function(data, ...) {
  pkcg03(adnca = data, scale = "LOG", ...)
}

#' Wrapper around aNCA::pkcg03() function. Calls the function with `SBS` scale argument.
#' @param data Data to be passed into the plotting function.
#' @param ...  Any other parameters to be passed into the plotting function.
#' @returns ggplot2 object for pkcg03.
#' @export
g_pkcg03_sbs <- function(data, ...) {
  pkcg03(adnca = data, scale = "SBS", ...)
}

#' Wrapper around aNCA::pkcg03() function. Mean linear plot grouped by dose.
#' @param data Data to be passed into the plotting function.
#' @param ...  Any other parameters to be passed into the plotting function.
#' @returns ggplot2 object for pkcg03.
#' @export
p_pkcg03_lin_dose <- function(data, ...) {
  pkcg03(adnca = data, scale = "LIN", mean_group_var = "DOSEA", ...)
}

#' Wrapper around aNCA::pkcg03() function. Mean log plot grouped by dose.
#' @param data Data to be passed into the plotting function.
#' @param ...  Any other parameters to be passed into the plotting function.
#' @returns ggplot2 object for pkcg03.
#' @export
p_pkcg03_log_dose <- function(data, ...) {
  pkcg03(adnca = data, scale = "LOG", mean_group_var = "DOSEA", ...)
}

#' Wrapper around aNCA::pkcg03() function. Mean side-by-side plot grouped by dose.
#' @param data Data to be passed into the plotting function.
#' @param ...  Any other parameters to be passed into the plotting function.
#' @returns ggplot2 object for pkcg03.
#' @export
p_pkcg03_sbs_dose <- function(data, ...) {
  pkcg03(adnca = data, scale = "SBS", mean_group_var = "DOSEA", ...)
}

#' Generate PK Concentration-Time Profile Plots
#'
#' This function generates a list of ggplots for Mean PK concentration-time profiles.
#'
#' @param adnca           A data frame containing the data.
#' @param xvar            A character string of the variable name for the x-axis.
#' @param yvar            A character string of the variable name for the y-axis.
#' @param xvar_unit       A character string of the unit for the x-axis variable.
#' @param yvar_unit       A character string of the unit for the y-axis variable.
#' @param xbreaks_var     A character string of the x-axis breaks.
#' @param xbreaks_mindist A numeric value for minimum distance between x-axis breaks in centimeters.
#' @param xmin            A numeric value specifying the minimum x-axis limit.
#' @param xmax            A numeric value specifying the maximum x-axis limit.
#' @param ymin            A numeric value for the minimum y-axis limit.
#' @param ymax            A numeric value for the maximum y-axis limit.
#' @param xlab            Character for x-axis label. Defaults: `xvar` label & `xvar_unit`.
#' @param ylab            Character for y-axis label. Defaults: `yvar` label & `yvar_unit`.
#' @param title           A character string for plot title.
#' @param subtitle        A character string for plot subtitle.
#' @param footnote        A character string of a manual footnote for the plot.
#' @param plotgroup_vars Columns for separate panels. Distinct analytes, specimens
#'   and axis units remain separate even when this selection is empty.
#' @param plotgroup_names A character vector of the grouping variable names.
#' @param studyid         A character string specifying the study ID variable.
#' @param scale           A character string:"LIN", "LOG", or "SBS", defining the y-axis scale.
#' @param mean_group_var  A character string specifying the grouping variable to plot by group.
#' @param plotly          Logical indicating whether to return plotly objects. Defaults to TRUE.
#' @param summary_method  A character string specifying the stat method to summarize observations.
#' @param whiskers_lwr_upr A character string specifying the whisker type (upper, lower or both)
#' @returns A list of ggplot objects for each unique group.
#' @importFrom dplyr mutate across rowwise ungroup group_by n summarise n_distinct
#' @importFrom ggplot2 aes scale_x_continuous labs geom_line geom_point geom_errorbar
#' @importFrom stats setNames median sd qt

#' @examples
#' \dontrun{
#'   adnca <- adnca_example
#'   attr(adnca[["AFRLT"]], "label") <- "Actual time from first dose"
#'   attr(adnca[["AVAL"]], "label") <- "Analysis val"
#'
#'   plots_lin <- pckg03(adnca = adnca, xmax = 1)
#'   plots_log <- pckg03(adnca = adnca, scale = "LOG")
#'   plots_sbs <- pckg03(
#'     adnca = adnca,
#'     xbreaks_var = "NFRLT",
#'     xmin = 100,
#'     xmax = 1000,
#'     scale = "SBS",
#'     plotly = TRUE,
#'     whiskers_lwr_upr = "Both"
#'   )
#' }

#' @details For logarithmic views, displayed means and error-bar endpoints below
#'   0.001 are truncated at 0.001 and explained in the footnote. Calculated
#'   statistics and the linear panel of side-by-side plots are unchanged.
#' @export
#' @author Kezia Kobana

pkcg03 <- function(
  adnca = data(),
  xvar = "NFRLT",
  yvar = "AVAL",
  xvar_unit = "RRLTU",
  yvar_unit = "AVALU",
  xbreaks_var = "NFRLT",
  xbreaks_mindist = 0.5,
  xmin = NA,
  xmax = NA,
  ymin = NA,
  ymax = NA,
  xlab = paste0("!", xvar, " [$", xvar_unit, "]"),
  ylab = paste0("!", yvar, " [$", yvar_unit, "]"),
  title = NULL,
  subtitle = NULL,
  footnote = NULL,
  # Inputs to split-by/seggregate plots
  plotgroup_vars = c("ROUTE", "PCSPEC", "PARAM"),
  # TODO(mateusz): Refactor when label attributes are implemented.
  plotgroup_names = list(
    "ROUTE" = "Route",
    "PCSPEC" = "Specimen",
    "PARAM" = "Analyte"
  ),
  # Specific inputs (needs metadata specification),
  scale = c("LIN", "LOG", "SBS")[1],
  studyid = "STUDYID",
  mean_group_var = "DOSEA",
  plotly = TRUE,
  summary_method = "Mean_sdi",
  whiskers_lwr_upr = c("Both", "Upper", "Lower")[1]
) {
  # Mean plot: drop rows flagged for summary exclusion (individual pkcg01/pkcg02
  # keep them). No-op when the flag column is absent.
  adnca <- filter_summary_excluded(adnca, flag = "PKSUMXF")

  xmin <- as.numeric(xmin)
  xmax <- as.numeric(xmax)
  ymin <- as.numeric(ymin)
  ymax <- as.numeric(ymax)

  # Define summary settings
  if (!summary_method %in% names(SUMMARY_SETTINGS)) {
    stop("Invalid summary_method. Choose from: ", paste(names(SUMMARY_SETTINGS), collapse = ", "))
  }

  if (!whiskers_lwr_upr %in% c("Both", "Upper", "Lower")) {
    stop("Invalid whiskers_lwr_upr. Choose from: 'Both', 'Upper', 'Lower'.")
  }

  # Define summary settings
  summary_settings <- SUMMARY_SETTINGS[[summary_method]]

  mid_value <- summary_settings$mid_value
  interval_value <- summary_settings$interval_value
  whiskers_value <- resolve_whiskers(summary_settings$whiskers_value,
                                     whiskers_lwr_upr, mid_value)

  plotgroup_vars <- .pkcg_groups(adnca, plotgroup_vars, xvar_unit, yvar_unit)
  adnca_grouped <- adnca %>%
    mutate(across(all_of(plotgroup_vars), as.character)) %>%
    dplyr::mutate(id_plot = .tlg_group_ids(!!!syms(plotgroup_vars)))

  # reapply col labels to grouped data and make sure all variables are labeled #
  old_labels <- c(formatters::var_labels(adnca), id_plot = NA)
  formatters::var_labels(adnca_grouped) <- ifelse(!is.na(old_labels),
                                                  old_labels,
                                                  names(adnca_grouped))

  plot_ids <- unique(adnca_grouped[["id_plot"]])
  # Create list of plots
  plots <- lapply(plot_ids, function(id_val) {
    plot_data <- adnca_grouped %>%
      filter(id_plot == id_val)


    # Keep timepoints for which at least 50% of the values are not BLQ by timepoint/group
    # (only if character col exists)
    keep_timepoint <- keep_blq_timepoints(
      plot_data,
      xvar = xvar,
      mean_group_var = mean_group_var
    )

    # Filter adnca to keep only timepoints of interest (group, timevar match keep_timepoint entries)
    plot_data <- plot_data %>% inner_join(keep_timepoint,
                                          by = c(mean_group_var, xvar))

    if (nrow(plot_data) == 0) {
      return(NULL)
    }

    method_label <- paste(
      dplyr::case_when(
        summary_method %in% c("Mean_se", "Mean_ci", "Mean_sdi") ~ "Mean",
        summary_method == "Median_ci" ~ "Median"
      ),
      switch(
        whiskers_lwr_upr,
        "Both"  = "\u00b1",
        "Upper" = "+",
        "Lower" = "-"
      ),
      switch(
        summary_method,
        "Mean_se"  = "SE",
        "Mean_ci"  = "CI",
        "Mean_sdi" = "SD",
        "Median_ci" = "CI"
      )
    )
    generated_title <- generate_title_mean(plot_data, title, scale, studyid, mean_group_var)
    if (is.null(title)) {
      title <- paste0(method_label, " ", generated_title)
    } else {
      title <- generated_title
    }

    subtitle <- generate_subtitle_mean(
      plot_data, subtitle, plotgroup_vars, plotgroup_names
    )

    title_text <- paste0(title, "<br>", "<sup>", subtitle, "</sup>")
    title_margin <- (0.5 * length(unlist(strsplit(title_text, "\n|<br>"))))

    #' magic numbers for footnote position and margin, work in app up to 4 lines
    footnote <- {
      if (is.null(footnote)) {
        ""
      } else {
        parse_annotation(plot_data, footnote)
      }
    }
    df_stats <- compute_summary_stats(
      plot_data, xvar, yvar, mean_group_var, interval_value, mid_value
    )
    # Separate display coordinates from the calculated statistics. Only log-view
    # coordinates use the existing 0.001 plotting floor, including error-bar bounds.
    df_stats$.plot_mid <- df_stats[[mid_value]]
    df_stats$.plot_lower <- df_stats[[whiskers_value[1]]]
    df_stats$.plot_upper <- df_stats[[whiskers_value[2]]]
    if (scale == "SBS") {
      req_sbs_pkgs()
      df_stats <- bind_rows(
        mutate(df_stats, view = "Linear view"),
        mutate(df_stats, view = "Semilogarithmic view (Log10)")
      )
    }
    log_rows <- if (scale == "SBS") {
      df_stats$view == "Semilogarithmic view (Log10)"
    } else {
      rep(scale == "LOG", nrow(df_stats))
    }
    display_cols <- c(".plot_mid", ".plot_lower", ".plot_upper")
    if (any(as.matrix(df_stats[log_rows, display_cols]) < 1e-3, na.rm = TRUE)) {
      footnote <- paste(
        c(footnote[nzchar(footnote)],
          "Log view: values and error bars below 0.001 are truncated at 0.001."),
        collapse = "<br>"
      )
    }
    df_stats[log_rows, display_cols] <- lapply(
      df_stats[log_rows, display_cols], pmax, 1e-3
    )
    footnote_y <- 0.1 + (0.05 * length(unlist(strsplit(footnote, "\n|<br>"))))
    strata_n <- paste0(mean_group_var, "_N")

    plot <- ggplot2::ggplot(
      data = df_stats,
      mapping = aes(
        x = .data[[xvar]],
        y = .data[[".plot_mid"]],
        color = .data[[strata_n]],
        shape = .data[[strata_n]],
        group = .data[[strata_n]]
      )
    ) +
      geom_point(size = 2, na.rm = TRUE) +
      geom_line(na.rm = TRUE) +
      geom_errorbar(
        aes(
          ymin = .data[[".plot_lower"]],
          ymax = .data[[".plot_upper"]]
        ),
        width = 0.45,
        na.rm = TRUE
      ) +
      labs(
        x = parse_annotation(plot_data, xlab),
        y = parse_annotation(plot_data, ylab),
        color = NULL,
        shape = NULL
      ) +
      ggplot2::theme_bw() +
      ggplot2::theme(
        legend.key.width = grid::unit(1, "cm"),
        legend.position = "bottom",
        legend.direction = "horizontal"
      )



    # Provide limits and additional potential future aesthetic customizations
    plot <- plot +
      theme(
        plot.title = element_text(family = "sans", size = 14, color = "black"),
        plot.subtitle = element_text(family = "sans", size = 11, color = "black")
      ) +
      coord_cartesian(xlim = c(xmin, xmax), ylim = c(ymin, ymax))

    if (scale == "LOG") {
      if (!plotly) {
        suppressMessages(
          plot <- plot +
            scale_y_continuous(
              transform = "log10",
              labels = \(x) ifelse(x == 1e-3, yes = 0, no = x)
            )
        )
      }
    }

    if (scale == "SBS") {

      plot <- plot +
        facet_wrap(~ view, scales = "free_y") +
        ggh4x::scale_y_facet(view == "Semilogarithmic view (Log10)",
          trans  = "log10",
          labels = \(x) ifelse(x == 1e-3, yes = 0, no = x)
        )
    }

    # Replace the default x scale with custom breaks. This comes after the side-by-side
    # faceting so the breaks are filtered against the panel that actually gets drawn
    plot <- add_filtered_x_scale(plot, plot_data[[xbreaks_var]], xbreaks_mindist)

    if (plotly) {
      # suppress warning `plotly.js does not (yet) support horizontal legend items`
      suppressWarnings({
        # Explicity set geom_line for plotly
        plot <- plot +
          geom_line(
            aes(
              y = .data[[".plot_mid"]],
              group = !!sym(mean_group_var)
            )
          )

        plotly_plot <- plot %>%
          ggplotly(
            tooltip = c("x", "y"),
            # FALSE so plotly keeps ggplot's breaks (tickmode "array"). With TRUE, plotly
            # regenerates ticks itself (tickmode "auto") and the X ticks option is ignored;
            # the SBS variant already relied on FALSE for exactly this reason.
            dynamicTicks = FALSE,
            height = 500 + (footnote_y * 25) + title_margin * 50
          ) %>%
          layout(
            # title and subtitle #
            title = list(text = title_text),
            annotations = list(
              x = 0,
              y = -footnote_y,
              text = footnote,
              showarrow = FALSE,
              yref = "paper",
              xref = "paper",
              align = "left",
              parse = TRUE
            )
          )

        if (scale == "LOG") {
          plotly_plot <- plotly_plot %>%
            layout(yaxis = list(
              type = "log",
              autorange = TRUE,
              tickformat = "~r"
            ))
          # See the pkcg01 branch: the ggplot is unscaled on the plotly path, so scale it
          # here to keep the exported image faithful to the widget.
          suppressMessages(
            plot <- plot +
              scale_y_continuous(
                transform = "log10",
                labels = \(x) ifelse(x == 1e-3, yes = 0, no = x)
              )
          )
        }

        # Attached last: layout() rebuilds the object and would drop it.
        .with_ggplot(
          plotly_plot,
          .label_stashed_ggplot(plot, title, subtitle, footnote)
        )
      })
    } else {
      plot <- plot +
        labs(
          title = title,
          subtitle = subtitle,
          caption = footnote
        )
    }
  })

  final_plots <- plots %>%
    setNames(plot_ids)

  # Filter out NULL elements from the list of plots
  Filter(Negate(is.null), final_plots)

}

#' Helper function for BLQ processing
#' @param plot_data Data frame containing the data to be processed.
#' @param xvar Character string of the variable name for the x-axis.
#' @param mean_group_var Character string specifying the grouping variable to plot by group.
#' @returns A data frame with valid timepoints based on BLQ criteria.
keep_blq_timepoints <- function(plot_data, xvar, mean_group_var) {
  # identify valid BLQ column
  blq_col <- intersect(c("AVALC", "AVALCAT1"), names(plot_data))[1]

  plot_data %>%
    mutate(is_blq = if (!is.na(blq_col)) {
      # Count number of BLQ samples for each timepoint by group
      grepl("BLQ|LTR|<[1-9]|<PCLLOQ", .data[[blq_col]])
    } else {
      FALSE
    }) %>%
    group_by(!!sym(mean_group_var), !!sym(xvar)) %>%
    summarise( # Count number of samples for each timepoint by group
      n_samples = n_distinct(USUBJID),
      # Compute BLQ ratio for each timepoint by group. Counted per subject, not per row:
      # `sum(is_blq)` over a denominator of distinct subjects can exceed 1 whenever a
      # subject contributes several records to a timepoint, dropping timepoints that are
      # well under the 50% threshold.
      n_blq_ratio = n_distinct(USUBJID[is_blq]) / n_samples,
      .groups = "drop"
    ) %>%
    filter(n_blq_ratio <= 0.5, n_samples > 1) %>%
    select(all_of(c(mean_group_var, xvar)))
}

# Helper Function for Title Generation
generate_title_mean <- function(plot_data, title, scale, studyid, mean_group_var) {
  if (is.null(title)) {
    paste0(
      "Plot of PK Concentration-Time Profile ",
      dplyr::case_when(
        scale == "LIN" ~ "linear",
        scale == "LOG" ~ "logarithmic",
        TRUE ~ "linear and logarithmic"
      ),
      " scale by ", parse_annotation(plot_data, paste0("!", mean_group_var)), ": ",
      unique(plot_data[[studyid]])
    )
  } else {
    parse_annotation(plot_data, title)
  }
}

# Helper Function for Subtitle Generation
generate_subtitle_mean <- function(plot_data, subtitle, plotgroup_vars, plotgroup_names) {
  if (is.null(subtitle)) {
    if (!length(plotgroup_vars)) return("")
    paste0(paste(.plotgroup_labels(plotgroup_vars, plotgroup_names), ": ",
                 unique(plot_data[, plotgroup_vars]),
                 sep = "", collapse = ", ")
    )
  } else {
    parse_annotation(plot_data, subtitle)
  }
}

# Resolve whiskers_value to a length-2 vector of c(lower, upper) column names.
# For one-sided whiskers, the missing bound is replaced with mid_value.
resolve_whiskers <- function(whiskers_value, whiskers_lwr_upr, mid_value) {
  if (whiskers_lwr_upr == "Upper") {
    whiskers_value <- whiskers_value[2]
  } else if (whiskers_lwr_upr == "Lower") {
    whiskers_value <- whiskers_value[1]
  }

  if (length(whiskers_value) == 1) {
    if (grepl("lwr$", whiskers_value)) {
      whiskers_value <- c(whiskers_value, mid_value)
    } else {
      whiskers_value <- c(mid_value, whiskers_value)
    }
  }
  whiskers_value
}

# Compute summary statistics per group and timepoint for pkcg03
compute_summary_stats <- function(plot_data, xvar, yvar, mean_group_var,
                                  interval_value, mid_value) {
  df_stats <- plot_data %>%
    group_by(.data[[mean_group_var]], .data[[xvar]]) %>%
    summarise(
      n = dplyr::n(),
      mean = mean(.data[[yvar]], na.rm = TRUE),
      sd = sd(.data[[yvar]], na.rm = TRUE),
      se = sd / sqrt(n),
      median = median(.data[[yvar]], na.rm = TRUE),
      mean_ci_lwr = mean - qt(0.975, n - 1) * se,
      mean_ci_upr = mean + qt(0.975, n - 1) * se,
      mean_sdi_lwr = mean - sd,
      mean_sdi_upr = mean + sd,
      mean_sei_lwr = mean - se,
      mean_sei_upr = mean + se,
      .groups = "drop"
    )

  if (interval_value == "median_ci") {
    median_ci <- plot_data %>%
      group_by(.data[[mean_group_var]], .data[[xvar]]) %>%
      summarise(
        median_ci_lwr = tryCatch(
          stats::wilcox.test(.data[[yvar]], conf.int = TRUE)$conf.int[1],
          error = function(e) NA_real_
        ),
        median_ci_upr = tryCatch(
          stats::wilcox.test(.data[[yvar]], conf.int = TRUE)$conf.int[2],
          error = function(e) NA_real_
        ),
        .groups = "drop"
      )
    df_stats <- dplyr::left_join(df_stats, median_ci, by = c(mean_group_var, xvar))
  }

  # Add N-count labels to group variable
  strata_n <- paste0(mean_group_var, "_N")
  df_n <- plot_data %>%
    group_by(.data[[mean_group_var]]) %>%
    summarise(N = n_distinct(USUBJID), .groups = "drop") %>%
    mutate(!!strata_n := paste0(.data[[mean_group_var]], " (N = ", N, ")"))
  df_stats <- dplyr::left_join(df_stats, df_n[, c(mean_group_var, strata_n)],
                               by = mean_group_var)

  # Remove rows where mid value is NA
  df_stats[!is.na(df_stats[[mid_value]]), ]
}

# Helper function to assert package availability
req_sbs_pkgs <- function() {
  if (!requireNamespace("ggh4x", quietly = FALSE))
    stop(
      "Side-by-side view requires `ggh4x` package, please install it with ",
      "`install.packages('ggh4x')`"
    )
  if (!requireNamespace("scales", quietly = FALSE))
    stop(
      "Side-by-side view requires `scales` package, please install it with ",
      "`install.packages('scales')`"
    )
}


SUMMARY_SETTINGS <- list(
  Mean_ci = list(
    mid_value = "mean",
    interval_value = "mean_ci",
    whiskers_value = c("mean_ci_lwr", "mean_ci_upr")
  ),
  Mean_sdi = list(
    mid_value = "mean",
    interval_value = "mean_sdi",
    whiskers_value = c("mean_sdi_lwr", "mean_sdi_upr")
  ),
  Mean_se = list(
    mid_value = "mean",
    interval_value = "mean_sei",
    whiskers_value = c("mean_sei_lwr", "mean_sei_upr")
  ),
  Median_ci = list(
    mid_value = "median",
    interval_value = "median_ci",
    whiskers_value = c("median_ci_lwr", "median_ci_upr")
  )
)
