#' Create PK Concentration Listing
#'
#' This function creates a listing of pharmacokinetic (PK) concentration data segregating a dataset
#' in lists that are customizable in title, footnotes, grouping/displayed variables, missing/zero
#' values and/or number of digits displayed.
#'
#' @param data A data frame containing the PK concentration data.
#' @param marker_data Full source dataset used to assign exclusion markers. Defaults
#'   to `data`. Supply the original dataset when listing a subset of its rows.
#' @param listgroup_vars A character vector specifying the variables to separate lists.
#' @param grouping_vars A character vector specifying the grouping variables within each list.
#' @param displaying_vars A character vector specifying the variables to display in the listing.
#' @param formatting_vars_table A data frame with the formatting of each variable. See details.
#' @param title A character string to parse specifying the main title for the entire listing.
#' @param subtitle A character string to parse specifying the subtitle to use for each list.
#' @param footnote A character string to parse specifying the footnote of the listing table.
#'
#' @returns A list of listings, each corresponding to a unique combination of
#'   the grouping variables.
#'
#' @details
#' The function performs the following steps:
#'   - Groups the data based on the specified grouping variables.
#'   - Formats the 0 and NA values as defined by the formatting table.
#'   - Creates a listing for each unique combination of the grouping variables.
#'
#' Excluded records retain their markers even when the concentration is missing.
#' Markers are appended to the configured `na_str` for missing values.
#' Summary reasons in `PKSUM1RS` use `*`, `**`, ... and NCA reasons in
#' `NCA<n>XRS` (or raw `exclude`) use `#`, `##`, ... in sorted reason order.
#' Multiple reasons are separated by commas. A bare marker is reserved for
#' unspecified exclusions when present. Each listing explains only its displayed
#' markers, using a shared dictionary across all listing groups.
#'
#' The `formatting_vars_table` should be a data frame with the following columns:
#'   - `var_name`: The name of the variable.
#'   - `Label`: The label for the variable.
#'   - `na_str`: The string to use for NA values.
#'   - `zero_str`: The string to use for 0 values.
#'   - `align`: The alignment for the variable (e.g., "center").
#'   - `format_fun`: The formatting function to use ("round" or "signif").
#'   - `digits`: The number of digits to use for numeric formatting.
#'
#' @examplesIf requireNamespace("rlistings", quietly = TRUE)
#'   # Create a sample dataframe 'data' with the required variables
#'   set.seed(123)
#'   data <- data.frame(
#'     PARAM = rep(c("Param1", "Param2"), each = 6),
#'     PCSPEC = rep(c("Blood", "Urine"), each = 6),
#'     TRT01A = rep(c("Treatment1", "Treatment2"), each = 6),
#'     USUBJID = rep(c(rep(1, 3), rep(2, 3)), 2),
#'     NFRLT = rep(1:3, 4),
#'     AFRLT = rep(1:3, 4) + runif(12, 0, 0.5),
#'     TIMEU = "hours",
#'     AVAL = rep(0:2, 4) + runif(12, 0, 0.5),
#'     AVALU = "mg/L"
#'   )
#'
#'   # Define the formatting table
#'   formatting_vars_table <- data.frame(var_name = names(data),
#'                                       Label = c("Parameter", "Specimen", "Treatment Arm",
#'                                                 "Unique Subject ID", "Norminal Time ($TIMEU)",
#'                                                 "Actual Time ($TIMEU)", "Time Unit",
#'                                                 "Analyte Value ($AVALU)", "Analyte Unit"),
#'                                       na_str = "Missing",
#'                                       zero_str = c(rep("0", 7), "BLQ", "0"),
#'                                       align = "center",
#'                                       format_fun = c(NA, NA, NA, NA,
#'                                                      "round", "round", NA, "round", NA),
#'                                       digits = c(NA, NA, NA, NA, 2, 2, NA, 3, NA))
#'
#'   # Call the l_pkcl01 function with the sample data
#'   listing_ex <- l_pkcl01(data = data,
#'                          listgroup_vars = c("PARAM", "PCSPEC"),
#'                          grouping_vars = c("TRT01A", "USUBJID"),
#'                          displaying_vars = c("NFRLT", "AFRLT", "AVAL"),
#'                          formatting_vars_table = formatting_vars_table,
#'                          title = "Listing of PK Concentration",
#'                          subtitle = "Subjects with !PARAM: $PARAM (!PCSPEC: $PCSPEC)"
#'                          )
#'   print(listing_ex)
#'
#' @import dplyr formatters
#' @importFrom stats setNames
#' @export
#' @author Gerardo Rodriguez
l_pkcl01 <- function(
  data,
  listgroup_vars = c("PARAM", "PCSPEC", "ROUTE"),
  grouping_vars = c("TRT01A", "USUBJID", "ATPTREF"),
  displaying_vars = c("NFRLT", "AFRLT", "AVAL"),
  formatting_vars_table = NULL,
  title = paste0("Listing of PK Concentration by Treatment Group,",
                 "Subject and Nominal Time, PK Population"),
  subtitle = NULL,
  footnote = NULL,
  marker_data = data
) {

  if (!requireNamespace("rlistings", quietly = TRUE)) {
    stop(
      "Package 'rlistings' is required for concentration listings. ",
      "Install it with install.packages('rlistings')"
    )
  }

  # If there are columns defined in the function that are not in the data, throw an error
  missing_cols <- setdiff(c(grouping_vars, displaying_vars), colnames(data))
  if (length(missing_cols) > 0) {
    stop(paste("Missing required columns:", paste(missing_cols, collapse = ",")))
  }

  # If the title was not user defined use the listgroup_vars argument to do it
  if (is.null(subtitle)) {
    subtitle <- paste(paste0("!", listgroup_vars),
                      paste0("$", listgroup_vars),
                      sep = ": ",
                      collapse = "\n")
  }

  # A sidebar table option with no rows configured arrives as an empty data frame rather than
  # NULL, so treat it as "not supplied" instead of failing on the absent `Label` column.
  if (!is.null(formatting_vars_table)) {
    has_labels <- "Label" %in% names(formatting_vars_table)
    if (nrow(formatting_vars_table) == 0 || !has_labels) formatting_vars_table <- NULL
  }

  # If the formatting table was not user defined make one standard
  if (is.null(formatting_vars_table)) {
    formatting_vars_table <-  data.frame(
      var_name = c(grouping_vars, displaying_vars)
    ) %>%
      rowwise() %>%
      # Create a label column
      mutate(
        # `!VAR` resolves to the column's `label` attribute, and parse_annotation yields the
        # literal string "ERR" when there is none — which would surface as an "ERR" column
        # header. Fall back to the column name, as .get_var_label() does elsewhere.
        Label = .get_var_label(data, var_name),
        na_str = "NA",
        zero_str = ifelse(var_name == "AVAL", "BLQ", "0"),
        align = "center",
        format_fun =  ifelse(is.double(data[[var_name]]), "round", NA),
        digits = ifelse(is.double(data[[var_name]]), 3, NA)
      ) %>%
      # For the default case (when possible) label includes unit
      mutate(
        Label = case_when(
          "AVALU" %in% names(data) & var_name == "AVAL" ~ paste0(Label, " ($AVALU)"),
          "RRLTU" %in% names(data) & var_name == "AFRLT" ~ paste0(Label, " ($RRLTU)"),
          "RRLTU" %in% names(data) & var_name == "NFRLT" ~ paste0(Label, " ($RRLTU)"),
          "RRLTU" %in% names(data) & var_name == "ARRLT" ~ paste0(Label, " ($RRLTU)"),
          "RRLTU" %in% names(data) & var_name == "NRRLT" ~ paste0(Label, " ($RRLTU)"),
          .default = Label
        )
      ) %>%
      ungroup()
  } else {
    formatting_vars_table <- formatting_vars_table %>%
      rowwise() %>%
      mutate(
        Label = parse_annotation(data, Label),
        digits = as.numeric(digits)
      )
  }

  # Create the proper object from the UI table for col_formatting
  formatting_vars_list <- formatting_vars_table %>%
    dplyr::rowwise() %>%
    group_map(~ {
      formatters::fmt_config(na_str = .x$na_str, format = NULL, align = .x$align)
    }) %>%
    setNames(nm = formatting_vars_table$var_name)

  # Create a special object to map labels to each variable
  format_labs <- formatting_vars_table %>%
    filter(!is.na(Label)) %>%
    select(var_name, Label) %>%
    pull(Label, var_name)

  # Create a special object to map 0 string values to each variable
  format_zero <- formatting_vars_table %>%
    select(var_name, zero_str) %>%
    pull(zero_str, var_name)

  # Create a special pair of objects to map number of digits to each variable
  format_digits <- formatting_vars_table %>%
    filter(!is.na(format_fun) & !is.na(digits)) %>%
    select(var_name, digits) %>%
    pull(digits, var_name)

  format_funs <- formatting_vars_table %>%
    filter(!is.na(format_fun) & !is.na(digits)) %>%
    select(var_name, format_fun) %>%
    pull(format_fun, var_name)

  # Group the data based on the listgroup_vars
  data_grouped <- data %>%
    mutate(across(all_of(listgroup_vars), as.character)) %>%
    rowwise() %>%
    dplyr::mutate(id_list = interaction(!!!syms(listgroup_vars))) %>%

    # Format number of digits
    mutate(across(
      all_of(names(format_digits)), ~
        do.call(format_funs[cur_column()],
                list(x = ., digits = format_digits[cur_column()]))
    )) %>%

    # Format 0 values as defined by format_zero
    mutate(across(
      all_of(names(format_zero)), ~
        ifelse(. == 0, format_zero[cur_column()], as.character(.))
    ))

  value_vars <- intersect(c("AVALC", "AVAL"), displaying_vars)
  na_str <- coalesce(
    formatting_vars_table$na_str[match(value_vars[1], formatting_vars_table$var_name)],
    "NA"
  )
  sum_dictionary <- .exclusion_details(
    marker_data, "PKSUMXF", .SUMMARY_EXCLUSION_MARKER, summary_only = TRUE
  )$dictionary
  nca_dictionary <- .exclusion_details(
    marker_data, "NCAXFL", .NCA_EXCLUSION_MARKER
  )$dictionary
  data_grouped <- .mark_sum_excl_vals(
    data_grouped, "PKSUMXF", value_vars, na_str, dictionary = sum_dictionary
  )
  data_grouped <- .mark_nca_excl_vals(
    data_grouped, "NCAXFL", value_vars, na_str, dictionary = nca_dictionary
  )

  # Make sure the data stays labelled
  var_labels(data_grouped) <- c(var_labels(data), id_list = "id")
  var_labels(data_grouped) <- ifelse(is.na(var_labels(data_grouped)),
                                     names(data_grouped),
                                     var_labels(data_grouped))

  # Split the lists based on the listgroup_vars
  lapply(unique(data_grouped[["id_list"]]), function(id_val) {

    list_data <- data_grouped %>% dplyr::filter(id_list ==  id_val)

    # Assign the labels requested by the user
    for (var_with_lab in names(format_labs)) {

      # Do the label
      label <- parse_annotation(list_data, format_labs[var_with_lab])
      attr(list_data[[var_with_lab]], "label") <- paste0(label, collapse = " \nor ")

      # Check label is unique for the list
      if (length(label) != 1) {
        .tlg_warn("pkcl01, but not unique label in ", id_val, " for ",
                  var_with_lab, ". Make sure when using $var that for each",
                  " list group only 1 expression applies. Here there are many: ",
                  paste(label, collapse = ", "))
      }
    }

    # Make all text definitions and filter columns
    title <- parse_annotation(data = list_data, text = title)
    list_titles <- gsub("<br>", "\n", parse_annotation(data = list_data,
                                                       text = subtitle))
    footnote <- parse_annotation(data = list_data, text = footnote)
    if (length(value_vars) > 0) {
      footnote <- .add_sum_excl_footnote(
        footnote,
        list_data,
        "PKSUMXF",
        dictionary = sum_dictionary
      )
      footnote <- .add_nca_excl_footnote(
        footnote,
        list_data,
        "NCAXFL",
        dictionary = nca_dictionary
      )
    }


    # Build the listing object
    rl <- rlistings::as_listing(
      df = list_data,
      key_cols = grouping_vars,
      disp_cols = displaying_vars,
      main_title = title,
      subtitles = list_titles,
      main_footer = footnote,
      col_formatting = formatting_vars_list
    )

  })  %>%

    setNames(unique(data_grouped[["id_list"]]))
}

#' Wrapper around aNCA::l_pkcl01() for TAD-based concentration listings.
#' @param data Data to be passed into the listing function.
#' @param ...  Any other parameters to be passed into the listing function.
#' @returns A named list of listing_df objects.
#' @export
l_pkcl01_tad <- function(data, ...) {
  data <- apply_labels(data)
  l_pkcl01(data, displaying_vars = c("NRRLT", "ARRLT", "AVAL"), ...)
}

#' Urine Concentration and Volume Listing (pkcl02)
#'
#' Filters ADNCA to urine specimen rows (`PCSPEC == "URINE"`, ignoring case) then
#' delegates to [l_pkcl01()] with VOLUME and VOLUMEU added to the displayed
#' columns when those columns are present in the data.
#'
#' @param data A CDISC ADNCA data frame (from `export_cdisc()$adnca`).
#' @param urine_specs Retained for compatibility with older scripts; ignored.
#'   The listing always includes only urine. Non-urine values trigger a warning.
#' @param listgroup_vars Character vector of columns used to split output into
#'   separate listings. Default: `c("PARAM", "PCSPEC")`.
#' @param displaying_vars Character vector of columns to display. When `NULL`
#'   (default), uses `c("NFRLT", "AFRLT", "AVAL")` plus `VOLUME`/`VOLUMEU`
#'   if those columns exist in the data.
#' @param title Main listing title. Bound as a named parameter rather than left
#'   to `...` so the sidebar can expose it: forwarding a user-supplied `title`
#'   through `...` while the wrapper also sets one is a duplicate-argument error
#'   at render time.
#' @param ... Additional arguments forwarded to [l_pkcl01()].
#' @inheritParams l_pkcl01
#'
#' @return A named list of `listing_df` objects.
#' @details `PCSPEC` is required to identify urine records. Missing specimen
#'   values are excluded. An error explains when `PCSPEC` is absent or no urine
#'   records remain.
#'
#' @examples
#' \dontrun{
#' adnca <- export_cdisc(res_nca)$adnca
#' listings <- l_pkcl02_uri(adnca)
#' print(listings[[1]])
#' }
#'
#' @export
l_pkcl02_uri <- function(
  data,
  urine_specs     = c("URINE"),
  listgroup_vars  = c("PARAM", "PCSPEC"),
  displaying_vars = NULL,
  title = paste0(
    "Listing of Urine PK Concentration and Volume ",
    "by Treatment Group, Subject and Nominal Time, PK Population"
  ),
  ...,
  marker_data = data
) {
  if (!all(toupper(urine_specs) %in% "URINE")) {
    .tlg_warn(
      "l_pkcl02_uri: urine_specs is ignored; only PCSPEC = URINE records are listed."
    )
  }
  if (!"PCSPEC" %in% names(data)) {
    stop(
      "l_pkcl02_uri: 'PCSPEC' column not found in data. ",
      "Provide PCSPEC to identify urine concentration records."
    )
  }
  urine <- filter(data, toupper(.data$PCSPEC) %in% "URINE")
  if (nrow(urine) == 0) {
    stop(
      "l_pkcl02_uri: no urine concentration data found. ",
      "Ensure PCSPEC contains URINE (case-insensitive)."
    )
  }

  if (is.null(displaying_vars)) {
    vol_vars        <- intersect(c("VOLUME", "VOLUMEU"), names(data))
    displaying_vars <- c("NFRLT", "AFRLT", vol_vars, "AVAL")
  }

  l_pkcl01(
    urine,
    marker_data = marker_data,
    listgroup_vars  = listgroup_vars,
    displaying_vars = displaying_vars,
    title = title,
    ...
  )
}
