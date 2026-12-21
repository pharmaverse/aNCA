# Sample data frame for testing
adnca <- data.frame(
  PARAM = c("A", "A", "B", "B"),
  PCSPEC = c("Plasma", "Plasma", "Plasma", "Plasma"),
  ROUTE = c("Oral", "Oral", "IV", "IV"),
  TRT01A = c("Treatment1", "Treatment1", "Treatment2", "Treatment2"),
  USUBJID = c("1", "2", "3", "4"),
  ATPTREF = c("Visit1", "Visit1", "Visit2", "Visit2"),
  NFRLT = c(0, 1, 0, 1),
  AFRLT = c(0, 1.12, 0, 1.055),
  AVAL = c(0, 20.12, 30.55, NA),
  AVALU = "mg/L",
  stringsAsFactors = FALSE
)

# Define labels
attr(adnca[["AFRLT"]], "label") <- "Actual time from first dose"
attr(adnca[["NFRLT"]], "label") <- "Planned time from first dose"
attr(adnca[["AVAL"]], "label") <- "Analysis value"
attr(adnca[["PARAM"]], "label") <- "Analyte"
attr(adnca[["TRT01A"]], "label") <- "Actual treatment"
attr(adnca[["PCSPEC"]], "label") <- "Specimen"
attr(adnca[["ROUTE"]], "label") <- "Administration"
attr(adnca[["USUBJID"]], "label") <- "Unique Subject ID"
attr(adnca[["ATPTREF"]], "label") <- "Actual visit"

describe("l_pkcl01 (rlistings not installed)", {
  it("stops with informative error when rlistings is unavailable", {
    testthat::with_mocked_bindings(
      requireNamespace = function(pkg, quietly = FALSE) {
        if (pkg == "rlistings") FALSE else TRUE
      },
      .package = "base",
      code = {
        expect_error(
          l_pkcl01(adnca,
                   listgroup_vars  = c("PCSPEC"),
                   grouping_vars   = c("TRT01A", "USUBJID", "ATPTREF"),
                   displaying_vars = c("NFRLT", "AFRLT", "AVAL")),
          "Package 'rlistings' is required"
        )
      }
    )
  })
})

describe("l_pkcl01", {
  skip_if_not_installed("rlistings")

  it("creates listings for each unique combination of grouping variables", {
    # For 1 case
    listings_1l <- l_pkcl01(adnca, listgroup_vars = c("PCSPEC"),
                            grouping_vars = c("TRT01A", "USUBJID", "ATPTREF"),
                            displaying_vars = c("NFRLT", "AFRLT", "AVAL"))
    expect_length(listings_1l, length(unique(adnca$PCSPEC)))
    expect_named(listings_1l, expected = as.character(unique(adnca$PCSPEC)))

    # For 2 case
    listings_2l <- l_pkcl01(adnca, listgroup_vars = c("PARAM", "PCSPEC", "ROUTE"),
                            grouping_vars = c("TRT01A", "USUBJID", "ATPTREF"),
                            displaying_vars = c("NFRLT", "AFRLT", "AVAL"))
    expect_length(listings_2l, length(unique(interaction(adnca$PARAM, adnca$PCSPEC, adnca$ROUTE))))
    expect_named(listings_2l, expected = as.character(
      unique(
        interaction(adnca$PARAM, adnca$PCSPEC, adnca$ROUTE)
      )
    )
    )

    # For 3 case
    listings_3l <- l_pkcl01(adnca[1:3, ], listgroup_vars = c("PARAM", "PCSPEC", "ROUTE", "USUBJID"),
                            grouping_vars = c("TRT01A", "USUBJID", "ATPTREF"),
                            displaying_vars = c("NFRLT", "AFRLT", "AVAL"))

    expect_length(listings_3l, length(unique(interaction(adnca[1:3, ]$PARAM,
                                                         adnca[1:3, ]$PCSPEC,
                                                         adnca[1:3, ]$ROUTE,
                                                         adnca[1:3, ]$USUBJID))))
    expect_named(listings_3l, expected = as.character(interaction(adnca[1:3, ]$PARAM,
                                                                  adnca[1:3, ]$PCSPEC,
                                                                  adnca[1:3, ]$ROUTE,
                                                                  adnca[1:3, ]$USUBJID)))


    # For 4 case
    listings_4l <- l_pkcl01(adnca, listgroup_vars = c("PARAM", "PCSPEC", "ROUTE", "USUBJID"),
                            grouping_vars = c("TRT01A", "USUBJID", "ATPTREF"),
                            displaying_vars = c("NFRLT", "AFRLT", "AVAL"))

    # Include lengths and names expected
    expect_length(listings_4l, length(unique(interaction(adnca$PARAM,
                                                         adnca$PCSPEC,
                                                         adnca$ROUTE,
                                                         adnca$USUBJID))))
    expect_named(listings_4l, expected = as.character(interaction(adnca$PARAM,
                                                                  adnca$PCSPEC,
                                                                  adnca$ROUTE,
                                                                  adnca$USUBJID)))

    # All in correct format (list) and each internal element internally inherits listing_df
    purrr::walk(
      list(listings_1l, listings_2l, listings_4l),
      function(x) expect_true(class(x) == "list")
    )

    expect_true(all(sapply(listings_1l, inherits, "listing_df")) &&
                  all(sapply(listings_2l, inherits, "listing_df")) &&
                  all(sapply(listings_4l, inherits, "listing_df")))
  })

  it("handles missing formatting_vars_table and uses a default built:", {
    listings <- l_pkcl01(adnca,
                         listgroup_vars = c("PARAM", "PCSPEC", "ROUTE"),
                         grouping_vars = c("TRT01A", "USUBJID", "ATPTREF"),
                         displaying_vars = c("NFRLT", "AFRLT", "AVAL"),
                         formatting_vars_table = NULL)

    # Adds labels as column names & includes units when obvious and present  (i.e, AVALU for AVAL)

    label_strings_with_aval_units <- c(TRT01A = attr(adnca$TRT01A, "label"),
                                       USUBJID = attr(adnca$USUBJID, "label"),
                                       ATPTREF = attr(adnca$ATPTREF, "label"),
                                       PARAM = attr(adnca$PARAM, "label"),
                                       PCSPEC = attr(adnca$PCSPEC, "label"),
                                       ROUTE = attr(adnca$ROUTE, "label"),
                                       NFRLT = attr(adnca$NFRLT, "label"),
                                       AFRLT = attr(adnca$AFRLT, "label"),
                                       # AVAL should include AVALU in parenthesis
                                       AVAL = paste0(attr(adnca$AVAL, "label"),
                                                     " (", unique(adnca$AVALU), ")"),
                                       AVALU = "AVALU",
                                       id_list = "id")

    expect_equal(formatters::var_labels(listings[[1]]),
                 expected = label_strings_with_aval_units)
  })

  it("handles missing subtitle and creates a default", {
    listings <- l_pkcl01(adnca, listgroup_vars = c("PARAM", "PCSPEC", "ROUTE"),
                         grouping_vars = c("TRT01A", "USUBJID", "ATPTREF"),
                         displaying_vars = c("NFRLT", "AFRLT", "AVAL"),
                         subtitle = NULL)

    # Check if the subtitle is in the correct format
    expect_equal(attr(listings[[1]], "subtitles"),
                 expected = "Analyte: A\nSpecimen: Plasma\nAdministration: Oral")

  })

  it("handles missing footnote (no footnote)", {
    listings <- l_pkcl01(adnca, listgroup_vars = c("PARAM", "PCSPEC", "ROUTE"),
                         grouping_vars = c("TRT01A", "USUBJID", "ATPTREF"),
                         displaying_vars = c("NFRLT", "AFRLT", "AVAL"),
                         footnote = NULL)
    expect_equal(attr(listings[[1]], "main_footer"), expected =  character())
  })

  it("handles empty data frame by providing empty list", {

    # Define the input for the function
    empty_adnca <- adnca[0, ]

    # Run the empty input and store the output
    empty_res <- l_pkcl01(empty_adnca, listgroup_vars = c("PARAM", "PCSPEC", "ROUTE"),
                          grouping_vars = c("TRT01A", "USUBJID", "ATPTREF"),
                          displaying_vars = c("NFRLT", "AFRLT", "AVAL"))

    # Define the expected output (empty object)
    empty_list <- list()
    names(empty_list) <- character()

    # Check if the output is as expected
    expect_equal(empty_res,
                 expected = empty_list)
  })

  it("handles missing required columns", {
    incomplete_adnca <- adnca %>% select(-AFRLT)
    expect_error(l_pkcl01(incomplete_adnca, listgroup_vars = c("PARAM", "PCSPEC", "ROUTE"),
                          grouping_vars = c("TRT01A", "USUBJID", "ATPTREF"),
                          displaying_vars = c("NFRLT", "AFRLT", "AVAL")),
                 "Missing required columns: AFRLT")
  })

  it("handles non-unique units", {
    non_unique_units_adnca <- adnca
    non_unique_units_adnca$AVALU <- c("ng/mL", "ng/mL", "ng/L", "g/L")
    expect_warning(l_pkcl01(non_unique_units_adnca, listgroup_vars = c("PARAM", "PCSPEC", "ROUTE"),
                            grouping_vars = c("TRT01A", "USUBJID", "ATPTREF"),
                            displaying_vars = c("NFRLT", "AFRLT", "AVAL")),
                   "pkcl01, but not unique label in B.Plasma.IV for AVAL. Make sure when")
  })

  it("handles custom formatting_vars_table", {
    custom_formatting_vars_table <- data.frame(
      var_name = c("TRT01A", "USUBJID", "ATPTREF", "NFRLT", "AFRLT", "AVAL"),
      Label = c("Treatment", "Subject ID", "Visit", "Nominal Time", "Actual Time",
                "Value ($AVALU)"),
      na_str = c("missing", "missing", "missing", "missing", "missing", "missing"),
      zero_str = c("0", "0", "0", "0", "0", "BLQ"),
      align = c("center", "center", "center", "center", "center", "center"),
      format_fun = c(NA, NA, NA, NA, "round", "signif"),
      digits = c(NA, NA, NA, NA, 2, 2),
      stringsAsFactors = FALSE
    )

    listings <- l_pkcl01(adnca, listgroup_vars = c("PARAM", "PCSPEC", "ROUTE"),
                         grouping_vars = c("TRT01A", "USUBJID", "ATPTREF"),
                         displaying_vars = c("NFRLT", "AFRLT", "AVAL"),
                         formatting_vars_table = custom_formatting_vars_table)

    # Check if 0s, NAs, and units are formatted correctly
    expect_equal(as.vector(listings$`A.Plasma.Oral`$NFRLT), c("0", "1"))
    expect_equal(as.vector(listings$`A.Plasma.Oral`$AFRLT), c("0", "1.12"))
    expect_equal(as.vector(listings$`A.Plasma.Oral`$AVAL), c("BLQ", "20"))
    expect_equal(as.vector(listings$`B.Plasma.IV`$NFRLT), c("0", "1"))
    expect_equal(as.vector(listings$`B.Plasma.IV`$AFRLT), c("0", "1.05"))
    expect_equal(as.vector(listings$`B.Plasma.IV`$AVAL), c("31", NA))
    expect_equal(attr(listings$`B.Plasma.IV`$AVAL, "format_na_str"), "missing")

    # Check the structure of the listings
    expect_equal(attr(listings$`A.Plasma.Oral`, "main_title"),
                 paste0("Listing of PK Concentration by Treatment Group,",
                        "Subject and Nominal Time, PK Population"))
    expect_equal(attr(listings$`A.Plasma.Oral`, "subtitles"),
                 "Analyte: A\nSpecimen: Plasma\nAdministration: Oral")
    expect_equal(attr(listings$`A.Plasma.Oral`, "main_footer"),
                 character())
    expect_equal(attr(listings$`B.Plasma.IV`, "main_title"),
                 paste0("Listing of PK Concentration by Treatment Group,",
                        "Subject and Nominal Time, PK Population"))
    expect_equal(attr(listings$`B.Plasma.IV`, "subtitles"),
                 "Analyte: B\nSpecimen: Plasma\nAdministration: IV")
    expect_equal(attr(listings$`B.Plasma.IV`, "main_footer"),
                 character())

    # Check the attributes of the columns
    expect_equal(attr(listings$`A.Plasma.Oral`$TRT01A, "label"), "Treatment")
    expect_equal(attr(listings$`A.Plasma.Oral`$USUBJID, "label"), "Subject ID")
    expect_equal(attr(listings$`A.Plasma.Oral`$ATPTREF, "label"), "Visit")
    expect_equal(attr(listings$`A.Plasma.Oral`$NFRLT, "label"), "Nominal Time")
    expect_equal(attr(listings$`A.Plasma.Oral`$AFRLT, "label"), "Actual Time")
    expect_equal(attr(listings$`A.Plasma.Oral`$AVAL, "label"), "Value (mg/L)")
    expect_equal(attr(listings$`A.Plasma.Oral`$AVALU, "label"), "AVALU")

    expect_equal(attr(listings$`B.Plasma.IV`$TRT01A, "label"), "Treatment")
    expect_equal(attr(listings$`B.Plasma.IV`$USUBJID, "label"), "Subject ID")
    expect_equal(attr(listings$`B.Plasma.IV`$ATPTREF, "label"), "Visit")
    expect_equal(attr(listings$`B.Plasma.IV`$NFRLT, "label"), "Nominal Time")
    expect_equal(attr(listings$`B.Plasma.IV`$AFRLT, "label"), "Actual Time")
    expect_equal(attr(listings$`B.Plasma.IV`$AVAL, "label"), "Value (mg/L)")
    expect_equal(attr(listings$`B.Plasma.IV`$AVALU, "label"), "AVALU")

  })

  it("treats an empty formatting_vars_table as if none was supplied", {
    # A `type: table` sidebar option with no configured rows reaches the function as a
    # zero-row, zero-column data frame rather than NULL (see tlg_option_table_server).
    empty_table <- dplyr::bind_rows()

    expect_no_error(
      listings <- l_pkcl01(adnca,
                           listgroup_vars  = c("PARAM", "PCSPEC", "ROUTE"),
                           grouping_vars   = c("TRT01A", "USUBJID", "ATPTREF"),
                           displaying_vars = c("NFRLT", "AFRLT", "AVAL"),
                           formatting_vars_table = empty_table)
    )

    # Falls back to the built-in defaults, i.e. identical to passing NULL
    expect_equal(listings, l_pkcl01(adnca,
                                    listgroup_vars  = c("PARAM", "PCSPEC", "ROUTE"),
                                    grouping_vars   = c("TRT01A", "USUBJID", "ATPTREF"),
                                    displaying_vars = c("NFRLT", "AFRLT", "AVAL")))
    expect_equal(attr(listings$`A.Plasma.Oral`$AVAL, "label"), "Analysis value (mg/L)")
  })

  it("treats a formatting_vars_table without a Label column as if none was supplied", {
    no_label_table <- data.frame(
      var_name = c("TRT01A", "USUBJID"),
      na_str = "NA",
      zero_str = "0",
      align = "center",
      format_fun = NA,
      digits = NA,
      stringsAsFactors = FALSE
    )

    expect_no_error(
      l_pkcl01(adnca,
               listgroup_vars  = c("PARAM", "PCSPEC", "ROUTE"),
               grouping_vars   = c("TRT01A", "USUBJID", "ATPTREF"),
               displaying_vars = c("NFRLT", "AFRLT", "AVAL"),
               formatting_vars_table = no_label_table)
    )
  })

  it("marks excluded missing concentrations and preserves missing-value formatting", {
    flagged_adnca <- adnca
    flagged_adnca$AVAL <- NA_real_
    flagged_adnca$AVALC <- NA_character_
    flagged_adnca$PKSUMXF <- c("Y", "", "Y", "")
    flagged_adnca$NCAXFL <- c("", "Y", "Y", "")

    for (value_var in c("AVAL", "AVALC")) {
      result <- l_pkcl01(flagged_adnca, listgroup_vars = "PCSPEC",
                         displaying_vars = value_var)[[1]]
      expect_equal(as.vector(result[[value_var]]), c("NA*", "NA#", "NA*#", NA))
      expect_equal(nrow(result), nrow(flagged_adnca))

      formatting <- data.frame(
        var_name = value_var, Label = "Concentration", na_str = "Missing",
        zero_str = "BLQ", align = "center", format_fun = NA, digits = NA
      )
      result <- l_pkcl01(flagged_adnca, listgroup_vars = "PCSPEC",
                         displaying_vars = value_var,
                         formatting_vars_table = formatting)[[1]]
      expect_equal(as.vector(result[[value_var]]),
                   c("Missing*", "Missing#", "Missing*#", NA))
      expect_match(paste(capture.output(print(result)), collapse = "\n"), "Missing\\*#")
    }
  })

  it("does not explain markers when no concentration column is displayed", {
    data <- adnca
    data$PKSUMXF <- "Y"
    data$PKSUM1RS <- "Reason A"
    data$NCAXFL <- "Y"
    result <- l_pkcl01(data, displaying_vars = "AFRLT", footnote = "Custom note")
    expect_equal(attr(result[[1]], "main_footer"), "Custom note")
    expect_equal(attr(result[[2]], "main_footer"), "Custom note")
    expect_length(l_pkcl01(data[FALSE, ]), 0)
  })

  it("marks missing concentrations with a raw NCA exclusion reason", {
    flagged_adnca <- adnca
    flagged_adnca$exclude <- c("", "", "", "Manual NCA exclusion")
    result <- l_pkcl01(flagged_adnca)[[2]]

    expect_equal(as.vector(result$AVAL), c("30.55", "NA#"))
  })

  it("marks PKSUMXF records and explains the marker in the footer", {
    flagged_adnca <- adnca
    flagged_adnca$PKSUMXF <- c("", "Y", "", "")

    listings <- l_pkcl01(flagged_adnca,
                         listgroup_vars = c("PARAM", "PCSPEC", "ROUTE"),
                         grouping_vars = c("TRT01A", "USUBJID", "ATPTREF"),
                         displaying_vars = c("NFRLT", "AFRLT", "AVAL"),
                         footnote = "Existing footnote")

    expect_equal(as.vector(listings$`A.Plasma.Oral`$AVAL), c("BLQ", "20.12*"))
    expect_equal(
      attr(listings$`A.Plasma.Oral`, "main_footer"),
      c(
        "Existing footnote",
        "* Record excluded from summary tables and plots (PKSUMXF = \"Y\")."
      )
    )
    expect_equal(attr(listings$`B.Plasma.IV`, "main_footer"), "Existing footnote")
  })

  it("uses one stable marker dictionary for summary reasons", {
    flagged_adnca <- adnca
    flagged_adnca$PKSUMXF <- c("Y", "Y", "", "")
    flagged_adnca$PKSUM1RS <- c("Reason B", "Reason A", "", "Reason C")

    listings <- l_pkcl01(
      flagged_adnca,
      listgroup_vars = c("PARAM", "PCSPEC", "ROUTE"),
      grouping_vars = c("TRT01A", "USUBJID", "ATPTREF"),
      displaying_vars = c("NFRLT", "AFRLT", "AVAL"),
      footnote = "Existing footnote"
    )

    expect_equal(as.vector(listings$`A.Plasma.Oral`$AVAL), c("BLQ**", "20.12*"))
    expect_equal(
      attr(listings$`A.Plasma.Oral`, "main_footer"),
      c(
        "Existing footnote",
        '* Record excluded from summary tables and plots (PKSUMXF = "Y", PKSUM1RS = "Reason A").',
        '** Record excluded from summary tables and plots (PKSUMXF = "Y", PKSUM1RS = "Reason B").'
      )
    )
    expect_true(grepl("\\*\\*", as.character(listings$`A.Plasma.Oral`$AVAL[1])))
  })

  it("marks NCAXFL records and explains the marker in the footer", {
    flagged_adnca <- adnca
    flagged_adnca$NCAXFL <- c("", "Y", "", "")

    listings <- l_pkcl01(flagged_adnca,
                         listgroup_vars = c("PARAM", "PCSPEC", "ROUTE"),
                         grouping_vars = c("TRT01A", "USUBJID", "ATPTREF"),
                         displaying_vars = c("NFRLT", "AFRLT", "AVAL"),
                         footnote = "Existing footnote")

    expect_equal(as.vector(listings$`A.Plasma.Oral`$AVAL), c("BLQ", "20.12#"))
    expect_equal(
      attr(listings$`A.Plasma.Oral`, "main_footer"),
      c(
        "Existing footnote",
        "# NCA excluded record (NCAXFL = \"Y\")."
      )
    )
    expect_equal(attr(listings$`B.Plasma.IV`, "main_footer"), "Existing footnote")
  })

  it("uses multiple NCA reason markers from exported NCA columns", {
    flagged_adnca <- adnca
    flagged_adnca$NCAXFL <- c("Y", "Y", "", "")
    flagged_adnca$NCA1XRS <- c("Reason B", "Reason A", "", "")
    flagged_adnca$NCA2XRS <- c("Reason C", "", "", "")

    listings <- l_pkcl01(
      flagged_adnca,
      listgroup_vars = c("PARAM", "PCSPEC", "ROUTE"),
      grouping_vars = c("TRT01A", "USUBJID", "ATPTREF"),
      displaying_vars = c("NFRLT", "AFRLT", "AVAL"),
      footnote = "Existing footnote"
    )

    expect_equal(as.vector(listings$`A.Plasma.Oral`$AVAL), c("BLQ##, ###", "20.12#"))
    expect_equal(
      attr(listings$`A.Plasma.Oral`, "main_footer"),
      c(
        "Existing footnote",
        "# NCA excluded record: NCA1XRS = \"Reason A\".",
        "## NCA excluded record: NCA1XRS = \"Reason B\".",
        "### NCA excluded record: NCA2XRS = \"Reason C\"."
      )
    )
  })

  it("marks raw PKNCA exclude records and explains the marker in the footer", {
    flagged_adnca <- adnca
    flagged_adnca$exclude <- c("", "Manual NCA exclusion", "", NA_character_)

    listings <- l_pkcl01(flagged_adnca,
                         listgroup_vars = c("PARAM", "PCSPEC", "ROUTE"),
                         grouping_vars = c("TRT01A", "USUBJID", "ATPTREF"),
                         displaying_vars = c("NFRLT", "AFRLT", "AVAL"),
                         footnote = "Existing footnote")

    expect_equal(as.vector(listings$`A.Plasma.Oral`$AVAL), c("BLQ", "20.12#"))
    expect_equal(
      attr(listings$`A.Plasma.Oral`, "main_footer"),
      c(
        "Existing footnote",
        "# NCA excluded record: exclude = \"Manual NCA exclusion\"."
      )
    )
    expect_equal(attr(listings$`B.Plasma.IV`, "main_footer"), "Existing footnote")
  })

  it("marks records excluded from both summaries and NCA calculations", {
    flagged_adnca <- adnca
    flagged_adnca$PKSUMXF <- c("", "Y", "", "")
    flagged_adnca$NCAXFL <- c("", "Y", "", "")

    listings <- l_pkcl01(flagged_adnca,
                         listgroup_vars = c("PARAM", "PCSPEC", "ROUTE"),
                         grouping_vars = c("TRT01A", "USUBJID", "ATPTREF"),
                         displaying_vars = c("NFRLT", "AFRLT", "AVAL"),
                         footnote = "Existing footnote")

    expect_equal(as.vector(listings$`A.Plasma.Oral`$AVAL), c("BLQ", "20.12*#"))
    expect_equal(
      attr(listings$`A.Plasma.Oral`, "main_footer"),
      c(
        "Existing footnote",
        "* Record excluded from summary tables and plots (PKSUMXF = \"Y\").",
        "# NCA excluded record (NCAXFL = \"Y\")."
      )
    )
  })
})

# --- l_pkcl02_uri -----------------------------------------------------------

uri_data <- data.frame(
  PARAM   = rep("DrugA", 4),
  PCSPEC  = rep(c("URINE", "SERUM"), each = 2),
  TRT01A  = rep(c("10mg", "50mg"), 2),
  USUBJID = c("S1", "S2", "S3", "S4"),
  ATPTREF = "DOSE 1",
  NFRLT   = c(0, 2, 0, 2),
  AFRLT   = c(0.1, 2.1, 0.1, 2.1),
  AVAL    = c(1.2, 3.4, 5.6, 7.8),
  AVALU   = "mg/mL",
  VOLUME  = c(100, 120, 110, 130),
  VOLUMEU = "mL",
  stringsAsFactors = FALSE
)

describe("l_pkcl02_uri", {
  skip_if_not_installed("rlistings")

  it("returns a named list of listing_df objects", {
    result <- l_pkcl02_uri(uri_data)
    expect_type(result, "list")
    purrr::walk(result, ~ expect_s3_class(.x, "listing_df"))
  })

  it("filters to URINE rows only", {
    result <- l_pkcl02_uri(uri_data)
    listing_df <- result[[1]]
    expect_equal(nrow(listing_df), 2)
    expect_equal(as.character(listing_df$USUBJID), c("S1", "S2"))
    expect_equal(as.numeric(listing_df$AVAL), c(1.2, 3.4))
    expect_equal(as.numeric(listing_df$VOLUME), c(100, 120))
  })

  it("matches urine specimens case-insensitively", {
    # Lowercase 'urine' must still be kept even though the default spec is
    # 'URINE' (CDISC); non-urine rows are dropped.
    mixed <- uri_data
    mixed$PCSPEC <- c("urine", "urine", "SERUM", "serum")
    result <- l_pkcl02_uri(mixed)
    expect_equal(sum(purrr::map_int(result, nrow)), 2L)
  })

  it("includes VOLUME and VOLUMEU in displaying_vars by default", {
    result <- l_pkcl02_uri(uri_data)[[1]]
    expect_true("VOLUME" %in% names(result))
    disp_cols <- attr(result, "listing_dispcols")
    expect_true(match("VOLUMEU", disp_cols) < match("AVAL", disp_cols))
  })

  # Issue #1430: `title` used to be hardcoded in the forwarded call to l_pkcl01, so the
  # sidebar could not expose it -- a user-supplied title was a duplicate-argument error.
  it("defaults to the catalog urine listing title", {
    result <- l_pkcl02_uri(uri_data)[[1]]
    expect_equal(
      formatters::main_title(result),
      paste0("Listing of Urine PK Concentration and Volume ",
             "by Treatment Group, Subject and Nominal Time, PK Population")
    )
  })

  it("accepts a user-supplied title instead of erroring on a duplicate argument", {
    result <- l_pkcl02_uri(uri_data, title = "My Urine Title")[[1]]
    expect_equal(formatters::main_title(result), "My Urine Title")
  })

  it("does not include VOLUME when column is absent from data", {
    data_no_vol <- uri_data[, setdiff(names(uri_data), c("VOLUME", "VOLUMEU"))]
    result <- l_pkcl02_uri(data_no_vol)[[1]]
    expect_false("VOLUME" %in% names(result))
  })

  it("stops with informative error when no urine rows found", {
    data_serum <- uri_data[uri_data$PCSPEC == "SERUM", , drop = FALSE]
    expect_error(l_pkcl02_uri(data_serum), "no urine concentration data found")
  })

  it("accepts custom displaying_vars", {
    result <- l_pkcl02_uri(uri_data, displaying_vars = c("NFRLT", "AVAL"))
    expect_type(result, "list")
    purrr::walk(result, ~ expect_s3_class(.x, "listing_df"))
  })

  it("marks urine records excluded from NCA calculations", {
    flagged_data <- uri_data
    flagged_data$NCAXFL <- c("", "Y", "", "")

    result <- l_pkcl02_uri(flagged_data)[[1]]

    expect_equal(as.vector(result$AVAL), c("1.2", "3.4#"))
    expect_true(
      "# NCA excluded record (NCAXFL = \"Y\")." %in%
        attr(result, "main_footer")
    )
  })

  it("uses the full ADNCA marker assignments in the urine listing", {
    data <- transform(
      adnca[1:2, ], PCSPEC = c("SERUM", "urine"),
      PKSUMXF = "Y", PKSUM1RS = c("Alpha", "Beta"),
      NCAXFL = "Y", NCA1XRS = c("First", ""), NCA2XRS = c("", "Second")
    )
    full <- l_pkcl01(data)[["A.urine.Oral"]]
    urine <- l_pkcl02_uri(data)[[1]]
    expect_equal(as.vector(urine$AVAL), "20.12**##")
    subset <- l_pkcl02_uri(data[2, ], marker_data = data)[[1]]
    expect_identical(subset$AVAL, urine$AVAL)
    expect_equal(as.vector(urine$AVAL), as.vector(full$AVAL))
    expect_identical(attr(urine, "main_footer"), attr(full, "main_footer"))
    expect_length(attr(urine, "main_footer"), 2)
  })

  it("passes through ... to l_pkcl01 (e.g. custom footnote)", {
    result <- l_pkcl02_uri(uri_data, footnote = "test footnote")
    expect_type(result, "list")
  })

  it("requires specimen information instead of treating unknown rows as urine", {
    data_no_pcspec <- uri_data[, setdiff(names(uri_data), "PCSPEC"), drop = FALSE]
    expect_error(
      l_pkcl02_uri(data_no_pcspec),
      "PCSPEC.*column not found"
    )
  })

  it("keeps all case variants and drops missing and non-urine specimens", {
    mixed <- uri_data[rep(1, 6), ]
    mixed$PCSPEC <- c("URINE", "Urine", "urine", "SERUM", NA, "")
    mixed$USUBJID <- paste0("S", seq_len(6))
    mixed$AVAL <- seq_len(6)
    result <- l_pkcl02_uri(mixed, listgroup_vars = "PARAM")[[1]]
    expect_equal(as.character(result$USUBJID), c("S1", "S2", "S3"))
    expect_equal(as.numeric(result$AVAL), 1:3)
  })

  it("explains empty input and missing specimen values", {
    expect_error(l_pkcl02_uri(uri_data[FALSE, ]), "no urine concentration data found")
    missing_specimens <- uri_data
    missing_specimens$PCSPEC <- c(NA, "", NA, "")
    expect_error(l_pkcl02_uri(missing_specimens), "no urine concentration data found")
  })

  it("preserves legacy urine calls without allowing the filter to be overridden", {
    expected <- l_pkcl02_uri(uri_data)
    expect_equal(l_pkcl02_uri(uri_data, urine_specs = c("Urine", "urine")), expected)
    expect_equal(l_pkcl02_uri(uri_data, urine_specs = character()), expected)
    expect_warning(
      actual <- l_pkcl02_uri(uri_data, urine_specs = c("URINE", "SERUM", NA)),
      "urine_specs is ignored", class = "tlg_warning"
    )
    expect_equal(actual, expected)
  })
})
