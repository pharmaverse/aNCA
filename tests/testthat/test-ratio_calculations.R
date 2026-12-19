data <- data.frame(
  USUBJID = c("A", "A", "A", "A", "A", "A", "A", "A", "A", "A", "A", "A"),
  TIME = c(0, 1, 2, 0, 1, 2, 0, 1, 2, 0, 1, 2),
  MATRIX = c(
    "BLOOD", "BLOOD", "BLOOD", "PLASMA", "PLASMA", "PLASMA",
    "BRAIN", "BRAIN", "BRAIN", "LIVER", "LIVER", "LIVER"
  ),
  CONC = c(10, 20, 15, 25, 30, 40, 5, 10, 8, 12, 18, 16),
  UNITS = rep("ng/mL", 12)
)

describe("multiple_matrix_ratios", {
  it("computes correct ratios", {
    result <- multiple_matrix_ratios(
      data, "MATRIX", "CONC", "UNITS",
      c("TIME", "USUBJID"), c("BLOOD", "BRAIN"),
      c("PLASMA", "LIVER")
    )

    expected_ratios <- c(
      10 / 25, 20 / 30, 15 / 40, 10 / 12, 20 / 18, 15 / 16,
      5 / 25, 10 / 30, 8 / 40, 5 / 12, 10 / 18, 8 / 16
    )
    expect_setequal(result$Ratio, signif(expected_ratios, 3))
  })

  it("handles missing data correctly", {
    data <- data.frame(
      USUBJID = rep("A", 16),
      TIME = rep(c(0, 1, 2, 3), each = 4),
      MATRIX = c(
        "BLOOD", "PLASMA", "BRAIN", "LIVER", "BLOOD", "PLASMA", "BRAIN", "LIVER",
        "BLOOD", "PLASMA", "BRAIN", "LIVER", "BLOOD", "PLASMA", "BRAIN", "LIVER"
      ),
      CONC = c(10, 25, NA, 12, 20, NA, 10, 18, 15, 40, 8, NA, 22, 44, 12, 20),
      UNITS = rep("ng/mL", 16)
    )

    result <- multiple_matrix_ratios(
      data, "MATRIX", "CONC", "UNITS",
      c("TIME", "USUBJID"), c("BLOOD", "BRAIN"),
      c("PLASMA", "LIVER")
    )

    expect_true(nrow(result) == 10)
  })

  it("handles non-matching time points correctly", {
    data <- data.frame(
      USUBJID = rep("A", 12),
      TIME = c(0, 1, 2, 3, 0, 1, 2, 4, 0, 1, 3, 4),
      MATRIX = c(
        "BLOOD", "PLASMA", "BRAIN", "LIVER", "BLOOD", "PLASMA", "BRAIN", "LIVER",
        "BLOOD", "PLASMA", "BRAIN", "LIVER"
      ),
      CONC = c(10, 25, 5, 12, 20, 30, 10, 18, 15, 40, 8, 16),
      UNITS = rep("ng/mL", 12)
    )

    result <- multiple_matrix_ratios(
      data, "MATRIX", "CONC", "UNITS",
      c("TIME", "USUBJID"), c("BLOOD", "BRAIN"),
      c("PLASMA", "LIVER")
    )

    expect_true(nrow(result) < 8)
  })
})

describe("calculate_ratios", {
  res <- FIXTURE_PKNCA_RES
  res$result$PPTEST <- translate_terms(res$result$PPTESTCD, "PPTESTCD", "PPTEST")
  test_groups <- data.frame(PARAM = "B")
  ref_groups <- data.frame(PARAM = "A")


  # Make a simple input version that has same units and only 1 subject
  res_simple <- res
  res_simple$result <- res$result %>%
    filter(USUBJID == 8) %>%
    mutate(
      PPORRESU = "ng/mL",
      PPSTRESU = "ng/mL"
    )

  it("computes correct ratios for simple case (data.frame)", {
    ratios <- calculate_ratios(
      res_simple$result,
      test_parameter = "CMAX",
      ref_parameter = "CMAX",
      match_cols = c("start", "end", "USUBJID"),
      ref_groups = ref_groups,
      test_groups = test_groups
    )

    expect_equal(ratios$PPSTRES, c(2 / 3, 4 / 5), tolerance = 1e-2)
    expect_true(all(grepl("RACMAX", ratios$PPTESTCD)))
  })

  it("computes correct ratios for simple case (PKNCAresults)", {
    pknca_res_with_ratios <- calculate_ratios(
      res_simple,
      test_parameter = "CMAX",
      ref_parameter = "CMAX",
      match_cols = c("start", "end", "USUBJID"),
      ref_groups = ref_groups,
      test_groups = test_groups
    )
    ratios <- pknca_res_with_ratios$result %>%
      filter(PPTESTCD == "RACMAX")

    expect_equal(nrow(pknca_res_with_ratios$result), nrow(res_simple$result) + 2)
    expect_equal(ratios$PPSTRES, c(2 / 3, 4 / 5), tolerance = 1e-2)
    expect_true(all(grepl("RACMAX", ratios$PPTESTCD)))
  })

  it("handles adjusting_factor", {
    ratios <- calculate_ratios(
      res_simple$result,
      test_parameter = "CMAX",
      ref_parameter = "CMAX",
      match_cols = c("start", "end", "USUBJID"),
      ref_groups = ref_groups,
      test_groups = test_groups,
      adjusting_factor = 2
    )

    expect_equal(ratios$PPORRES, c(2 / 3, 4 / 5) * 2)
    expect_true(all(grepl("RACMAX", ratios$PPTESTCD)))
  })

  it("retains undefined ratios as missing values while preserving finite values", {
    numerator <- c(2, 0, 2, 2, 2, NA_real_, Inf, -Inf, NaN, 0, 4, 1e308)
    denominator <- c(0, 0, NA_real_, Inf, -Inf, 2, 2, 2, 2, 2, 2, 1e-308)
    input <- data.frame(
      USUBJID = rep(seq_along(numerator), 2),
      PARAM = rep(c("A", "B"), each = length(numerator)),
      PPTESTCD = "CMAX",
      PPORRES = c(denominator, numerator),
      PPSTRES = c(denominator, numerator),
      PPORRESU = "ng/mL",
      PPSTRESU = "ng/mL"
    )

    ratios <- calculate_ratios(
      input, test_parameter = "CMAX", match_cols = "USUBJID",
      ref_groups = data.frame(PARAM = "A"), test_groups = data.frame(PARAM = "B"),
      adjusting_factor = 100, custom_pptestcd = "MPCMAX"
    )

    expected <- c(rep(NA_real_, 9), 0, 200, NA_real_)
    expect_equal(ratios$USUBJID, seq_along(numerator))
    expect_identical(ratios$PPORRES, expected)
    expect_identical(ratios$PPSTRES, expected)
    expect_true(all(ratios$PPTESTCD == "MPCMAX"))
    expect_true(all(ratios$PPANMETH == "CMAX TO CMAX [PARAM: A]"))
    expect_true(all(ratios$PPSTRESU == "fraction"))
  })

  it("handles undefined original and standard ratios independently after unit conversion", {
    input <- data.frame(
      USUBJID = rep(1:2, 2), PARAM = rep(c("A", "B"), each = 2),
      PPTESTCD = "CMAX", PPORRES = c(2000, 0, 4, 4),
      PPSTRES = c(0, 2000, 4, 4),
      PPORRESU = rep(c("pg/mL", "ng/mL"), each = 2),
      PPSTRESU = rep(c("pg/mL", "ng/mL"), each = 2)
    )

    ratios <- calculate_ratios(
      input, test_parameter = "CMAX", match_cols = "USUBJID",
      ref_groups = data.frame(PARAM = "A"), test_groups = data.frame(PARAM = "B"),
      adjusting_factor = 100
    )

    expect_identical(ratios$PPORRES, c(200, NA_real_))
    expect_identical(ratios$PPSTRES, c(NA_real_, 200))
    expect_true(all(ratios$PPORRESU == "fraction"))
    expect_true(all(ratios$PPSTRESU == "fraction"))
  })

  it("handles unit conversions when needed and possible to convert", {
    res_with_diff_units <- res_simple
    res_with_diff_units$result <- res_simple$result %>%
      mutate(
        PPORRESU = ifelse(PARAM == "B", "ng/mL", "pg/mL"),
        PPSTRESU = ifelse(PARAM == "B", "ng/mL", "pg/mL")
      )

    ratios <- calculate_ratios(
      res_with_diff_units,
      test_parameter = "CMAX",
      ref_parameter = "CMAX",
      match_cols = c("start"),
      ref_groups = ref_groups,
      test_groups = test_groups
    )
    ratios <- ratios$result %>%
      filter(PPTESTCD == "RACMAX")

    expect_equal(ratios$PPORRES, c(2 / 3, 4 / 5) * 1000)
    expect_equal(ratios$PPORRESU, rep("fraction", 2))
    expect_true(all(grepl("RACMAX", ratios$PPTESTCD)))
  })

  it("handles when unit conversions are needed but not possible to convert", {
    res_with_diff_units <- res_simple
    res_with_diff_units$result <- res_simple$result %>%
      mutate(
        PPORRESU = ifelse(PARAM == "B", "ng/mL", "unknown_unit"),
        PPSTRESU = ifelse(PARAM == "B", "ng/mL", "unknown_unit")
      )

    ratios <- calculate_ratios(
      res_with_diff_units,
      test_parameter = "CMAX",
      ref_parameter = "CMAX",
      match_cols = c("start"),
      ref_groups = ref_groups,
      test_groups = test_groups
    )
    ratios <- ratios$result %>%
      filter(PPTESTCD == "RACMAX")

    expect_equal(ratios$PPORRES, c(2 / 3, 4 / 5))
    expect_equal(ratios$PPORRESU, rep("ng/mL/unknown_unit", 2))
  })

  it("returns error when a non-group column is used for match_cols or ref_groups", {
    expect_error(
      calculate_ratios(
        res,
        test_parameter = "CMAX",
        ref_parameter = "CMAX",
        match_cols = c("UNKNOWN_COL"),
        ref_groups = c(ref_groups, "UNKNOWN_COL"),
        test_groups = test_groups
      ),
      "match_cols and ref_groups must contain valid group column names in PKNCAres:"
    )

    expect_error(
      calculate_ratios(
        res,
        test_parameter = "CMAX",
        ref_parameter = "CMAX",
        match_cols = c("start"),
        ref_groups = ref_groups,
        test_groups = data.frame(UNKNOWN_COL = "X")
      ),
      "match_cols and ref_groups must contain valid group column names in PKNCAres:"
    )
  })

  it("allows custom PPTESTCD", {
    ratios <- calculate_ratios(
      res_simple,
      test_parameter = "CMAX",
      ref_parameter = "CMAX",
      match_cols = c("start"),
      ref_groups = ref_groups,
      test_groups = test_groups,
      custom_pptestcd = "MYRATIO"
    )
    ratios <- ratios$result %>%
      filter(PPTESTCD == "MYRATIO")
    expect_equal(ratios$PPTESTCD, c("MYRATIO", "MYRATIO"))
  })

  it("computes correct ratios when test_parameter and ref_parameter are different", {
    # Create a result with two parameters: CMAX and TMAX
    res_diff <- res_simple
    res_diff$result <- rbind(
      res_simple$result %>% mutate(PPTESTCD = "CMAX", PPORRES = 2, PPSTRES = 2),
      res_simple$result %>% mutate(PPTESTCD = "TMAX", PPORRES = 3, PPSTRES = 3)
    )
    # Use CMAX as test, TMAX as reference
    ratios <- calculate_ratios(
      res_diff,
      test_parameter = "CMAX",
      ref_parameter = "TMAX",
      match_cols = c("start", "end", "USUBJID"),
      ref_groups = ref_groups,
      test_groups = test_groups
    )
    ratios_df <- ratios$result %>% filter(PPTESTCD == "RACMAX")
    expect_equal(ratios_df$PPORRES, rep(c(2 / 3), 4))
    expect_equal(ratios_df$PPSTRES, rep(c(2 / 3), 4))
    expect_true(all(grepl("RACMAX", ratios_df$PPTESTCD)))
  })

  it("it returns warning in simple case but test_parameter is FAKE ", {
    expect_warning(
      calculate_ratios(
        res_simple$result,
        test_parameter = "FAKE",
        ref_parameter = "CMAX",
        match_cols = c("start", "end", "USUBJID"),
        ref_groups = ref_groups,
        test_groups = test_groups
      ), "No test_parameter"
    )
  })

  it("it returns warning in simple case but ref_parameter is FAKE ", {
    expect_warning(
      calculate_ratios(
        res_simple$result,
        test_parameter = "CMAX",
        ref_parameter = "FAKE",
        match_cols = c("start", "end", "USUBJID"),
        ref_groups = ref_groups,
        test_groups = test_groups
      ), "No ref_parameter"
    )
  })

  it("handles no test and reference matches (data.frame) and returns correct structure", {
    # Use test_groups that don't exist in the data to force an empty df_test
    test_groups_no_match <- data.frame(PARAM = "Z")

    ratios_empty <- calculate_ratios.data.frame(
      res_simple$result,
      test_parameter = "CMAX",
      ref_parameter = "CMAX",
      match_cols = c("start", "end", "USUBJID"),
      ref_groups = ref_groups,
      test_groups = test_groups_no_match
    )

    # Check that it returned an empty data frame
    expect_equal(nrow(ratios_empty), 0)

    # Check that the critical columns exist
    expect_true("PPANMETH" %in% names(ratios_empty))
    expect_true("PPORRESU" %in% names(ratios_empty))
    expect_true("PPSTRESU" %in% names(ratios_empty))

    # Check that the columns have the correct (character) type
    expect_true(is.character(ratios_empty$PPANMETH))
    expect_true(is.character(ratios_empty$PPORRESU))
    expect_true(is.character(ratios_empty$PPSTRESU))
  })
  it("uses all alternative groups to ref_groups when test_groups is NULL", {
    test_groups <- NULL
    ref_groups <- data.frame(PARAM = "A")

    ratios <- calculate_ratios(
      res_simple$result,
      test_parameter = "CMAX",
      ref_parameter = "CMAX",
      match_cols = c("start", "end", "USUBJID"),
      ref_groups = ref_groups,
      test_groups = test_groups
    )
    expect_equal(ratios$PPSTRES, c(2 / 3, 4 / 5), tolerance = 1e-2)
    expect_true(all(grepl("RACMAX", ratios$PPTESTCD)))
  })
  it("returns only PPORRESU when PPSTRESU is not defined in the input", {
    res_no_units <- res_simple
    res_no_units$result <- res_simple$result %>%
      select(-PPSTRESU, -PPSTRES)

    ratios <- calculate_ratios(
      res_no_units,
      test_parameter = "CMAX",
      ref_parameter = "CMAX",
      match_cols = c("start", "end", "USUBJID"),
      ref_groups = ref_groups,
      test_groups = test_groups
    )
    ratios_df <- ratios$result %>%
      filter(PPTESTCD == "RACMAX")

    expect_equal(ratios_df$PPORRESU, rep("fraction", 2))
    expect_false("PPSTRESU" %in% names(ratios_df))
  })

  it("aggregates reference values with aggregate_subject='yes'", {
    # Fixture: subjects 1,2,7 are EX PARAM A; subjects 3,4,5 are IV PARAM A
    # No subject has both routes, so aggregate uses mean of IV subjects
    res_agg <- res
    res_agg$result <- res$result %>%
      filter(PARAM == "A", PPTESTCD == "CMAX", type_interval == "main") %>%
      mutate(PPORRESU = "ng/mL", PPSTRESU = "ng/mL")

    ratios <- calculate_ratio_app(
      res = res_agg,
      test_parameter = "CMAX",
      ref_parameter = "CMAX",
      test_group = "(all other levels)",
      ref_group = "ROUTE: intravascular",
      aggregate_subject = "yes"
    )

    ex_subjects <- res_agg$result %>% filter(ROUTE == "extravascular")
    iv_mean <- mean(
      res_agg$result$PPORRES[res_agg$result$ROUTE == "intravascular"],
      na.rm = TRUE
    )

    expect_equal(nrow(ratios), nrow(ex_subjects))
    expect_equal(sort(ratios$PPORRES), sort(ex_subjects$PPORRES / iv_mean))
    expect_true(all(grepl("\\(mean\\)", ratios$PPTESTCD)))
  })

  it("if-needed uses individual match when available", {
    # Subject 8 has both EX (ATPTREF=1) and IV (ATPTREF=2) for PARAM A
    # With if-needed, subject 8 gets an individual ratio (no aggregation needed)
    res_ifn <- res
    res_ifn$result <- res$result %>%
      filter(USUBJID == 8, PARAM == "A", PPTESTCD == "CMAX", type_interval == "main") %>%
      mutate(PPORRESU = "ng/mL", PPSTRESU = "ng/mL")

    ratios <- calculate_ratio_app(
      res = res_ifn,
      test_parameter = "CMAX",
      ref_parameter = "CMAX",
      test_group = "(all other levels)",
      ref_group = "ROUTE: intravascular",
      aggregate_subject = "if-needed"
    )

    ex_val <- res_ifn$result %>%
      filter(ROUTE == "extravascular") %>%
      pull(PPORRES)
    iv_val <- res_ifn$result %>%
      filter(ROUTE == "intravascular") %>%
      pull(PPORRES)

    expect_equal(nrow(ratios), 1)
    expect_equal(ratios$PPORRES, ex_val / iv_val)
    expect_false(grepl("\\(mean\\)", ratios$PPTESTCD))
  })

  it("if-needed falls back to aggregation when no individual match exists", {
    # Subjects 1,2,7 are EX only; subjects 3,4,5 are IV only (PARAM A)
    # No subject has both routes, so if-needed must fall back to aggregation
    res_ifn <- res
    res_ifn$result <- res$result %>%
      filter(
        PARAM == "A", PPTESTCD == "CMAX", type_interval == "main",
        USUBJID %in% c(1, 2, 3, 4, 5, 7)
      ) %>%
      mutate(PPORRESU = "ng/mL", PPSTRESU = "ng/mL")

    ratios <- calculate_ratio_app(
      res = res_ifn,
      test_parameter = "CMAX",
      ref_parameter = "CMAX",
      test_group = "(all other levels)",
      ref_group = "ROUTE: intravascular",
      aggregate_subject = "if-needed"
    )

    ex_subjects <- res_ifn$result %>% filter(ROUTE == "extravascular")
    iv_mean <- mean(
      res_ifn$result$PPORRES[res_ifn$result$ROUTE == "intravascular"],
      na.rm = TRUE
    )

    expect_equal(nrow(ratios), nrow(ex_subjects))
    expect_equal(sort(ratios$PPORRES), sort(ex_subjects$PPORRES / iv_mean))
    expect_true(all(grepl("\\(mean\\)", ratios$PPTESTCD)))
  })

  it("if-needed uses individual where available and aggregates the rest", {
    # Subject 8 has both routes (individual match possible)
    # Subjects 1,2,7 are EX only (must fall back to aggregation)
    # IV subjects: 3,4,5 (IV only) + 8 (both routes)
    res_mix <- res
    res_mix$result <- res$result %>%
      filter(PARAM == "A", PPTESTCD == "CMAX", type_interval == "main") %>%
      mutate(PPORRESU = "ng/mL", PPSTRESU = "ng/mL")

    ratios <- calculate_ratio_app(
      res = res_mix,
      test_parameter = "CMAX",
      ref_parameter = "CMAX",
      test_group = "(all other levels)",
      ref_group = "ROUTE: intravascular",
      aggregate_subject = "if-needed"
    )

    # Subject 8: individual ratio (EX / IV for that subject, no mean suffix)
    s8_ex <- res_mix$result %>%
      filter(USUBJID == 8, ROUTE == "extravascular") %>%
      pull(PPORRES)
    s8_iv <- res_mix$result %>%
      filter(USUBJID == 8, ROUTE == "intravascular") %>%
      pull(PPORRES)
    s8_ratio <- ratios %>% filter(USUBJID == 8)
    expect_equal(nrow(s8_ratio), 1)
    expect_equal(s8_ratio$PPORRES, s8_ex / s8_iv)
    expect_false(grepl("\\(mean\\)", s8_ratio$PPTESTCD))

    # Subjects 1,2,7: aggregated ratio (EX / mean of all IV, with mean suffix)
    # Subject 2 has 2 ATPTREFs (both EX), so 4 rows total
    other_ratios <- ratios %>% filter(USUBJID != 8)
    expect_equal(nrow(other_ratios), 4)
    expect_true(all(grepl("\\(mean\\)", other_ratios$PPTESTCD)))
  })
})

describe("parse_interval_parameter", {
  it("parses a range-suffixed parameter", {
    result <- parse_interval_parameter("AUCINT_0-20")
    expect_true(result$is_interval)
    expect_equal(result$base, "AUCINT")
    expect_equal(result$start, 0)
    expect_equal(result$end, 20)
  })

  it("parses decimal start/end values", {
    result <- parse_interval_parameter("AUCINT_0.5-12.5")
    expect_true(result$is_interval)
    expect_equal(result$base, "AUCINT")
    expect_equal(result$start, 0.5)
    expect_equal(result$end, 12.5)
  })

  it("returns is_interval=FALSE for a regular parameter", {
    result <- parse_interval_parameter("CMAX")
    expect_false(result$is_interval)
    expect_equal(result$base, "CMAX")
    expect_null(result$start)
    expect_null(result$end)
  })

  it("handles multi-part base names", {
    result <- parse_interval_parameter("AUCINTAda_0-24")
    expect_true(result$is_interval)
    expect_equal(result$base, "AUCINTAda")
    expect_equal(result$start, 0)
    expect_equal(result$end, 24)
  })
})

describe("calculate_table_ratios", {
  res <- FIXTURE_PKNCA_RES
  res$result$PPTEST <- translate_terms(res$result$PPTESTCD, "PPTESTCD", "PPTEST")

  # Simplify to one subject with uniform units
  res_simple <- res
  res_simple$result <- res$result %>%
    filter(USUBJID == 8) %>%
    mutate(PPORRESU = "ng/mL", PPSTRESU = "ng/mL")

  it("pairs each analyte with the reference in its own supplemental group", {
    run <- res_simple
    run$data$options$keep_interval_cols <- c(run$data$options$keep_interval_cols, "FEDSTATE")
    base <- subset(run$result, PPTESTCD == "CMAX" & ATPTREF == 1)
    data <- bind_rows(
      transform(base, FEDSTATE = "Fed", PPORRES = ifelse(PARAM == "A", 4, 1)),
      transform(base, FEDSTATE = "Fasted", PPORRES = ifelse(PARAM == "A", 8, 6))
    )
    for (rows in list(data, data[rev(seq_len(nrow(data))), ])) {
      run$result <- rows
      ratios <- calculate_ratio_app(run, "CMAX", ref_group = "PARAM: A")
      expect_equal(ratios$PPORRES[match(c("Fed", "Fasted"), ratios$FEDSTATE)], c(0.25, 0.75))
    }
  })

  it("matches parent and metabolite despite different analyte flags", {
    run <- res_simple
    run$data$options$keep_interval_cols <- c(run$data$options$keep_interval_cols, "METABFL")
    run$result <- transform(subset(run$result, PPTESTCD == "CMAX" & ATPTREF == 1),
                            METABFL = ifelse(PARAM == "A", "", "Y"),
                            PPORRES = ifelse(PARAM == "A", 4, 1))
    expect_equal(calculate_ratio_app(run, "CMAX", ref_group = "PARAM: A")$PPORRES, 0.25)
  })

  it("averages subjects only within the matching dose and supplemental group", {
    run <- res_simple
    run$data$options$keep_interval_cols <- c(run$data$options$keep_interval_cols, "CONDITION")
    base <- subset(run$result, PPTESTCD == "CMAX" & ATPTREF == 1)
    ref <- subset(base, PARAM == "A")
    run$result <- bind_rows(
      transform(subset(base, PARAM == "B"), CONDITION = "Fed", PPORRES = 2),
      transform(ref, CONDITION = "Fasted", PPORRES = 8),
      transform(ref, CONDITION = "Fed", USUBJID = 1, PPORRES = 3),
      transform(ref, CONDITION = "Fed", USUBJID = 2, PPORRES = 5),
      transform(ref, CONDITION = "Fed", ATPTREF = 2, DOSNOA = 2, PPORRES = 11)
    )
    for (mode in c("if-needed", "yes")) {
      ratios <- calculate_ratio_app(run, "CMAX", ref_group = "PARAM: A", aggregate_subject = mode)
      expect_equal(ratios$PPORRES, 0.5)
    }
  })

  it("compares doses within each supplemental group", {
    run <- res_simple
    run$data$options$keep_interval_cols <- c(run$data$options$keep_interval_cols, "CONDITION")
    ref <- subset(run$result, PPTESTCD == "CMAX" & ATPTREF == 1 & PARAM == "A")
    first <- bind_rows(transform(ref, CONDITION = "Fed", PPORRES = 4),
                       transform(ref, CONDITION = "Fasted", PPORRES = 8))
    first$ATPTREF <- "DOSE 1"
    run$result <- bind_rows(first, transform(first, ATPTREF = "DOSE 2", DOSNOA = 2, start = 24,
                                             end = 48, PPORRES = c(1, 6)))
    ratios <- calculate_ratio_app(run, "CMAX", ref_group = "ATPTREF: DOSE 1")
    expect_equal(ratios$PPORRES[match(c("Fed", "Fasted"), ratios$CONDITION)], c(0.25, 0.75))
  })

  it("checks generated codes against the other definitions in either order", {
    config <- data.frame(
      TestParameter = "CMAX", RefParameter = "CMAX", TestGroups = "(all other levels)",
      RefGroups = "PARAM: A", AggregateSubject = "no", AdjustingFactor = c(1, 100),
      PPTESTCD = c("", "RACMAX")
    )
    for (rows in list(config, config[2:1, ], transform(config, PPTESTCD = ""))) {
      expect_error(
        calculate_table_ratios(res_simple, rows), "RACMAX", class = "ratio_code_conflict"
      )
    }
  })

  it("rejects conflicting definitions but computes identical configurations once", {
    config <- data.frame(
      TestParameter = "CMAX", RefParameter = "CMAX", TestGroups = "(all other levels)",
      RefGroups = "PARAM: A", AggregateSubject = "no", AdjustingFactor = 1, PPTESTCD = "SHARED"
    )
    app <- new.env()
    source(system.file("shiny/modules/tab_nca.R", package = "aNCA"), local = app)
    single <- calculate_table_ratios(res_simple, config)$result
    repeated <- calculate_table_ratios(res_simple, rbind(config, config))$result
    expect_equal(repeated$PPORRES, single$PPORRES)
    for (other in list(transform(config, RefParameter = "CMIN"),
                       transform(config, AdjustingFactor = 100))) {
      error <- expect_error(
        calculate_table_ratios(res_simple, rbind(config, other)), class = "ratio_code_conflict"
      )
      expect_match(app$.parse_pknca_error(error), "SHARED.*Assign a different code")
    }
  })

  it("computes correct ratio values for a single-row ratio table", {
    ratio_table <- data.frame(
      TestParameter = "CMAX",
      RefParameter = "CMAX",
      TestGroups = "(all other levels)",
      RefGroups = "PARAM: A",
      AggregateSubject = "no",
      AdjustingFactor = "1",
      PPTESTCD = "MYRATIO",
      stringsAsFactors = FALSE
    )

    result <- calculate_table_ratios(res_simple, ratio_table)
    ratio_rows <- result$result %>% filter(PPTESTCD == "MYRATIO")

    # Compute expected B/A CMAX ratios from fixture data
    cmax_a <- res_simple$result %>%
      filter(PPTESTCD == "CMAX", PARAM == "A") %>%
      pull(PPORRES)
    cmax_b <- res_simple$result %>%
      filter(PPTESTCD == "CMAX", PARAM == "B") %>%
      pull(PPORRES)

    expect_equal(nrow(ratio_rows), length(cmax_b))
    expect_equal(sort(ratio_rows$PPORRES), sort(cmax_b / cmax_a), tolerance = 1e-6)
    expect_true(all(ratio_rows$PPORRESU == "fraction"))
  })

  it("applies adjusting factor correctly across multiple rows", {
    ratio_table <- data.frame(
      TestParameter = c("CMAX", "CMAX"),
      RefParameter = c("CMAX", "CMAX"),
      TestGroups = c("(all other levels)", "(all other levels)"),
      RefGroups = c("PARAM: A", "PARAM: A"),
      AggregateSubject = c("no", "no"),
      AdjustingFactor = c("1", "100"),
      PPTESTCD = c("RATIO1", "RATIO2"),
      stringsAsFactors = FALSE
    )

    result <- calculate_table_ratios(res_simple, ratio_table)
    r1 <- result$result %>% filter(PPTESTCD == "RATIO1")
    r2 <- result$result %>% filter(PPTESTCD == "RATIO2")

    # RATIO2 should be exactly 100x RATIO1
    expect_equal(sort(r2$PPORRES), sort(r1$PPORRES) * 100, tolerance = 1e-6)
    expect_equal(nrow(r1), nrow(r2))
  })


  it("uses auto-generated PPTESTCD when PPTESTCD column is empty string", {
    ratio_table <- data.frame(
      TestParameter = "CMAX",
      RefParameter = "CMAX",
      TestGroups = "(all other levels)",
      RefGroups = "PARAM: A",
      AggregateSubject = "no",
      AdjustingFactor = "1",
      PPTESTCD = "",
      stringsAsFactors = FALSE
    )

    result <- calculate_table_ratios(res_simple, ratio_table)
    ratio_rows <- result$result %>% filter(grepl("^RACMAX", PPTESTCD))

    expect_true(nrow(ratio_rows) > 0)
  })

  it("warns when no comparable groups are found", {
    ratio_table <- data.frame(
      TestParameter = "CMAX",
      RefParameter = "CMAX",
      TestGroups = "PARAM: NONEXISTENT",
      RefGroups = "PARAM: A",
      AggregateSubject = "no",
      AdjustingFactor = "1",
      PPTESTCD = "BADRATIO",
      stringsAsFactors = FALSE
    )

    expect_warning(
      calculate_table_ratios(res_simple, ratio_table),
      "not computed"
    )
  })

  it("adds PPANMETH column if not already present", {
    res_no_anmeth <- res_simple
    res_no_anmeth$result <- res_simple$result %>% select(-any_of("PPANMETH"))

    ratio_table <- data.frame(
      TestParameter = "CMAX",
      RefParameter = "CMAX",
      TestGroups = "(all other levels)",
      RefGroups = "PARAM: A",
      AggregateSubject = "no",
      AdjustingFactor = "1",
      PPTESTCD = "TESTRATIO",
      stringsAsFactors = FALSE
    )

    result <- calculate_table_ratios(res_no_anmeth, ratio_table)
    expect_true("PPANMETH" %in% names(result$result))
  })
})

describe("calculate_ratio_app with interval parameters", {
  res <- FIXTURE_PKNCA_RES
  res$result$PPTEST <- translate_terms(res$result$PPTESTCD, "PPTESTCD", "PPTEST")
  res_simple <- res
  res_simple$result <- res$result %>%
    filter(USUBJID == 8) %>%
    mutate(
      PPORRESU = "ng/mL",
      PPSTRESU = "ng/mL"
    )

  # The fixture has manual intervals with AUCINT at start_dose=0,end_dose=2
  # and start_dose=2,end_dose=4 for both ATPTREF periods.
  res_interval <- res
  res_interval$result <- res$result %>%
    filter(USUBJID == 8) %>%
    mutate(
      PPORRESU = "ng/mL",
      PPSTRESU = "ng/mL"
    )

  it("computes ratios using interval parameter as test", {
    interval_rows <- res_interval$result %>%
      filter(PPTESTCD == "AUCINT", start_dose == 0, end_dose == 2)
    skip_if(nrow(interval_rows) == 0, "No AUCINT_0-2 rows in fixture")

    ratios <- calculate_ratio_app(
      res = res_interval,
      test_parameter = "AUCINT_0-2",
      ref_parameter = "AUCINT_0-2",
      ref_group = "PARAM: A",
      test_group = "(all other levels)",
      aggregate_subject = "no"
    )

    expect_true(nrow(ratios) > 0)
    expect_true(all(grepl("RAAUCINT", ratios$PPTESTCD)))
  })

  it("filters to the correct interval and excludes other intervals", {
    ratios_0_2 <- calculate_ratio_app(
      res = res_interval,
      test_parameter = "AUCINT_0-2",
      ref_parameter = "AUCINT_0-2",
      ref_group = "PARAM: A",
      test_group = "(all other levels)",
      aggregate_subject = "no"
    )

    ratios_2_4 <- calculate_ratio_app(
      res = res_interval,
      test_parameter = "AUCINT_2-4",
      ref_parameter = "AUCINT_2-4",
      ref_group = "PARAM: A",
      test_group = "(all other levels)",
      aggregate_subject = "no"
    )

    if (nrow(ratios_0_2) > 0 && nrow(ratios_2_4) > 0) {
      expect_false(identical(ratios_0_2$PPORRES, ratios_2_4$PPORRES))
    }
  })

  it("works with non-interval parameters unchanged", {
    ratios <- calculate_ratio_app(
      res = res_interval,
      test_parameter = "CMAX",
      ref_parameter = "CMAX",
      ref_group = "PARAM: A",
      test_group = "(all other levels)",
      aggregate_subject = "no"
    )

    expect_true(nrow(ratios) > 0)
    expect_true(all(grepl("RACMAX", ratios$PPTESTCD)))
  })

  it("supports different interval params as test and ref", {
    # When test and ref are different interval parameters with different ranges,
    # start/end must be excluded from match_cols so the merge can succeed.
    interval_rows_0_2 <- res_interval$result %>%
      filter(PPTESTCD == "AUCINT", start_dose == 0, end_dose == 2)
    skip_if(nrow(interval_rows_0_2) == 0, "No AUCINT_0-2 rows in fixture")

    ratios <- calculate_ratio_app(
      res = res_interval,
      test_parameter = "AUCINT_0-2",
      ref_parameter = "AUCINT_2-4",
      ref_group = "PARAM: A",
      test_group = "(all other levels)",
      aggregate_subject = "no"
    )

    expect_true(nrow(ratios) > 0)
  })

  it("processes a single-row ratio table and appends results", {
    ratio_table <- data.frame(
      TestParameter = "CMAX",
      RefParameter = "CMAX",
      TestGroups = "(all other levels)",
      RefGroups = "PARAM: A",
      AggregateSubject = "no",
      AdjustingFactor = "1",
      PPTESTCD = "MYRATIO",
      stringsAsFactors = FALSE
    )

    result <- calculate_table_ratios(res_simple, ratio_table)
    ratio_rows <- result$result %>% filter(PPTESTCD == "MYRATIO")

    # Verify the ratio values match B/A CMAX ratios for subject 8
    cmax_a <- res_simple$result %>%
      filter(PPTESTCD == "CMAX", PARAM == "A") %>%
      pull(PPORRES)
    cmax_b <- res_simple$result %>%
      filter(PPTESTCD == "CMAX", PARAM == "B") %>%
      pull(PPORRES)

    expect_equal(nrow(ratio_rows), length(cmax_b))
    expect_equal(sort(ratio_rows$PPORRES), sort(cmax_b / cmax_a), tolerance = 1e-6)
    expect_true(all(ratio_rows$PPORRESU == "fraction"))
  })
  it("applies adjusting factor correctly across rows", {
    ratio_table <- data.frame(
      TestParameter = c("CMAX", "CMAX"),
      RefParameter = c("CMAX", "CMAX"),
      TestGroups = c("(all other levels)", "(all other levels)"),
      RefGroups = c("PARAM: A", "PARAM: A"),
      AggregateSubject = c("no", "no"),
      AdjustingFactor = c("1", "100"),
      PPTESTCD = c("RATIO1", "RATIO2"),
      stringsAsFactors = FALSE
    )

    result <- calculate_table_ratios(res_simple, ratio_table)
    r1 <- result$result %>% filter(PPTESTCD == "RATIO1")
    r2 <- result$result %>% filter(PPTESTCD == "RATIO2")

    # RATIO2 values should be exactly 100x RATIO1
    expect_equal(sort(r2$PPORRES), sort(r1$PPORRES) * 100, tolerance = 1e-6)
  })
})

describe("configured analyte ratios across NCA and sibling outputs", {
  it("retains three ratios and their direction, dose and route on real example data", {
    skip_if_not_installed("rlistings")
    # Reproduce the three October 20 configurations with both routes and doses.
    # The bolus subjects include the reported one- and two-subject treatment arms.
    example <- subset(
      adnca_example,
      USUBJID %in% c("S1-01", "S1-06", "S1-07", "S1-08") &
        ATPTREF %in% c("DOSE 1", "DOSE 2") & PCSPEC == "SERUM"
    )
    example <- create_metabfl(example, "Metab-DrugA")
    nca_data <- PKNCA_create_data_object(example)
    study_types <- unique(.derive_study_types(nca_data)$type)
    selections <- setNames(rep(list(c("cmax", "auclast")), length(study_types)), study_types)
    nca_data <- PKNCA_update_data_object(
      nca_data, method = "lin up/log down",
      selected_analytes = unique(example$PARAM),
      selected_profile = unique(example$ATPTREF), selected_pcspec = "SERUM",
      start_impute = TRUE, parameter_selections = selections,
      keep_interval_cols = "TRT01A"
    )
    nca <- PKNCA_calculate_nca(nca_data)
    nca$result$PPTESTCD <- translate_terms(nca$result$PPTESTCD, "PKNCA", "PPTESTCD")
    configs <- data.frame(
      TestParameter = c("AUCLST", "CMAX", "CMAX"),
      RefParameter = c("AUCLST", "CMAX", "CMAX"),
      TestGroups = "(all other levels)",
      RefGroups = c("PARAM: DrugA", "PARAM: Metab-DrugA", "PARAM: DrugA"),
      AggregateSubject = "no", AdjustingFactor = 1,
      PPTESTCD = c("MRAUCLST", "MRCMAX", "MRCMAX11")
    )
    result <- calculate_table_ratios(nca, configs)
    adpp <- export_cdisc(result, grouping_vars = c("TRT01A", "ATPTREF", "ROUTE"))$adpp
    ratio_rows <- adpp[adpp$PARAMCD %in% configs$PPTESTCD, ]
    profile_key <- function(df) paste(df$USUBJID, df$ATPTREF, df$ROUTE)
    expect_equal(nrow(ratio_rows), 24L)

    for (i in seq_len(nrow(configs))) {
      code <- configs$PPTESTCD[i]
      rows <- ratio_rows[ratio_rows$PARAMCD == code, ]
      reference <- sub("PARAM: ", "", configs$RefGroups[i], fixed = TRUE)
      base <- nca$result[nca$result$PPTESTCD == configs$TestParameter[i], ]
      numerator <- base[base$PARAM != reference, ]
      denominator <- base[base$PARAM == reference, ]
      num_idx <- match(profile_key(rows), profile_key(numerator))
      ref_idx <- match(profile_key(rows), profile_key(denominator))
      expected <- numerator$PPSTRES[num_idx] / denominator$PPSTRES[ref_idx]
      expect_equal(nrow(rows), 8L)
      expect_setequal(rows$ATPTREF, c("DOSE 1", "DOSE 2"))
      expect_setequal(rows$ROUTE, c("INTRAVENOUS BOLUS", "INTRAVENOUS DRIP"))
      expect_false(anyNA(expected))
      expect_equal(as.numeric(rows$AVAL), expected, tolerance = 1e-10)
    }
    direct <- ratio_rows[ratio_rows$PARAMCD == "MRCMAX11", ]
    inverse <- ratio_rows[ratio_rows$PARAMCD == "MRCMAX", ]
    ref_idx <- match(profile_key(direct), profile_key(inverse))
    expect_equal(as.numeric(direct$AVAL * inverse$AVAL[ref_idx]), rep(1, 8), tolerance = 1e-10)

    tables <- t_pkpt03_MP_col(adpp)
    listings <- l_pkpl01_mp(adpp)
    plots <- p_pkpg06_mp(adpp)
    expect_length(tables, 8L)
    expect_identical(names(listings), names(tables))
    expect_identical(names(plots), names(tables))
    observed <- character()
    for (i in seq_along(plots)) {
      plotted <- plots[[i]]$data
      row_key <- paste(profile_key(plotted), plotted$PARAMCD)
      adpp_key <- paste(profile_key(ratio_rows), ratio_rows$PARAMCD)
      idx <- match(row_key, adpp_key)
      expect_false(anyNA(idx))
      expect_equal(as.numeric(plotted$AVAL), as.numeric(ratio_rows$AVAL[idx]), tolerance = 0)
      observed <- c(observed, row_key)
      listing <- as.data.frame(listings[[i]])
      for (j in seq_len(nrow(plotted))) {
        subject <- match(plotted$USUBJID[j], listing$USUBJID)
        expect_equal(listing[[plotted$PARAM[j]]][subject], round(plotted$AVAL[j], 3))
      }
      summary <- tables[[i]]
      for (j in seq_len(nrow(summary))) {
        values <- plotted$AVAL[
          plotted$TRT01A == summary$TRT01A[j] & plotted$PARAM == summary$PARAM[j]
        ]
        expect_equal(summary$n[j], length(values))
        expect_equal(summary$Mean[j], round(mean(values), 3))
        expect_equal(summary$Min[j], round(min(values), 3))
        expect_equal(summary$Max[j], round(max(values), 3))
      }
    }
    expect_equal(anyDuplicated(observed), 0L)
    expect_setequal(observed, paste(profile_key(ratio_rows), ratio_rows$PARAMCD))
  })
})
