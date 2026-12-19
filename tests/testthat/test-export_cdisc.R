CDISC_COLS <- metadata_nca_variables %>%
  filter(Dataset %in% c("ADNCA", "ADPP", "PP")) %>%
  arrange(Order) %>%
  split(.[["Dataset"]])

# Subset results just to simplify the testing
test_pknca_res <- FIXTURE_PKNCA_RES %>%
  mutate(PPTESTCD = translate_terms(
    PPTESTCD, "PPTESTCD", "PKNCA"
  )) %>%
  filter(
    USUBJID %in% unique(USUBJID)[1:2],
    PPTESTCD %in% c("cmax", "aucint.last", "r.squared")
  )

# Add special columns for testing in the concentration data
test_pknca_res$data$conc$data <- test_pknca_res$data$conc$data %>%
  mutate(
    ATPT = "Post-dose",
    ATPTN = 1,
    PCTPT = "Post-dose",
    PCTPTNUM = 1,
    PCTPTREF = as.character(ATPTREF),
    VISIT = paste0("VISIT ", ATPTREF),
    ATPTREFN = as.integer(factor(ATPTREF)),
    VISITNUM = ATPTREFN,
    EPOCH = "OBSERVATION"
  )
test_pknca_res$data$dose$data <- test_pknca_res$data$dose$data %>%
  mutate(
    PCRFTDTC = case_when(
      ATPTREF == 1 ~ "2023-01-01T00:00",
      ATPTREF == 2 ~ "2023-01-02T00:00",
      TRUE ~ NA_character_
    ),
    PCRFTDTM = case_when(
      ATPTREF == 1 ~ "2023-01-01 00:00",
      ATPTREF == 2 ~ "2023-01-02 00:00",
      TRUE ~ NA_character_
    )
  )

describe("metadata_nca_variables is consistent with what is expected", {
  pp_var <- CDISC_COLS$PP %>%
    filter(Variable == "PTAETORD")
  expect_equal(
    pp_var$Label,
    "Planned Order of Element within Arm"
  )
  adpp_var <- CDISC_COLS$ADPP %>%
    filter(Variable == "PPFAST")
  expect_equal(
    adpp_var$Label,
    "Fasting Status"
  )
  adnca_var <- CDISC_COLS$ADNCA %>%
    filter(Variable == "ROUTE")
  expect_equal(
    adnca_var$Label,
    "Route of Administration"
  )
})

describe("export_cdisc", {
  it("validates the example dataset with its default grouping variables", {
    groups <- c("TRT01A", "RACE", "SEX", "DOSFRM", "CUSTOM")
    example <- adnca_example
    example$CUSTOM <- "Study-specific group"
    data <- PKNCA_create_data_object(example)
    types <- unique(.derive_study_types(data)$type)
    selections <- setNames(lapply(types, function(type) {
      if (type == "Excretion Data") "ae" else c("cmax", "auclast")
    }), types)
    data <- PKNCA_update_data_object(
      data, method = "lin up/log down",
      selected_analytes = unique(adnca_example$PARAM),
      selected_profile = unique(adnca_example$ATPTREF),
      selected_pcspec = unique(adnca_example$PCSPEC),
      keep_interval_cols = groups, parameter_selections = selections
    )
    result <- suppressWarnings(PKNCA_calculate_nca(data))
    exported <- export_cdisc(result, grouping_vars = groups)

    for (dataset in c("adpp", "adnca")) {
      expect_gt(nrow(exported[[dataset]]), 0)
      expect_true(all(groups %in% names(exported[[dataset]])))
      expect_equal(unique(exported[[dataset]]$DOSFRM), unique(adnca_example$DOSFRM))
    }
    findings <- validate_export_outputs(list(CDISC = exported), grouping_vars = groups)
    expect_equal(nrow(findings), 4)
    expect_true(all(findings$Severity == "warning"))
    expect_setequal(findings$Variable, c("DOSFRM", "CUSTOM"))
    expect_equal(unique(exported$adpp$CUSTOM), "Study-specific group")
    expect_true(all(c(groups, "PPCAT", "PPSPEC") %in% attr(exported$adpp, "nca_group_vars")))
    expect_equal(unique(exported$adnca$CUSTOM), "Study-specific group")
    expect_false(export_validation_blocks_save(findings))
  })

  it("exports a list with CDISC objects", {
    result <- export_cdisc(test_pknca_res)
    expect_type(result, "list")
    expect_named(result, c("pp", "adpp", "adnca"))
  })

  it("exports a PP dataset with CDISC labels", {
    result <- export_cdisc(test_pknca_res)
    pp <- result$pp
    expect_s3_class(pp, "data.frame")
    expect_true(all(names(pp) %in% CDISC_COLS$PP$Variable))
    expect_equal(nrow(pp), 12)
    expect_equal(
      unname(formatters::var_labels(pp)),
      translate_terms(names(pp), "Variable", "Label", metadata_nca_variables)
    )
  })

  it("exports a ADPP dataset with CDISC labels", {
    result <- export_cdisc(test_pknca_res)
    adpp <- result$adpp
    expect_s3_class(adpp, "data.frame")
    allowed_cols <- c(CDISC_COLS$ADPP$Variable, "DOSEA", "DOSEU")
    expect_true(all(names(adpp) %in% allowed_cols))
    expect_equal(nrow(adpp), 12)
    expect_equal(
      unname(formatters::var_labels(adpp)),
      translate_terms(names(adpp), "Variable", "Label", metadata_nca_variables)
    )
  })

  it("exports a ADNCA dataset with CDISC labels", {
    result <- export_cdisc(test_pknca_res)
    adnca <- result$adnca
    expect_s3_class(adnca, "data.frame")
    expect_true(all(names(adnca) %in% CDISC_COLS$ADNCA$Variable))
    expect_equal(nrow(adnca), nrow(test_pknca_res$data$conc$data))
    expect_equal(
      unname(formatters::var_labels(adnca)),
      translate_terms(names(adnca), "Variable", "Label", metadata_nca_variables)
    )
  })

  it("derives when possible ATPT, ATPTN, ATPTREF (PCTPT, PCTPTNUM, PCTPTREF)", {
    test_pknca_res_no_atpt <- test_pknca_res
    test_pknca_res_no_atpt$data$conc$data <- test_pknca_res_no_atpt$data$conc$data %>%
      select(-ATPT, -ATPTN)

    res_no_atpt_vars <- export_cdisc(test_pknca_res_no_atpt)

    # Check derivation when PCTPT, PCTPTNUM, PCTPTREF are present
    expect_equal(
      unique(res_no_atpt_vars$adnca$ATPT),
      unique(test_pknca_res_no_atpt$data$conc$data$PCTPT)
    )
    expect_equal(
      unique(res_no_atpt_vars$adnca$ATPTN),
      unique(test_pknca_res_no_atpt$data$conc$data$PCTPTNUM)
    )
    expect_equal(
      unique(res_no_atpt_vars$adnca$ATPTREF),
      unique(test_pknca_res_no_atpt$data$conc$data$PCTPTREF)
    )

    # Check is NA when not defined and PCTPTREF is not present
    test_pknca_res_no_pctpt <- test_pknca_res_no_atpt
    test_pknca_res_no_pctpt$data$conc$data <- test_pknca_res_no_atpt$data$conc$data %>%
      select(-PCTPT, -PCTPTNUM, -PCTPTREF, -ATPTREF)
    res_no_atpt_pctpt_vars <- export_cdisc(test_pknca_res_no_pctpt)

    expect_equal(
      unique(res_no_atpt_pctpt_vars$adnca$ATPT),
      NA_character_
    )
    expect_equal(
      unique(res_no_atpt_pctpt_vars$adnca$ATPTN),
      NA
    )
  })

  it("derives PPSTINT and PPENINT for interval (INT) parameters", {
    for (int_param in c("AUCINT", "CAVGINT", "RCAMINT")) {
      modified_test_pknca_res <- test_pknca_res
      modified_test_pknca_res$result <- modified_test_pknca_res$result %>%
        mutate(PPTESTCD = translate_terms(PPTESTCD)) %>%
        mutate(PPTESTCD = ifelse(PPTESTCD == "AUCINT", int_param, PPTESTCD))

      result <- export_cdisc(modified_test_pknca_res)

      # Check that PPSTINT and PPENINT are derived correctly
      expect_true("PPSTINT" %in% names(result$pp))
      expect_true("PPENINT" %in% names(result$pp))
      expect_equal(
        result$pp$PPSTINT[which(result$pp$PPTESTCD == int_param)],
        rep(c("PT0H", "PT2H"), times = 3)
      )
      expect_equal(
        result$pp$PPENINT[which(result$pp$PPTESTCD == int_param)],
        rep(c("PT2H", "PT4H"), times = 3)
      )
    }
  })

  it("consolidates dose-aware AUCint PPTESTCDs and sets PPANMETH", {
    da_params <- list(
      AUCINTda   = "AUCINT",
      AUCINTIPda = "AUCINTIP"
    )
    for (da_cd in names(da_params)) {
      expected_cd <- da_params[[da_cd]]
      modified_test_pknca_res <- test_pknca_res
      modified_test_pknca_res$result <- modified_test_pknca_res$result %>%
        mutate(PPTESTCD = translate_terms(PPTESTCD)) %>%
        mutate(PPTESTCD = ifelse(PPTESTCD == "AUCINT", da_cd, PPTESTCD))

      result <- export_cdisc(modified_test_pknca_res)

      # Dose-aware params should be consolidated to their base PPTESTCD
      int_rows <- which(grepl("INT", result$pp$PPTESTCD))
      expect_true(all(result$pp$PPTESTCD[int_rows] == expected_cd))

      # PPANMETH should be set for consolidated rows; PKNCA after 0.12.1 reports
      # its own method, which the metadata value is prepended to
      expect_true("PPANMETH" %in% names(result$pp))
      expect_true(all(
        startsWith(result$pp$PPANMETH[int_rows], "Interpolation truncated at next dose time")
      ))

      # PPSTINT/PPENINT should still be derived correctly
      expect_equal(
        result$pp$PPSTINT[int_rows],
        rep(c("PT0H", "PT2H"), times = 3)
      )
    }
  })

  it("derives PPREASND & PPSTAT correctly in all situations", {
    modified_test_pknca_res <- test_pknca_res
    modified_test_pknca_res$result <- modified_test_pknca_res$result %>%
      mutate(
        # Case NA without reason
        PPSTRES = ifelse(PPTESTCD == "aucint.last", NA, PPSTRES),
        exclude = ifelse(PPTESTCD == "cmax", NA, exclude),
        # Case NA with reason
        PPSTRES = ifelse(PPTESTCD == "cmax" & USUBJID == unique(USUBJID)[1], NA, PPSTRES),
        exclude = ifelse(
          PPTESTCD == "cmax" & USUBJID == unique(USUBJID)[1],
          "Excluded due to protocol deviation",
          exclude
        ),
        # Reason with > 200 characters
        PPSTRES = ifelse(PPTESTCD == "cmax" & USUBJID == unique(USUBJID)[2], NA, PPSTRES),
        exclude = ifelse(
          PPTESTCD == "cmax" & USUBJID == unique(USUBJID)[2],
          paste(rep("A", 201), collapse = ""),
          exclude
        ),
      )

    result <- export_cdisc(modified_test_pknca_res)

    expect_equal(filter(result$pp, PPTESTCD == "AUCINT") %>%
                   pull(PPREASND) %>%
                   unique(),
                 "NOT DERIVED")
    expect_equal(filter(result$pp, PPTESTCD == "CMAX" & USUBJID == unique(USUBJID)[1]) %>%
                   pull(PPREASND) %>%
                   unique(),
                 "Excluded due to protocol deviation")
    expect_equal(filter(result$pp, PPTESTCD == "CMAX" & USUBJID == unique(USUBJID)[2]) %>%
                   pull(PPREASND) %>%
                   unique(),
                 paste0(rep("A", 200), collapse = ""))
  })

  it("derives correctly PPRFTDTC (if either PCRFTDTC or PCRFTDTM are present)", {
    test_no_pcrftdtc <- test_pknca_res
    test_no_pcrftdtm <- test_pknca_res
    test_nothing <- test_pknca_res

    res <- export_cdisc(test_pknca_res)
    test_no_pcrftdtc$data$dose$data <- test_no_pcrftdtc$data$dose$data %>%
      select(-PCRFTDTC)
    res_no_pcrftdtc <- export_cdisc(test_no_pcrftdtc)
    test_no_pcrftdtm$data$dose$data <- test_no_pcrftdtm$data$dose$data %>%
      select(-PCRFTDTM)
    res_no_pcrftdtm <- export_cdisc(test_no_pcrftdtm)
    test_nothing$data$dose$data <- test_nothing$data$dose$data %>%
      select(-PCRFTDTC, -PCRFTDTM)
    res_nothing <- export_cdisc(test_nothing)


    # Check that PPRFTDTC is derived correctly (specifying also seconds)
    expected_val <- paste0(unique(test_pknca_res$data$dose$data$PCRFTDTC), ":00") %>%
      as.character()

    expect_equal(unique(res$pp$PPRFTDTC), expected_val)
    expect_equal(unique(res_no_pcrftdtc$pp$PPRFTDTC), expected_val)
    expect_equal(unique(res_no_pcrftdtm$pp$PPRFTDTC), expected_val)
    expect_equal(unique(res_nothing$pp$PPRFTDTC), NA_character_)
  })

  it("exports and validates a non-missing PCRFTDTM", {
    datetime_res <- test_pknca_res
    datetime_res$data$dose$data <- datetime_res$data$dose$data %>%
      mutate(
        PCRFTDTM = if_else(
          ATPTREF == 1,
          "01-01-2023 00:00",
          "02-01-2023 00:00"
        )
      )

    exported <- export_cdisc(datetime_res)
    expect_s3_class(exported$adnca$PCRFTDTM, "POSIXct")
    expect_true(any(!is.na(exported$adnca$PCRFTDTM)))

    findings <- validate_export_outputs(list(
      CDISC = list(adnca = exported$adnca["PCRFTDTM"])
    ))

    expect_false(any(findings$Variable == "PCRFTDTM"))
    expect_false(export_validation_blocks_save(findings))
  })

  it("derives PPGRPID correctly, using ATPTREF and/or PARAM, PCSPEC.", {
    test_no_atptref <- test_pknca_res
    test_no_param_pcspec <- test_pknca_res

    test_no_atptref$data$conc$data <- test_no_atptref$data$conc$data %>%
      select(-any_of("ATPTREF"))
    test_no_atptref$data$dose$data <- test_no_atptref$data$dose$data %>%
      select(-any_of("ATPTREF"))
    test_no_atptref$result <- test_no_atptref$result %>%
      select(-any_of("ATPTREF"))

    test_no_param_pcspec$data$conc$data <- test_no_param_pcspec$data$conc$data %>%
      select(-any_of(c("PCSPEC")))
    test_no_param_pcspec$data$dose$data <- test_no_param_pcspec$data$dose$data %>%
      select(-any_of(c("PCSPEC")))
    test_no_param_pcspec$result <- test_no_atptref$result %>%
      select(-any_of(c("PCSPEC")))
    test_no_param_pcspec$data$conc$columns$groups$group_vars <- "USUBJID"

    res <- export_cdisc(test_pknca_res)
    res_no_atptref <- export_cdisc(test_no_atptref)
    res_no_param_pcspec <- export_cdisc(test_no_param_pcspec)

    # Check that PPGRPID is derived correctly
    conc_group_cols <- c(group_vars(test_pknca_res$data$conc), "ATPTREF")
    group_dose_cols <- group_vars(test_pknca_res$data$dose)
    exp_grpid <- as.data.frame(test_pknca_res) %>%
      left_join(test_pknca_res$data$conc$data %>%
                  select(all_of(c(conc_group_cols, "ATPTREF", "VISIT"))) %>%
                  group_by(!!!syms(conc_group_cols)) %>%
                  slice(1),
                by = conc_group_cols) %>%
      # Expected derivations
      mutate(
        GRPID_REGULAR = paste0(PARAM, "-", PCSPEC, "-", ATPTREF),
        GRPID_NO_ATPTREF = paste0(PARAM, "-", PCSPEC)
      ) %>%
      # Arrange in same order as results
      arrange(!!!syms(c(group_dose_cols, "start", "end", "PPTESTCD")))

    expect_equal(res$pp$PPGRPID, exp_grpid$GRPID_REGULAR, ignore_attr = TRUE)
    expect_equal(res_no_atptref$pp$PPGRPID, exp_grpid$GRPID_NO_ATPTREF, ignore_attr = TRUE)
  })

  it("does not derive SUBJID if not present with USUBJID, STUDYID", {
    test_with_subjid <- test_pknca_res
    test_with_subjid$data$conc$data <- test_pknca_res$data$conc$data %>%
      filter(USUBJID %in% unique(USUBJID)[1:2]) %>%
      mutate(
        STUDYID = "S1",
        SUBJID = ifelse(USUBJID == unique(USUBJID)[1], 1, 2),
        USUBJID = paste0(STUDYID, "-", SUBJID)
      )
    test_with_subjid$data$dose$data <- test_pknca_res$data$dose$data %>%
      filter(USUBJID %in% unique(USUBJID)[1:2]) %>%
      mutate(
        STUDYID = "S1",
        SUBJID = ifelse(USUBJID == unique(USUBJID)[1], 1, 2),
        USUBJID = paste0(STUDYID, "-", SUBJID)
      )
    test_with_subjid$data$intervals <- test_with_subjid$data$intervals %>%
      mutate(
        STUDYID = "S1",
        SUBJID = ifelse(USUBJID == unique(USUBJID)[1], 1, 2),
        USUBJID = paste0(STUDYID, "-", SUBJID)
      )
    test_with_subjid$result <- test_with_subjid$result %>%
      mutate(
        STUDYID = "S1",
        SUBJID = ifelse(USUBJID == unique(USUBJID)[1], 1, 2),
        USUBJID = paste0(STUDYID, "-", SUBJID)
      )

    test_no_subjid <- test_with_subjid
    test_no_subjid$data$dose$data <- test_with_subjid$data$dose$data %>%
      select(-SUBJID)

    test_no_subjid_no_studyid <- test_with_subjid
    test_no_subjid_no_studyid$data$dose$data <- test_with_subjid$data$dose$data %>%
      select(-SUBJID, -STUDYID)

    res_with_subjid <- export_cdisc(test_with_subjid)
    res_no_subjid <- export_cdisc(test_no_subjid)
    res_no_subjid_no_studyid <- export_cdisc(test_no_subjid_no_studyid)

    # Check that SUBJID is derived correctly
    expected_vals <- as.character(test_with_subjid$data$conc$data$SUBJID)
    expect_equal(res_with_subjid$adnca$SUBJID, expected_vals, ignore_attr = TRUE)
    expect_equal(res_no_subjid_no_studyid$adnca$SUBJID, expected_vals, ignore_attr = TRUE)
  })

  it("derives PPFAST from EXFAST, PCFAST, or FEDSTATE as appropriate", {
    # Case 1: EXFAST present
    test_exfast <- test_pknca_res
    test_exfast$data$dose$data$EXFAST <- ifelse(
      test_exfast$data$dose$data$USUBJID == unique(test_exfast$data$dose$data$USUBJID)[1],
      "Y",
      "N"
    )
    res_exfast <- export_cdisc(test_exfast)
    expect_equal(unique(res_exfast$pp$PPFAST), c("Y", "N"))

    # Case 2: PCFAST present
    test_pcfast <- test_exfast
    test_pcfast$data$dose$data <- test_pcfast$data$dose$data %>%
      rename(PCFAST = EXFAST)
    res_pcfast <- export_cdisc(test_pcfast)
    expect_equal(unique(res_pcfast$pp$PPFAST), c("Y", "N"))

    # Case 3: FEDSTATE present
    test_fedstate <- test_exfast
    test_fedstate$data$dose$data <- test_fedstate$data$dose$data %>%
      rename(FEDSTATE = EXFAST)
    res_fedstate <- export_cdisc(test_fedstate)
    expect_equal(unique(res_fedstate$pp$PPFAST), c("Y", "N"))

    # Case 4: No variable to derive PPFAST
    test_no_fast <- test_pknca_res
    res_no_fast <- export_cdisc(test_no_fast)
    expect_true(!"PPFAST" %in% names(res_no_fast$pp))
  })

  it("derives PARAMCD (analyte) if PARAMCD or PCTESTCD are present for ADNCA", {
    # Case 1: PARAMCD present
    test_paramcd <- test_pknca_res
    analyte_codes <- paste0(test_paramcd$data$conc$data$PARAM, 1)
    test_paramcd$data$conc$data$PARAMCD <- analyte_codes
    res_paramcd <- export_cdisc(test_paramcd)
    expect_equal(unique(res_paramcd$adnca$PARAMCD), unique(analyte_codes))

    # Case 2: PCTESTCD present
    test_pctestcd <- test_pknca_res
    test_pctestcd$data$conc$data$PCTESTCD <- analyte_codes
    res_pctestcd <- export_cdisc(test_pctestcd)
    expect_equal(unique(res_pctestcd$adnca$PARAMCD), unique(analyte_codes))

    # Case 3: Neither PARAMCD nor PCTESTCD present, then is NA
    test_no_paramcd_pctestcd <- test_pknca_res
    res_no_paramcd_pctestcd <- export_cdisc(test_no_paramcd_pctestcd)
    expect_true(all(is.na(res_no_paramcd_pctestcd$adnca$PARAMCD)))
  })

  it("derives labelled NCA exclusion columns (NCAXFL, NCAXFN, NCAwXRS, NCAwXRSN) when needed", {

    # Include a example with exclusions
    test_with_excl <- test_pknca_res
    excl_col <- test_with_excl$data$conc$columns$exclude

    test_with_excl$data$conc$data <- test_with_excl$data$conc$data %>%
      mutate(
        !!excl_col := case_when(
          USUBJID == unique(USUBJID)[1] ~ "Vomiting",
          USUBJID == unique(USUBJID)[2] ~ "Samples contaminated",
          USUBJID == unique(USUBJID)[3] ~ "Vomiting; Samples contaminated",
          TRUE ~ NA_character_
        )
      )
    conc_data <- test_with_excl$data$conc$data

    # Run the example
    res_with_excl <- export_cdisc(test_with_excl)
    adnca_with_excl <- res_with_excl$adnca

    # Test labels and outputs expected
    expected_ncaxfl <- ifelse(is.na(conc_data[[excl_col]]), "", "Y")
    attr(expected_ncaxfl, "label") <- "PK NCA Exclusion Flag"
    expect_equal(adnca_with_excl$NCAXFL, expected_ncaxfl)

    expected_ncaxfn <- ifelse(is.na(conc_data[[excl_col]]), NA_integer_, 1)
    attr(expected_ncaxfn, "label") <- "PK NCA Exclusion Flag (N)"
    expect_equal(adnca_with_excl$NCAXFN, expected_ncaxfn)

    expected_nca1xrs <- ifelse(
      conc_data[[excl_col]] %in% c("Vomiting", "Vomiting; Samples contaminated"),
      "Vomiting",
      ""
    )
    attr(expected_nca1xrs, "label") <- "Reason 1 for PK NCA Exclusion"
    expect_equal(adnca_with_excl$NCA1XRS, expected_nca1xrs)

    expected_nca1xrsn <- ifelse(
      conc_data[[excl_col]] %in% c("Vomiting", "Vomiting; Samples contaminated"),
      1,
      NA_integer_
    )
    attr(expected_nca1xrsn, "label") <- "Reason for PK NCA Exclusion of 1 (N)"
    expect_equal(adnca_with_excl$NCA1XRSN, expected_nca1xrsn)


    expected_nca2xrs <- ifelse(
      conc_data[[excl_col]] %in% c("Samples contaminated", "Vomiting; Samples contaminated"),
      "Samples contaminated",
      ""
    )
    attr(expected_nca2xrs, "label") <- "Reason 2 for PK NCA Exclusion"
    expect_equal(adnca_with_excl$NCA2XRS, expected_nca2xrs)

    expected_nca2xrsn <- ifelse(
      conc_data[[excl_col]] %in% c("Samples contaminated", "Vomiting; Samples contaminated"),
      1,
      NA_integer_
    )
    attr(expected_nca2xrsn, "label") <- "Reason for PK NCA Exclusion of 2 (N)"
    expect_equal(adnca_with_excl$NCA2XRSN, expected_nca2xrsn)
  })

  # Performs correctly the one-to-many mappings between PKNCA and PPTESTCD
  it("differentiates cl.xxx for extravascular (bioavailability, F) and intravascular", {
    test_cl_data <- FIXTURE_PKNCA_DATA
    test_cl_data$intervals <- test_cl_data$intervals %>%
      filter(USUBJID %in% unique(USUBJID)[c(5, 7)]) %>%
      mutate(
        cl.last = TRUE,
        cl.obs = TRUE,
        cl.pred = TRUE,
        cl.all = TRUE
      )
    test_cl_result <- suppressWarnings(PKNCA::pk.nca(test_cl_data))
    test_cl_result$result <- test_cl_result$result %>%
      filter(PPTESTCD %in% c("cl.last", "cl.obs", "cl.pred")) %>%
      mutate(
        PPSTRES = PPORRES,
        PPSTRESU = PPORRESU
      )

    res <- export_cdisc(test_cl_result)

    res_of_infusion_subj <- res$pp %>% filter(USUBJID == unique(USUBJID)[1])
    res_of_ev_subj <- res$pp %>% filter(USUBJID == unique(USUBJID)[2])

    expect_true(all(res_of_infusion_subj$PPTESTCD %in% c("CLO", "CLP", "CLALL", "CLLST")))
    expect_true(all(
      res_of_infusion_subj$PPTEST %in% c(
        "Total CL Obs",
        "Total CL Pred",
        "CL (based on AUCall)",
        "CL (based on AUClast)"
      )
    ))
    expect_true(all(res_of_ev_subj$PPTESTCD %in% c("CLFO", "CLFP", "CLFLST")))
    expect_true(all(
      res_of_ev_subj$PPTEST %in% c(
        "Total CL Obs by F",
        "Total CL Pred by F",
        "CL (based on AUCall) by F",
        "CL (based on AUClast) by F"
      )
    ))
  })

  it("differentiates vz.xxx for extravascular (bioavailability, F) and intravascular", {
    test_vz_data <- FIXTURE_PKNCA_DATA
    test_vz_data$intervals <- test_vz_data$intervals %>%
      filter(USUBJID %in% unique(USUBJID)[c(5, 7)]) %>%
      mutate(
        vz.obs = TRUE,
        vz.pred = TRUE
      )
    test_vz_result <- suppressWarnings(PKNCA::pk.nca(test_vz_data))
    test_vz_result$result <- test_vz_result$result %>%
      filter(PPTESTCD %in% c("vz.obs", "vz.pred")) %>%
      mutate(
        PPSTRES = PPORRES,
        PPSTRESU = PPORRESU
      )

    res <- export_cdisc(test_vz_result)

    res_of_infusion_subj <- res$pp %>% filter(USUBJID == unique(USUBJID)[1])
    res_of_ev_subj <- res$pp %>% filter(USUBJID == unique(USUBJID)[2])

    expect_true(all(res_of_infusion_subj$PPTESTCD %in% c("VZO", "VZP")))
    expect_true(all(
      res_of_infusion_subj$PPTEST %in% c(
        "Vz Obs",
        "Vz Pred"
      )
    ))
    expect_true(all(res_of_ev_subj$PPTESTCD %in% c("VZFO", "VZFP")))
    expect_true(all(res_of_ev_subj$PPTEST %in% c(
      "Vz Obs by F",
      "Vz Pred by F"
    )))
  })

  it("differentiates mrt.xxx for extravascular (EV), infusion (IC) and bolus (IB)", {
    test_mrt_data <- FIXTURE_PKNCA_DATA
    test_mrt_data$intervals <- test_mrt_data$intervals %>%
      filter(USUBJID %in% unique(USUBJID)[c(5, 6, 7)]) %>%
      mutate(
        mrt.last = TRUE,
        mrt.obs = TRUE,
        mrt.pred = TRUE
      )
    test_mrt_result <- suppressWarnings(PKNCA::pk.nca(test_mrt_data))
    test_mrt_result$result <- test_mrt_result$result %>%
      filter(PPTESTCD %in% c("mrt.last", "mrt.obs", "mrt.pred")) %>%
      mutate(
        PPSTRES = PPORRES,
        PPSTRESU = PPORRESU
      )

    res <- export_cdisc(test_mrt_result)

    res_of_infusion_subj <- res$pp %>% filter(USUBJID == unique(USUBJID)[1])
    res_of_bolus_subj <- res$pp %>% filter(USUBJID == unique(USUBJID)[2])
    res_of_ev_subj <- res$pp %>% filter(USUBJID == unique(USUBJID)[3])

    expect_true(all(res_of_infusion_subj$PPTESTCD %in% c("MRTICIFO", "MRTICIFP", "MRTICLST")))
    expect_true(all(
      res_of_infusion_subj$PPTEST %in% c(
        "MRT IV Cont Inf Infinity Obs",
        "MRT IV Cont Inf Infinity Pred",
        "MRT IV Cont Inf to Last Nonzero Conc"
      )
    ))
    expect_true(all(res_of_bolus_subj$PPTESTCD %in% c("MRTIBIFO", "MRTIBIFP", "MRTIBLST")))
    expect_true(all(
      res_of_bolus_subj$PPTEST %in% c(
        "MRT IV Bolus Infinity Obs",
        "MRT IV Bolus Infinity Pred",
        "MRT IV Bolus to Last Nonzero Conc"
      )
    ))
    expect_true(all(res_of_ev_subj$PPTESTCD %in% c("MRTEVIFO", "MRTEVIFP", "MRTEVLST")))
    expect_true(all(res_of_ev_subj$PPTEST %in% c(
      "MRT Extravasc Infinity Obs",
      "MRT Extravasc Infinity Pred",
      "MRT Extravasc to Last Nonzero Conc"
    )))
  })

  it("PPSUMXF is always present and empty when no exclusions and no flag rules", {
    clean_res <- test_pknca_res
    clean_res$result$exclude <- NA_character_
    result <- export_cdisc(clean_res)
    expect_true("PPSUMXF" %in% names(result$adpp))
    expect_true(all(result$adpp$PPSUMXF == ""))
  })

  it("sets PPSUMXF to Y for excluded rows via .pp_excl marker", {
    tagged_res <- test_pknca_res
    tagged_res$result$exclude <- NA_character_
    n <- nrow(tagged_res$result)
    tagged_res$result$.pp_excl <- c(TRUE, rep(FALSE, n - 1))
    result <- export_cdisc(tagged_res)
    expect_true("PPSUMXF" %in% names(result$adpp))
    expect_equal(sum(result$adpp$PPSUMXF == "Y"), 1)
    expect_equal(sum(result$adpp$PPSUMXF == ""), n - 1)
    expect_false(".pp_excl" %in% names(result$adpp))
    expect_false(".pp_excl_reason" %in% names(result$adpp))
  })

  it("PPSUMXF is character type when exclusions present", {
    tagged_res <- test_pknca_res
    n <- nrow(tagged_res$result)
    tagged_res$result$.pp_excl <- c(TRUE, rep(FALSE, n - 1))
    result <- export_cdisc(tagged_res)
    expect_type(result$adpp$PPSUMXF, "character")
  })

  it("PPSUMXF handles multiple excluded rows", {
    tagged_res <- test_pknca_res
    tagged_res$result$exclude <- NA_character_
    n <- nrow(tagged_res$result)
    tagged_res$result$.pp_excl <- c(TRUE, TRUE, TRUE, rep(FALSE, n - 3))
    result <- export_cdisc(tagged_res)
    expect_equal(sum(result$adpp$PPSUMXF == "Y"), 3)
    expect_equal(sum(result$adpp$PPSUMXF == ""), n - 3)
  })

  it("PPSUMXF handles all rows excluded", {
    tagged_res <- test_pknca_res
    n <- nrow(tagged_res$result)
    tagged_res$result$.pp_excl <- rep(TRUE, n)
    result <- export_cdisc(tagged_res)
    expect_true(all(result$adpp$PPSUMXF == "Y"))
    expect_equal(sum(result$adpp$PPSUMXF == ""), 0)
  })

  it("PPSUMXF and PPSUMRSN do not appear in PP output", {
    tagged_res <- test_pknca_res
    tagged_res$result$.pp_excl <- rep(FALSE, nrow(tagged_res$result))
    result <- export_cdisc(tagged_res)
    expect_false("PPSUMXF" %in% names(result$pp))
    expect_false("PPSUMRSN" %in% names(result$pp))
    expect_false(".pp_excl" %in% names(result$pp))
  })

  it("PPSUMXF and PPSUMRSN are present when exclusions exist", {
    tagged_res <- test_pknca_res
    n <- nrow(tagged_res$result)
    tagged_res$result$.pp_excl <- c(TRUE, rep(FALSE, n - 1))
    result <- export_cdisc(tagged_res)
    expect_true("PPSUMXF" %in% names(result$adpp))
    expect_true("PPSUMRSN" %in% names(result$adpp))
  })

  it("PPSUMRSN is always present and empty when no exclusions and no flag rules", {
    clean_res <- test_pknca_res
    clean_res$result$exclude <- NA_character_
    result <- export_cdisc(clean_res)
    expect_true("PPSUMRSN" %in% names(result$adpp))
    expect_true(all(result$adpp$PPSUMRSN == ""))
  })

  it("PPSUMRSN contains exclusion reason from .pp_excl_reason", {
    tagged_res <- test_pknca_res
    n <- nrow(tagged_res$result)
    tagged_res$result$.pp_excl <- c(TRUE, TRUE, rep(FALSE, n - 2))
    tagged_res$result$.pp_excl_reason <- c(
      "Outlier", "Protocol deviation", rep(NA_character_, n - 2)
    )
    result <- export_cdisc(tagged_res)
    reasons <- result$adpp$PPSUMRSN
    expect_true(any(grepl("Outlier", reasons)))
    expect_true(any(grepl("Protocol deviation", reasons)))
    expect_false(".pp_excl_reason" %in% names(result$adpp))
  })

  it("PPSUMRSN is character type when exclusions present", {
    tagged_res <- test_pknca_res
    n <- nrow(tagged_res$result)
    tagged_res$result$.pp_excl <- c(TRUE, rep(FALSE, n - 1))
    tagged_res$result$.pp_excl_reason <- c("Outlier", rep(NA_character_, n - 1))
    result <- export_cdisc(tagged_res)
    expect_type(result$adpp$PPSUMRSN, "character")
  })

  it("PPSUMXF works correctly with grouping_vars", {
    tagged_res <- test_pknca_res
    tagged_res$result$exclude <- NA_character_
    n <- nrow(tagged_res$result)
    tagged_res$result$.pp_excl <- c(TRUE, rep(FALSE, n - 1))
    tagged_res$data$conc$data$GROUP <- "GroupA"
    tagged_res$result$GROUP <- "GroupA"
    result <- export_cdisc(tagged_res, grouping_vars = "GROUP")
    expect_true("PPSUMXF" %in% names(result$adpp))
    expect_true("GROUP" %in% names(result$adpp))
    expect_equal(sum(result$adpp$PPSUMXF == "Y"), 1)
  })

  it("includes non-standard grouping_vars columns in ADNCA and ADPP outputs", {
    test_with_grpvars <- test_pknca_res
    test_with_grpvars$data$conc$data$GROUP <- "GroupA"
    test_with_grpvars$result$GROUP <- "GroupA"

    result <- export_cdisc(test_with_grpvars, grouping_vars = "GROUP")

    expect_true("GROUP" %in% names(result$adnca))
    expect_true("GROUP" %in% names(result$adpp))
    expect_false("GROUP" %in% names(result$pp))
    expect_equal(unique(result$adnca$GROUP), "GroupA")
    expect_equal(unique(result$adpp$GROUP), "GroupA")
  })

  it("does not include grouping_vars columns when not specified (default)", {
    result <- export_cdisc(test_pknca_res)
    expect_false("GROUP" %in% names(result$adnca))
    expect_false("GROUP" %in% names(result$adpp))
    expect_false("GROUP" %in% names(result$pp))
  })
})

describe(".get_subjid", {
  it("returns SUBJID when present", {
    data <- data.frame(SUBJID = c("1", "2"))
    result <- get_subjid(data)
    expect_equal(result, c("1", "2"))
  })

  it("derives SUBJID when USUBJID & STUDYID are present", {
    data <- data.frame(USUBJID = c("S1-1", "S1-2"), STUDYID = "S1")
    result <- get_subjid(data)
    expect_equal(result, c("1", "2"))
  })

  it("derives SUBJID correctly with multiple STUDYIDs", {
    data <- data.frame(
      USUBJID = c("STUDY1-001", "STUDY2-002", "STUDY1-003"),
      STUDYID = c("STUDY1", "STUDY2", "STUDY1")
    )
    result <- get_subjid(data)
    expect_equal(result, c("001", "002", "003"))
  })

  it("returns NA when neither USUBJID nor SUBJID are present", {
    data <- data.frame()
    result <- get_subjid(data)
    expect_true(all(is.na(result)))
  })
})

describe("export_cdisc PKSUMXF derivation", {
  it("defaults PKSUMXF to empty string when not in conc data", {
    result <- export_cdisc(test_pknca_res)
    adnca <- result$adnca
    expect_true("PKSUMXF" %in% names(adnca))
    expect_true(all(adnca$PKSUMXF == ""))
  })

  it("preserves PKSUMXF from conc data", {
    res_with_flags <- test_pknca_res
    n <- nrow(res_with_flags$data$conc$data)
    res_with_flags$data$conc$data$PKSUMXF <- rep("", n)
    res_with_flags$data$conc$data$PKSUMXF[1] <- "Y"

    result <- export_cdisc(res_with_flags)
    adnca <- result$adnca

    expect_equal(adnca$PKSUMXF[1], "Y")
    expect_true(all(adnca$PKSUMXF[-1] == ""))
  })

  it("PKSUMXF is listed in ADNCA metadata", {
    adnca_vars <- metadata_nca_variables %>%
      filter(Dataset == "ADNCA")
    expect_true("PKSUMXF" %in% adnca_vars$Variable)
    pksumxf_row <- adnca_vars %>% filter(Variable == "PKSUMXF")
    expect_equal(nrow(pksumxf_row), 1)
    expect_equal(pksumxf_row$Label, "PK Summary Exclusion Flag")
    expect_equal(pksumxf_row$Type, "text")
    expect_equal(pksumxf_row$Core, "Perm")
  })

  it("derives PKSUMXFN as 1 when PKSUMXF is Y, NA otherwise", {
    res_with_flags <- test_pknca_res
    n <- nrow(res_with_flags$data$conc$data)
    res_with_flags$data$conc$data$PKSUMXF <- rep("", n)
    res_with_flags$data$conc$data$PKSUMXF[1] <- "Y"

    result <- export_cdisc(res_with_flags)
    adnca <- result$adnca

    expect_true("PKSUMXFN" %in% names(adnca))
    expect_equal(adnca$PKSUMXFN[1], 1L)
    expect_true(all(is.na(adnca$PKSUMXFN[-1])))
  })

  it("PKSUMXFN is all NA when no exclusions", {
    result <- export_cdisc(test_pknca_res)
    adnca <- result$adnca
    expect_true("PKSUMXFN" %in% names(adnca))
    expect_true(all(is.na(adnca$PKSUMXFN)))
  })

  it("PKSUMXFN is listed in ADNCA metadata", {
    adnca_vars <- metadata_nca_variables %>%
      filter(Dataset == "ADNCA")
    expect_true("PKSUMXFN" %in% adnca_vars$Variable)
    pksumxfn_row <- adnca_vars %>% filter(Variable == "PKSUMXFN")
    expect_equal(nrow(pksumxfn_row), 1)
    expect_equal(pksumxfn_row$Label, "PK Summary Exclusion Flag (N)")
    expect_equal(pksumxfn_row$Type, "integer")
    expect_equal(pksumxfn_row$Core, "Perm")
  })
})

describe("export_cdisc: flag_rules NULL or empty produces no CRITy columns", {

  it("produces no CRITy columns when flag_rules is NULL, but PPSUMXF/PPSUMRSN are present", {
    result <- export_cdisc(test_pknca_res, flag_rules = NULL)
    adpp <- result$adpp
    crit_cols <- grep("^CRIT", names(adpp), value = TRUE)
    expect_length(crit_cols, 0)
    expect_true("PPSUMXF" %in% names(adpp))
    expect_true("PPSUMRSN" %in% names(adpp))
  })

  it("produces no CRITy columns when flag_rules is empty, but PPSUMXF/PPSUMRSN are present", {
    result <- export_cdisc(test_pknca_res, flag_rules = character(0))
    adpp <- result$adpp
    crit_cols <- grep("^CRIT", names(adpp), value = TRUE)
    expect_length(crit_cols, 0)
    expect_true("PPSUMXF" %in% names(adpp))
    expect_true("PPSUMRSN" %in% names(adpp))
  })
})

describe("export_cdisc: CRITy column creation", {

  it("creates CRIT1 and CRIT1FL for a single flag rule", {
    result <- export_cdisc(test_pknca_res, flag_rules = c("R2ADJ < 0.7"))
    adpp <- result$adpp
    expect_true("CRIT1" %in% names(adpp))
    expect_true("CRIT1FL" %in% names(adpp))
    expect_equal(unique(adpp$CRIT1), "R2ADJ >= 0.7")
  })

  it("creates CRITy columns for each flag rule", {
    rules <- c("R2ADJ < 0.7", "AUCPEO > 20")
    result <- export_cdisc(test_pknca_res, flag_rules = rules)
    adpp <- result$adpp
    expect_true("CRIT1" %in% names(adpp))
    expect_true("CRIT1FL" %in% names(adpp))
    expect_true("CRIT2" %in% names(adpp))
    expect_true("CRIT2FL" %in% names(adpp))
    expect_equal(unique(adpp$CRIT1), "R2ADJ >= 0.7")
    expect_equal(unique(adpp$CRIT2), "AUCPEO <= 20")
  })
})

describe("export_cdisc: CRITyFL values", {

  it("CRITyFL is Y and CRITy contains inverted criterion when satisfied", {
    result <- export_cdisc(test_pknca_res, flag_rules = c("R2ADJ < 0.7"))
    adpp <- result$adpp
    expect_true(all(adpp$CRIT1FL == "Y"))
    expect_true(all(adpp$CRIT1 == "R2ADJ >= 0.7"))
  })

  it("CRITyFL is empty and CRITy contains inverted criterion for violated records", {
    modified <- test_pknca_res
    modified$result <- modified$result %>%
      mutate(
        exclude = ifelse(
          PPTESTCD == "cmax" & USUBJID == unique(USUBJID)[1],
          "R2ADJ < 0.7",
          exclude
        )
      )
    result <- export_cdisc(modified, flag_rules = c("R2ADJ < 0.7"))
    adpp <- result$adpp
    flagged <- adpp %>%
      filter(PPTESTCD == "CMAX" & USUBJID == unique(USUBJID)[1])
    unflagged <- adpp %>%
      filter(!(PPTESTCD == "CMAX" & USUBJID == unique(USUBJID)[1]))
    expect_true(all(flagged$CRIT1FL == ""))
    expect_true(all(flagged$CRIT1 == "R2ADJ >= 0.7"))
    expect_true(all(unflagged$CRIT1FL == "Y"))
    expect_true(all(unflagged$CRIT1 == "R2ADJ >= 0.7"))
  })

  it("handles multiple rules where only one is violated", {
    modified <- test_pknca_res
    modified$result <- modified$result %>%
      mutate(
        exclude = ifelse(
          PPTESTCD == "cmax" & USUBJID == unique(USUBJID)[1],
          "R2ADJ < 0.7",
          exclude
        )
      )
    result <- export_cdisc(modified, flag_rules = c("R2ADJ < 0.7", "AUCPEO > 20"))
    adpp <- result$adpp
    flagged <- adpp %>%
      filter(PPTESTCD == "CMAX" & USUBJID == unique(USUBJID)[1])
    expect_true(all(flagged$CRIT1FL == ""))
    expect_true(all(flagged$CRIT1 == "R2ADJ >= 0.7"))
    expect_true(all(flagged$CRIT2FL == "Y"))
    expect_true(all(flagged$CRIT2 == "AUCPEO <= 20"))
  })
})

describe(".invert_criterion_operator", {
  it("inverts < to >=", {
    expect_equal(aNCA:::.invert_criterion_operator("R2ADJ < 0.7"), "R2ADJ >= 0.7")
  })
  it("inverts > to <=", {
    expect_equal(aNCA:::.invert_criterion_operator("AUCPEO > 20"), "AUCPEO <= 20")
  })
  it("inverts <= to >", {
    expect_equal(aNCA:::.invert_criterion_operator("X <= 5"), "X > 5")
  })
  it("inverts >= to <", {
    expect_equal(aNCA:::.invert_criterion_operator("Y >= 10"), "Y < 10")
  })
  it("returns unchanged string when no operator found", {
    expect_equal(aNCA:::.invert_criterion_operator("no operator"), "no operator")
  })
})

describe("export_cdisc: PPSUMXF and PPSUMRSN derivation", {

  # The base fixture may have pre-existing exclude values from PKNCA
  # (e.g., half-life failures). Clear them to isolate PPSUMXF/PPSUMRSN logic.
  clean_res <- test_pknca_res
  clean_res$result <- clean_res$result %>% mutate(exclude = NA_character_)

  it("sets PPSUMXF to empty when no exclusions exist", {
    result <- export_cdisc(clean_res, flag_rules = c("R2ADJ < 0.7"))
    adpp <- result$adpp
    expect_true("PPSUMXF" %in% names(adpp))
    expect_true(all(adpp$PPSUMXF == ""))
  })

  it("sets PPSUMXF to Y for records with any exclusion", {
    modified <- clean_res
    modified$result <- modified$result %>%
      mutate(
        exclude = ifelse(
          PPTESTCD == "cmax" & USUBJID == unique(USUBJID)[1],
          "R2ADJ < 0.7",
          exclude
        )
      )
    result <- export_cdisc(modified, flag_rules = c("R2ADJ < 0.7"))
    adpp <- result$adpp
    flagged <- adpp %>%
      filter(PPTESTCD == "CMAX" & USUBJID == unique(USUBJID)[1])
    unflagged <- adpp %>%
      filter(!(PPTESTCD == "CMAX" & USUBJID == unique(USUBJID)[1]))
    expect_true(all(flagged$PPSUMXF == "Y"))
    expect_true(all(unflagged$PPSUMXF == ""))
  })

  it("populates PPSUMRSN with the exclusion reasons", {
    modified <- clean_res
    modified$result <- modified$result %>%
      mutate(
        exclude = ifelse(
          PPTESTCD == "cmax" & USUBJID == unique(USUBJID)[1],
          "R2ADJ < 0.7; AUCPEO > 20",
          exclude
        )
      )
    result <- export_cdisc(modified, flag_rules = c("R2ADJ < 0.7", "AUCPEO > 20"))
    adpp <- result$adpp
    flagged <- adpp %>%
      filter(PPTESTCD == "CMAX" & USUBJID == unique(USUBJID)[1])
    unflagged <- adpp %>%
      filter(!(PPTESTCD == "CMAX" & USUBJID == unique(USUBJID)[1]))
    expect_equal(unique(flagged$PPSUMRSN), "R2ADJ < 0.7; AUCPEO > 20")
    expect_true(all(unflagged$PPSUMRSN == ""))
  })
})

describe("export_cdisc: flag columns do not leak to other outputs", {

  it("does not leak the exclude column into the final ADPP output", {
    result <- export_cdisc(test_pknca_res, flag_rules = c("R2ADJ < 0.7"))
    expect_false("exclude" %in% names(result$adpp))
  })

  it("does not add CRITy or PPSUMXF columns to the PP dataset", {
    result <- export_cdisc(test_pknca_res, flag_rules = c("R2ADJ < 0.7"))
    pp <- result$pp
    crit_cols <- grep("^CRIT|PPSUMXF|PPSUMRSN", names(pp), value = TRUE)
    expect_length(crit_cols, 0)
  })

  it("includes ATPTREF and ROUTE in ADPP when present in source data (#1276)", {
    result <- export_cdisc(test_pknca_res)
    expect_true("ATPTREF" %in% names(result$adpp))
    expect_true("ROUTE" %in% names(result$adpp))
    # Verify values are carried through, not just the column names
    expect_true(any(!is.na(result$adpp$ATPTREF)))
    expect_true(any(!is.na(result$adpp$ROUTE)))
  })
})

describe("export_cdisc: PKSUM1RS column", {
  it("includes PKSUM1RS in ADNCA output", {
    result <- export_cdisc(test_pknca_res)
    expect_true("PKSUM1RS" %in% names(result$adnca))
  })

  it("PKSUM1RS is empty when PKSUMXF is not Y", {
    result <- export_cdisc(test_pknca_res)
    adnca <- result$adnca
    non_excluded <- adnca$PKSUMXF != "Y"
    if (any(non_excluded)) {
      expect_true(all(adnca$PKSUM1RS[non_excluded] == ""))
    }
  })

  it("populates PKSUM1RS from general exclusion reasons", {
    modified <- test_pknca_res
    n <- nrow(modified$data$conc$data)
    modified$data$conc$data$PKSUMXF <- rep("", n)
    modified$data$conc$data$PKSUM1RS <- rep("", n)
    modified$data$conc$data$PKSUMXF[c(1, 2)] <- "Y"
    modified$data$conc$data$PKSUM1RS[c(1, 2)] <- "Protocol deviation"
    result <- export_cdisc(modified)
    adnca <- result$adnca
    expect_equal(adnca$PKSUMXF[c(1, 2)], c("Y", "Y"))
    expect_equal(adnca$PKSUM1RS[c(1, 2)], c("Protocol deviation", "Protocol deviation"))
  })

  it("PKSUM1RS contains half-life reason for half-life-only exclusions", {
    modified <- test_pknca_res
    modified$data$conc$data$is.excluded.hl <- FALSE
    modified$data$conc$data$is.excluded.hl[3] <- TRUE
    result <- export_cdisc(modified)
    adnca <- result$adnca
    expect_equal(adnca$PKSUMXF[3], "Y")
    expect_equal(adnca$PKSUM1RS[3], "Half-life point exclusion")
  })

  it("combines general and half-life exclusion reasons", {
    modified <- test_pknca_res
    n <- nrow(modified$data$conc$data)
    modified$data$conc$data$PKSUMXF <- rep("", n)
    modified$data$conc$data$PKSUM1RS <- rep("", n)
    modified$data$conc$data$PKSUMXF[3] <- "Y"
    modified$data$conc$data$PKSUM1RS[3] <- "Protocol deviation"
    modified$data$conc$data$is.excluded.hl <- FALSE
    modified$data$conc$data$is.excluded.hl[3] <- TRUE
    result <- export_cdisc(modified)
    adnca <- result$adnca
    expect_equal(adnca$PKSUMXF[3], "Y")
    expect_equal(adnca$PKSUM1RS[3], "Protocol deviation; Half-life point exclusion")
  })
})
