# Tests for shared TLG helpers in R/utils-tlg.R.

describe("split_and_apply: annotation labels", {
  it("preserves custom column labels and values after dropping incomplete split keys", {
    data <- data.frame(PARAM = c("A", NA, "B", "A"), AVAL = c(2, 99, 8, 6))
    attr(data$AVAL, "label") <- "Measured concentration"

    expect_warning(
      split <- split_and_apply(data, "PARAM", identity),
      "1 row\\(s\\).*excluded"
    )
    expect_named(split, c("PARAM: A", "PARAM: B"))
    expect_equal(as.numeric(split[[1]]$AVAL), c(2, 6))
    expect_equal(as.numeric(split[[2]]$AVAL), 8)
    for (part in split) {
      expect_equal(parse_annotation(part, "Assay: !AVAL"), "Assay: Measured concentration")
    }
  })
})

describe("filter_summary_excluded", {
  it("drops PKSUMXF == 'Y' rows (ADNCA summary exclusion)", {
    df <- data.frame(
      x = 1:5,
      PKSUMXF = c("", "Y", "", "Y", NA_character_),
      stringsAsFactors = FALSE
    )
    result <- filter_summary_excluded(df, flag = "PKSUMXF")
    expect_equal(result$x, c(1L, 3L, 5L))
  })

  it("drops PPSUMXF == 'Y' rows (ADPP summary exclusion)", {
    df <- data.frame(
      x = 1:4,
      PPSUMXF = c("", "Y", "", "Y"),
      stringsAsFactors = FALSE
    )
    result <- filter_summary_excluded(df, flag = "PPSUMXF")
    expect_equal(result$x, c(1L, 3L))
  })

  it("is a no-op when no exclusion-flag column is present", {
    df <- data.frame(x = 1:3)
    expect_equal(filter_summary_excluded(df, flag = "PKSUMXF")$x, 1:3)
  })

  it("uses only PPSUMXF for ADPP summaries when both flags are present", {
    df <- data.frame(
      x = 1:4,
      PKSUMXF = c("Y", "",  "",  ""),
      PPSUMXF = c("",  "Y", "",  ""),
      stringsAsFactors = FALSE
    )
    expect_equal(filter_summary_excluded(df, flag = "PPSUMXF")$x, c(1L, 3L, 4L))
  })

  it("uses only PKSUMXF for ADNCA summaries when both flags are present", {
    df <- data.frame(
      x = 1:4,
      PKSUMXF = c("Y", "",  "",  ""),
      PPSUMXF = c("",  "Y", "",  ""),
      stringsAsFactors = FALSE
    )
    expect_equal(filter_summary_excluded(df, flag = "PKSUMXF")$x, c(2L, 3L, 4L))
  })

  it("preserves column label attributes across the row filter", {
    df <- data.frame(
      AVAL = c(1, 2, 3),
      PKSUMXF = c("", "Y", ""),
      stringsAsFactors = FALSE
    )
    attr(df$AVAL, "label") <- "Analysis Value"
    result <- filter_summary_excluded(df, flag = "PKSUMXF")
    expect_equal(attr(result$AVAL, "label"), "Analysis Value")
    expect_equal(nrow(result), 2)
  })
})

describe(".select_stats", {
  # A minimal flat summary table: two key columns + a full stat block.
  flat <- data.frame(
    TRT01A = c("A", "B"),
    PARAM  = c("AUC", "AUC"),
    n      = c(3L, 4L),
    Mean   = c(10, 20),
    SD     = c(1, 2),
    CV_pct = c(10, 10),
    stringsAsFactors = FALSE
  )

  it("returns the frame unchanged when stats is NULL or empty", {
    expect_identical(.select_stats(flat, NULL), flat)
    expect_identical(.select_stats(flat, character(0)), flat)
  })

  it("keeps key columns plus the selected stats, preserving order", {
    out <- .select_stats(flat, c("n", "CV_pct"))
    expect_equal(names(out), c("TRT01A", "PARAM", "n", "CV_pct"))
    # Key columns and kept values are untouched.
    expect_equal(out$TRT01A, c("A", "B"))
    expect_equal(out$CV_pct, c(10, 10))
  })

  it("silently ignores requested stats the table does not produce", {
    # n_blq / GeoMean are not columns of `flat`.
    out <- .select_stats(flat, c("Mean", "n_blq", "GeoMean"))
    expect_equal(names(out), c("TRT01A", "PARAM", "Mean"))
  })

  it("rebuilds col_groups and drops groups left without columns", {
    # Group-comparison shape: prefixed leaf names + a col_groups attribute.
    sep <- .GROUP_SEP
    g <- data.frame(TRT01A = "A", PARAM = "AUC", stringsAsFactors = FALSE)
    for (lvl in c("F", "M")) {
      for (st in c("n", "Mean", "SD")) {
        g[[paste0(lvl, sep, st)]] <- 1
      }
    }
    attr(g, "col_groups") <- list(
      F = paste0("F", sep, c("n", "Mean", "SD")),
      M = paste0("M", sep, c("n", "Mean", "SD"))
    )

    out <- .select_stats(g, c("n", "Mean"))
    # Both key columns survive; each group keeps only n + Mean leaves.
    expect_equal(
      names(out),
      c("TRT01A", "PARAM",
        paste0("F", sep, c("n", "Mean")),
        paste0("M", sep, c("n", "Mean")))
    )
    cg <- attr(out, "col_groups")
    expect_equal(names(cg), c("F", "M"))
    expect_true(all(vapply(cg, length, integer(1)) == 2L))
    expect_true(all(unlist(cg) %in% names(out)))
  })

  it("drops a group entirely when none of its stats are selected", {
    sep <- .GROUP_SEP
    g <- data.frame(TRT01A = "A", stringsAsFactors = FALSE)
    g[[paste0("F", sep, "n")]] <- 1
    g[[paste0("F", sep, "Mean")]] <- 2
    attr(g, "col_groups") <- list(F = paste0("F", sep, c("n", "Mean")))

    # Select a stat the group never had -> group vanishes, only key column left.
    out <- .select_stats(g, "SD")
    expect_equal(names(out), "TRT01A")
    expect_equal(length(attr(out, "col_groups")), 0L)
  })
})

describe(".parse_ratio_reference", {
  it("extracts a single key/value pair from the bracket", {
    out <- .parse_ratio_reference("CMAX TO CMAX [PARAM: DrugA]")[[1]]
    expect_equal(out, c(PARAM = "DrugA"))
  })

  it("extracts every key when the reference spans several grouping variables", {
    out <- .parse_ratio_reference("CMAX TO CMAX [PARAM: DrugA, PCSPEC: Plasma]")[[1]]
    expect_equal(out, c(PARAM = "DrugA", PCSPEC = "Plasma"))
  })

  it("preserves bracketed analytes in both ratio metadata formats", {
    methods <- c(
      "CMAX TO CMAX [PARAM: [14C]-DrugA]",
      "CMAX TO mean(CMAX) [reference: PARAM=[14C]-DrugA; multiplier: 100]",
      paste0(
        "Interpolation [source: nominal]; CMAX TO CMAX ",
        "[PARAM: DrugA [salt [sodium]], PCSPEC: Plasma]"
      )
    )
    out <- .parse_ratio_reference(methods)

    expect_equal(out[[1]], c(PARAM = "[14C]-DrugA"))
    expect_equal(out[[2]], c(PARAM = "[14C]-DrugA"))
    expect_equal(out[[3]], c(PARAM = "DrugA [salt [sodium]]", PCSPEC = "Plasma"))
  })

  it("reads reference details separately from an already-applied multiplier", {
    methods <- c(
      "CMAX TO CMAX [reference: PARAM=DrugA]",
      "CMAX TO mean(CMAX) [reference: PARAM=DrugA, PCSPEC=Plasma; multiplier: 100]"
    )
    out <- .parse_ratio_reference(methods)
    expect_equal(out[[1]], c(PARAM = "DrugA"))
    expect_equal(out[[2]], c(PARAM = "DrugA", PCSPEC = "Plasma"))
  })

  it("preserves comma-containing reference values in the new metadata format", {
    out <- .parse_ratio_reference(paste0(
      "Linear up log down; CMAX TO CMAX ",
      "[reference: PARAM=Drug A, Extended Release, PCSPEC=Plasma; multiplier: 0.01]"
    ))[[1]]
    expect_equal(out, c(PARAM = "Drug A, Extended Release", PCSPEC = "Plasma"))
  })

  it("does not treat a multiplier-only bracket as a reference group", {
    expect_length(.parse_ratio_reference("CMAX TO CMAX [multiplier: 100]")[[1]], 0)
  })

  it("ignores an analysis method prepended by .apply_metadata_ppanmeth()", {
    # export_cdisc() prepends the parameter's own method with "; ", so the ratio
    # string is not always the whole field.
    out <- .parse_ratio_reference(
      "Interpolation truncated at next dose time; AUCINT TO AUCINT [PARAM: DrugA]"
    )[[1]]
    expect_equal(out, c(PARAM = "DrugA"))
  })

  it("returns nothing when the groups are identical and no bracket was written", {
    expect_length(.parse_ratio_reference("CMAX TO CMAX")[[1]], 0)
  })

  it("returns nothing for NA or an unparseable bracket", {
    expect_length(.parse_ratio_reference(NA_character_)[[1]], 0)
    expect_length(.parse_ratio_reference("CMAX TO CMAX [DrugA]")[[1]], 0)
    expect_length(.parse_ratio_reference("CMAX TO CMAX [PARAM: DrugA")[[1]], 0)
  })

  it("keeps a reference value that itself contains the ', ' separator", {
    # ", " separates pairs and can also occur inside an analyte name.  Dropping
    # the unprefixed fragment truncated the denominator, and truncation merges:
    # two distinct references collapse to one split key and get pooled.
    er <- .parse_ratio_reference("CMAX TO CMAX [PARAM: Drug A, Extended Release]")[[1]]
    ir <- .parse_ratio_reference("CMAX TO CMAX [PARAM: Drug A, Immediate Release]")[[1]]
    expect_equal(er, c(PARAM = "Drug A, Extended Release"))
    expect_false(identical(unname(er), unname(ir)))
  })

  it("still separates the pairs when a value contains ', '", {
    out <- .parse_ratio_reference("CMAX TO CMAX [PARAM: Drug A, ER, PCSPEC: Plasma]")[[1]]
    expect_equal(out, c(PARAM = "Drug A, ER", PCSPEC = "Plasma"))
  })

  it("is vectorized over the column", {
    out <- .parse_ratio_reference(c("A TO B [PARAM: X]", "A TO B"))
    expect_length(out, 2)
    expect_equal(out[[1]], c(PARAM = "X"))
    expect_length(out[[2]], 0)
  })
})

describe(".parse_ratio_parameters", {
  it("reads the pair with and without a reference bracket", {
    expect_equal(
      .parse_ratio_parameters(c("AUCLST TO CMAX", "AUCLST TO CMAX [PARAM: DrugA]")),
      matrix(
        c("AUCLST", "AUCLST", "CMAX", "CMAX"),
        ncol = 2, dimnames = list(NULL, c("test", "ref"))
      )
    )
  })

  it("ignores an analysis method prepended by .apply_metadata_ppanmeth()", {
    out <- .parse_ratio_parameters("Linear up log down; AUCLST TO CMAX")
    expect_equal(unname(out[1, ]), c("AUCLST", "CMAX"))
  })

  it("removes outer reference metadata without losing bracketed reference values", {
    out <- .parse_ratio_parameters(c(
      "CMAX TO CMAX [PARAM: [14C]-DrugA]",
      paste0(
        "Interpolation [source: nominal]; AUCLST TO mean(CMAX) ",
        "[reference: PARAM=DrugA [salt [sodium]]; multiplier: 100]"
      )
    ))
    expect_equal(unname(out), cbind(c("CMAX", "AUCLST"), c("CMAX", "mean(CMAX)")))
  })

  it("reads generated mean codes and aggregated references without losing their labels", {
    out <- .parse_ratio_parameters(c(
      "CMAX TO mean(CMAX) [reference: PARAM=DrugA; multiplier: 100]",
      "RACMAX (mean) TO RACMAX (mean)",
      "RACMAX (mean) TO mean(RACMAX (mean)) [multiplier: 2]"
    ))
    expect_equal(
      unname(out),
      cbind(
        c("CMAX", "RACMAX (mean)", "RACMAX (mean)"),
        c("mean(CMAX)", "RACMAX (mean)", "mean(RACMAX (mean))")
      )
    )
  })

  it("returns NA for NA and for free text that merely contains ' TO '", {
    out <- .parse_ratio_parameters(c(NA_character_, "measured from dose TO last conc"))
    expect_true(all(is.na(out)))
  })
})

describe("filter_ratio_rows", {
  # Minimal ADPP shape: one parent row, one analyte-referenced (M/P) ratio row,
  # one treatment-referenced ratio row.
  adpp <- data.frame(
    PARAMCD = c("CMAX", "MRCMAX", "RACMAX"),
    PPCAT   = c("DrugA", "Metab-DrugA", "DrugA"),
    TRT01A  = c("50mg", "50mg", "50mg"),
    AVAL    = c(10, 0.5, 2),
    PPANMETH = c(
      NA_character_,
      "CMAX TO CMAX [PARAM: DrugA]",
      "CMAX TO CMAX [TRT01A: 10mg]"
    ),
    stringsAsFactors = FALSE
  )

  it("selects ratio rows on PPANMETH and names the parent alongside the metabolite", {
    out <- filter_ratio_rows(adpp, "caller", "analyte")
    expect_equal(nrow(out), 1)
    expect_equal(out$PARAMCD, "MRCMAX")
    expect_equal(as.character(out$RATIOREF), "DrugA")
    expect_equal(as.character(out$RATIO), "Metab-DrugA / DrugA")
  })

  it("reads the numerator from PPCAT, where export_cdisc() puts the analyte", {
    # The bracket key is the pre-export column name (PARAM); in ADPP that value
    # lives in PPCAT, so the numerator must be resolved through the rename.
    out <- filter_ratio_rows(adpp, "caller", "analyte")
    expect_equal(
      as.character(out$RATIO),
      paste0(out$PPCAT, " / ", as.character(out$RATIOREF))
    )
  })

  it("labels the derived columns so !RATIO annotations resolve", {
    out <- filter_ratio_rows(adpp, "caller", "analyte")
    expect_equal(attr(out$RATIO, "label"), "Test Analyte / Reference Analyte")
    expect_equal(attr(out$RATIOREF, "label"), "Reference Analyte (Denominator)")
  })

  it("labels inverse analyte ratios without changing configured values or parameter names", {
    inverse <- adpp[2, ]
    inverse$PPCAT <- "DrugA"
    inverse$PPANMETH <- "CMAX TO CMAX [PARAM: Metab-DrugA]"
    inverse$AVAL <- 2
    out <- filter_ratio_rows(inverse, "caller", "analyte")
    expect_equal(as.character(out$RATIO), "DrugA / Metab-DrugA")
    expect_equal(as.character(out$RATIOREF), "Metab-DrugA")
    expect_equal(attr(out$RATIO, "label"), "Test Analyte / Reference Analyte")
    expect_equal(attr(out$RATIOREF, "label"), "Reference Analyte (Denominator)")
    expect_equal(out$AVAL, 2)
    expect_identical(out$PARAMCD, inverse$PARAMCD)
    expect_identical(out$PARAM, inverse$PARAM)
  })

  it("selects treatment ratios as the complement of the analyte ones", {
    out <- filter_ratio_rows(adpp, "caller", "other")
    expect_equal(nrow(out), 1)
    expect_equal(out$PARAMCD, "RACMAX")
    expect_equal(as.character(out$RATIO), "50mg / 10mg")
    expect_equal(attr(out$RATIO, "label"), "Test / Reference")
  })

  it("classifies both metadata formats alike and preserves the configured ADPP values", {
    configured <- adpp
    configured$PPANMETH[2:3] <- c(
      "CMAX TO mean(CMAX) [reference: PARAM=DrugA; multiplier: 100]",
      "CMAX TO CMAX [reference: TRT01A=10mg]"
    )
    configured$AVAL[2] <- 37
    configured$AVALU <- c("ng/mL", "%", "fraction")
    original <- configured

    analyte <- filter_ratio_rows(configured, "caller", "analyte")
    other <- filter_ratio_rows(configured, "caller", "other")
    expect_equal(analyte$AVAL, 37)
    expect_equal(analyte$AVALU, "%")
    expect_equal(as.character(analyte$RATIO), "Metab-DrugA / DrugA")
    expect_equal(other$AVAL, 2)
    expect_equal(as.character(other$RATIO), "50mg / 10mg")
    expect_identical(configured, original)
  })

  it("selects configured bracketed analytes and preserves their complete labels and values", {
    configured <- adpp[rep(2, 3), ]
    configured$PPCAT <- "Metab-[14C]-DrugA"
    configured$AVAL <- c(0.41, 41, 0.62)
    configured$PPANMETH <- c(
      "CMAX TO CMAX [PARAM: [14C]-DrugA]",
      "CMAX TO mean(CMAX) [reference: PARAM=[14C]-DrugA; multiplier: 100]",
      paste0(
        "Interpolation [source: nominal]; CMAX TO CMAX ",
        "[PARAM: [14C]-DrugA [salt [sodium]]]"
      )
    )
    original <- configured

    out <- filter_ratio_rows(configured, "caller", "analyte")
    expect_identical(out$AVAL, configured$AVAL)
    expect_equal(as.character(out$RATIOREF), c(
      "[14C]-DrugA", "[14C]-DrugA", "[14C]-DrugA [salt [sodium]]"
    ))
    expect_equal(as.character(out$RATIO), paste(out$PPCAT, "/", out$RATIOREF))
    expect_identical(configured, original)
  })

  it("keeps custom source parameter codes containing spaces with bracketed analytes", {
    configured <- adpp[2, ]
    configured$PPANMETH <- "Ratio with spaces TO Ratio with spaces [PARAM: [14C]-DrugA]"

    out <- filter_ratio_rows(configured, "caller", "analyte")
    expect_equal(as.character(out$RATIOREF), "[14C]-DrugA")
    expect_identical(out$AVAL, configured$AVAL)
  })

  it("does not select bracketed methods without a ratio or an incomplete comparison", {
    ordinary <- adpp[1, ]
    for (method in c(
      "Interpolation [source: nominal] [PARAM: [14C]-DrugA]",
      "CMAX TO CMAX [PARAM: [14C]-DrugA"
    )) {
      ordinary$PPANMETH <- method
      expect_error(filter_ratio_rows(ordinary, "caller", "any"), "no ratio parameters found")
    }
  })

  it("keeps valid ratios whose varying profile identifiers include missing values", {
    profiles <- adpp[rep(2, 3), ]
    profiles$AVAL <- c(0.5, 0.8, 0.2)
    profiles$ATPTREF <- c("DOSE 1", "DOSE 2", NA_character_)
    profiles$PPSTINT <- c(0, 0, NA_real_)
    original <- profiles

    out <- filter_ratio_rows(profiles, "caller", "analyte")
    splits <- split_and_apply(out, .ratio_profile_vars(out), identity)
    expect_equal(length(splits), 3)
    expect_setequal(vapply(splits, function(x) x$AVAL, numeric(1)), profiles$AVAL)
    expect_equal(out$ATPTREF, c("DOSE 1", "DOSE 2", "(unspecified)"))
    expect_equal(out$PPSTINT, c("0", "0", "(unspecified)"))
    expect_identical(out$AVAL, profiles$AVAL)
    expect_identical(profiles, original)
  })

  it("keeps crossover dose amounts together for comparison between treatments", {
    profiles <- adpp[rep(2, 2), ]
    profiles$USUBJID <- "S1"
    profiles$TRT01A <- c("5mg", "10mg")
    profiles$DOSEA <- c(5, 10)
    profiles$AVAL <- c(0.2, 0.4)

    out <- filter_ratio_rows(profiles, "caller", "analyte")
    splits <- split_and_apply(out, .ratio_profile_vars(out), identity)

    expect_false("DOSEA" %in% .ratio_profile_vars(out))
    expect_length(splits, 1)
    expect_equal(nrow(splits[[1]]), 2)
    expect_identical(splits[[1]]$TRT01A, profiles$TRT01A)
    expect_identical(splits[[1]]$AVAL, profiles$AVAL)
  })

  it("retains a repeated within-subject profile with a missing dose amount", {
    profiles <- adpp[rep(2, 3), ]
    profiles$USUBJID <- "S1"
    profiles$DOSEA <- c(5, 10, NA_real_)
    profiles$DOSEU <- "mg"
    profiles$AVAL <- c(0.2, 0.4, 0.9)
    original <- profiles

    out <- filter_ratio_rows(profiles, "caller", "analyte")
    splits <- split_and_apply(out, .ratio_profile_vars(out), identity)

    expect_length(splits, 3)
    expect_setequal(vapply(splits, function(x) x$AVAL, numeric(1)), profiles$AVAL)
    expect_equal(out$DOSEA, c("5", "10", "(unspecified)"))
    expect_identical(out$AVAL[out$DOSEA == "(unspecified)"], 0.9)
    expect_identical(profiles, original)
  })

  it("keeps repeated within-subject profiles distinct when only dose units differ", {
    profiles <- adpp[rep(2, 2), ]
    profiles$USUBJID <- "S1"
    profiles$DOSEA <- 5
    profiles$DOSEU <- c("mg", "ug")
    profiles$AVAL <- c(0.2, 0.7)

    out <- filter_ratio_rows(profiles, "caller", "analyte")
    splits <- split_and_apply(out, .ratio_profile_vars(out), identity)

    expect_length(splits, 2)
    expect_setequal(vapply(splits, function(x) x$DOSEU, character(1)), profiles$DOSEU)
    expect_setequal(vapply(splits, function(x) x$AVAL, numeric(1)), profiles$AVAL)
    expect_identical(out$DOSEA, profiles$DOSEA)
  })

  it("does not read free-text analysis method as a ratio", {
    # PPANMETH is a permitted ADPP variable carrying free text, and
    # .apply_metadata_ppanmeth() writes a parameter's own method into it.  A bare
    # grepl(" TO ") swept those rows into the ratio outputs.
    prose <- adpp[adpp$PARAMCD == "CMAX", ]
    prose$PPANMETH <- "Concentrations interpolated from dose TO last measurable conc"
    expect_error(filter_ratio_rows(prose, "caller", "any"), "no ratio parameters found")
  })

  it("does not read a bracketed annotation with no comparison as a ratio", {
    # The bracket alone used to be enough, so an analysis method that happens to
    # carry a "key: value" note was summarized under a ratio heading and labelled
    # with the note's value -- without containing " TO " anywhere.
    noted <- adpp[adpp$PARAMCD == "CMAX", ]
    noted$PPANMETH <- "Interpolated [source: nominal]"
    expect_error(filter_ratio_rows(noted, "caller", "any"), "no ratio parameters found")
  })

  it("still selects a ratio whose parameter code is not a bare token", {
    # A ratio of a ratio carries "RAAUCLST (mean)" as its parameter, so the pair
    # is not a two-token string; the reference bracket identifies it instead.
    chained <- adpp[adpp$PARAMCD == "RACMAX", ]
    chained$PPANMETH <- "RACMAX (mean) TO RACMAX (mean) [TRT01A: 10mg]"
    expect_equal(nrow(filter_ratio_rows(chained, "caller", "other")), 1)
  })

  it("names both sides of a reference that spans analyte and specimen", {
    # Keeping only the analyte key read "Metab / DrugA" for a metabolite in urine
    # referenced against the parent in serum, hiding the change of matrix.
    cross <- adpp[adpp$PARAMCD == "MRCMAX", ]
    cross$PPSPEC <- "URINE"
    cross$PPANMETH <- "CMAX TO CMAX [PARAM: DrugA, PCSPEC: SERUM]"
    out <- filter_ratio_rows(cross, "caller", "analyte")
    expect_equal(as.character(out$RATIOREF), "DrugA, SERUM")
    expect_equal(as.character(out$RATIO), "Metab-DrugA, URINE / DrugA, SERUM")
  })

  it("warns rather than silently replacing a RATIO column already in the data", {
    clash <- adpp
    clash$RATIO <- "pre-existing"
    expect_warning(
      filter_ratio_rows(clash, "caller", "analyte"),
      "already has a column named RATIO"
    )
  })

  it("keeps both families under ref_type = 'any'", {
    expect_equal(nrow(filter_ratio_rows(adpp, "caller", "any")), 2)
  })

  it("does not mistake mean-residence-time parameters for ratios", {
    # Every MRT parameter starts with "MR", which is why selection keys on
    # PPANMETH rather than on a PARAMCD prefix.
    mrt <- data.frame(
      PARAMCD = c("MRTLST", "MRTIFO", "MRTIBLST", "MRTICIFO", "MRTEVIFP"),
      PPCAT   = "DrugA",
      AVAL    = 1:5,
      PPANMETH = NA_character_,
      stringsAsFactors = FALSE
    )
    expect_error(
      filter_ratio_rows(mrt, "caller", "analyte"),
      "no ratio parameters found"
    )
  })

  it("errors with re-run instructions when no ratios were configured", {
    no_ratios <- adpp[adpp$PARAMCD == "CMAX", ]
    expect_error(filter_ratio_rows(no_ratios, "caller", "analyte"), "^caller: ")
    expect_error(
      filter_ratio_rows(no_ratios, "caller", "analyte"),
      "Parameter Selection > Ratios and re-run the NCA"
    )
  })

  it("errors when PPANMETH was dropped entirely for being all-missing", {
    expect_error(
      filter_ratio_rows(adpp[, setdiff(names(adpp), "PPANMETH")], "caller", "analyte"),
      "no ratio parameters found"
    )
  })

  it("says which family was found when the wrong one is requested", {
    only_mp <- adpp[adpp$PARAMCD != "RACMAX", ]
    expect_error(
      filter_ratio_rows(only_mp, "caller", "other"),
      "none are treatment ratios.*only metabolite/parent ratios were found"
    )
  })

  it("does not claim the complement is all treatment ratios", {
    # The non-analyte family also holds route, specimen and same-group ratios, so
    # the message must not name treatment in that direction.
    only_same_group <- adpp[adpp$PARAMCD == "MRCMAX", ]
    only_same_group$PPANMETH <- "AUCLST TO CMAX"
    expect_error(
      filter_ratio_rows(only_same_group, "caller", "analyte"),
      "only ratios referenced against something other than the analyte were found"
    )
  })

  it("names the parameter pair for a same-group ratio, which has no bracket", {
    bare <- adpp[adpp$PARAMCD == "MRCMAX", ]
    bare$PPANMETH <- "AUCLST TO CMAX"
    # No bracket means no reference key, so nothing identifies it as M/P.
    expect_error(filter_ratio_rows(bare, "caller", "analyte"), "none are metabolite")

    # Left as NA these rows were dropped by split_and_apply() and l_pkpl04_mp
    # rendered an empty listing, even though this is a real ratio.
    out <- filter_ratio_rows(bare, "caller", "other")
    expect_true(is.na(out$RATIOREF))
    expect_equal(as.character(out$RATIO), "AUCLST / CMAX")
  })

  it("labels same-group and chained ratios without treating multipliers as groups", {
    same_group <- adpp[rep(3, 3), ]
    same_group$PPANMETH <- c(
      "AUCLST TO CMAX [multiplier: 100]",
      "RACMAX (mean) TO RACMAX (mean)",
      "RACMAX (mean) TO mean(RACMAX (mean)) [multiplier: 2]"
    )
    out <- filter_ratio_rows(same_group, "caller", "other")
    expect_true(all(is.na(out$RATIOREF)))
    expect_equal(as.character(out$RATIO), c(
      "AUCLST / CMAX",
      "RACMAX (mean) / RACMAX (mean)",
      "RACMAX (mean) / mean(RACMAX (mean))"
    ))
    expect_identical(out$AVAL, same_group$AVAL)
  })

  it("prefers the reference group over the parameter pair when both are readable", {
    out <- filter_ratio_rows(adpp, "caller", "analyte")
    expect_equal(as.character(out$RATIO), "Metab-DrugA / DrugA")
  })

  it("gives every selected row a label, so none is dropped as a stray NA", {
    # RATIO is a split key and split_and_apply() drops rows with an NA there, so a
    # missing label makes the row vanish behind a warning.  Selection admits a row
    # only when one of the two parsers reads it, and either one supplies a label:
    # the reference groups, or the parameter pair for a bracket-less same-group ratio.
    mixed <- adpp[rep(which(adpp$PARAMCD != "CMAX"), 2), ]
    mixed$PPANMETH[3:4] <- "AUCLST TO CMAX"
    out <- filter_ratio_rows(mixed, "caller", "any")
    expect_equal(nrow(out), 4)
    expect_false(anyNA(out$RATIO))
    expect_true("AUCLST / CMAX" %in% as.character(out$RATIO))
  })

  it("shows the reference alone when only some reference keys reach ADPP", {
    # ROUTE has no ADPP column here, so reading TRT01A alone would render
    # "50mg / 10mg, iv" -- two sides of a "/" describing different things.
    partial <- adpp[adpp$PARAMCD == "RACMAX", ]
    partial$PPANMETH <- "CMAX TO CMAX [TRT01A: 10mg, ROUTE: iv]"
    out <- filter_ratio_rows(partial, "caller", "other")
    expect_equal(as.character(out$RATIOREF), "10mg, iv")
    expect_equal(as.character(out$RATIO), "10mg, iv")
  })

  it("names both sides when every reference key does reach ADPP", {
    both <- adpp[adpp$PARAMCD == "RACMAX", ]
    both$TRT01A <- "50mg"
    both$PPANMETH <- "CMAX TO CMAX [TRT01A: 10mg]"
    out <- filter_ratio_rows(both, "caller", "other")
    expect_equal(as.character(out$RATIO), "50mg / 10mg")
  })

  it("keeps a reference key whose ADPP column is absent from the data", {
    # PCSPEC is renamed to PPSPEC on export; if neither is present the reference
    # is still reported, only the numerator side is unknown.
    spec <- adpp[adpp$PARAMCD == "RACMAX", ]
    spec$PPANMETH <- "CMAX TO CMAX [PCSPEC: Plasma]"
    out <- filter_ratio_rows(spec, "caller", "other")
    expect_equal(as.character(out$RATIOREF), "Plasma")
    expect_equal(as.character(out$RATIO), "Plasma")
  })
})

describe("filter_ratio_rows: ratios that could not be computed", {
  # One M/P ratio with a value, one the NCA run left empty.
  adpp <- data.frame(
    PARAMCD  = c("MRCMAX", "MRAUCLST"),
    PARAM    = c("Metabolite Ratio for Max Conc", "Metabolite Ratio for AUClast"),
    PPCAT    = "Metab-DrugA",
    AVAL     = c(0.5, NA_real_),
    PPANMETH = "CMAX TO CMAX [PARAM: DrugA]",
    stringsAsFactors = FALSE
  )

  it("warns and names the parameter that came back empty", {
    expect_warning(
      filter_ratio_rows(adpp, "caller", "analyte"),
      "no value was computed for 1 of 2 ratio parameter\\(s\\).*AUClast"
    )
  })

  it("raises it as a user-facing tlg_warning, not console noise", {
    # Only `tlg_warning` conditions are surfaced as notifications by the Shiny layer.
    expect_warning(
      filter_ratio_rows(adpp, "caller", "analyte"),
      class = "tlg_warning"
    )
  })

  it("keeps the empty rows rather than silently dropping them", {
    out <- suppressWarnings(filter_ratio_rows(adpp, "caller", "analyte"))
    expect_equal(nrow(out), 2)
    expect_true(any(is.na(out$AVAL)))
  })

  it("stays quiet when every ratio has a value", {
    ok <- adpp
    ok$AVAL <- c(0.5, 0.8)
    expect_no_warning(filter_ratio_rows(ok, "caller", "analyte"))
  })

  it("checks the selected value column when AVAL is missing", {
    alternate <- transform(adpp, AVAL = NA_real_, PPSTRESN = c(0.5, 0.8))
    expect_no_warning(
      out <- filter_ratio_rows(alternate, "caller", "analyte", value_var = "PPSTRESN")
    )
    expect_identical(out$PPSTRESN, alternate$PPSTRESN)
    expect_identical(out$AVAL, alternate$AVAL)
  })

  it("warns for missing selected values even when AVAL contains values", {
    alternate <- transform(adpp, AVAL = c(0.5, 0.8), PPSTRESN = NA_real_)
    expect_warning(
      out <- filter_ratio_rows(alternate, "caller", "analyte", value_var = "PPSTRESN"),
      "no value was computed for 2 of 2 ratio parameter\\(s\\)"
    )
    expect_identical(out$PPSTRESN, alternate$PPSTRESN)
    expect_identical(out$AVAL, alternate$AVAL)
  })

  it("stays quiet when a parameter is only partly missing", {
    # A single subject with no value is normal; the warning is for a parameter
    # that produced nothing at all.
    partial <- rbind(adpp, transform(adpp[2, ], AVAL = 0.9))
    expect_no_warning(filter_ratio_rows(partial, "caller", "analyte"))
  })
})

# Issue #1430: title, subtitle and footnote resolution shared by the table TLGs.

describe(".tlg_label", {
  df <- data.frame(
    PARAM  = c("DrugA", "DrugA"),
    TRT01A = c("5 mg", "10 mg"),
    stringsAsFactors = FALSE
  )

  it("returns NULL for unset text so the caller can fall back to its own default", {
    expect_null(.tlg_label(df, NULL))
    expect_null(.tlg_label(df, ""))
  })

  it("resolves a $COL token that is constant within the split", {
    expect_equal(.tlg_label(df, "Analyte: $PARAM"), "Analyte: DrugA")
  })

  it("collapses a token that varies within the split instead of returning a vector", {
    # A vector reaching labs()/as_listing() blanks the label rather than erroring, so the
    # helper must hand back exactly one string.
    out <- .tlg_label(df, "Treatment: $TRT01A")
    expect_length(out, 1L)
    expect_equal(out, "Treatment: 5 mg, Treatment: 10 mg")
  })

  it("passes plain text through unchanged", {
    expect_equal(.tlg_label(df, "NE: Not Estimable"), "NE: Not Estimable")
  })
})

describe(".split_subtitle", {
  it("returns NULL when there are no split variables", {
    expect_null(.split_subtitle(data.frame(A = 1), character(0)))
  })

  it("uses the column label when one is present", {
    df <- data.frame(PARAM = "DrugA", stringsAsFactors = FALSE)
    attr(df$PARAM, "label") <- "Parameter"
    expect_equal(.split_subtitle(df, "PARAM"), "Parameter: $PARAM")
  })

  it("falls back to the column name rather than emitting ERR", {
    # `!PARAM` would resolve to the literal string "ERR" when the column carries no label,
    # which is what ADNCA does for PARAM/PCSPEC.
    df <- data.frame(PARAM = "DrugA", stringsAsFactors = FALSE)
    expect_equal(.split_subtitle(df, "PARAM"), "PARAM: $PARAM")
  })

  it("joins several split variables with newlines", {
    df <- data.frame(PARAM = "DrugA", PCSPEC = "SERUM", stringsAsFactors = FALSE)
    expect_equal(.split_subtitle(df, c("PARAM", "PCSPEC")), "PARAM: $PARAM\nPCSPEC: $PCSPEC")
  })
})

describe(".attach_table_labs", {
  df   <- data.frame(n = 1)
  data <- data.frame(PARAM = "DrugA", stringsAsFactors = FALSE)

  it("attaches all three labels as attributes", {
    out <- .attach_table_labs(df, data, "T", "Analyte: $PARAM", "F")
    expect_equal(attr(out, "tlg_title"), "T")
    expect_equal(attr(out, "tlg_subtitle"), "Analyte: DrugA")
    expect_equal(attr(out, "tlg_footnote"), "F")
  })

  it("leaves the table contents untouched and omits labels that are unset", {
    out <- .attach_table_labs(df, data, "T", NULL, NULL)
    expect_equal(names(out), names(df))
    expect_equal(out$n, df$n)
    expect_null(attr(out, "tlg_subtitle"))
    expect_null(attr(out, "tlg_footnote"))
  })
})

describe("sidebar label settings normalization", {
  source(file.path(system.file("shiny", package = "aNCA"), "functions", "utils-tlg.R"),
         local = TRUE)
  definitions <- list(example = list(options = list(
    title = list(type = "text"), subtitle = list(type = "text"),
    footnote = list(type = "text"), time_filter = list(type = "select")
  )))
  it("keeps blank labels and tokens verbatim", {
    labels <- list(example = list(title = "$STUDYID", subtitle = "", footnote = "!AVAL\nNote"))
    expect_identical(.normalize_tlg_labels(labels, definitions), labels)
    expect_identical(.normalize_tlg_labels(NULL, definitions), list())
  })
  it("warns and ignores malformed or unsupported values while retaining valid labels", {
    labels <- list(example = list(title = "Kept", subtitle = NA_character_,
                                  footnote = list("nested"), time_filter = "1"))
    expect_warning(actual <- .normalize_tlg_labels(labels, definitions), "invalid TLG labels")
    expect_identical(actual, list(example = list(title = "Kept")))
    expect_warning(
      actual <- .normalize_tlg_labels(list(unknown = list(title = "Wrong catalog")), definitions),
      "invalid TLG labels"
    )
    expect_length(actual, 0L)
    for (invalid in list("bad", list(list(title = "unnamed")),
                         setNames(list(list(), list()), c("example", "example")))) {
      expect_warning(actual <- .normalize_tlg_labels(invalid, definitions), "unique catalog names")
      expect_identical(actual, list())
    }
  })
})

describe("configured ratio identity across ADPP outputs", {
  check_outputs <- function(data, expected) {
    for (rows in list(data, data[rev(seq_len(nrow(data))), ])) {
      tables <- t_pkpt03_MP_col(rows)
      listings <- l_pkpl01_mp(rows)
      plots <- p_pkpg06_mp(rows)
      expect_identical(names(tables), names(listings))
      expect_identical(names(plots), names(listings))
      expect_equal(sort(unname(vapply(tables, function(x) x$Mean, numeric(1)))),
                   sort(unname(colMeans(expected))))
      expect_true(all(vapply(tables, function(x) x$n == 2, logical(1))))
      for (key in colnames(expected)) {
        page <- grep(key, names(tables), fixed = TRUE)
        expect_length(page, 1L)
        if (length(page) != 1L) next
        listing <- listings[[page]]
        plotted <- plots[[page]]$data
        subjects <- c("S1", "S2")
        listed <- as.numeric(listing[["M/P Cmax"]])
        expect_equal(listed, expected[match(listing$USUBJID, subjects), key])
        expect_equal(as.numeric(plotted$AVAL), expected[match(plotted$USUBJID, subjects), key])
      }
    }
  }

  base <- subset(mp_adpp_fixture(), PARAMCD == "RACMAX" & ATPTREF == "DOSE 1")

  it("keeps fed, fasted and custom groups separate across repeated dose records", {
    data <- rbind(
      transform(base, FEDSTATE = "Fed", PHASEID = "A", AVAL = c(0.25, 0.35)),
      transform(base, FEDSTATE = "Fasted", PHASEID = "A", AVAL = c(0.75, 0.85)),
      transform(base, FEDSTATE = "Fed", PHASEID = "B", AVAL = c(0.45, 0.55))
    )
    data <- rbind(data, data[1, ], transform(data[2, ], AVAL = NA_real_))
    attr(data, "nca_group_vars") <- c("FEDSTATE", "PHASEID")
    check_outputs(data, cbind(
      "FEDSTATE: Fed / PHASEID: A" = c(0.25, 0.35),
      "FEDSTATE: Fasted / PHASEID: A" = c(0.75, 0.85),
      "FEDSTATE: Fed / PHASEID: B" = c(0.45, 0.55)
    ))
  })

  it("preserves both comparisons in existing ADPP with a reused code", {
    other <- transform(base, PPANMETH = "CMAX TO CMIN [PARAM: DrugA]", AVAL = c(2, 3))
    check_outputs(rbind(base, other), cbind("CMAX TO CMAX" = c(0.5, 0.3), "CMAX TO CMIN" = c(2, 3)))
  })

  it("does not choose between conflicting measurements for one profile", {
    ambiguous <- rbind(base, transform(base[1, ], AVAL = 0.7))
    for (output in list(t_pkpt03_MP_col, l_pkpl01_mp, p_pkpg06_mp)) {
      expect_error(output(ambiguous), "Conflicting values")
    }
  })

  it("respects explicit splits when CSV drops the run's grouping attribute", {
    data <- rbind(transform(base, PHASEID = "A"), transform(base, PHASEID = "B", AVAL = AVAL + 1))
    attr(data, "nca_group_vars") <- "PHASEID"
    path <- tempfile(fileext = ".csv")
    write.csv(data, path, row.names = FALSE)
    rows <- read.csv(path)
    groups <- c("RATIO", "PHASEID")
    tables <- t_pkpt03_MP_col(rows, list_vars = groups)
    expect_equal(sort(unname(vapply(tables, function(d) d$Mean, numeric(1)))), c(0.4, 1.4))
    plots <- p_pkpg06_mp(rows, list_vars = groups)
    listings <- l_pkpl01_mp(rows, listgroup_vars = groups)
    for (i in seq_along(tables)) {
      values <- if (grepl("PHASEID: A", names(tables)[i])) c(0.5, 0.3) else c(1.5, 1.3)
      expect_equal(plots[[i]]$data$AVAL, values)
      expect_equal(as.numeric(listings[[i]][["M/P Cmax"]]), values)
    }
  })

  it("validates only rows included in the requested output", {
    data <- rbind(base, transform(base, PPSUMXF = "Y", AVAL = 99))
    expect_equal(as.numeric(t_pkpt03_MP_col(data)[[1]]$Mean), 0.4)
    expect_equal(p_pkpg06_mp(data)[[1]]$data$AVAL, c(0.5, 0.3))
    expect_error(l_pkpl01_mp(data), "Conflicting values")
    data <- rbind(base, transform(data, PARAM = "Other"))
    out <- l_pkpl01_mp(data, param_filter = "M/P Cmax")
    expect_equal(as.numeric(out[[1]][["M/P Cmax"]]), c(0.5, 0.3))
  })

  it("retains each treatment when custom strata pool treatments in either order", {
    data <- rbind(transform(base, PHASEID = "A"),
                  transform(base, PHASEID = "A", TRT01A = "20mg", AVAL = AVAL + 1))
    for (rows in list(data, data[4:1, ])) {
      tab <- t_pkpt03_MP_col(rows, strat_var = c("PHASEID", "PARAM"))[[1]]
      expect_equal(as.numeric(tab$n), 4)
      expect_equal(as.numeric(tab$Mean), 0.9)
      plot <- p_pkpg06_mp(rows, strat_var = "PHASEID")[[1]]
      expect_equal(sort(plot$data$AVAL), c(0.3, 0.5, 1.3, 1.5))
    }
  })

  it("recognizes exported standard route without a std_route column", {
    route <- transform(base, PPANMETH = "CMAX TO CMAX [std_route: intravascular]")
    expect_equal(as.numeric(l_pkpl04_mp(route)[[1]][["M/P Cmax"]]), c(0.5, 0.3))
  })

  it("recognizes distinct custom source parameters", {
    custom <- transform(base, PPANMETH = "Custom Peak TO Custom Trough [PARAM: DrugA]")
    expect_equal(as.numeric(t_pkpt03_MP_col(custom)[[1]]$Mean), 0.4)
  })

  it("uses declared groups to distinguish metadata from a custom source comparison", {
    data <- transform(base, source = "raw", PPANMETH = "DOSE TO LAST [source: nominal]")
    expect_error(l_pkpl04_mp(data), "no ratio parameters")
    attr(data, "nca_group_vars") <- "PHASEID"
    data$PHASEID <- "B"
    expect_error(l_pkpl04_mp(data), "no ratio parameters")
    attr(data, "nca_group_vars") <- "source"
    data$PPANMETH <- "CMAX TO CMAX [source: nominal]"
    expect_equal(as.numeric(l_pkpl04_mp(data)[[1]][["M/P Cmax"]]), c(0.5, 0.3))
  })

  it("excludes annotated prose while retaining configured treatment ratios", {
    data <- transform(base, PPANMETH = "CMAX TO CMAX [ATPTREF: DOSE 0]")
    ordinary <- transform(base, PARAM = "Cmax", PARAMCD = "CMAX", AVAL = 99,
                          PPANMETH = c("From dose TO last sample [source: nominal]",
                                       "DOSE TO LAST [source: nominal]"))
    out <- l_pkpl04_mp(rbind(data, ordinary))
    expect_length(out, 1)
    expect_equal(as.numeric(out[[1]][["M/P Cmax"]]), c(0.5, 0.3))
    expect_error(l_pkpl04_mp(ordinary), "no ratio parameters")
  })
})
