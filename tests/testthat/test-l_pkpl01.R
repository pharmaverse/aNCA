# Shared fixture: minimal ADPP-like data frame
pkpl_data <- data.frame(
  USUBJID = rep(paste0("S", 1:4), each = 2),
  TRT01A  = rep(c("10mg", "10mg", "50mg", "50mg"), each = 2),
  PARAM   = rep(c("Cmax", "AUClast"), 4),
  PARAMCD = rep(c("CMAX", "AUCLST"), 4),
  AVAL    = c(5, 20, 6, 22, 10, 40, 11, 38),
  AVALU   = rep(c("ng/mL", "ng/mL*h"), 4),
  PPCAT   = "DrugA Plasma",
  PPSPEC  = "SERUM",
  METABFL = NA_character_,
  stringsAsFactors = FALSE
)

# The parent rows plus the ratio rows that Parameter Selection > Ratios appends
# during the NCA run: one metabolite/parent family (reference on the analyte) and
# one treatment family (reference on TRT01A).
.pkpl_ratio_rows <- function(ppcat, bracket, prefix, rows = TRUE, divisor = 2) {
  # `rows` keeps the fixture honest: a ratio row exists only for the test side of
  # the comparison, never for the reference group itself.  `divisor` gives each
  # analyte its own values, so a test can tell which one a cell came from.
  src <- pkpl_data[rows, , drop = FALSE]
  transform(
    src,
    PPCAT    = ppcat,
    PARAM    = paste(prefix, src$PARAM),
    PARAMCD  = paste0(substr(prefix, 1, 2), src$PARAMCD),
    AVAL     = src$AVAL / divisor,
    AVALU    = "fraction",
    PPANMETH = paste0(src$PARAMCD, " TO ", src$PARAMCD, " [", bracket, "]")
  )
}

# The treatment family spans both analytes: a treatment ratio compares groups
# within an analyte, so the parent and the metabolite each get their own row for
# the same comparison.  A single-analyte fixture cannot show whether the two are
# kept apart.
pkpl_ratio_data <- rbind(
  transform(pkpl_data, PPANMETH = NA_character_),
  .pkpl_ratio_rows("Metab-DrugA Plasma", "PARAM: DrugA Plasma", "MRatio"),
  .pkpl_ratio_rows(
    "DrugA Plasma", "TRT01A: 10mg", "TRatio",
    rows = pkpl_data$TRT01A == "50mg"
  ),
  .pkpl_ratio_rows(
    "Metab-DrugA Plasma", "TRT01A: 10mg", "TRatio",
    rows = pkpl_data$TRT01A == "50mg", divisor = 4
  )
)

describe("l_pkpl01 (rlistings not installed)", {
  it("stops with informative error when rlistings is unavailable", {
    testthat::with_mocked_bindings(
      requireNamespace = function(pkg, quietly = FALSE) {
        if (pkg == "rlistings") FALSE else TRUE
      },
      .package = "base",
      code = {
        expect_error(l_pkpl01(pkpl_data), "Package 'rlistings' is required")
      }
    )
  })
})

describe("l_pkpl01", {
  it("returns a named list", {
    result <- l_pkpl01(pkpl_data)
    expect_type(result, "list")
    expect_true(length(result) >= 1)
  })

  it("each element is a listing_df", {
    result <- l_pkpl01(pkpl_data)
    purrr::walk(result, ~ expect_s3_class(.x, "listing_df"))
  })

  it("splits by PPCAT/PPSPEC — one entry per combination", {
    two_cats <- rbind(
      pkpl_data,
      transform(pkpl_data, PPCAT = "DrugB Plasma")
    )
    result <- l_pkpl01(two_cats)
    expect_equal(length(result), 2)
  })

  it("stops with informative error when required columns are missing", {
    bad <- pkpl_data[, setdiff(names(pkpl_data), "AVAL")]
    expect_error(l_pkpl01(bad), "missing required columns")
  })

  it("pivots PARAM to columns — each unique PARAM becomes a column", {
    result <- l_pkpl01(pkpl_data)[[1]]
    expect_true("Cmax" %in% names(result) || "AUClast" %in% names(result))
    expect_false("PARAM" %in% names(result))
  })

  it("uses custom grouping_vars", {
    result <- l_pkpl01(pkpl_data, grouping_vars = c("TRT01A"))
    expect_type(result, "list")
    purrr::walk(result, ~ expect_s3_class(.x, "listing_df"))
  })

  it("rejects conflicting values within one profile before rounding", {
    multi <- rbind(pkpl_data, transform(pkpl_data[1, ], AVAL = 5.0001))
    expect_error(l_pkpl01(multi), "Conflicting values")
  })

  it("agrees with the summary table and the box plot on which row it shows", {
    # The three outputs collapse the same repeated rows independently: the
    # listing pivots, the table dedups, the plot dedups after dropping missing
    # values.  When they disagreed, a subject appeared with a value in one, blank
    # in the second and missing from the third's n -- on identical input.
    multi <- do.call(rbind, lapply(c("S1", "S2"), function(s) {
      transform(
        pkpl_data[pkpl_data$USUBJID == s & pkpl_data$PARAM == "Cmax", ][rep(1, 3), ],
        AVAL = c(NA, 7, 7)
      )
    }))

    listed <- as.numeric(l_pkpl01(multi)[[1]][["Cmax"]])
    tabled <- t_pkpt03_col(multi, list_vars = character(0), strat_var = "PARAM")[[1]]
    plotted <- p_pkpg03_boxp(multi)[[1]]$data$AVAL

    expect_equal(listed, c(7, 7))
    expect_equal(as.integer(tabled$n), 2L)
    expect_equal(as.numeric(tabled$Mean), 7)
    expect_setequal(plotted, c(7, 7))
  })

  it("still reports NA when every row for a subject is missing", {
    all_na <- transform(
      pkpl_data[rep(1, 3), ], AVISIT = paste("Cycle", 1:3), AVAL = NA_real_
    )
    expect_equal(as.numeric(l_pkpl01(all_na)[[1]][["Cmax"]]), rep(NA_real_, 3))
  })

  it("handles multi-interval ADPP (duplicate PARAM rows per subject) without error", {
    # Simulate ADPP with two dose intervals: same USUBJID+PARAM appears twice
    dup_data <- rbind(pkpl_data, pkpl_data)
    dup_data$DOSNOA <- rep(1:2, each = nrow(pkpl_data))
    expect_no_error({
      result <- l_pkpl01(dup_data)
    })
    purrr::walk(result, ~ expect_s3_class(.x, "listing_df"))
  })
})

describe("PK listing parameter selection", {
  it("shows only selected parameters and retains subject values and units", {
    result <- l_pkpl01(pkpl_data, param_filter = "Cmax")[[1]]
    expect_equal(rlistings::listing_dispcols(result), c("TRT01A", "USUBJID", "Cmax"))
    expect_equal(as.character(result$USUBJID), paste0("S", 1:4))
    expect_equal(as.numeric(result$Cmax), c(5, 6, 10, 11))
    expect_equal(attr(result$Cmax, "label"), "Cmax (ng/mL)")
    expect_false("AUClast" %in% names(result))
  })

  it("preserves all parameters by default or with an empty selection", {
    defaults <- l_pkpl01(pkpl_data)
    expect_equal(l_pkpl01(pkpl_data, param_filter = character()), defaults)
    expect_equal(l_pkpl01(pkpl_data, param_filter = c("Cmax", "AUClast")), defaults)
    expect_setequal(rlistings::listing_dispcols(defaults[[1]]),
                    c("TRT01A", "USUBJID", "Cmax", "AUClast"))
  })

  it("selects values from the chosen parameter variable", {
    result <- l_pkpl01(pkpl_data, param_var = "PARAMCD", param_filter = "AUCLST")[[1]]
    expect_equal(rlistings::listing_dispcols(result), c("TRT01A", "USUBJID", "AUCLST"))
    expect_equal(as.numeric(result$AUCLST), c(20, 22, 40, 38))
    expect_equal(attr(result$AUCLST, "label"), "AUCLST (ng/mL*h)")
  })

  it("returns no listings for unmatched selections, including without split variables", {
    expect_equal(l_pkpl01(pkpl_data, param_filter = "missing"), list())
    expect_equal(l_pkpl01(pkpl_data, listgroup_vars = character(),
                          param_filter = "missing"), list())
  })

  it("keeps grouping when parameters differ between listing pages", {
    other <- transform(pkpl_data[pkpl_data$PARAM == "Cmax", ], PPCAT = "DrugB")
    result <- l_pkpl01(rbind(pkpl_data, other), param_filter = "AUClast")
    expect_length(result, 1)
    expect_match(names(result), "DrugA")
    expect_equal(as.numeric(result[[1]]$AUClast), c(20, 22, 40, 38))
  })

  it("passes name and code selections through both configured ratio wrappers", {
    data <- mp_adpp_fixture()
    treatment <- subset(data, !is.na(PPANMETH))
    treatment$PPANMETH <- sub("PARAM: DrugA", "ATPTREF: DOSE 1", treatment$PPANMETH)
    data <- rbind(data, treatment)
    for (fn in list(l_pkpl01_mp, l_pkpl04_mp)) {
      by_name <- fn(data, param_filter = "M/P Cmax")
      by_code <- fn(data, param_var = "PARAMCD", param_filter = "RACMAX")
      expect_length(by_name, 2)
      expect_length(by_code, 2)
      expect_equal(as.numeric(by_name[[1]][["M/P Cmax"]]), c(0.5, 0.3))
      expect_equal(as.numeric(by_code[[1]]$RACMAX), c(0.5, 0.3))
      expect_false("M/P AUClast" %in% rlistings::listing_dispcols(by_name[[1]]))
      expect_false("RAAUCLST" %in% rlistings::listing_dispcols(by_code[[1]]))
      expect_equal(fn(data, param_filter = character()), fn(data))
      expect_equal(fn(data, param_filter = "CMAX"), list())
    }
  })
})

describe("l_pkpl01_mp", {
  listings <- function(data = mp_adpp_fixture(), ...) {
    l_pkpl01_mp(data, ...)
  }

  it("lists the M/P ratio rows and names the parent in the listing key", {
    result <- listings()
    expect_length(result, 2)
    expect_true(all(grepl("RATIO: Metab-DrugA / DrugA / PPSPEC: PLASMA", names(result))))
    purrr::walk(result, ~ expect_s3_class(.x, "listing_df"))
  })

  it("shows configured values under direction-neutral ratio column headers", {
    listing <- listings()[[1]]
    expect_equal(as.numeric(listing[["M/P Cmax"]]), c(0.5, 0.3))
    expect_match(
      formatters::var_labels(listing)[["M/P Cmax"]],
      "Analyte Ratio (Test / Reference)", fixed = TRUE
    )
  })

  it("keeps both dose profiles without pooling subject values", {
    result <- listings()
    dose1 <- result[[grep("ATPTREF: DOSE 1", names(result))]]
    dose2 <- result[[grep("ATPTREF: DOSE 2", names(result))]]
    expect_equal(as.numeric(dose1[["M/P Cmax"]]), c(0.5, 0.3))
    expect_equal(as.numeric(dose2[["M/P Cmax"]]), c(0.25, 0.75))
    expect_false(any(c("Cmax", "AUClast") %in% names(dose1)))
  })

  it("keeps excluded ratios in listings while summaries use the ADPP flag", {
    data <- mp_adpp_fixture()
    data$PPSUMXF[data$USUBJID == "S1"] <- "Y"
    data$PKSUMXF <- ifelse(data$USUBJID == "S2", "Y", "")

    listed <- l_pkpl01_mp(data)
    tabled <- t_pkpt03_MP_col(data)
    plotted <- p_pkpg06_mp(data)
    dose1 <- grep("ATPTREF: DOSE 1", names(listed))
    summary <- tabled[[grep("ATPTREF: DOSE 1", names(tabled))]]
    plot_data <- plotted[[grep("ATPTREF: DOSE 1", names(plotted))]]$data

    expect_equal(as.numeric(listed[[dose1]][["M/P Cmax"]]), c(0.5, 0.3))
    expect_equal(summary$n[summary$PARAM == "M/P Cmax"], 1L)
    expect_equal(summary$Mean[summary$PARAM == "M/P Cmax"], 0.3)
    expect_equal(unique(plot_data$USUBJID), "S2")
    expect_equal(plot_data$AVAL[plot_data$PARAMCD == "RACMAX"], 0.3)
  })

  it("lists changed ADPP ratios without recalculating ordinary values", {
    data <- mp_adpp_fixture()
    selected <- !is.na(data$PPANMETH)
    data$AVAL[selected] <- data$AVAL[selected] + 2
    result <- listings(data)
    dose1 <- result[[grep("ATPTREF: DOSE 1", names(result))]]
    expect_equal(as.numeric(dose1[["M/P Cmax"]]), c(2.5, 2.3))
  })

  it("keeps shared-label dose profiles separate using DOSNOA", {
    data <- mp_same_label_fixture(dose_numbers = TRUE)
    result <- l_pkpl01_mp(data)
    expect_length(result, 2)
    dose1 <- result[[grep("DOSNOA: 1$", names(result))]]
    dose2 <- result[[grep("DOSNOA: 2$", names(result))]]
    expect_equal(as.numeric(dose1[["M/P Cmax"]]), c(NA_real_, 0.3))
    expect_equal(as.numeric(dose2[["M/P Cmax"]]), c(0.25, 0.75))
    expect_equal(as.character(dose1$USUBJID), c("S1", "S2"))
    expect_equal(as.character(dose2$USUBJID), c("S1", "S2"))
  })

  it("keeps shared-label dose profiles separate using DOSEA", {
    data <- mp_same_label_fixture(dose_numbers = FALSE)
    result <- l_pkpl01_mp(data)
    expect_length(result, 2)
    dose1 <- result[[grep("DOSEA: 10$", names(result))]]
    dose2 <- result[[grep("DOSEA: 20$", names(result))]]
    expect_equal(as.numeric(dose1[["M/P Cmax"]]), c(NA_real_, 0.3))
    expect_equal(as.numeric(dose2[["M/P Cmax"]]), c(0.25, 0.75))
    expect_equal(as.character(dose1$USUBJID), c("S1", "S2"))
    expect_equal(as.character(dose2$USUBJID), c("S1", "S2"))
  })

  it("keeps dose amounts varying only between subjects in the same comparison", {
    data <- mp_adpp_fixture()
    data$DOSEA <- ifelse(data$USUBJID == "S1", 10, 20)
    data$TRT01A <- paste0(data$DOSEA, "mg")
    result <- l_pkpl01_mp(data)
    expect_length(result, 2)
    expect_false(any(grepl("DOSEA:", names(result), fixed = TRUE)))
    dose1 <- result[[grep("ATPTREF: DOSE 1", names(result))]]
    expect_setequal(as.character(dose1$TRT01A), c("10mg", "20mg"))
    expect_equal(as.numeric(dose1[["M/P Cmax"]]), c(0.5, 0.3))
  })

  it("displays ratios whose reference analyte includes square brackets", {
    for (reference in c("[PARAM: [14C]-DrugA]", "[reference: PARAM=[14C]-DrugA]")) {
      data <- mp_adpp_fixture()
      data$PPANMETH <- sub("[PARAM: DrugA]", reference, data$PPANMETH, fixed = TRUE)
      result <- l_pkpl01_mp(data)
      expect_length(result, 2)
      expect_true(all(grepl("Metab-DrugA / [14C]-DrugA", names(result), fixed = TRUE)))
      dose1 <- result[[grep("ATPTREF: DOSE 1", names(result))]]
      expect_equal(as.numeric(dose1[["M/P Cmax"]]), c(0.5, 0.3))
    }
  })

  it("uses explicitly selected ADPP value and unit columns", {
    data <- transform(mp_adpp_fixture(), PPSTRESN = AVAL + 1)
    result <- listings(data, value_var = "PPSTRESN", unit_var = "PPSTRESU")
    dose1 <- result[[grep("ATPTREF: DOSE 1", names(result))]]
    expect_equal(as.numeric(dose1[["M/P Cmax"]]), c(1.5, 1.3))
  })

  it("errors instead of listing raw values when no ratios were configured", {
    expect_error(
      listings(subset(mp_adpp_fixture(), PPCAT == "DrugA")),
      "l_pkpl01_mp: no ratio parameters found.*Parameter Selection > Ratios"
    )
  })

  it("does not treat mean-residence-time parameters as ratios", {
    mrt <- transform(
      pkpl_data,
      PARAMCD = rep(c("MRTLST", "MRTIFO"), 4),
      PPANMETH = NA_character_
    )
    expect_error(listings(mrt), "no ratio parameters found")
  })
})

describe("l_pkpl04_mp", {
  it("keeps parameters on the same subject row when displaying parameter codes", {
    data <- subset(mp_adpp_fixture(), !is.na(PPANMETH))
    data$PPANMETH <- sub("PARAM: DrugA", "ATPTREF: DOSE 1", data$PPANMETH)
    named <- l_pkpl04_mp(data)
    coded <- l_pkpl04_mp(data, param_var = "PARAMCD")
    expect_equal(vapply(coded, nrow, integer(1)), vapply(named, nrow, integer(1)))
    expect_false("PARAM" %in% rlistings::listing_dispcols(coded[[1]]))
    codes <- unique(data$PARAMCD)
    expect_true(all(codes %in% rlistings::listing_dispcols(coded[[1]])))
    expect_false(anyNA(as.data.frame(coded[[1]])[, codes]))
  })

  it("lists treatment ratios, the complement of the M/P ones", {
    result <- l_pkpl04_mp(pkpl_ratio_data)
    expect_setequal(
      names(result),
      c(
        "RATIO: 50mg / 10mg / PPCAT: DrugA Plasma / PPSPEC: SERUM",
        "RATIO: 50mg / 10mg / PPCAT: Metab-DrugA Plasma / PPSPEC: SERUM"
      )
    )
    purrr::walk(result, ~ expect_s3_class(.x, "listing_df"))
  })

  it("keeps each analyte's treatment ratio in its own listing", {
    # "50mg / 10mg" names the groups being compared, not the analyte, so it is
    # the same label for the parent and for the metabolite.  Splitting on it
    # alone put both in one column, where pivot_wider keeps a single value per
    # subject: half the ratios were dropped and the survivors came from whichever
    # analyte happened to have a value, with nothing marking which.
    result <- l_pkpl04_mp(pkpl_ratio_data)
    parent <- result[["RATIO: 50mg / 10mg / PPCAT: DrugA Plasma / PPSPEC: SERUM"]]
    metab  <- result[["RATIO: 50mg / 10mg / PPCAT: Metab-DrugA Plasma / PPSPEC: SERUM"]]

    # Both subjects on 50mg appear in both listings, at that analyte's own values.
    expect_equal(as.character(parent[["USUBJID"]]), c("S3", "S4"))
    expect_equal(as.character(metab[["USUBJID"]]), c("S3", "S4"))
    expect_equal(as.numeric(parent[["TRatio Cmax"]]), c(10, 11) / 2)
    expect_equal(as.numeric(metab[["TRatio Cmax"]]), c(10, 11) / 4)
  })

  it("keeps both dose profiles of each configured treatment ratio", {
    data <- subset(mp_adpp_fixture(), !is.na(PPANMETH))
    data$PPANMETH <- sub("PARAM: DrugA", "TRT01A: 5mg", data$PPANMETH, fixed = TRUE)
    data$PARAM <- sub("M/P", "Treatment", data$PARAM, fixed = TRUE)
    result <- l_pkpl04_mp(data)

    expect_length(result, 2)
    dose1 <- result[[grep("ATPTREF: DOSE 1", names(result))]]
    dose2 <- result[[grep("ATPTREF: DOSE 2", names(result))]]
    expect_equal(as.numeric(dose1[["Treatment Cmax"]]), c(0.5, 0.3))
    expect_equal(as.numeric(dose2[["Treatment Cmax"]]), c(0.25, 0.75))
  })

  it("keeps shared-label treatment-ratio profiles separate using DOSNOA", {
    data <- mp_same_label_fixture(dose_numbers = TRUE)
    data$PPANMETH <- sub("PARAM: DrugA", "TRT01A: Placebo", data$PPANMETH, fixed = TRUE)
    data$PARAM <- sub("M/P", "Treatment", data$PARAM, fixed = TRUE)
    result <- l_pkpl04_mp(data)
    expect_length(result, 2)
    dose1 <- result[[grep("DOSNOA: 1$", names(result))]]
    dose2 <- result[[grep("DOSNOA: 2$", names(result))]]
    expect_equal(as.numeric(dose1[["Treatment Cmax"]]), c(NA_real_, 0.3))
    expect_equal(as.numeric(dose2[["Treatment Cmax"]]), c(0.25, 0.75))
  })

  it("keeps shared-label treatment-ratio profiles separate using DOSEA", {
    data <- mp_same_label_fixture(dose_numbers = FALSE)
    data$PPANMETH <- sub("PARAM: DrugA", "TRT01A: Placebo", data$PPANMETH, fixed = TRUE)
    data$PARAM <- sub("M/P", "Treatment", data$PARAM, fixed = TRUE)
    result <- l_pkpl04_mp(data)
    expect_length(result, 2)
    dose1 <- result[[grep("DOSEA: 10$", names(result))]]
    dose2 <- result[[grep("DOSEA: 20$", names(result))]]
    expect_equal(as.numeric(dose1[["Treatment Cmax"]]), c(NA_real_, 0.3))
    expect_equal(as.numeric(dose2[["Treatment Cmax"]]), c(0.25, 0.75))
  })

  it("excludes metabolite/parent ratios and raw parameter rows", {
    cols <- names(l_pkpl04_mp(pkpl_ratio_data)[[1]])
    expect_true(any(grepl("TRatio", cols)))
    expect_false(any(grepl("MRatio", cols)))
    expect_false(any(grepl("^Cmax|^AUClast", cols)))
  })

  it("errors when the data holds only metabolite/parent ratios", {
    mp_only <- rbind(
      transform(pkpl_data, PPANMETH = NA_character_),
      .pkpl_ratio_rows("Metab-DrugA Plasma", "PARAM: DrugA Plasma", "MRatio")
    )
    expect_error(
      l_pkpl04_mp(mp_only),
      "none are treatment ratios.*only metabolite/parent ratios were found"
    )
  })

  it("errors instead of listing raw rows when no ratios were configured", {
    expect_error(
      l_pkpl04_mp(transform(pkpl_data, PPANMETH = NA_character_)),
      "l_pkpl04_mp: no ratio parameters found"
    )
  })
})

describe("ordinary listing profile keys", {
  it("keeps internal profile keys out of explicitly selected display columns", {
    data <- subset(pkpl_data, TRT01A == "10mg")
    listing <- l_pkpl01(data, grouping_vars = "USUBJID")[[1]]
    expect_equal(rlistings::listing_dispcols(listing), c("USUBJID", "AUClast", "Cmax"))
    expect_equal(as.numeric(listing$Cmax), c(5, 6))
  })

  it("never fills dose 1 Cmax with dose 2 while retaining dose 1 AUClast", {
    data <- subset(mp_adpp_fixture(), PPCAT == "DrugA")
    data$AVAL[data$ATPTREF == "DOSE 2"] <- data$AVAL[data$ATPTREF == "DOSE 2"] * 2
    data$AVAL[1] <- NA_real_
    for (rows in list(data, data[rev(seq_len(nrow(data))), ])) {
      listing <- l_pkpl01(rows)[[1]]
      expect_equal(nrow(listing), 4L)
      expect_true("ATPTREF" %in% rlistings::listing_dispcols(listing))
      idx <- order(listing$USUBJID, listing$ATPTREF)
      expect_equal(as.numeric(listing$Cmax[idx]), c(NA, 20, 30, 60))
      expect_equal(as.numeric(listing$AUClast[idx]), c(100, 200, 300, 600))
    }
  })
})
