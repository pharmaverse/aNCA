#' Export CDISC Data
#'
#' This function processes the results from a PKNCA and exports them into CDISC compliant datasets.
#' Attention: All parameters that do no match pptest dataframe will be lost in this pipeline!
#'
#'@details Outputs are the following:
#'  * pknca_result Output from function call `pk.nca()` (formatted)
#'  * pknca_result_raw Output from function call `pk.nca()` (needs to be merged with upper later
#'                      on but now we avoid merge conflict)
#'
#' @param res_nca Object with results of the NCA analysis. If
#'   `res_nca$result` contains a `.pp_excl` column (logical), excluded rows
#'   are merged into the `exclude` column so they appear in `PPSUMXF`/`PPSUMRSN`.
#'   If `.pp_excl_reason` (character) is also present, it populates `PPSUMRSN`.
#' @param grouping_vars Character vector of non-standard grouping variable names to include
#'   as additional columns in ADNCA, ADPP, and PP outputs. Defaults to `character(0)`.
#' @param flag_rules Character vector of flag rule exclusion messages applied during NCA
#'   (e.g., `c("R2ADJ < 0.8", "AUCPEO > 20")`). Each entry generates a CRITy/CRITyFL
#'   column pair in ADPP, plus PPSUMXF and PPSUMRSN columns. Defaults to `NULL` (no flags).
#'
#' @returns A list with two data frames:
#' \describe{
#' \item{pp}{A data frame containing the PP (Pharmacokinetic Parameters) domain data.}
#' \item{adpp}{A data frame containing the ADPP (Analysis Dataset for Pharmacokinetic Parameters)
#'            domain data.}
#' }
#'
#'
#' @import dplyr
#' @importFrom formatters `var_labels<-`
#' @export
export_cdisc <- function(res_nca, grouping_vars = character(0), flag_rules = NULL) {
  # Define the CDISC columns we need and its rules using the metadata_nca_variables object
  CDISC_COLS <- metadata_nca_variables %>%
    filter(Dataset %in% c("ADNCA", "ADPP", "PP")) %>%
    arrange(Order) %>%
    split(.[["Dataset"]])

  # Only select from results the requested parameters by the user
  res_nca_req <- res_nca

  # Define group columns in the data
  group_conc_cols <- unique(unlist(res_nca$data$conc$columns$groups))
  group_dose_cols <- unique(unlist(res_nca$data$dose$columns$groups))
  group_diff_cols <- setdiff(group_conc_cols, group_dose_cols)
  concu_col <- res_nca$data$conc$columns$concu
  route_col <- res_nca$data$dose$columns$route
  duration_col <- res_nca$data$dose$columns$duration
  conc_group_sp_cols <- res_nca$data$conc$columns$groups$group_analyte %>%
    append(
      setdiff(
        unname(unlist(res_nca$data$conc$columns$groups)),
        unname(unlist(res_nca$data$dose$columns$groups))
      )
    ) %>%
    unique()

  conc_nca_excl_col <- res_nca$data$conc$columns$exclude
  conc_timeu_col <- res_nca$data$conc$columns$timeu[[1]]
  conc_time_col <- res_nca$data$conc$columns$time[[1]]
  dose_time_col <- res_nca$data$dose$columns$time[[1]]
  to_match_res_cols <- c(
    group_vars(res_nca$data$conc),
    unname(unlist(res_nca$data$options["keep_interval_cols"]))
  )

  dose_info <- res_nca$data$dose$data %>%
    # Select only the columns that are used in the NCA results
    select(
      any_of(c(
        # Variables defined for the dose information
        to_match_res_cols, dose_time_col,  route_col, duration_col, conc_timeu_col,
        # Raw variables that can be directly used in PP or ADPP if present
        CDISC_COLS$PP$Variable, CDISC_COLS$ADPP$Variable,
        # Dose amount/unit — not in ADPP CDISC metadata but needed for dose-proportionality TLGs
        "DOSEA", "DOSEU",
        # Variables that can be used to guess other missing variables
        "PCRFTDTM", "PCRFTDTC", "PCTPTREF", "VISIT", "ATPTREF", "EXFAST",
        "PCFAST", "FEDSTATE", "EPOCH"
      ))
    ) %>%
    select(-any_of(conc_group_sp_cols)) %>%
    distinct()

  conc_info <- res_nca$data$conc$data %>%
    select(
      any_of(c(
        to_match_res_cols, conc_timeu_col, conc_time_col,
        # Variables that can be used to guess other missing variables
        "PCRFTDTM", "PCRFTDTC", "PCTPTREF", "VISIT", "ATPTREF", "EXFAST",
        "PCFAST", "FEDSTATE", "EPOCH"
      ))
    ) %>%
    distinct() %>%
    # Select the first record as dose record information
    arrange(.[[conc_time_col]]) %>%
    select(-!!sym(conc_time_col)) %>%
    group_by(!!!syms(intersect(to_match_res_cols, names(.)))) %>%
    slice(1) %>%
    ungroup()

  cdisc_info <- res_nca_req$result  %>%
    left_join(conc_info,
              by = intersect(names(.), names(conc_info)),
              suffix = c("", ".y")) %>%
    left_join(dose_info,
              by = intersect(to_match_res_cols, names(dose_info)),
              suffix = c("", ".z")) %>%
    group_by(
      across(any_of(c(
        group_conc_cols, "start", "end", "PPTESTCD", "type_interval"
      )))
    ) %>%
    arrange(!!!syms(c(group_dose_cols, "start", "end", group_diff_cols, "PPTESTCD"))) %>%

    # Name parameters according to CDISC standards
    mutate(
      PPTESTCD = translate_terms(PPTESTCD, "PKNCA", "PPTESTCD"),
      PPTEST = translate_terms(PPTESTCD, "PPTESTCD", "PPTEST")
    ) %>%

    # Parameters whose metadata defines PPANMETH (e.g. dose-aware AUCint)
    # get their PPTESTCD consolidated to the base form (strip lowercase
    # suffix) and PPANMETH populated from the metadata.
    .apply_metadata_ppanmeth() %>%

    # Parameters with a one-to-many mapping in PKNCA / CDISC
    mutate(
      # Column for one-to-many criteria
      is.iv = !!sym(route_col) == "intravascular",
      is.iv.bolus = is.iv & !!sym(duration_col) == 0,

      # Parameters affected
      is.cl.parameter = grepl("CL(LST|O|P|ALL)", PPTESTCD),
      is.mrt.parameter = grepl("MRT(LST|IFO|IFP)", PPTESTCD),
      is.vz.parameter = grepl("VZ(O|P)", PPTESTCD),

      PPTEST = case_when(
        # cl, vz
        (is.cl.parameter | is.vz.parameter) & !is.iv ~ paste0(PPTEST, " by F"),

        # mrt
        is.mrt.parameter & is.iv.bolus ~ gsub("(MRT )(.*)", "\\1IV Bolus \\2", PPTEST),
        is.mrt.parameter & is.iv ~ gsub("(MRT )(.*)", "\\1IV Cont Inf \\2", PPTEST),
        is.mrt.parameter & !is.iv ~ gsub("(MRT )(.*)", "\\1Extravasc \\2", PPTEST),

        # others
        TRUE ~ PPTEST
      ),
      PPTESTCD = case_when(
        # cl, vz
        (is.cl.parameter | is.vz.parameter) & !is.iv ~ gsub("(CL|VZ)(.*)", "\\1F\\2", PPTESTCD),

        # mrt
        is.mrt.parameter & is.iv.bolus ~ gsub("(MRT)(LST|IFO|IFP)", "\\1IB\\2", PPTESTCD),
        is.mrt.parameter & is.iv ~ gsub("(MRT)(LST|IFO|IFP)", "\\1IC\\2", PPTESTCD),
        is.mrt.parameter & !is.iv ~ gsub("(MRT)(LST|IFO|IFP)", "\\1EV\\2", PPTESTCD),

        # others
        TRUE ~ PPTESTCD
      )
    ) %>%

    ungroup() %>%
    #  Recode PPTESTCD PKNCA names to CDISC abbreviations
    add_derived_pp_vars(
      conc_timeu_col = conc_timeu_col,
      conc_group_sp_cols = conc_group_sp_cols,
      dose_time_col = dose_time_col
    ) %>%
    # Map PPTEST CDISC descriptions using PPTESTCD CDISC names
    group_by(USUBJID)  %>%
    mutate(PPSEQ = row_number())  %>%
    ungroup() %>%

    # Select only columns needed for PP, ADPP, ADNCA
    # Keep "exclude" and manual exclusion markers for ADPP flag derivation
    select(any_of(c(
      metadata_nca_variables[["Variable"]], "exclude", grouping_vars,
      ".pp_excl", ".pp_excl_reason"
    ))) %>%
    # Make character expected columns NA_character_ if missing
    mutate(
      across(
        .cols = setdiff(
          metadata_nca_variables %>%
            filter(Core == "Exp" & (Type == "Char" | Type == "text")) %>%
            pull(Variable),
          names(.)
        ),
        .fns = ~ NA_character_,
        .names = "{.col}"
      )
    ) %>%
    # Make numeric expected columns NA if missing
    mutate(
      across(
        .cols = setdiff(
          metadata_nca_variables %>%
            filter(Core == "Exp" & (Type != "Char" & Type != "text")) %>%
            pull(Variable),
          names(.)
        ),
        .fns = ~ NA,
        .names = "{.col}"
      )
    ) %>%
    # Adjust class and length to the standards
    adjust_class_and_length(metadata_nca_variables)

  # Add labels to the columns (skip internal columns not in metadata)
  labels_map <- metadata_nca_variables %>%
    filter(!duplicated(Variable)) %>%
    pull(Label, Variable)
  known_cols <- intersect(names(cdisc_info), names(labels_map))
  var_labels(cdisc_info)[known_cols] <- labels_map[known_cols]

  # select pp columns
  pp <- cdisc_info %>%
    select(any_of(c(CDISC_COLS$PP$Variable, "PPFAST"))) %>%
    # Deselect permitted columns with only NAs
    select(
      -which(
        names(.) %in% CDISC_COLS$PP$Variable[CDISC_COLS$PP$Core == "Perm"] &
          sapply(., function(x) all(is.na(x))) &
          !names(.) %in% c("EPOCH") # here are exceptions not justified by CDISC
      )
    )

  adpp <- cdisc_info %>%
    select(any_of(c(
      CDISC_COLS$ADPP$Variable, "exclude", grouping_vars,
      ".pp_excl", ".pp_excl_reason",
      "DOSEA", "DOSEU"
    ))) %>%
    # Deselect permitted columns with only NAs
    select(
      -which(
        names(.) %in% CDISC_COLS$ADPP$Variable[CDISC_COLS$ADPP$Core == "Perm"] &
          sapply(., function(x) all(is.na(x))) &
          !names(.) %in% c("EPOCH") # here are exceptions not justified by CDISC
      )
    ) %>%
    # Merge manual exclusions (.pp_excl) into the exclude column
    # so .add_crit_flags() picks them up for PPSUMXF/PPSUMRSN
    .merge_manual_exclusions() %>%
    # Add CRITy/CRITyFL flags and PPSUMXF/PPSUMRSN based on flag rules
    .add_crit_flags(flag_rules) %>%
    select(-any_of(c("exclude", ".pp_excl", ".pp_excl_reason"))) %>%
    # Apply labels to columns added by .add_crit_flags()
    {
      adpp_df <- . # nolint: object_name_linter
      new_cols <- intersect(names(adpp_df), names(labels_map))
      needs_label <- function(col) is.null(attr(adpp_df[[col]], "label"))
      unlabeled <- new_cols[vapply(new_cols, needs_label, logical(1))]
      if (length(unlabeled) > 0) {
        var_labels(adpp_df)[unlabeled] <- labels_map[unlabeled]
      }
      adpp_df
    }

  adnca <- res_nca$data$conc$data %>%
    left_join(dose_info,
              by = intersect(names(res_nca$data$conc$data), names(dose_info)),
              suffix = c("", ".y")) %>%
    mutate(
      PARAMCD = if ("PARAMCD" %in% names(.)) {
        PARAMCD
      } else if ("PCTESTCD" %in% names(.)) {
        PCTESTCD
      } else {
        NA_character_
      },
      PKSUMXF = {
        flag <- if ("PKSUMXF" %in% names(.)) {
          PKSUMXF
        } else {
          rep("", nrow(.))
        }
        if ("is.excluded.hl" %in% names(.)) {
          flag <- ifelse(is.excluded.hl, "Y", flag)
        }
        flag
      },
      PKSUMXFN = ifelse(PKSUMXF == "Y", 1L, NA_integer_),
      PKSUM1RS = .derive_pksum1rs(., PKSUMXF),
      SUBJID = get_subjid(.),
      ATPT = if ("ATPT" %in% names(.)) {
        ATPT
      } else if ("PCTPT" %in% names(.)) {
        PCTPT
      } else {
        NA_character_
      },
      ATPTN = if ("ATPTN" %in% names(.)) {
        ATPTN
      } else if ("PCTPTNUM" %in% names(.)) {
        PCTPTNUM
      } else {
        NA
      },
      ATPTREF = if ("ATPTREF" %in% names(.)) {
        ATPTREF
      } else if ("PCTPTREF" %in% names(.)) {
        PCTPTREF
      } else {
        NA_character_
      },
      PCSTRESU = if (!is.null(concu_col)) {
        .[[concu_col]]
      } else {
        NA_character_
      },
      PCRFTDTM = if ("PCRFTDTM" %in% names(.)) {
        as.POSIXct(strptime(PCRFTDTM, format = "%d-%m-%Y %H:%M"))
      } else {
        NA
      }
    ) %>%

    # Order columns using a standard, and then put the rest of the columns
    select(any_of(c(CDISC_COLS$ADNCA$Variable, conc_nca_excl_col, grouping_vars))) %>%

    # Create NCA exclusion flags using the PKNCA exclude column
    .create_nca_excl_columns(conc_nca_excl_col) %>%

    # Adjust class and length to the standards
    adjust_class_and_length(metadata_nca_variables) %>%

    # Add the missing labels
    apply_labels()

  # Keep the run's grouping keys available to TLGs without adding dataset columns.
  groups <- .ratio_key_column(union(to_match_res_cols, grouping_vars))
  attr(adpp, "nca_group_vars") <- intersect(groups, names(adpp))
  list(pp = pp, adpp = adpp, adnca = adnca)
}

#' Function to identify the common prefix in a character vector.
#' @details
#' Checks the common prefix for all provided strings. If no
#' common prefix is detected, returns empty string.
#'get
#' @param strings Character vector with strings to check.
#' @returns A character string with common prefix.
#'
#' @examples
#' find_common_prefix(c("abc-100", "abc-102", "abc-103")) # "abc-10"
#' @noRd
#' @keywords internal
find_common_prefix <- function(strings) {
  # Get the strings with the greatest prefix mismatch
  letters <- sort(strings) %>%
    .[c(1, length(.))] %>%
    # For the comparison make all have same number of letters
    sapply(\(x) substr(x, 0, min(nchar(.)))) %>%
    strsplit("")

  mismatch <- letters[[1]] != letters[[2]]

  substr(strings[[1]], 0, which(mismatch)[1] - 1)
}

#' Helper function to extract SUBJID from data
#'
#' This function extracts the `SUBJID` from the provided dataset. If `SUBJID` is not available,
#' it attempts to derive it from `USUBJID` by removing the `STUDYID` prefix or the common prefix
#' shared by all `USUBJID` values.
#'
#' @details
#' The function first checks if `SUBJID` exists in the dataset. If not, it derives `SUBJID` from
#' `USUBJID` by:
#' \itemize{
#'   \item Removing the `STUDYID` prefix if it exists.
#'   \item Removing the longest common prefix shared by all `USUBJID` values.
#' }
#' If neither `SUBJID` nor `USUBJID` is available, the function returns `NA`.
#'
#' @param data A data frame containing `SUBJID`, `USUBJID`, and optionally `STUDYID`.
#'
#' @returns A vector of `SUBJID` values.
#'
#' @examples
#' data <- data.frame(
#'   STUDYID = c("STUDY1", "STUDY1"),
#'   USUBJID = c("STUDY1-001", "STUDY1-002")
#' )
#' get_subjid(data)
#'
#' @noRd
#' @keywords internal

#' Derive PKSUM1RS (exclusion reason) for ADNCA rows
#'
#' Combines general exclusion reasons (stored in PKSUM1RS by
#' `add_exclusion_reasons()`) with half-life point exclusion reasons.
#' Returns empty string for non-excluded rows.
#'
#' @param data The ADNCA data frame being built.
#' @param pksumxf Character vector of PKSUMXF values.
#' @returns Character vector of exclusion reasons.
#' @keywords internal
#' @noRd
.derive_pksum1rs <- function(data, pksumxf) {
  reason <- if ("PKSUM1RS" %in% names(data)) {
    data$PKSUM1RS
  } else {
    rep("", nrow(data))
  }
  # Append half-life exclusion reason when applicable
  if ("is.excluded.hl" %in% names(data)) {
    hl_rows <- !is.na(data$is.excluded.hl) & data$is.excluded.hl
    reason[hl_rows] <- ifelse(
      reason[hl_rows] == "",
      "Half-life point exclusion",
      paste0(reason[hl_rows], "; Half-life point exclusion")
    )
  }
  ifelse(pksumxf == "Y", reason, "")
}

get_subjid <- function(data) {
  if ("SUBJID" %in% names(data)) {
    data$SUBJID
  } else if ("USUBJID" %in% names(data)) {
    if ("STUDYID" %in% names(data)) {
      mapply(
        function(sid, uid) sub(paste0(sid, "\\W?"), "", uid),
        as.character(data$STUDYID),
        as.character(data$USUBJID),
        USE.NAMES = FALSE
      )
    } else {
      gsub(find_common_prefix(data$USUBJID), "", data$USUBJID)
    }
  } else {
    NA
  }
}

# Helper: add derived CDISC variables based on PKNCA terms
add_derived_pp_vars <- function(df, conc_group_sp_cols, conc_timeu_col, dose_time_col) {
  df %>%
    mutate(
      DOMAIN = "PP",
      # Group ID
      PPGRPID = {
        if ("ATPTREF" %in% names(.)) {
          paste(!!!syms(c(conc_group_sp_cols, "ATPTREF")), sep = "-")
        } else {
          paste(!!!syms(c(conc_group_sp_cols)), sep = "-")
        }
      },
      # Parameter Category
      PPCAT = PARAM,
      PPSCAT = "NON-COMPARTMENTAL",
      PPSPEC = if ("PCSPEC" %in% names(.)) PCSPEC else NA_character_,
      # Specific ID variables
      PPSPID = if ("STUDYID" %in% names(.)) {
        paste0("/F:EDT-", STUDYID, "_PKPARAM_aNCA")
      } else {
        NA_character_
      },
      SUBJID = get_subjid(.),
      # Parameter Variables
      PPORRES = as.character(round(as.numeric(PPORRES), 12)),
      PPSTRESN = round(as.numeric(PPSTRES), 12),
      PPSTRESC = as.character(format(PPSTRESN, scientific = FALSE, trim = TRUE)),
      # SD0027: Units should be NA if there is no value
      PPORRESU = ifelse(is.na(PPORRES), NA_character_, PPORRESU),
      PPSTRESU = ifelse(is.na(PPSTRES), NA_character_, PPSTRESU),
      # Status and Reason for Exclusion
      PPSTAT = ifelse(is.na(PPSTRES), "NOT DONE",  ""),
      PPREASND = case_when(
        !is.na(exclude) & is.na(PPSTRES) ~ exclude,
        is.na(PPSTRES) ~ "NOT DERIVED",
        TRUE ~ ""
      ),
      PPREASND = substr(PPREASND, 0, 200),
      # Datetime
      PPRFTDTC = {
        if ("PCRFTDTC" %in% names(.)) {
          .format_to_dtc(.[["PCRFTDTC"]])
        } else if ("PCRFTDTM" %in% names(.)) {
          .format_to_dtc(.[["PCRFTDTM"]])
        } else {
          NA_character_
        }
      },
      PPTPTREF = if ("PCTPTREF" %in% names(.)) {
        PCTPTREF
      } else {
        NA_character_
      },
      EPOCH = if ("EPOCH" %in% names(.)) {
        EPOCH
      } else {
        NA_character_
      },
      # TODO start and end intervals in case of partial aucs -> see oak file in templates
      PPSTINT = ifelse(
        grepl("INT", PPTESTCD),
        convert_to_iso8601_duration(start - .[[dose_time_col]], .[[conc_timeu_col]]),
        NA_character_
      ),
      PPENINT = ifelse(
        grepl("INT", PPTESTCD),
        convert_to_iso8601_duration(end - .[[dose_time_col]], .[[conc_timeu_col]]),
        NA_character_
      ),
      PPFAST = {
        if ("EXFAST" %in% names(.)) {
          EXFAST
        } else if ("PCFAST" %in% names(.)) {
          PCFAST
        } else if ("FEDSTATE" %in% names(.)) {
          FEDSTATE
        } else {
          NULL
        }
      },
      # ADPP Specific
      AVAL = PPSTRESN,
      AVALC = PPSTRESC,
      AVALU = PPSTRESU,
      PARAMCD = PPTESTCD,
      PARAM = PPTEST
    )
}

# Helper function to format date columns
.format_to_dtc <- function(dt) {
  dtc_vectors <- c(
    "%Y-%m-%dT%H:%M:%S",
    "%Y-%m-%dT%H:%M",
    "%Y-%m-%d %H:%M:%S",
    "%Y-%m-%d %H:%M"
  ) %>%
    lapply(\(format) strptime(dt, format = format))

  dtc_vectors_nas <- sapply(dtc_vectors, function(x) sum(is.na(x)))
  dtc_vectors[[which.min(dtc_vectors_nas)]] %>%
    format("%Y-%m-%dT%H:%M:%S")
}

##' Create NCA exclusion flag columns from a semicolon-separated reason column
##'
##' This internal helper parses a character column that may contain one or more
##' semicolon-separated exclusion reasons and expands it into CDISC-style
##' `NCA<n>XRS` (reason text) and `NCA<n>XRSN` (numeric flag) columns. It also
##' creates `NCAXFL`/`NCAXFN` summary flags and removes the original exclusion
##' column.
##'
##' @param data A data.frame containing the exclusion column.
##' @param nca_excl_colname Character name of the column in `data` that holds
##'   semicolon-separated exclusion reasons.
##' @returns The input `data` with new `NCA<n>XRS`, `NCA<n>XRSN`, `NCAXFL`, and
##'   `NCAXFN` columns added; the original exclusion column is removed.
##' @noRd
##' @keywords internal
.create_nca_excl_columns <- function(data, nca_excl_colname) {

  # Split the elements based on `;` and store them in a list
  split_reasons <- strsplit(data[[nca_excl_colname]], "; ")
  reasons <- unique(na.omit(unlist(split_reasons)))

  # Create new columns NCAnXR for the range 1:max_elements
  for (i in seq_along(reasons)) {
    fl_col <- paste0("NCA", i, "XRS")
    data[[fl_col]] <- sapply(split_reasons, function(x) ifelse(reasons[i] %in% x, reasons[i], ""))
    attr(data[[fl_col]], "label") <- paste0("Reason ", i, " for PK NCA Exclusion")

    fln_col <- paste0("NCA", i, "XRSN")
    data[[fln_col]] <- sapply(split_reasons, function(x) ifelse(reasons[i] %in% x, 1, NA_integer_))
    attr(data[[fln_col]], "label") <- paste0("Reason for PK NCA Exclusion of ", i, " (N)")
  }

  # Create NCAXFL, NCAXFN columns based on whether there is any exclusion reason
  is_included <- is.na(data[[nca_excl_colname]]) | data[[nca_excl_colname]] == ""
  if (any(!is_included)) {
    data$NCAXFL <- ifelse(is_included, "", "Y")
    attr(data$NCAXFL, "label") <- "NCA Exclusion Flag"
    data$NCAXFN <- ifelse(is_included, NA_integer_, 1)
    attr(data$NCAXFN, "label") <- "NCA Exclusion Number"
  }

  # Remove the original exclusion column and return the output
  data %>%
    select(-!!sym(nca_excl_colname))
}

#' Invert comparison operator in a flag rule message
#'
#' Flag rules describe the violation condition (e.g. "R2ADJ < 0.7").
#' CRITy should show the acceptance criterion, so the operator is inverted
#' (e.g. "R2ADJ >= 0.7").
#'
#' @param msg A single flag rule string like "R2ADJ < 0.7".
#' @returns The string with the comparison operator inverted.
#' @noRd
#' @keywords internal
.invert_criterion_operator <- function(msg) {
  # Order matters: match two-char operators before single-char ones
  operators <- c(">=" = "<", "<=" = ">", ">" = "<=", "<" = ">=")
  for (op in names(operators)) {
    pattern <- paste0(" ", op, " ")
    if (grepl(pattern, msg, fixed = TRUE)) {
      return(sub(pattern, paste0(" ", operators[[op]], " "), msg, fixed = TRUE))
    }
  }
  msg
}

#' Add CRITy/CRITyFL and PPSUMXF/PPSUMRSN columns to ADPP
#'
#' For each flag rule message, creates a CRITy column (acceptance criterion
#' with inverted operator) and CRITyFL column ("Y" if criterion satisfied,
#' "" if violated) by grepping the `exclude` column. PPSUMXF is "Y" when the
#' record is excluded from summaries, empty when included.
#'
#' @param data A data.frame with an `exclude` column from PKNCA results.
#' @param flag_rules Character vector of exclusion messages applied during NCA
#'   (e.g., `c("R2ADJ < 0.8", "AUCPEO > 20")`). If `NULL` or empty, returns
#'   data unchanged.
#' @returns The input data with CRITy, CRITyFL, PPSUMXF, and PPSUMRSN columns added.
#' @noRd
#' @keywords internal
.add_crit_flags <- function(data, flag_rules) {
  exclude_vals <- data[["exclude"]]
  # Treat NA as no exclusion
  exclude_vals[is.na(exclude_vals)] <- ""

  # Add CRITy/CRITyFL columns for each flag rule
  # CRITy = acceptance criterion (operator inverted from violation rule)
  # CRITyFL = "Y" when criterion is satisfied, "" when violated
  if (!is.null(flag_rules) && length(flag_rules) > 0) {
    for (i in seq_along(flag_rules)) {
      rule_msg <- flag_rules[i]
      crit_col <- paste0("CRIT", i)
      critfl_col <- paste0("CRIT", i, "FL")

      # CRITy: acceptance criterion (inverted operator)
      data[[crit_col]] <- .invert_criterion_operator(rule_msg)

      # Split on "; " (PKNCA separator) and do exact element matching to avoid
      # substring false positives (e.g. "R2 < 0.7" matching inside "R2ADJ < 0.7")
      is_violated <- vapply(strsplit(exclude_vals, "; ", fixed = TRUE), function(parts) {
        rule_msg %in% parts
      }, logical(1))
      data[[critfl_col]] <- ifelse(is_violated, "", "Y")
    }
  }

  # PPSUMXF/PPSUMRSN: derived from whether exclude is populated
  # (covers both flag-rule and manual exclusions)
  ppsum <- .derive_ppsum_flags(exclude_vals)
  data[["PPSUMXF"]] <- ppsum$PPSUMXF
  data[["PPSUMRSN"]] <- ppsum$PPSUMRSN

  data
}

#' Derive PPSUMXF and PPSUMRSN from an exclude-values vector
#'
#' Single source of truth for the PPSUMXF/PPSUMRSN derivation used by both
#' the CDISC export pipeline and the parameter exclusions UI preview.
#'
#' @param exclude_vals Character vector where non-empty entries indicate exclusion.
#'   NA values are treated as no exclusion.
#' @param max_reason_len Maximum character length for PPSUMRSN. Values exceeding
#'   this are truncated with a trailing ellipsis. Default 200 (from ADPP metadata).
#' @returns A list with `PPSUMXF` (character) and `PPSUMRSN` (character).
#' @noRd
#' @keywords internal
.derive_ppsum_flags <- function(exclude_vals, max_reason_len = 200L) {
  exclude_vals[is.na(exclude_vals)] <- ""
  has_exclusions <- exclude_vals != ""
  # Truncate long reasons to respect ADPP field length
  too_long <- nchar(exclude_vals) > max_reason_len
  if (any(too_long)) {
    exclude_vals[too_long] <- paste0(
      substr(exclude_vals[too_long], 1, max_reason_len - 3), "..."
    )
  }
  list(
    PPSUMXF = ifelse(has_exclusions, "Y", ""),
    PPSUMRSN = exclude_vals
  )
}

#' Merge manual parameter exclusions into the exclude column
#'
#' If `.pp_excl` (logical) and `.pp_excl_reason` (character) columns are present,
#' appends the manual exclusion reason to the `exclude` column so that
#' `.add_crit_flags()` picks them up for PPSUMXF/PPSUMRSN.
#'
#' @param data A data.frame with optional `.pp_excl` and `.pp_excl_reason` columns.
#' @returns The input data with manual exclusions merged into `exclude`.
#' @noRd
#' @keywords internal
.merge_manual_exclusions <- function(data) {
  if (!".pp_excl" %in% names(data)) return(data)

  excl_flag <- data[[".pp_excl"]]
  excl_reason <- if (".pp_excl_reason" %in% names(data)) {
    data[[".pp_excl_reason"]]
  } else {
    rep(NA_character_, nrow(data))
  }

  # Ensure exclude column exists
  if (!"exclude" %in% names(data)) {
    data[["exclude"]] <- NA_character_
  }

  # Append manual exclusion reason to exclude for flagged rows
  for (i in which(excl_flag)) {
    reason <- excl_reason[i]
    if (is.na(reason) || reason == "") reason <- "Manual exclusion"
    existing <- data[["exclude"]][i]
    data[["exclude"]][i] <- if (is.na(existing) || existing == "") {
      reason
    } else {
      paste(existing, reason, sep = "; ")
    }
  }

  data
}

#' Apply PPANMETH from parameter metadata during CDISC export
#'
#' Parameters whose metadata row has a non-empty PPANMETH column (e.g.
#' dose-aware AUCint variants) get their PPTESTCD consolidated to the
#' base form by stripping the trailing lowercase suffix, and PPANMETH
#' is populated from the metadata. If PPANMETH already has a value
#' (e.g. from ratio calculations), the metadata value is prepended.
#'
#' @param df Data frame with at least a PPTESTCD column.
#' @returns The data frame with PPANMETH set and PPTESTCDs consolidated.
#' @keywords internal
#' @noRd
.apply_metadata_ppanmeth <- function(df) {
  # Build lookup from metadata: PPTESTCD -> PPANMETH (only non-empty)
  ppanmeth_lookup <- metadata_nca_parameters[
    nzchar(metadata_nca_parameters$PPANMETH) &
      !is.na(metadata_nca_parameters$PPANMETH),
    c("PPTESTCD", "PPANMETH")
  ]
  if (nrow(ppanmeth_lookup) == 0) return(df)

  has_method <- df$PPTESTCD %in% ppanmeth_lookup$PPTESTCD
  if (!any(has_method)) return(df)

  if (!"PPANMETH" %in% names(df)) df$PPANMETH <- NA_character_

  # Look up the method for each matching row
  method_vals <- ppanmeth_lookup$PPANMETH[
    match(df$PPTESTCD[has_method], ppanmeth_lookup$PPTESTCD)
  ]

  # Prepend to existing PPANMETH if already populated
  existing <- df$PPANMETH[has_method]
  df$PPANMETH[has_method] <- ifelse(
    is.na(existing) | existing == "",
    method_vals,
    paste(method_vals, existing, sep = "; ")
  )

  # Derive CDISC PPTESTCD by stripping trailing lowercase suffix
  df$PPTESTCD[has_method] <- gsub("[a-z]+$", "", df$PPTESTCD[has_method])
  df$PPTEST[has_method] <- translate_terms(
    df$PPTESTCD[has_method], "PPTESTCD", "PPTEST"
  )

  df
}
