#' Transform Units
#'
#' This function transforms a value from an initial unit to a target unit.
#'
#' @param initial_unit A character string representing the initial unit.
#' @param target_unit A character string representing the target unit.
#' @returns A numeric value for the conversion factor from the initial to the target unit,
#' or NA if the units are not convertible.
#' @examples
#' get_conversion_factor("meter", "kilometer")
#' get_conversion_factor("sec", "min")
#' @importFrom units set_units
#' @export
get_conversion_factor <- function(initial_unit, target_unit) {
  initial_unit <- rep_len(initial_unit, max(length(initial_unit), length(target_unit)))
  target_unit <- rep_len(target_unit, length(initial_unit))

  vapply(seq_along(initial_unit), function(i) {
    tryCatch({
      conversion <- units::set_units(
        units::set_units(1, initial_unit[i], mode = "standard"),
        target_unit[i], mode = "standard"
      )
      unname(as.numeric(conversion))
    }, error = function(e) {
      if (isTRUE(paste0(initial_unit[i]) == paste0(target_unit[i]))) {
        1
      } else {
        NA_real_
      }
    })
  }, FUN.VALUE = numeric(1))
}


#' Apply default target units onto a data-derived units table
#'
#' Takes a table of desired target units (with `PPTESTCD` and `PPSTRESU`)
#' and merges it with a data-derived units table to fill in `PPORRESU` and
#' calculate `conversion_factor`. Parameters not present in the defaults
#' retain their data-derived values.
#'
#' @param default_units A data frame with at least `PPTESTCD` and `PPSTRESU` columns.
#' @param data_units A data frame with the full data-derived units table
#'   (`PPTESTCD`, `PPORRESU`, `PPSTRESU`, `conversion_factor`, and optional group columns).
#'
#' @returns A list with two elements:
#'   * `units` - The complete units table with defaults applied.
#'   * `failed` - A data frame of rows where conversion factor could not be calculated.
#'
#' @importFrom dplyr left_join mutate coalesce filter select any_of
#' @export
apply_unit_defaults <- function(default_units, data_units) {
  # Identify group columns (everything except the core unit columns)
  core_cols <- c("PPTESTCD", "PPORRESU", "PPSTRESU", "conversion_factor")
  group_cols <- setdiff(names(data_units), core_cols)

  # Join imported defaults onto data units by PPTESTCD (and any group columns present)
  join_cols <- intersect(c("PPTESTCD", group_cols), names(default_units))

  merged <- left_join(
    data_units,
    default_units %>%
      select(any_of(c(join_cols, "PPSTRESU"))) %>%
      rename(imported_PPSTRESU = PPSTRESU),
    by = join_cols
  )

  # Apply imported PPSTRESU where available, keep data default otherwise
  merged <- merged %>%
    mutate(
      PPSTRESU = coalesce(imported_PPSTRESU, PPSTRESU),
      conversion_factor = get_conversion_factor(PPORRESU, PPSTRESU)
    ) %>%
    select(-imported_PPSTRESU)

  # Identify rows where conversion failed
  failed <- merged %>% filter(is.na(conversion_factor))

  # For failed rows, revert to data defaults (PPSTRESU = PPORRESU, factor = 1)
  if (nrow(failed) > 0) {
    merged <- merged %>%
      mutate(
        PPSTRESU = ifelse(is.na(conversion_factor), PPORRESU, PPSTRESU),
        conversion_factor = ifelse(is.na(conversion_factor), 1, conversion_factor)
      )
  }

  list(units = merged, failed = failed)
}

#' Keep only units that differ from their data-derived default
#'
#' Change detection is value-based: a row is considered "changed" when its
#' target unit (`PPSTRESU`) differs from the original unit (`PPORRESU`). This
#' replaces the previous `default` flag, which only tracked edits made through
#' the Units modal and missed automatic changes such as volume simplification.
#'
#' @param units A units table with `PPORRESU` and `PPSTRESU` columns.
#'
#' @returns The subset of rows where `PPSTRESU` differs from `PPORRESU`.
#'   Rows where either unit is `NA` are excluded to avoid emitting
#'   `NA`-based entries downstream.
#' @export
changed_units <- function(units) {
  if (is.null(units) || nrow(units) == 0) {
    return(units)
  }
  keep <- !is.na(units$PPSTRESU) &
    !is.na(units$PPORRESU) &
    units$PPSTRESU != units$PPORRESU
  units[keep, , drop = FALSE]
}


#' Convert Numeric Value and Unit to ISO 8601 Duration
#'
#' The function converts a numeric value and its associated time unit into ISO 8601 duration string.
#'
#' @param value A numeric value representing the time/duration.
#' @param unit A character string representing the unit of the time/duration.
#' @returns A character string representing the duration in ISO 8601 format.
#' @details
#' It is a sensitive function that assumes that a valid time unit is given by the user.
#' That means that if other units starting with 'y', 'm', 'w', 'd', 'h', or 's' are provided,
#' it will make a naive guess that it refers to a time unit as year, month, week, day, hour, sec...
#'
#' @keywords internal
convert_to_iso8601_duration <- Vectorize(function(value, unit) {

  # NA values remain NA
  if (is.na(value)) return(NA)

  # Input validation
  if (!is.numeric(value)) {
    stop("'value' must be a numeric.")
  }
  if (is.infinite(value)) {
    value <- tolower(value)
  }
  if (!is.character(unit)) {
    stop("'unit' must be a character string.")
  }
  if (!grepl("^[ymwdhs]", tolower(unit))) {
    stop("Unsupported unit. Accepted units start with 'y', 'm', 'w', 'd', 'h', or 's'.")
  }

  # Try to standardize the unit using units::set_units
  unit <- tryCatch(
    {
      units::set_units(1, tolower(unit), mode = "standard") %>% units::deparse_unit()
    },
    error = function(e) {
      # If an error occurs, return the original unit
      unit
    }
  )

  # Construct the ISO 8601 duration
  if (unit %in% c("h", "min", "s")) {
    # Time components need a "PT" prefix
    paste0("PT", value, toupper(substr(unit, 1, 1)))
    # Period components need a "P" prefix
    # Note: Months and years are not standardized by units package
  } else {
    paste0("P", value, toupper(substr(unit, 1, 1)))
  }
})



#' Convert Volume Units to Match Concentration Denominator Units
#'
#' This function identifies rows associated with excretion samples (e.g., urine, feces, bile)
#' and adjusts the `VOLUME` and `VOLUMEU` columns so that the volume unit matches the
#' denominator unit in the corresponding concentration unit (`AVALU`).
#' This is necessary for PKNCA calculation of excretion parameters.
#'
#' It uses the \pkg{units} package to perform unit-safe conversions. If a direct conversion
#' between volume and the concentration denominator is not possible (e.g., between mass and volume),
#' a fallback conversion is attempted using a neutral density of `1 (target_unit / original_unit)`.
#' The function modifies only the `VOLUME` and `VOLUMEU` columns when necessary and leaves all
#' other data unchanged.
#'
#' @param df A data frame containing pharmacokinetic data.
#' @param avalu A character string specifying the column name for
#' concentration values (default: "AVALU").
#' @param volume A character string specifying the column name for
#' volume or mass values (default: "VOLUME").
#' @param volumeu A character string specifying the column name for
#' volume or mass units (default: "VOLUMEU").
#'  It must contain the following columns:
#'   \describe{
#'     \item{PCSPEC}{Sample type (e.g., urine, feces, bile, plasma).}
#'     \item{AVAL}{Concentration values.}
#'     \item{AVALU}{Concentration units (e.g., "ug/mL", "mg/g").}
#'     \item{VOLUME}{Volume or mass values for integration.}
#'     \item{VOLUMEU}{Units for the `VOLUME` column (e.g., "mL", "g").}
#'   }
#'
#' @returns A modified data frame with `VOLUME` and `VOLUMEU` converted (where necessary)
#'  so that multiplying `AVAL * VOLUME` results in a unit with consistent dimensionality
#'  (typically mass or moles).
#' A new column `AMOUNTU` is created to represent the product of `AVALU` and `VOLUMEU`.
#'
#' @details
#' The function:
#' \enumerate{
#'   \item Parses the denominator from `AVALU` (e.g., "ug/mL" → "mL").
#'   \item Attempts to convert the corresponding `VOLUME` to that unit.
#'   \item If direct conversion fails, assumes a neutral density of 1
#'    (i.e., `1 unit_target / unit_original`) and retries.
#'   \item Leaves units unchanged for non-excreta samples or already-valid combinations.
#' }
#'
#' The function assumes that the `AVALU` column contains concentration units
#' in the form of "x/y" (e.g., "ug/mL", "mg/g").
#' Each conversion that changes a unit is logged, and a single summary message
#' lists every distinct conversion and the groups it applies to, so the app
#' can show one summary popup instead of one notification per converted row.
#' @importFrom dplyr `%>%` mutate sym
#' @importFrom glue glue
#' @importFrom purrr pmap_chr
#' @importFrom units set_units drop_units
#' @examples
#' df <- data.frame(
#'   PCSPEC = c("urine", "feces", "plasma"),
#'   AVAL = c(100, 5, 70),
#'   AVALU = c("ug/mL", "mg/g", "ng/mL"),
#'   VOLUME = c(2, 1.5, 3),
#'   VOLUMEU = c("L", "mL", "mL"),
#'   stringsAsFactors = FALSE
#' )
#'
#' df_converted <- convert_volume_units(df)
#'
#' @export
convert_volume_units <- function(df,
                                 avalu = "AVALU",
                                 volume = "VOLUME",
                                 volumeu = "VOLUMEU") {

  required_cols <- c(avalu, volume, volumeu)
  if (!all(required_cols %in% names(df))) {
    return(df)
  }

  conversions <- list()

  for (i in seq_len(nrow(df))) {
    concu <- df[[avalu]][i]
    vol <- df[[volume]][i]
    volu <- df[[volumeu]][i]

    if (any(is.na(c(concu, vol, volu)))) next

    unit_parts <- strsplit(concu, "/")[[1]]
    if (length(unit_parts) != 2) next

    denom_unit <- trimws(unit_parts[2])

    tryCatch({
      u_vol <- set_units(vol, volu, mode = "standard")
      u_vol_new <- tryCatch(
        set_units(u_vol, denom_unit, mode = "standard"),
        error = function(e) {
          # Attempt indirect conversion via neutral density
          density_unit <- paste0(denom_unit, "/", volu)
          density <- set_units(1, density_unit, mode = "standard")
          u_vol * density
        }
      )
      df[[volume]][i] <- drop_units(u_vol_new)
      df[[volumeu]][i] <- denom_unit

      # Keep track of the conversions that changed a unit, so a single
      # summary can be shown to the user afterwards (see log_conversion_summary).
      if (denom_unit != volu) {
        conversions <- append(conversions, list(list(
          from = volu,
          to = denom_unit,
          concu = concu,
          pcspec = if ("PCSPEC" %in% names(df)) df[["PCSPEC"]][i] else NA_character_,
          usubjid = if ("USUBJID" %in% names(df)) df[["USUBJID"]][i] else NA_character_
        )))
      }

      log_conversion(i, vol, volu, u_vol_new, denom_unit, concu, verbose = TRUE)
      TRUE
    }, error = function(e) {
      warning(glue("Row {i}: Failed to convert {vol} {volu} to {denom_unit}
                         (concentration: {concu}): {e$message}"))
    })

  }

  # Show one summary of all the conversions applied, instead of one
  # notification per converted row.
  log_conversion_summary(conversions)

  df %>%
    mutate(
      AMOUNTU = pmap_chr(
        list(!!sym(avalu), !!sym(volumeu)),
        function(avalu_val, volumeu_val) {
          tryCatch({
            if (is.na(avalu_val) || is.na(volumeu_val)) return(NA_character_)
            u1 <- set_units(1, avalu_val, mode = "standard")
            u2 <- set_units(1, volumeu_val, mode = "standard")
            deparse_unit(u1 * u2)
          }, error = function(e) {
            NA_character_
          })
        }
      )
    )
}

#'Log conversions applied to dataset
#'
#' This helper function logs the conversion of volume units in a dataset.
#'
#' @param row The row number where the conversion is applied.
#' @param vol The original volume value.
#' @param volu The original volume unit.
#' @param u_vol_new The new volume value after conversion.
#' @param denom_unit The denominator unit derived from the concentration unit.
#' @param concu The concentration unit.
#' @param verbose A logical indicating whether to log the conversion (default: TRUE).
#' @returns NULL if units remained the same, or log info of the conversions that were applied
#'
#' @keywords internal
log_conversion <- function(row, vol, volu, u_vol_new, denom_unit, concu, verbose = TRUE) {
  same_units <- denom_unit == volu

  if (!verbose || same_units) return()

  msg <- sprintf(
    "Row %d: Converted volume from %.6g %s to %.6g %s (based on concentration unit denominator- AVALU = %s)",
    row, vol, volu, u_vol_new, denom_unit, concu
  )
  message(msg)
}

#' Summarise volume unit conversions applied to a dataset
#'
#' Emits a single message listing each distinct unit conversion
#' (original unit to new unit, with the concentration unit denominator)
#' and the groups it applies to (PCSPEC and USUBJID values). The Shiny
#' app shows this message as one summary popup; the per-row messages
#' from `log_conversion()` stay in the log only.
#'
#' @param conversions A list of conversions, each with `from`, `to`,
#'   `concu`, `pcspec` and `usubjid` elements (see `convert_volume_units()`).
#' @returns `NULL`, invisibly.
#'
#' @keywords internal
#' @noRd
log_conversion_summary <- function(conversions) {
  if (length(conversions) == 0) {
    return(invisible(NULL))
  }

  keys <- vapply(
    conversions,
    function(x) paste(x$from, x$to, x$concu, sep = "\r"),
    character(1)
  )
  lines <- vapply(unique(keys), function(key) {
    group <- conversions[keys == key]
    first <- group[[1]]
    pcspecs <- unique(vapply(group, function(x) x$pcspec, character(1)))
    pcspecs <- pcspecs[!is.na(pcspecs)]
    usubjids <- unique(vapply(group, function(x) x$usubjid, character(1)))
    usubjids <- usubjids[!is.na(usubjids)]
    groups <- c(
      if (length(pcspecs) > 0) {
        paste0("PCSPEC = ", paste(pcspecs, collapse = ", "))
      },
      if (length(usubjids) > 0) {
        paste0("USUBJID = ", paste(usubjids, collapse = ", "))
      }
    )
    detail <- if (length(groups) > 0) {
      paste0(" for ", paste(groups, collapse = ", "))
    } else {
      ""
    }
    sprintf(
      "Converted volume from %s to %s (based on concentration unit denominator- AVALU = %s)%s.",
      first$from, first$to, first$concu, detail
    )
  }, character(1))

  message(paste(c("Volume unit conversion summary:", lines), collapse = "\n"))
}

#' Simplify compound unit expressions
#'
#' This function takes a units object or a character string representing a unit expression
#' and returns a simplified units using the units package simplifications.
#'
#' @param x A units object, character string, or vector of either to be simplified.
#' @param as_character Logical. TRUE returns the result as a character,
#' FALSE (default) as a unit object.
#' @returns A simplified units object, or a list of units objects if input is a vector.
#' @examples
#' # Using a units object
#' u <- units::set_units(1, "L*g/mg", mode = "standard")
#' simplify_unit(u)
#'
#' # Using a character string
#' simplify_unit("(mg*L)/(mL)")
#'
#' @importFrom units units_options set_units deparse_unit drop_units
#' @export
simplify_unit <- function(x, as_character = FALSE) {

  # Handle NA input
  if (is.na(x)) {
    return(if (as_character) NA_character_ else NA_real_)
  }

  # handle special case: unitless
  if (is.character(x) && tolower(x) == "unitless") {
    if (as_character) {
      return("unitless")
    } else {
      return(set_units(1, "unitless", check_is_valid = FALSE)) # Return unitless object
    }
  }

  # If input is a units object, use its value. Otherwise, default to 1.
  value <- if (inherits(x, "units")) drop_units(x) else 1
  # If input is a units object, deparse its units.
  unit_char <- if (inherits(x, "units")) deparse_unit(x) else x

  # Temporarily set the simplify option to TRUE
  old_opt <- units_options("simplify")
  on.exit(units_options(simplify = old_opt))
  units_options(simplify = TRUE)

  tryCatch({
    # Attempt to parse and simplify
    simplified_obj <- units::set_units(value, unit_char, mode = "standard")

    if (as_character) {
      units::deparse_unit(simplified_obj)
    } else {
      simplified_obj
    }
  }, error = function(e) {
    # Log warning and return original
    warning("Unit '", unit_char, "' could not be simplified.")

    if (as_character) {
      unit_char
    } else {
      x
    }
  })
}
