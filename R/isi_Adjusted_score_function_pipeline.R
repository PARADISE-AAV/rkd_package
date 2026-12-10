# =============================================================================
# ISI (Immunosuppression / Treatment Intensity Score) pipeline
# R translation of ISI_score_base__RIV_MC__2_.ipynb
#
# Requires: dplyr, tidyr, purrr, rlang, stringr
# =============================================================================

# for na.locf() forward-fill

# -----------------------------------------------------------------------------
# 1. GENERIC HELPERS
# -----------------------------------------------------------------------------

#' @title sigmoid curve
#' @description Logistic decay curve used for every "sigmoid" ITIS component
#' @param x data
#' @param A max of ISI
#' @param n time when the drug have no effect
#' @param d time when the drug is at mid effect
#' 
sigmoid_curve <- function(x, A, n, d) {
  A / (1 + exp(n * (x - d)))
}

#' @title build_sigmoid_params
#' @description Build calculate_A / calculate_d / calculate_n closures from the two
#' anchor points (dose1 -> A1/d1, dose2 -> A2/d2) plus the two "vanish day"
#' anchors, exactly mirroring the notebook's linear-interpolation blocks.
#' @param A1 the max of ISI score with the min dose
#' @param A2  the max of ISI score with the max dose
#' @param dose1 min dose
#' @param dose2 max dose
#' @param d1 the days after which the immunosuppression effect is reduced by 50% for min dose
#' @param d2  the days after which the immunosuppression effect is reduced by 50% for max dose
#' @param vanish1 the time in days to the disappearance of the immunosuppression effects for min dose
#' @param vanish2  the time in days to the disappearance of the immunosuppression effects for max dose
#' 
build_sigmoid_params <- function(A1, A2, dose1, dose2, d1, d2, vanish1, vanish2) {
  m_A <- (A2 - A1) / (dose2 - dose1)
  b_A <- A1 - m_A * dose1
  calculate_A <- function(dose) m_A * dose + b_A

  m_d <- (d2 - d1) / (dose2 - dose1)
  b_d <- d1 - m_d * dose1
  calculate_d <- function(dose) m_d * dose + b_d

  calculate_n_from_vanish <- function(A, d, vanish_day) log(99) / (vanish_day - d)
  n1 <- calculate_n_from_vanish(A1, d1, vanish1)
  n2 <- calculate_n_from_vanish(A2, d2, vanish2)

  m_n <- (n2 - n1) / (dose2 - dose1)
  b_n <- n1 - m_n * dose1
  calculate_n <- function(dose) m_n * dose + b_n

  list(calculate_A = calculate_A, calculate_d = calculate_d, calculate_n = calculate_n)
}

#' @title cumulative_ITIS
#' @description Cumulative "1 - prod(1 - x_i)" combination rule used everywhere in the
#' notebook to combine several ITIS components into one score.
#' @param df  dataframe
#' @param cols column
#' @param out_col output column
#' 
cumulative_ITIS <- function(df, cols, out_col) {
  cols <- intersect(cols, names(df))
  vals <- as.matrix(df[cols])
  out <- apply(vals, 1, function(row) {
    row <- row[!is.na(row)]
    if (length(row) == 0) return(NA_real_)
    1 - prod(1 - row)
  })
  df[[out_col]] <- out
  df
}


# -----------------------------------------------------------------------------
# 2 Adjustement function
# -----------------------------------------------------------------------------

#' @title Age adjustment, multiplicative
#'
#' @description Multiplies a dose by 1.5 (age 65-73), 2.0 (age 74-82) or 2.5 (age > 82).
#' Doses of patients younger than 65, or with missing age, are unchanged.
#' A missing dose stays missing.
#'
#' @param dose Numeric vector of doses.
#' @param age Numeric vector of ages in whole years, same length as `dose`.
#'
#' @return Numeric vector of age-adjusted doses, same length as `dose`.
#' @examples
#' age_adjust_mult(c(500, 500, 500, 500), c(50, 70, 80, 90))
#' @importFrom dplyr case_when
#' @keywords internal
#' @export
age_adjust_mult <- function(dose, age) {
  case_when(
    age >= 65 & age <= 73 ~ dose * 1.5,
    age >= 74 & age <= 82 ~ dose * 2.0,
    age >  82             ~ dose * 2.5,
    .default = dose
  )
}

#' @title Age adjustment, additive
#'
#' @description Adds 50 mg (age 65-73), 100 mg (age 74-82) or 150 mg (age > 82) to a dose.
#' Doses of patients younger than 65, or with missing age, are unchanged.
#'
#' @param dose Numeric vector of doses.
#' @param age Numeric vector of ages in whole years, same length as `dose`.
#'
#' @return Numeric vector of age-adjusted doses, same length as `dose`.
#' @examples
#' age_adjust_add(c(100, 100, 100, 100), c(50, 70, 80, 90))
#' @importFrom dplyr case_when
#' @keywords internal
#' @export
age_adjust_add <- function(dose, age) {
  case_when(
    age >= 65 & age <= 73 ~ dose + 50,
    age >= 74 & age <= 82 ~ dose + 100,
    age >  82             ~ dose + 150,
    .default = dose
  )
}

#' @title Lymphocyte adjustment, multiplicative
#'
#' @description Multiplies a dose by 1.5 when 0.3 < lymphocyte count <= 0.7 and by 2.0 when
#' lymphocyte count <= 0.3. Doses with lymphocyte count > 0.7 or missing are
#' unchanged.
#'
#' @param dose Numeric vector of doses.
#' @param lymph Numeric vector of lymphocyte counts, same length as `dose`.
#'
#' @return Numeric vector of adjusted doses, same length as `dose`.
#' @examples
#' lymph_adjust_mult(c(500, 500, 500, 500), c(1.2, 0.5, 0.2, NA))
#' @importFrom dplyr case_when
#' @keywords internal
#' @export
lymph_adjust_mult <- function(dose, lymph) {
  case_when(
    lymph > 0.3 & lymph <= 0.7 ~ dose * 1.5,
    lymph <= 0.3               ~ dose * 2.0,
    .default = dose
  )
}

#' Lymphocyte adjustment, additive
#'
#' Adds 50 mg when 0.3 < lymphocyte count <= 0.7 and 100 mg when lymphocyte
#' count <= 0.3. Doses with lymphocyte count > 0.7 or missing are unchanged.
#'
#' @inheritParams lymph_adjust_mult
#'
#' @return Numeric vector of adjusted doses, same length as `dose`.
#' @examples
#' lymph_adjust_add(c(100, 100, 100, 100), c(1.2, 0.5, 0.2, NA))
#' @importFrom dplyr case_when
#' @keywords internal
#' @export
lymph_adjust_add <- function(dose, lymph) {
  case_when(
    lymph > 0.3 & lymph <= 0.7 ~ dose + 50,
    lymph <= 0.3               ~ dose + 100,
    .default = dose
  )
}



# -----------------------------------------------------------------------------
# IV drugs
# -----------------------------------------------------------------------------

#' @title Age-adjust all IV dose columns of one drug
#'
#' @description Applies [age_adjust_mult()] to every column named
#' `<prefix>_<n>_dose_value` for `n` in `1:n_max`. Columns that do not exist
#' are skipped.
#'
#' @param df Data frame containing `Age_Encounters` and the dose columns.
#' @param prefix Character scalar, drug prefix of the dose columns: `"mtp"`
#'   (methylprednisolone), `"cyc"` (IV cyclophosphamide) or `"rtx"`
#'   (rituximab).
#' @param n_max Integer scalar, highest dose number to look for (14 for MTP,
#'   17 for CYC, 33 for RTX).
#'
#' @return `df` with the dose-value columns age-adjusted.
#' @examples
#' d <- data.frame(Age_Encounters = c(50, 70, 90),
#'                 mtp_1_dose_value = c(500, 500, 500))
#' age_adjust_iv_doses(d, "mtp", 14)
#' @export
age_adjust_iv_doses <- function(df, prefix, n_max) {
  for (n in seq_len(n_max)) {
    col <- paste0(prefix, "_", n, "_dose_value")
    if (col %in% names(df)) {
      df[[col]] <- age_adjust_mult(
        suppressWarnings(as.numeric(df[[col]])),
        df$Age_Encounters
      )
    }
  }
  df
}

#' @title Dose-specific vanish day for IV cyclophosphamide
#'
#' @description Linear interpolation of the number of days after which the lymphocyte
#' adjustment stops applying: `dose_min` maps to `vanish_min` and `dose_max`
#' to `vanish_max`; the result is clamped to `[vanish_min, vanish_max]`.
#'
#' @param dose Numeric vector of doses (mg).
#' @param dose_min,dose_max Numeric scalars, dose range of the interpolation.
#'   Defaults 150 and 8000.
#' @param vanish_min,vanish_max Numeric scalars, vanish days at `dose_min` and
#'   `dose_max`. Defaults 60 and 110.
#'
#' @return Numeric vector of vanish days, same length as `dose`.
#' @examples
#' cyc_vanish_day(c(100, 150, 4000, 8000, 10000))
#' @keywords internal
#' @export
cyc_vanish_day <- function(dose,
                           dose_min   = 150,
                           dose_max   = 8000,
                           vanish_min = 60,
                           vanish_max = 110) {
  m <- (vanish_max - vanish_min) / (dose_max - dose_min)
  b <- vanish_min - m * dose_min
  
}

#' @title Lymphocyte adjustment of IV cyclophosphamide doses
#'
#' @description For each dose `n`, applies [lymph_adjust_mult()] to `cyc_<n>_dose_value`
#' only on visits that fall inside the dose's vanish window, i.e.
#' `0 <= (Date_Of_Visit - cyc_<n>_dose_date) <= cyc_vanish_day(dose)`. Run it
#' after [age_adjust_iv_doses()].
#'
#' @param df Data frame containing `Date_Of_Visit`, `Lymphocyte.count.x10.9.L` and the
#'   columns `cyc_<n>_dose_date` and `cyc_<n>_dose_value`.
#' @param n_max Integer scalar, highest dose number to look for. Default 17.
#'
#' @return `df` with `cyc_<n>_dose_date` converted to `Date` and
#'   `cyc_<n>_dose_value` adjusted inside the vanish window.
#' @examples
#' d <- data.frame(
#'   Date_Of_Visit    = as.Date("2024-02-01"),
#'   Lymphocyte.count.x10.9.L = 0.2,
#'   cyc_1_dose_date  = as.Date("2024-01-15"),
#'   cyc_1_dose_value = 1000
#' )
#' lymph_adjust_cyc_iv(d, n_max = 1)
#' @export
lymph_adjust_cyc_iv <- function(df, n_max) {
  for (n in seq_len(n_max)) {
    date_col <- paste0("cyc_", n, "_dose_date")
    dose_col <- paste0("cyc_", n, "_dose_value")
    if (date_col %in% names(df) && dose_col %in% names(df)) {
      
      df[[date_col]] <- as.Date(df[[date_col]])
      df[[dose_col]] <- suppressWarnings(as.numeric(df[[dose_col]]))
      
      interval <- as.numeric(floor(
        difftime(df$Date_Of_Visit, df[[date_col]], units = "days")
      ))
      vanish_day <- cyc_vanish_day(df[[dose_col]])
      in_window  <- !is.na(interval) & !is.na(vanish_day) &
        interval >= 0 & interval <= vanish_day
      
      adjusted <- lymph_adjust_mult(df[[dose_col]], df$Lymphocyte.count.x10.9.L)
      df[[dose_col]] <- ifelse(in_window, adjusted, df[[dose_col]])
    }
  }
  df
}



#' @title Adjust RTX score based on absolute CD19 B-cell count
#'
#' @description Applies CD19-based adjustments to the RTX IV ISI score to account for
#' B-cell depletion and repopulation.
#'
#' The adjustment follows these rules:
#' \itemize{
#'   \item If CD19 is 0 (complete B-cell depletion) and the current RTX
#'   score is lower than the previous visit's score, the previous score
#'   is carried forward.
#'   \item If CD19 is greater than 10 (B-cell repopulation), the RTX
#'   score is set to 0.
#'   \item If CD19 is missing, the RTX score remains unchanged.
#' }
#'
#' The previous visit's RTX score (lagged score) is calculated within
#' each patient, after ordering observations by `RKD.ID` and
#' `Date_Of_Visit`. Importantly, the lagged score is calculated before
#' any CD19-based adjustments are applied.
#'
#' @param df A data frame containing patient identifiers, visit dates,
#'   RTX scores and absolute CD19 counts.
#' @param cd19_col Character string specifying the column containing
#'   absolute CD19 counts. Defaults to `"absolute_cd19_count"`.
#' @param score_col Character string specifying the RTX score column.
#'   Defaults to `"RTX_IV_ISI_score"`.
#'
#' @return A data frame with the RTX score adjusted according to
#'   absolute CD19 counts. An additional column,
#'   `RTX_IV_ISI_score_lag1`, contains the previous visit's unadjusted
#'   RTX score.
#'
#' @details
#' The function requires the columns `RKD.ID` and `Date_Of_Visit`
#' to identify patients and order their visits.
#'
#' If the specified CD19 column is absent, a warning is issued and
#' the original data frame is returned without adjustment.
#'
#' @examples
#' df <- data.frame(
#'   RKD.ID = c("A", "A", "A", "B"),
#'   Date_Of_Visit = as.Date(c(
#'     "2024-01-01", "2024-02-01",
#'     "2024-03-01", "2024-01-01"
#'   )),
#'   RTX_IV_ISI_score = c(5, 3, 4, 6),
#'   absolute_cd19_count = c(20, 0, 15, NA)
#' )
#'
#' apply_cd19_adjustment_rtx(df)
#'
#' @seealso [dplyr::lag()], [dplyr::arrange()], [dplyr::group_by()]
#' @export
apply_cd19_adjustment_rtx <- function(
    df,
    cd19_col = "Absolute.CD19.count..cells.uL.",
    score_col = "RTX_IV_ISI_score") {
  
  if (!cd19_col %in% names(df)) {
    warning(
      sprintf(
        "'%s' not found; skipping RTX CD19 adjustment.",
        cd19_col
      )
    )
    return(df)
  }
  
  df[[cd19_col]] <- suppressWarnings(
    as.numeric(df[[cd19_col]])
  )
  
  df <- df |>
    dplyr::arrange(.data$RKD.ID, .data$Date_Of_Visit) |>
    dplyr::group_by(.data$RKD.ID) |>
    dplyr::mutate(
      RTX_IV_ISI_score_lag1 = dplyr::lag(.data[[score_col]], 1)
    ) |>
    dplyr::ungroup()
  
  cd19 <- df[[cd19_col]]
  score <- df[[score_col]]
  lag1 <- df$RTX_IV_ISI_score_lag1
  
  # Complete B-cell depletion: prevent score waning
  m1 <- !is.na(cd19) &
    cd19 == 0 &
    !is.na(score) &
    !is.na(lag1) &
    score < lag1
  
  df[[score_col]][m1] <- lag1[m1]
  
  # B-cell repopulation: reset RTX score
  m2 <- !is.na(cd19) & cd19 > 10
  
  df[[score_col]][m2] <- 0
  
  return(df)
}


# -----------------------------------------------------------------------------
# Oral drugs
# -----------------------------------------------------------------------------

#' @title Adjust oral cyclophosphamide dose
#'
#' @description Age adjustment ([age_adjust_mult()]) followed by lymphocyte adjustment
#' ([lymph_adjust_mult()]). No clamping; the course dose
#' (relative dose x days since start, capped at 25000) is computed downstream.
#'
#' @param df Data frame containing `Dose_Cyclophosphamide - UATC/L01AA01`,
#'   `Age_Encounters` and `Lymphocyte.count.x10.9.L`.
#'
#' @return `df` with a new column `cyc_oral_relative_dose`.
#' @examples
#' d <- data.frame(`Dose_Cyclophosphamide - UATC/L01AA01` = 100,
#'                 Age_Encounters = 70, Lymphocyte.count.x10.9.L = 0.5,
#'                 check.names = FALSE)
#' adjust_cyc_oral(d)$cyc_oral_relative_dose
#' @export
adjust_cyc_oral <- function(df) {
  dose <- suppressWarnings(
    as.numeric(df[["cyc_oral_course"]])
  )
  dose <- age_adjust_mult(dose, df$Age_Encounters)
  df$cyc_oral_relative_dose <- lymph_adjust_mult(dose, df$Lymphocyte.count.x10.9.L)
  df
}

#' @title Adjust azathioprine dose
#'
#' @description Additive age adjustment ([age_adjust_add()]), then additive lymphocyte
#' adjustment ([lymph_adjust_add()]), then clamped to 25-250 mg.
#'
#' @param df Data frame containing `Dose_Azathioprine - UATC/L04AX01`,
#'   `Age_Encounters` and `Lymphocyte.count.x10.9.L`.
#'
#' @return `df` with a new column `aza_absolute_dose`.
#' @examples
#' d <- data.frame(`Dose_Azathioprine - UATC/L04AX01` = 100,
#'                 Age_Encounters = 80, Lymphocyte.count.x10.9.L = 0.2,
#'                 check.names = FALSE)
#' adjust_aza(d)$aza_absolute_dose
#' @export
adjust_aza <- function(df) {
  dose <- suppressWarnings(
    as.numeric(df[["Dose_Azathioprine - UATC/L04AX01"]])
  )
  dose <- age_adjust_add(dose, df$Age_Encounters)
  dose <- lymph_adjust_add(dose, df$Lymphocyte.count.x10.9.L)
  df
}

#' @title Adjust mycophenolate mofetil dose
#'
#' @description Age adjustment ([age_adjust_mult()]), then lymphocyte adjustment
#' ([lymph_adjust_mult()]), then clamped to 125-4000 mg.
#'
#' @param df Data frame containing
#'   `Dose_Mycophenolate mofetil - UATC/L04AA06`, `Age_Encounters` and
#'   `Lymphocyte.count.x10.9.L`.
#'
#' @return `df` with new columns `mmf_relative_dose` (age-adjusted only) and
#'   `mmf_relative_dose2` (age- and lymphocyte-adjusted, clamped).
#' @examples
#' d <- data.frame(`Dose_Mycophenolate mofetil - UATC/L04AA06` = 1000,
#'                 Age_Encounters = 70, Lymphocyte.count.x10.9.L = 0.5,
#'                 check.names = FALSE)
#' adjust_mmf(d)$mmf_relative_dose2
#' @export
adjust_mmf <- function(df) {
  dose <- suppressWarnings(
    as.numeric(df[["Dose_Mycophenolate mofetil - UATC/L04AA06"]])
  )
  dose <- age_adjust_mult(dose, df$Age_Encounters)
  df$mmf_relative_dose  <- dose
  
  df
}

#' @title Adjust methotrexate dose
#'
#' @description Age adjustment only (no lymphocyte adjustment). The dose is multiplied by
#' 50 (age 65-73), 100 (age 74-82) or 150 (age > 82), then clamped to 0.35-5.
#' As a consequence every patient aged 65 or over ends at the upper bound of 5.
#'
#' @param df Data frame containing `Dose_Methotrexate - UATC/L01BA01` and
#'   `Age_Encounters`.
#'
#' @return `df` with a new column `Meth_relative_dose`.
#' @examples
#' d <- data.frame(`Dose_Methotrexate - UATC/L01BA01` = c(0.5, 0.5),
#'                 Age_Encounters = c(50, 70), check.names = FALSE)
#' adjust_meth(d)$Meth_relative_dose
#' @importFrom dplyr case_when
#' @export
adjust_meth <- function(df) {
  dose <- suppressWarnings(
    as.numeric(df[["Dose_Methotrexate - UATC/L01BA01"]])
  )
  dose <- case_when(
    df$Age_Encounters >= 65 & df$Age_Encounters <= 73 ~ dose * 50,
    df$Age_Encounters >= 74 & df$Age_Encounters <= 82 ~ dose * 100,
    df$Age_Encounters >  82                           ~ dose * 150,
    .default = dose
  )
  df
}




# -----------------------------------------------------------------------------
# 3. IV-THERAPY (long -> wide -> visit-merge -> dose-combine) MACHINERY
#    Used for Methylprednisolone (mtp), IV Cyclophosphamide (cyc) and
#    Rituximab (rtx).
# -----------------------------------------------------------------------------

#' @title pivot_iv_wide
#' @description Pivot a long-format IV-therapy extract to one row per patient, with
#' sequential dose columns  <prefix>_<n>_dose_date / <prefix>_<n>_dose_value
#' @param iv_drug IVTherapy frame
#' @param prefix name of the drug
pivot_iv_wide <- function(iv_drug, prefix) {
  iv_drug <- iv_drug %>%
    arrange(RKD.ID, Date.of.IV.therapy) %>%
    group_by(RKD.ID) %>%
    mutate(dose_number = row_number()) %>%
    ungroup()
  
  wide_date <- iv_drug %>%
    select(RKD.ID, dose_number, Date.of.IV.therapy) %>%
    pivot_wider(names_from = dose_number, values_from = Date.of.IV.therapy,
                names_glue = paste0(prefix, "_{dose_number}_dose_date"))
  
  wide_value <- iv_drug %>%
    select(RKD.ID, dose_number, Dose.of.IV.therapy) %>%
    pivot_wider(names_from = dose_number, values_from = Dose.of.IV.therapy,
                names_glue = paste0(prefix, "_{dose_number}_dose_value"))
  
  full_join(wide_date, wide_value, by = "RKD.ID")
}

#' @title merge_visits_with_iv
#' @description Merge the wide dose table onto the visit-level data, blanking any dose
#' that has not yet occurred as of that visit (dose_date must be < visit date).
#' @param visits encounter dataframe 
#' @param wide wide
#' @param prefix prefix
#' 
merge_visits_with_iv <- function(visits, wide, prefix) {
  df <- visits %>% mutate(Date_Of_Visit = as.Date(Date_Of_Visit))
  df <- left_join(df, wide, by = "RKD.ID")
  
  dose_date_cols <- grep(paste0("^", prefix, "_[0-9]+_dose_date$"), names(df), value = TRUE)
  
  for (dc in dose_date_cols) {
    n <- as.integer(str_extract(dc, "(?<=_)[0-9]+(?=_)"))
    vc <- paste0(prefix, "_", n, "_dose_value")
    df[[dc]] <- as.Date(df[[dc]])
    keep <- !is.na(df[[dc]]) & (df[[dc]] < df$Date_Of_Visit)
    df[[dc]][!keep] <- as.Date(NA)
    df[[vc]][!keep] <- NA
  }
  df
}

#' @title reorder_iv_columns
#' @description Reorder columns so each dose block (date, value, and optional vanish columns) sits together in
#' ascending dose-number order, matching reorder_*_columns() in the notebook.
#' @param df dataframe
#' @param prefix prefix
#' @param extra_suffixes extra suffixes
#' 
reorder_iv_columns <- function(df, prefix, extra_suffixes = character(0)) {
  cols <- names(df)
  dose_nums <- sort(unique(as.integer(str_match(
    grep(paste0("^", prefix, "_[0-9]+_dose_date$"), cols, value = TRUE),
    paste0("^", prefix, "_([0-9]+)_dose_date$"))[, 2])))
  
  core_cols <- cols[!startsWith(cols, paste0(prefix, "_"))]
  
  suffixes <- c("dose_date", "dose_value", extra_suffixes)
  dose_blocks <- unlist(lapply(dose_nums, function(n) {
    candidates <- paste0(prefix, "_", n, "_", suffixes)
    candidates[candidates %in% cols]
  }))
  
  other_cols <- setdiff(cols[startsWith(cols, paste0(prefix, "_"))], dose_blocks)
  
  df[, c(core_cols, dose_blocks, other_cols)]
}

#' @title update_iv_doses
#' @description Combine two adjacent doses into one, per patient, when they occurred
#' within `max_days` of each other: the target dose's date/value are folded
#' into the base dose (summed), and the target columns are blanked.
#' Direct translation of update_mtp_doses / update_cyc_doses / update_rtx_doses.
#' @param df dataframe
#' @param prefix prefix
#' @param max_days max days
#' 


update_iv_doses <- function(df, prefix, max_days) {
  
  dose_dates <- grep(
    paste0("^", prefix, "_[0-9]+_dose_date$"),
    names(df),
    value = TRUE
  )
  
  dose_numbers <- as.numeric(
    sub(paste0("^", prefix, "_([0-9]+)_dose_date$"), "\\1", dose_dates)
  )
  
  dose_dates <- dose_dates[order(dose_numbers)]
  dose_values <- sub("_dose_date$", "_dose_value", dose_dates)
  
  if (length(dose_dates) < 2) return(df)
  
  df[dose_dates] <- lapply(df[dose_dates], as.Date)
  df[dose_values] <- lapply(
    df[dose_values],
    function(x) suppressWarnings(as.numeric(x))
  )
  
  df %>%
    group_by(RKD.ID) %>%
    group_modify(function(g, key) {
      
      for (r in seq_len(nrow(g))) {
        
        base_idx <- NA_integer_
        last_date <- as.Date(NA)
        
        for (i in seq_along(dose_dates)) {
          
          current_date <- g[[dose_dates[i]]][r]
          
          if (is.na(current_date)) next
          
          current_value <- g[[dose_values[i]]][r]
          
          # First administration
          if (is.na(base_idx)) {
            base_idx <- i
            last_date <- current_date
            next
          }
          
          interval_days <- as.numeric(current_date - last_date)
          
          if (!is.na(interval_days) &&
              interval_days >= 0 &&
              interval_days <= max_days) {
            
            base_value <- dose_values[base_idx]
            
            g[[base_value]][r] <-
              (if (is.na(g[[base_value]][r])) 0 else g[[base_value]][r]) +
              (if (is.na(current_value)) 0 else current_value)
            
            # Blank current dose
            g[[dose_dates[i]]][r] <- as.Date(NA)
            g[[dose_values[i]]][r] <- NA_real_
            
            # Keep the last administration date for comparison
            last_date <- current_date
            
          } else {
            # Start a new group of doses
            base_idx <- i
            last_date <- current_date
          }
        }
      }
      
      g
    }) %>%
    ungroup()
}



#' @title apply_rename_plan
#' @description Rename dose blocks, e.g. rename_map = list(c(10,6), c(13,7)) means
#' "<prefix>_10_dose_date" -> "<prefix>_6_dose_date", etc. (applied in order,
#' exactly as in the notebook's sequential rename() calls).
#' @param df dataframe
#' @param prefix prefix
#' @param rename_map rename map
#' 
apply_rename_plan <- function(df, prefix, rename_map) {
  for (pair in rename_map) {
    old_n <- pair[1]; new_n <- pair[2]
    old_date <- paste0(prefix, "_", old_n, "_dose_date")
    old_val  <- paste0(prefix, "_", old_n, "_dose_value")
    new_date <- paste0(prefix, "_", new_n, "_dose_date")
    new_val  <- paste0(prefix, "_", new_n, "_dose_value")
    if (old_date %in% names(df)) names(df)[names(df) == old_date] <- new_date
    if (old_val  %in% names(df)) names(df)[names(df) == old_val]  <- new_val
  }
  df
}

#' @title drop_all_na_columns
#' @description Drop columns that are entirely NA (mirrors df.dropna(axis=1, how='all'))
#' @param df dataframe
drop_all_na_columns <- function(df) {
  df[, colSums(!is.na(df)) > 0, drop = FALSE]
}

#' @title compute_days_since_dose
#' @description Days between visit and each remaining dose date, clipped at 0.
#' @param df dataframe
#' @param prefix prefix
#' @param doses doses
#' 
compute_days_since_dose <- function(df, prefix, doses) {
  for (n in doses) {
    dc <- paste0(prefix, "_", n, "_dose_date")
    if (dc %in% names(df)) {
      newcol <- paste0("days_visit_minus_", prefix, n)
      df[[newcol]] <- as.numeric(as.Date(df$Date_Of_Visit) - as.Date(df[[dc]]))
      df[[newcol]] <- pmax(df[[newcol]], 0, na.rm = FALSE)
      df[[newcol]][is.na(df[[newcol]])] <- NA_real_
    }
  }
  df
}

#' @title compute_dose_ITIS_scores
#' @description Clip dose values, then compute the per-dose ITIS (sigmoid) score for a
#' whole run of doses (1..max(doses)), creating <prefix>_dose<n>_ISI_score.
#' @param df dataframe
#' @param prefix prefix
#' @param doses doses
#' @param clip_lower clip lower
#' @param clip_upper clip upper
#' @param sp sp
#'  
compute_dose_ITIS_scores <- function(df, prefix, doses, clip_lower, clip_upper, sp) {
  for (n in doses) {
    value_col <- paste0(prefix, "_", n, "_dose_value")
    if (value_col %in% names(df)) {
      df[[value_col]] <- suppressWarnings(as.numeric(df[[value_col]]))
      df[[value_col]] <- pmin(pmax(df[[value_col]], clip_lower), clip_upper)
    }
  }
  
  for (n in doses) {
    value_col <- paste0(prefix, "_", n, "_dose_value")
    time_col  <- paste0("days_visit_minus_", prefix, n)
    out_col   <- paste0(prefix, "_dose", n, "_ISI_score")
    
    if (value_col %in% names(df) && time_col %in% names(df)) {
      dose <- df[[value_col]]
      time <- df[[time_col]]
      A <- sp$calculate_A(dose)
      d <- sp$calculate_d(dose)
      n_ <- sp$calculate_n(dose)
      score <- sigmoid_curve(time, A, n_, d)
      score[is.na(dose) | is.na(time)] <- NA_real_
      df[[out_col]] <- score
    }
  }
  df
}

# -----------------------------------------------------------------------------
# 4. CONTINUOUS-MEDICATION MACHINERY
#    Used for oral Cyclophosphamide, Azathioprine, Mycophenolate Mofetil.
#    conmed is the long "continuous medication" extract with one row per
#    prescription episode: RKD.ID, Drug, Start.Date, Stop.Date, Dose, ...
# -----------------------------------------------------------------------------

#' @title merge_continuous_medication
#' @description Attach a drug's Start.Date / Stop.Date / dose-related columns onto the
#' visit-level data for the (single) episode active at each visit
#' (Start.Date < Date_Of_Visit <= Stop.Date), then forward-fill Stop.Date
#' per patient and compute the day-interval since that stop date.
#' @param visits Encounter frame
#' @param conmed Continuous medication frame
#' @param drug_name Drug Name
#' @param prefix Prefix of column name
#' 
merge_continuous_medication <- function(visits, conmed, drug_name, prefix) {
  drug_df <- conmed %>%
    filter(Drug == drug_name) %>%
    distinct(RKD.ID, Drug, Start.Date, Dose, .keep_all = TRUE) %>%
    rename(!!paste0(prefix, "_Unit.of.Doses") := Unit.of.Doses,
           !!paste0(prefix, "_Frequency")     := Frequency,
           !!paste0(prefix, "_Start.Date")    := Start.Date,
           !!paste0(prefix, "_On.going")      := On.going,
           !!paste0(prefix, "_Stop.Date")     := Stop.Date) %>%
    mutate(across(all_of(c(paste0(prefix, "_Start.Date"), paste0(prefix, "_Stop.Date"))), as.Date))
  
  visits <- visits %>% mutate(Date_Of_Visit = as.Date(Date_Of_Visit))
  
  start_col <- paste0(prefix, "_Start.Date")
  stop_col  <- paste0(prefix, "_Stop.Date")
  cols_to_merge <- c(paste0(prefix, "_Unit.of.Doses"), paste0(prefix, "_Frequency"),
                     start_col, paste0(prefix, "_On.going"), stop_col)
  
  merged <- left_join(visits, drug_df, by = "RKD.ID")
  filtered <- merged %>%
    filter(!!sym(start_col) < Date_Of_Visit, Date_Of_Visit <= !!sym(stop_col))
  
  visits <- left_join(
    visits,
    filtered %>% select(RKD.ID, Date_Of_Visit, all_of(cols_to_merge)),
    by = c("RKD.ID", "Date_Of_Visit")
  ) %>%
    distinct(RKD.ID, Date_Of_Visit, .keep_all = TRUE)
  
  # blank rows where the visit IS the start date
  is_start_visit <- !is.na(visits[[start_col]]) & (visits[[start_col]] == visits$Date_Of_Visit)
  visits[is_start_visit, cols_to_merge] <- NA
  
  # forward-fill Stop.Date within patient, then compute interval (>=0)
  visits <- visits %>%
    arrange(RKD.ID, Date_Of_Visit) %>%
    group_by(RKD.ID) %>%
    mutate(!!paste0(prefix, "_Stop.Date_ffill") := zoo::na.locf(!!sym(stop_col), na.rm = FALSE)) %>%
    ungroup()
  
  interval_col <- paste0("interval_from_", prefix, "_stop_date")
  visits[[interval_col]] <- as.numeric(visits$Date_Of_Visit - visits[[paste0(prefix, "_Stop.Date_ffill")]])
  visits[[interval_col]] <- pmax(visits[[interval_col]], 0)
  
  visits
}

#' @description Linear dose->score mapping used for Aza / MMF / Methotrexate:
#' score = min_score for dose<=min_dose, max_score for dose>=max_dose,
#' linear in between.
#' @title linear_dose_score
#' @param dose dataframe 
#' @param min_dose minimal dose
#' @param max_dose maximal dose
#' @param min_score minimal score
#' @param max_score maximal score
linear_dose_score <- function(dose, min_dose, max_dose, min_score, max_score) {
  score <- ifelse(dose <= min_dose, min_score,
                  ifelse(dose >= max_dose, max_score,
                         min_score + (dose - min_dose) / (max_dose - min_dose) * (max_score - min_score)))
  score[is.na(dose)] <- NA_real_
  score
}


# -----------------------------------------------------------------------------
# 5. PER-DRUG PIPELINES
#    Each function takes the running visit-level data frame and returns it
#    with new score column(s) attached. Numeric parameters and dose-combine
#    sequences are transcribed directly from the notebook.
# -----------------------------------------------------------------------------

## ---- 4.1 Methylprednisolone IV (mtp) --------------------------------------
#' @title run_mtp_pipeline
#' @param data1 dataframe with all the previous ISI score calculated
#' @param IV IV Therapy frame
run_mtp_pipeline <- function(data1, IV) {
  mtp <- IV %>% filter(IV.therapy == "Methylprednisolone - UATC/D07AA01")
  mtp <- mtp[, colSums(!is.na(mtp)) > 0]

  mask_g <- mtp$Unit.of.dose == "g"
  mtp$Dose.of.IV.therapy[mask_g] <- mtp$Dose.of.IV.therapy[mask_g] * 1000
  mtp$Unit.of.dose[mask_g] <- "mg"
  mtp$Dose.of.IV.therapy[mtp$Dose.of.IV.therapy < 250] <- 250

  mtp_wide <- pivot_iv_wide(mtp, "mtp")
  df <- merge_visits_with_iv(data1, mtp_wide, "mtp")
  df <- reorder_iv_columns(df, "mtp")
  df <- drop_all_na_columns(df)

  # Sequential dose-combination plan (max_days = 30, as in the notebook)
  
  df <- drop_all_na_columns(df)

  #df <- apply_rename_plan(df, "mtp", list(c(13,13)))
  df <- update_iv_doses(df, "mtp", max_days = 30)
  df <- drop_all_na_columns(df)
  a=colnames(df)[ncol(df)]
  max_dose=as.numeric(substr(a, 5, 6))

  doses <- 1:max_dose
  df <- compute_days_since_dose(df, "mtp", max_dose)
  df <- age_adjust_iv_doses(df, "mtp", max_dose)

  sp <- build_sigmoid_params(A1 = 0.40, A2 = 0.80, dose1 = 250, dose2 = 3000,
                              d1 = 15, d2 = 21, vanish1 = 21, vanish2 = 30)
  df <- compute_dose_ITIS_scores(df, "mtp", doses, clip_lower = 250, clip_upper = 3000, sp)

  itis_cols <- paste0("mtp_dose", doses, "_ISI_score")
  df <- cumulative_ITIS(df, itis_cols, "MTP_IV_ISI_score")
  df$MTP_IV_ISI_score[is.na(df$MTP_IV_ISI_score)] <- 0
  df
}

## ---- 4.2 IV Cyclophosphamide (cyc) -----------------------------------------
#' @title run_cyc_iv_pipeline
#' @param mtp_with_intervals dataframe with all the previous ISI score calculated
#' @param IV IV Therapy frame
run_cyc_iv_pipeline <- function(mtp_with_intervals, IV) {
  cyc <- IV %>% filter(IV.therapy == "Cyclophosphamide Injectable Solution - UATC/ L01AA01")
  cyc <- cyc[, colSums(!is.na(cyc)) > 0]

  mask_g <- cyc$Unit.of.dose == "g"
  cyc$Dose.of.IV.therapy[mask_g] <- cyc$Dose.of.IV.therapy[mask_g] * 1000
  cyc$Unit.of.dose[mask_g] <- "mg"
  cyc$Dose.of.IV.therapy[cyc$Dose.of.IV.therapy < 150] <- 150

  cyc_wide <- pivot_iv_wide(cyc, "cyc")
  df <- merge_visits_with_iv(mtp_with_intervals, cyc_wide, "cyc")
  df <- drop_all_na_columns(df)
  df <- reorder_iv_columns(df, "cyc")

  
  df <- update_iv_doses(df, "cyc",180)
  df <- drop_all_na_columns(df)

  #df <- apply_rename_plan(df, "cyc", list(c(6,5), c(7,6), c(8,7), c(9,8), c(10,9), c(11,10), c(12,11)))

  a=colnames(df)[ncol(df)]
  max_dose=as.numeric(substr(a, 5, 6))
  
  doses <- 1:max_dose
  df <- compute_days_since_dose(df, "cyc", doses)
  df <- age_adjust_iv_doses(df, "cyc", max_dose)
  df <- lymph_adjust_cyc_iv(df, max_dose)

  sp <- build_sigmoid_params(A1 = 0.60, A2 = 0.90, dose1 = 150, dose2 = 8000,
                              d1 = 40, d2 = 80, vanish1 = 60, vanish2 = 110)
  df <- compute_dose_ITIS_scores(df, "cyc", doses, clip_lower = 150, clip_upper = 8000, sp)

  # dose 8 is excluded from the cumulative combination in the notebook
  itis_cols <- paste0("cyc_dose", setdiff(doses, 8), "_ISI_score")
  df <- cumulative_ITIS(df, itis_cols, "CYC_IV_ISI_score")
  df$CYC_IV_ISI_score[is.na(df$CYC_IV_ISI_score)] <- 0
  df
}

## ---- 4.3 Rituximab (rtx) ---------------------------------------------------
#' @title run_rtx_pipeline
#' @param rtx_with_intervals dataframe with all the previous ISI score calculated
#' @param IV IV Therapy frame
run_rtx_pipeline <- function(rtx_with_intervals, IV) {
  rtx <- IV %>%
    filter(IV.therapy %in% c("Rituximab - UATC/L01XC02 -- Mabthera",
                              "Rituximab - UATC/L01XC02 -- Ruxience",
                              "Rituximab - UATC/L01XC02 -- Truxima")) %>%
    distinct(RKD.ID, IV.therapy, Date.of.IV.therapy, Dose.of.IV.therapy, .keep_all = TRUE)

  mask_g <- rtx$Unit.of.dose == "g"
  rtx$Dose.of.IV.therapy[mask_g] <- rtx$Dose.of.IV.therapy[mask_g] * 1000
  rtx$Unit.of.dose[mask_g] <- "mg"
  rtx$Dose.of.IV.therapy[rtx$Dose.of.IV.therapy < 500] <- 500

  rtx_wide <- pivot_iv_wide(rtx, "rtx")
  df <- merge_visits_with_iv(rtx_with_intervals, rtx_wide, "rtx")
  df <- drop_all_na_columns(df)

  # max_days = 60, as in the notebook's update_rtx_doses default
  
  df <- update_iv_doses(df, "rtx", 60)
  df <- drop_all_na_columns(df)

  #df <- apply_rename_plan(df, "rtx", list(c(24,23), c(26,24), c(27,25), c(29,26), c(31,27), c(33,28)))
  df <- reorder_iv_columns(df, "rtx")

  a=colnames(df)[ncol(df)]
  max_dose=as.numeric(substr(a, 5, 6))
  
  doses <- 1:max_dose
  df <- compute_days_since_dose(df, "rtx", doses)
  df <- age_adjust_iv_doses(df, "rtx", max_dose)

  sp <- build_sigmoid_params(A1 = 0.70, A2 = 0.85, dose1 = 500, dose2 = 2000,
                              d1 = 160, d2 = 200, vanish1 = 240, vanish2 = 300)
  df <- compute_dose_ITIS_scores(df, "rtx", doses, clip_lower = 500, clip_upper = 2000, sp)

  # dose 8 is excluded from the cumulative combination in the notebook
  itis_cols <- paste0("rtx_dose", setdiff(doses, 8), "_ISI_score")
  df <- cumulative_ITIS(df, itis_cols, "RTX_IV_ISI_score")
  df$RTX_IV_ISI_score[is.na(df$RTX_IV_ISI_score)] <- 0
  
  df <- apply_cd19_adjustment_rtx(df)
  df
}

## ---- 4.4 Oral Cyclophosphamide --------------------------------------------
#' @title run_cyc_oral_pipeline
#' @param df dataframe with all the previous ISI score calculated
#' @param conmed Continuous medication frame
run_cyc_oral_pipeline <- function(df, conmed) {
  df <- merge_continuous_medication(df, conmed, "Cyclophosphamide - UATC/L01AA01", "cyc_oral")

  df$Days_Difference <- as.numeric(df$Date_Of_Visit - df$cyc_oral_Start.Date)
  # "Dose_Cyclophosphamide - UATC/L01AA01" must already exist upstream (daily dose, mg)
  df$cyc_oral_course <- df[["Dose_Cyclophosphamide - UATC/L01AA01"]] * df$Days_Difference
  df$cyc_oral_course[df$cyc_oral_course > 25000 & !is.na(df$cyc_oral_course)] <- 25000

  df <- df %>%
    arrange(RKD.ID, Date_Of_Visit) %>%
    group_by(RKD.ID) %>%
    mutate(cyc_oral_Stop.Date = zoo::na.locf(cyc_oral_Stop.Date, na.rm = FALSE),
           cyc_oral_course    = zoo::na.locf(cyc_oral_course,    na.rm = FALSE)) %>%
    ungroup()

  df$interval_from_oral_cyc <- as.numeric(df$Date_Of_Visit - df$cyc_oral_Stop.Date)
  df$interval_from_oral_cyc[df$interval_from_oral_cyc < 0] <- 0
  df <- adjust_cyc_oral(df)
  

  sp <- build_sigmoid_params(A1 = 0.60, A2 = 0.90, dose1 = 75, dose2 = 25000,
                              d1 = 70, d2 = 90, vanish1 = 90, vanish2 = 115)
  A <- sp$calculate_A(df$cyc_oral_course)
  d <- sp$calculate_d(df$cyc_oral_course)
  n <- sp$calculate_n(df$cyc_oral_course)
  df$CYC_Oral_ISI_score <- sigmoid_curve(df$interval_from_oral_cyc, A, n, d)
  df$CYC_Oral_ISI_score[is.na(df$cyc_oral_course) | is.na(df$interval_from_oral_cyc)] <- NA_real_
  df$CYC_Oral_ISI_score[is.na(df$CYC_Oral_ISI_score)] <- 0
  df
}

## ---- 4.5 Prednisolone (categorical) ---------------------------------------
#' @title run_prednisolone_pipeline
#' @param df dataframe with all the previous ISI score calculated

run_prednisolone_pipeline <- function(df) {
  itis_map <- c(
    "< 5 mg/day"    = 0.10,
    "5 - 10 mg/day" = 0.25,
    "11 - 20 mg/day"= 0.45,
    "> 20 mg/day"   = 0.75
  )
  df$Prednisolone_ISI_score <- 0
  mask <- !is.na(df$Current.corticosteroid.dose)
  df$Prednisolone_ISI_score[mask] <- unname(itis_map[df$Current.corticosteroid.dose[mask]])

  # if a high-enough IV methylprednisolone dose was given, oral steroid
  # contribution is zeroed out for that visit
  df$Prednisolone_ISI_score[df$MTP_IV_ISI_score > 0.25] <- 0
  df$Prednisolone_ISI_score[is.na(df$Prednisolone_ISI_score)] <- 0
  df
}

## ---- 4.6 Azathioprine ------------------------------------------------------
#' @title run_aza_pipeline
#' @param df dataframe with all the previous ISI score calculated
#' @param conmed Continuous medication frame
run_aza_pipeline <- function(df, conmed) {
  df <- merge_continuous_medication(df, conmed, "Azathioprine - UATC/L04AX01", "aza")

  dosecol <- "Dose_Azathioprine - UATC/L04AX01"
  df[[dosecol]][df[[dosecol]] < 25]  <- 25
  df[[dosecol]][df[[dosecol]] > 250] <- 250

  df <- df %>% arrange(RKD.ID, Date_Of_Visit) %>%
    mutate(aza_Dose_ffill = zoo::na.locf(.data[[dosecol]], na.rm = FALSE))
  
  df <- adjust_aza(df)

  df$Aza_ISI_score <- linear_dose_score(df[[dosecol]], min_dose = 25, max_dose = 250,
                                         min_score = 0.15, max_score = 0.60)

  sp <- build_sigmoid_params(A1 = 0.15, A2 = 0.60, dose1 = 25, dose2 = 250,
                              d1 = 8, d2 = 10, vanish1 = 10, vanish2 = 14)
  A <- sp$calculate_A(df$aza_Dose_ffill); d <- sp$calculate_d(df$aza_Dose_ffill); n <- sp$calculate_n(df$aza_Dose_ffill)
  score2 <- sigmoid_curve(df$interval_from_aza_stop_date, A, n, d)
  score2[is.na(df$aza_Dose_ffill) | is.na(df$interval_from_aza_stop_date)] <- NA_real_

  df$Aza_ISI_score <- ifelse(is.na(df$Aza_ISI_score), score2, df$Aza_ISI_score)
  df$Aza_ISI_score[is.na(df$Aza_ISI_score)] <- 0

  df$aza_Stop.Date_ffill <- NULL
  df$interval_from_aza_stop_date <- NULL
  df$aza_Dose_ffill <- NULL
  df
}

## ---- 4.7 Mycophenolate Mofetil (MMF) --------------------------------------
#' @title run_mmf_pipeline
#' @param df dataframe with all the previous ISI score calculated
#' @param conmed Continuous medication frame
run_mmf_pipeline <- function(df, conmed) {
  df <- merge_continuous_medication(df, conmed, "Mycophenolate mofetil - UATC/L04AA06", "mmf")

  dosecol <- "Dose_Mycophenolate mofetil - UATC/L04AA06"
  df[[dosecol]][df[[dosecol]] < 125] <- 125
  
  df <- adjust_mmf(df)

  df$MMF_ISI_score <- linear_dose_score(df[[dosecol]], min_dose = 125, max_dose = 4000,
                                         min_score = 0.25, max_score = 0.75)

  df <- df %>% arrange(RKD.ID, Date_Of_Visit) %>%
    mutate(mmf_Dose_ffill = zoo::na.locf(.data[[dosecol]], na.rm = FALSE))
  
  

  sp <- build_sigmoid_params(A1 = 0.25, A2 = 0.75, dose1 = 125, dose2 = 4000,
                              d1 = 5, d2 = 7, vanish1 = 7, vanish2 = 9)
  A <- sp$calculate_A(df$mmf_Dose_ffill); d <- sp$calculate_d(df$mmf_Dose_ffill); n <- sp$calculate_n(df$mmf_Dose_ffill)
  score2 <- sigmoid_curve(df$interval_from_mmf_stop_date, A, n, d)
  score2[is.na(df$mmf_Dose_ffill) | is.na(df$interval_from_mmf_stop_date)] <- NA_real_

  df$MMF_ISI_score <- ifelse(is.na(df$MMF_ISI_score), score2, df$MMF_ISI_score)
  df$MMF_ISI_score[is.na(df$MMF_ISI_score)] <- 0
  df
}

## ---- 4.8 Methotrexate ------------------------------------------------------
#' @title run_methotrexate_pipeline
#' @param df dataframe with all the previous ISI score calculated
#' @param conmed Continuous medication frame
run_methotrexate_pipeline <- function(df,conmed) {
  # "Dose_Methotrexate - UATC/L01BA01" and a stop-date column
  # "meth_Stop.Date" are assumed to already exist upstream, as in the notebook.
  df <- merge_continuous_medication(df, conmed, "Methotrexate - UATC/L01BA01", "meth")
  
  dosecol <- "Dose_Methotrexate - UATC/L01BA01"
  df[[dosecol]][df[[dosecol]] < 0.35] <- 0.35
  df[[dosecol]][df[[dosecol]] > 5]    <- 5
  
  

  df <- df %>% arrange(RKD.ID, Date_Of_Visit) %>%
    group_by(RKD.ID) %>%
    mutate(meth_Stop.Date_ffill = zoo::na.locf(meth_Stop.Date, na.rm = FALSE)) %>%
    ungroup()
  df$interval_from_meth_stop_date <- as.numeric(df$Date_Of_Visit - df$meth_Stop.Date_ffill)

  df <- df %>% arrange(RKD.ID, Date_Of_Visit) %>%
    mutate(meth_Dose_ffill = zoo::na.locf(.data[[dosecol]], na.rm = FALSE))
  
  df <- adjust_meth(df)

  df$Methotrexate_ISI_score <- linear_dose_score(df[[dosecol]], min_dose = 0.35, max_dose = 5,
                                                  min_score = 0.10, max_score = 0.55)

  sp <- build_sigmoid_params(A1 = 0.10, A2 = 0.55, dose1 = 0.35, dose2 = 5,
                              d1 = 8, d2 = 10, vanish1 = 10, vanish2 = 14)
  A <- sp$calculate_A(df$meth_Dose_ffill); d <- sp$calculate_d(df$meth_Dose_ffill); n <- sp$calculate_n(df$meth_Dose_ffill)
  score2 <- sigmoid_curve(df$interval_from_meth_stop_date, A, n, d)
  score2[is.na(df$meth_Dose_ffill) | is.na(df$interval_from_meth_stop_date)] <- NA_real_

  df$Methotrexate_ISI_score <- ifelse(is.na(df$Methotrexate_ISI_score), score2, df$Methotrexate_ISI_score)
  df$Methotrexate_ISI_score[is.na(df$Methotrexate_ISI_score)] <- 0

  df$meth_Stop.Date_ffill <- NULL
  df$interval_from_meth_stop_date <- NULL
  df$meth_Dose_ffill <- NULL
  df
}

## ---- 4.9 Avacopan -----------------------------------------------------------
#' @title run_avacopan_pipeline
#' @param df dataframe with all the previous ISI score calculated
run_avacopan_pipeline <- function(df) {
  df$Avacopan_ISI_score <- ifelse(df[["Drug_Avacopan (C5aR inhibitor)"]] == "Avacopan (C5aR inhibitor)", 0.50, 0)
  df$Avacopan_ISI_score[is.na(df$Avacopan_ISI_score)] <- 0
  df
}

# -----------------------------------------------------------------------------
# 5. MASTER ORCHESTRATION FUNCTION
# -----------------------------------------------------------------------------

#' Run the full ISI-score pipeline.
#'
#' @param data1  visit-level clinical data (one row per RKD.ID + Date_Of_Visit),
#'   must already contain: Current.corticosteroid.dose, "Dose_Cyclophosphamide - UATC/L01AA01",
#'   "Dose_Azathioprine - UATC/L04AX01", "Dose_Mycophenolate mofetil - UATC/L04AA06",
#'   "Dose_Methotrexate - UATC/L01BA01", meth_Stop.Date, "Drug_Avacopan (C5aR inhibitor)"
#'   (these are produced by an earlier data-cleaning stage not included in this notebook).
#' @param IV     long-format IV-therapy extract (RKD.ID, IV.therapy, Date.of.IV.therapy,
#'   Dose.of.IV.therapy, Unit.of.dose, ...)
#' @param conmed long-format continuous-medication extract (RKD.ID, Drug, Start.Date,
#'   Stop.Date, Dose, Unit.of.Doses, Frequency, On.going, ...)
#'
#' @return data1 with one row per visit and a final "Cumulative_ISI_score_base" column
#'   (plus every intermediate *_ISI_score component, for auditing).
#' 
#' @import dplyr
#' @import tidyr
#' @import purrr
#' @import stringr
#' @import zoo
#' 
compute_cumulative_isi_score_adjusted <- function(data1, IV, conmed) {

  data1 <- data1 %>% rename(Date_Of_Visit = any_of(c("Date.Of.Visit", "Date_Of_Visit")))
  IV <- IV %>%
    rename(RKD.ID = any_of("RKD ID"),
           IV.therapy = any_of("IV therapy"),
           Date.of.IV.therapy = any_of("Date of IV therapy"),
           Dose.of.IV.therapy = any_of("Dose of IV therapy")) %>%
    mutate(Date.of.IV.therapy = as.Date(Date.of.IV.therapy)) %>%
    arrange(RKD.ID, Date.of.IV.therapy) %>%
    distinct(RKD.ID, Date.of.IV.therapy, IV.therapy, .keep_all = TRUE) %>%
    select(RKD.ID, IV.therapy, Date.of.IV.therapy, Dose.of.IV.therapy,
           Unit.of.dose, any_of("Unit.of.dose...other"))

  conmed <- conmed %>%
    distinct(RKD.ID, Drug, Start.Date, Dose, .keep_all = TRUE) %>%
    mutate(Start.Date = as.Date(Start.Date), Stop.Date = as.Date(Stop.Date))

  df <- run_mtp_pipeline(data1, IV)
  df <- run_cyc_iv_pipeline(df, IV)
  df <- run_rtx_pipeline(df, IV)
  df <- run_cyc_oral_pipeline(df, conmed)
  df <- run_prednisolone_pipeline(df)
  df <- run_aza_pipeline(df, conmed)
  df <- run_mmf_pipeline(df, conmed)
  df <- run_methotrexate_pipeline(df,conmed)
  df <- run_avacopan_pipeline(df)

  df <- cumulative_ITIS(df, c("CYC_Oral_ISI_score", "CYC_IV_ISI_score"), "Cumulative__CYC_ISI_score")

  final_cols <- c("MTP_IV_ISI_score", "RTX_IV_ISI_score", "Cumulative__CYC_ISI_score",
                  "Prednisolone_ISI_score", "Aza_ISI_score", "MMF_ISI_score",
                  "Methotrexate_ISI_score", "Avacopan_ISI_score")
  df <- cumulative_ITIS(df, final_cols, "Cumulative_ISI_score_base")
  df$Cumulative_ISI_score_base_round_2 <- round(df$Cumulative_ISI_score_base, 2)

  df
  
  
}

# -----------------------------------------------------------------------------
# Example usage:
#
# data1  <- read.csv("Redcap_clinical_data_harmonized.csv")
# IV     <- read.csv("Redcap_IVTherapy_data_merged.csv")
# conmed <- read.csv("Redcap_countinuous_medication_data_merged.csv")
#
# result <- compute_cumulative_isi_score(data1, IV, conmed)
# write.csv(result, "Cumulative_ISI_score_base.csv", row.names = FALSE)
# -----------------------------------------------------------------------------
