# MassWateR ----

#' Prepare result data from MassWateR
#'
#' @description
#' `prep_mwr_results()` is a helper function for [format_results()] that
#' standardizes MassWateR result data.
#' \itemize{
#'  \item{Transfers "BDL" and "AQL" values from "Result Value" to "Result
#'  Measure Qualifier".}
#'  \item{Data in "QC Reference Value" is copied to its own row.}
#'  \item{Adds column "Detection Limit Unit"}
#' }
#'
#' @param .data Dataframe
#'
#' @returns Dataframe matching the standard format used by [format_results()]
#'
#' @noRd
prep_mwr_results <- function(.data) {
  # Prep data
  .data[["Result Value"]] <- as.character(.data[["Result Value"]])
  .data[["QC Reference Value"]] <- as.character(.data[["QC Reference Value"]])

  # Set variables
  qc_ref <- c(
    "Quality Control Sample-Field Replicate",
    "Quality Control Sample-Lab Duplicate 2",
    "Quality Control Sample-Lab Spike Target",
    "Quality Control Field Replicate Msr/Obs",
    "Quality Control-Meter Lab Duplicate 2",
    "Quality Control-Calibration Check Buffer"
  )
  names(qc_ref) <- c(
    "Sample-Routine",
    "Quality Control Sample-Lab Duplicate",
    "Quality Control Sample-Lab Spike",
    "Field Msr/Obs",
    "Quality Control-Meter Lab Duplicate",
    "Quality Control-Calibration Check"
  )

  .data |>
    # Send QC Reference Value to own row
    dplyr::mutate(
      "QC Reference Value" = dplyr::if_else(
        is.na(.data[["QC Reference Value"]]),
        NA,
        paste0("NA|", .data[["QC Reference Value"]])
      )
    ) |>
    tidyr::separate_longer_delim(dplyr::all_of("QC Reference Value"), "|") |>
    # Update new rows
    dplyr::mutate(
      "QC Reference Value" = dplyr::if_else(
        .data[["QC Reference Value"]] == "NA",
        NA,
        .data[["QC Reference Value"]]
      )
    ) |>
    dplyr::mutate(
      "Result Value" = dplyr::if_else(
        is.na(.data[["QC Reference Value"]]),
        .data[["Result Value"]],
        .data[["QC Reference Value"]]
      )
    ) |>
    dplyr::mutate(
      "Activity Type" = dplyr::if_else(
        .data[["Activity Type"]] %in% names(qc_ref) &
          !is.na(.data[["QC Reference Value"]]),
        unname(qc_ref[.data[["Activity Type"]]]),
        .data[["Activity Type"]]
      )
    ) |>
    # Update qualifiers, result value
    dplyr::mutate(
      "Result Measure Qualifier" = dplyr::case_when(
        .data[["Result Value"]] == "BDL" ~ "DL",
        .data[["Result Value"]] == "AQL" ~ "GT",
        TRUE ~ .data[["Result Measure Qualifier"]]
      )
    ) |>
    dplyr::mutate(
      "Result Value" = dplyr::if_else(
        .data[["Result Value"]] %in% c("BDL", "AQL"),
        NA,
        .data[["Result Value"]]
      )
    ) |>
    # Final column adjustments
    dplyr::select(!"QC Reference Value") |>
    col_to_numeric("Result Value") |>
    dplyr::mutate("Quantitation Limit Unit" = .data[["Result Unit"]])
}

#' Add QC Reference Value to MassWateR result data
#'
#' @description
#' `add_qc_ref()` is a helper function for [results_to_mwr()] that
#' transfers duplicate values to "QC Reference Value"
#'
#' @param .data Dataframe
#'
#' @returns Updated dataframe where rows with duplicate samples have been
#' removed, and their values transferred to the "QC Reference Value" column in
#' the matching row.
#'
#' @noRd
add_qc_ref <- function(.data) {
  # Set variables
  qc_ref <- c(
    "Sample-Routine",
    "Quality Control Sample-Lab Duplicate",
    "Quality Control Sample-Lab Spike",
    "Field Msr/Obs",
    "Quality Control-Meter Lab Duplicate",
    "Quality Control-Calibration Check"
  )
  names(qc_ref) <- c(
    "Quality Control Sample-Field Replicate",
    "Quality Control Sample-Lab Duplicate 2",
    "Quality Control Sample-Lab Spike Target",
    "Quality Control Field Replicate Msr/Obs",
    "Quality Control-Meter Lab Duplicate 2",
    "Quality Control-Calibration Check Buffer"
  )

  # Check - any rows with duplicate/replicate data?
  chk <- .data[["Activity Type"]] %in% c(qc_ref, names(qc_ref)) &
    is.na(.data[["QC Reference Value"]])

  if (all(!chk)) {
    return(.data) # no duplicates, return original data
  }

  # Split data in two categories: possible duplicates, leave as-is
  dat1 <- .data[which(chk), ] # possible duplicate/replicate
  dat2 <- .data[which(!chk), ] # leave as-is

  # Prep duplicate data
  # - Add activity type category
  # - Sort rows with replicate samples AFTER initial samples
  dat1 <- dat1 |>
    dplyr::mutate(
      "temp_activity" = dplyr::if_else(
        .data[["Activity Type"]] %in% names(qc_ref),
        qc_ref[.data[["Activity Type"]]],
        .data[["Activity Type"]]
      )
    ) |>
    dplyr::mutate(
      "temp_rank" = dplyr::if_else(
        .data[["Activity Type"]] %in% names(qc_ref), 2, 1
      )
    ) |>
    dplyr::arrange(.data$temp_rank) |>
    dplyr::select(!"temp_rank")

  # Group data, check for paired data
  group_col <- setdiff(
    colnames(dat1),
    c(
      "Activity Type", "Result Value", "Result Measure Qualifier",
      "Local Record ID", "Result Comment"
    )
  )

  dat_temp <- dat1 |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_col))) |>
    dplyr::add_count()

  chk <- dat_temp$n == 2
  chk2 <- dat_temp$n > 2

  if (any(chk2)) {
    bad_rows <- which(chk2)

    warning(
      "Unable to set QC Reference Value if more than 2 matching samples. ",
      "Check row(s): ", paste(bad_rows, collapse = ", "),
      call. = FALSE
    )
  }

  if (all(!chk)) {
    return(.data) # no pairs found, return original data
  } else if (any(!chk)) {
    # send non-pairs to dat2
    dat_temp <- dat1[which(!chk), ] |>
      dplyr::select(!"temp_activity")
    dat2 <- rbind(dat2, dat_temp)

    # set dat1 to true pairs
    dat1 <- dat1[which(chk), ]
  }

  # Combine duplicate rows
  dat1 <- dat1 |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_col))) |>
    dplyr::summarize(
      "Activity Type" = dplyr::first(.data[["Activity Type"]]),
      "Result Value" = stringr::str_flatten(.data[["Result Value"]], "|"),
      "Result Measure Qualifier" = stringr::str_flatten(
        .data[["Result Measure Qualifier"]],
        collapse = ",",
        na.rm = TRUE
      ),
      "Local Record ID" = stringr::str_flatten(
        .data[["Local Record ID"]],
        collapse = "; ",
        na.rm = TRUE
      ),
      "Result Comment" = stringr::str_flatten(
        .data[["Result Comment"]],
        collapse = "; ",
        na.rm = TRUE
      ),
      .groups = "drop"
    )

  # Edit concatenated columns to remove duplicate strings
  dat1 <- dat1 |>
    dplyr::mutate(
      "Result Measure Qualifier" = dplyr::if_else(
        .data[["Result Measure Qualifier"]] %in% c(NA, ""),
        NA,
        sapply(
          .data[["Result Measure Qualifier"]],
          function(x) str_unique(x),
          USE.NAMES = FALSE
        )
      )
    ) |>
    dplyr::mutate(
      "Local Record ID" = dplyr::if_else(
        .data[["Local Record ID"]] %in% c(NA, ""),
        NA,
        sapply(
          .data[["Local Record ID"]],
          function(x) str_unique(x, "; "),
          USE.NAMES = FALSE
        )
      )
    ) |>
    dplyr::mutate(
      "Result Comment" = dplyr::if_else(
        .data[["Result Comment"]] %in% c(NA, ""),
        NA,
        sapply(
          .data[["Result Comment"]],
          function(x) str_unique(x, "; "),
          USE.NAMES = FALSE
        )
      )
    ) |>
    # Set QC Reference Value, Result Value
    dplyr::mutate(
      "QC Reference Value" = dplyr::if_else(
        grepl("\\|", .data[["Result Value"]]),
        stringr::str_split_i(.data[["Result Value"]], "\\|", 2),
        .data[["QC Reference Value"]]
      )
    ) |>
    dplyr::mutate(
      "Result Value" = dplyr::if_else(
        grepl("\\|", .data[["Result Value"]]),
        stringr::str_split_i(.data[["Result Value"]], "\\|", 1),
        .data[["Result Value"]]
      )
    ) |>
    # Drop extra column
    dplyr::select(!"temp_activity")

  # Join data, fix formatting
  dat <- rbind(dat1, dat2)

  # Adjust formatting
  dat <- as.data.frame(dat) |>
    dplyr::arrange(
      .data[["Activity Start Date"]],
      .data[["Activity Start Time"]]
    )
}

#' Results to MassWateR
#'
#' @description
#' `results_to_mwr()` is a helper function for [format_results()] that
#' formats result data for MassWateR.
#' \itemize{
#'  \item{Updates "Result Value" and "Result Measure Qualifier" for over-detects
#'  and under-detects}
#'  \item{Transfers duplicate values to "QC Reference Value"}
#'  \item{Standardizes units}
#' }
#'
#' @param .data Dataframe
#'
#' @returns Dataframe matching the standard format used by MassWateR
#'
#' @noRd
results_to_mwr <- function(.data) {
  # Prep data
  .data[["Result Value"]] <- as.character(.data[["Result Value"]])
  .data[["QC Reference Value"]] <- as.character(.data[["QC Reference Value"]])

  column_order <- colnames(.data)

  # Update qualifiers, result value; standardize units
  q_under <- c(
    "<2B", "2-5B", "BQL", "BRL", "D>T", "DL", "IDL", "K", "LTGTE", "U", "BDL"
  )
  q_over <- c("GT", "E", "EE", "AQL")

  message("\tStandardizing units")
  # Remove q_under, q_over string values from `Result Value` & store for later
  dat <- dplyr::mutate(.data, "temp_val" = .data$`Result Value`)

  chk <- .data$`Result Value` %in% c(q_under, q_over)
  if (any(chk)) {
    dat[which(chk), "Result Value"] <- NA
  }

  # Update units
  dat <- dat |>
    standardize_units(
      "Characteristic Name",
      "Result Value",
      "Result Unit",
      "masswater"
    ) |>
    standardize_units_across(
      "Result Unit",
      "Quantitation Limit Unit",
      "Quantitation Limit",
      "masswater"
    ) |>
    dplyr::mutate("Result Value" = as.character(.data$`Result Value`)) |>
    dplyr::mutate(
      "Result Value" = dplyr::case_when(
        .data[["Result Measure Qualifier"]] %in% q_under ~ "BDL",
        .data[["Result Measure Qualifier"]] %in% q_over ~ "AQL",
        .data$temp_val %in% q_under ~ "BDL",
        .data$temp_val %in% q_over ~ "AQL",
        TRUE ~ .data[["Result Value"]]
      )
    ) |>
    dplyr::select(!"temp_val") |>
    dplyr::mutate(
      "Result Measure Qualifier" = dplyr::if_else(
        .data[["Result Measure Qualifier"]] %in% c(q_under, q_over),
        NA,
        .data[["Result Measure Qualifier"]]
      )
    )

  chk <- dat[["Result Unit"]] == dat[["Quantitation Limit Unit"]] |
    is.na(dat[["Quantitation Limit Unit"]])
  if (all(chk)) {
    dat[["Quantitation Limit Unit"]] <- NULL
  }

  # Depth check - set default to "Surface" for select parameters
  # Eg depth, height, wind, etc
  surface_params <- c(
    "Depth", "Secchi Depth", "Depth, Secchi disk depth", "Gage", "Height, gage",
    "Air Temp", "Temperature, air", "Cloud cover", "Wind direction, horizontal",
    "Wind force, Beaufort scale"
  )
  chk <- is.na(dat$`Activity Depth/Height Measure`) &
    is.na(dat$`Activity Relative Depth Name`) &
    dat$`Characteristic Name` %in% surface_params

  if (any(chk)) {
    message("\tUpdating relative depth for select parameters")
    dat[which(chk), "Activity Relative Depth Name"] <- "Surface"
  }

  # Transfer duplicate samples to QC Reference Value
  message("\tAdding QC Reference Value")
  dat <- add_qc_ref(dat) |>
    dplyr::mutate(
      "Activity Type" = dplyr::if_else(
        .data[["Activity Type"]] == "Quality Control Field Replicate Msr/Obs",
        "Field Msr/Obs",
        .data[["Activity Type"]]
      )
    )

  # Adjust formatting
  dat <- dat |>
    dplyr::select(dplyr::any_of(column_order)) |>
    col_to_numeric("Result Value") |>
    col_to_numeric("QC Reference Value")
}

# wqdashboard ----

#' Results to wqdashboard
#'
#' @description
#' `results_to_wqd()` is a helper function for [format_results()] that
#' formats result data for wqdashboard.
#' \itemize{
#'  \item{Checks if Detection_Limit_Type is an upper limit; updates
#'  Lower_Detection_Limit and Upper_Detection_Limit accordingly}
#'  \item{Converts depth from feet to meters}
#' }
#'
#' @param .data Dataframe
#'
#' @returns Dataframe matching the format used by wqdashboard
#'
#' @noRd
results_to_wqd <- function(.data) {
  # Update depth, pH units
  dat <- .data |>
    col_to_numeric("Depth", silent = FALSE) |>
    set_units("Depth", "Depth_Unit", "m", unit_format = "wqdashboard") |>
    dplyr::mutate(
      "Result_Unit" = dplyr::if_else(
        .data$Parameter == "pH" & is.na(.data$Result_Unit),
        "None",
        .data$Result_Unit
      )
    )

  # Adjust detection limits
  chk <- is.na(dat$Detection_Limit_Type)
  if (all(chk)) {
    dat$Detection_Limit_Type <- NULL
    return(dat)
  }

  dat |>
    dplyr::mutate(
      "Upper_Detection_Limit" = dplyr::if_else(
        grepl("upper", .data$Detection_Limit_Type, ignore.case = TRUE) &
          is.na(.data$Upper_Detection_Limit),
        .data$Lower_Detection_Limit,
        .data$Upper_Detection_Limit
      )
    ) |>
    dplyr::mutate(
      "Lower_Detection_Limit" = dplyr::if_else(
        grepl("upper", .data$Detection_Limit_Type, ignore.case = TRUE),
        NA,
        .data$Lower_Detection_Limit
      )
    )
}

# WQX -----

#' Prepare result data from WQX
#'
#' @description
#' `prep_wqx_results()` is a helper function for [format_results()] that
#' standardizes WQX result data.
#' \itemize{
#'  \item{Uses "Result Detection Condition" to update "Result Measure
#'  Qualifier"}
#' }
#'
#' @param .data Dataframe
#'
#' @returns Dataframe matching the standard format used by [format_results()]
#'
#' @noRd
prep_wqx_results <- function(.data) {
  # Update qualifiers
  .data |>
    dplyr::mutate(
      "Result Measure Qualifier" = dplyr::case_when(
        !is.na(.data[["Result Measure Qualifier"]]) ~
          .data[["Result Measure Qualifier"]],
        .data[["Result Detection Condition"]] %in%
          c("Detected Not Quantified", "Present Below Quantification Limit") ~
          "BQL",
        .data[["Result Detection Condition"]] == "Not Reported" ~ "NRR",
        .data[["Result Detection Condition"]] ==
          "Present Above Quantification Limit" ~ "GT",
        .data[["Result Detection Condition"]] == "Not Detected" ~ "DL",
        .data[["Result Detection Condition"]] == "Trace" ~ "TR",
        TRUE ~ NA
      )
    )
}

#' Results to WQX
#'
#' @description
#' `results_to_wqx()` is a helper function for [format_results()] that
#' formats result data for WQX
#' \itemize{
#'  \item{Uses "Result Measure Qualifier" to update "Result Detection
#'  Condition"}
#' }
#'
#' @param .data Dataframe
#'
#' @inheritParams format_results
#'
#' @returns Dataframe matching the standard format used by WQX
#'
#' @noRd
results_to_wqx <- function(.data) {
  # Update Result Detection Condition
  .data |>
    dplyr::mutate(
      "Result Detection Condition" = dplyr::case_when(
        !is.na(.data[["Result Detection Condition"]]) ~
          .data[["Result Detection Condition"]],
        .data[["Result Measure Qualifier"]] %in% c("2-5B", "D>T") ~
          "Detected Not Quantified",
        .data[["Result Measure Qualifier"]] == "NRR" ~ "Not Reported",
        .data[["Result Measure Qualifier"]] == "GT" ~
          "Present Above Quantification Limit",
        .data[["Result Measure Qualifier"]] == "DL" ~ "Not Detected",
        .data[["Result Measure Qualifier"]] == "BQL" ~
          "Present Below Quantification Limit",
        .data[["Result Measure Qualifier"]] == "TR" ~ "Trace",
        TRUE ~ NA
      )
    )
}

# MA_BRC ----

#' Preformat result data from the Blackstone River Coalition
#'
#' @description
#' `prep_brc_results()` is a helper function for [format_results()] that
#' standardizes result data from the Blackstone River Coalition (MA_BRC).
#' \itemize{
#'  \item{Adds columns "DATE", "TIME", "ACTIVITY_TYPE", "DEPTH_CATEGORY",
#'  "PROJECT_ID"}
#' }
#'
#' @param .data Input Dataframe
#' @param date_format String. Date format. Uses the same formatting as
#' [lubridate::parse_date_time()]. Default value is "Y-m-d H:M".
#' @param tz String. Timezone. Default value is "America/New York".
#'
#' @returns Dataframe matching the standard format used by [format_results()]
#'
#' @noRd
prep_brc_results <- function(.data, date_format = "Y-m-d H:M",
                             tz = "America/New_York") {
  .data |>
    col_to_date(
      "DATE_TIME",
      date_format = date_format,
      tz = tz,
      datetime = TRUE
    ) |>
    dplyr::mutate("DATE" = as.Date(.data$DATE_TIME, tz = tz)) |>
    dplyr::mutate("TIME" = format(.data$DATE_TIME, "%H:%M")) |>
    dplyr::mutate(
      "ACTIVITY_TYPE" = dplyr::case_when(
        grepl("Field Blank", .data$PARAMETER, fixed = TRUE) ~ "Field Blank",
        grepl("Lab Blank", .data$PARAMETER, fixed = TRUE) ~ "Lab Blank",
        grepl("Replicate", .data$PARAMETER, fixed = TRUE) ~ "Replicate",
        TRUE ~ "Grab"
      )
    ) |>
    dplyr::mutate(
      "PARAMETER" = dplyr::case_when(
        .data$ACTIVITY_TYPE == "Field Blank" ~
          gsub(" Field Blank", "", .data$PARAMETER),
        .data$ACTIVITY_TYPE == "Lab Blank" ~
          gsub(" Lab Blank", "", .data$PARAMETER),
        .data$ACTIVITY_TYPE == "Replicate" ~
          gsub(" Replicate", "", .data$PARAMETER),
        TRUE ~ .data$PARAMETER
      )
    ) |>
    dplyr::mutate(
      "DEPTH_CATEGORY" = dplyr::if_else(
        .data$PARAMETER == "Water Depth",
        NA,
        "Surface"
      )
    ) |>
    dplyr::mutate("PROJECT_ID" = "BRC")
}

#' Results to Blackstone River Coalition
#'
#' @description
#' `results_to_brc()` is a helper function for [format_results()] that
#' formats result data for the Blackstone River Coalition (MA_BRC).
#' \itemize{
#'  \item{Uses "DATE", "TIME" columns to fill "DATE_TIME" column}
#'  \item{Uses "ACTIVITY_TYPE" column to update "PARAMETER" column}
#'  \item{Adds column "UNIQUE_ID"}
#'  \item{Removes columns "DATE", "TIME", "ACTIVITY_TYPE", "DEPTH_CATEGORY",
#'  "PROJECT_ID"}
#' }
#'
#' @param .data Dataframe
#'
#' @returns
#' Dataframe matching the standard format used by the Blackstone River
#' Coalition.
#'
#' @noRd
results_to_brc <- function(.data) {
  .data |>
    dplyr::mutate("DATE_TIME" = paste(.data$DATE, .data$TIME)) |>
    dplyr::mutate(
      "PARAMETER" = dplyr::if_else(
        .data$ACTIVITY_TYPE %in% c("Field Blank", "Lab Blank", "Replicate"),
        paste(.data$PARAMETER, .data$ACTIVITY_TYPE),
        .data$PARAMETER
      )
    ) |>
    dplyr::mutate(
      "UNIQUE_ID" = dplyr::case_when(
        .data$PARAMETER == "Air Temperature" ~ "TAC",
        .data$PARAMETER == "Conductivity" ~ "COND",
        .data$PARAMETER == "Conductivity Replicate" ~ "CONDR",
        .data$PARAMETER == "Dissolved Oxy Saturation" ~ "OXYSAT",
        .data$PARAMETER == "Dissolved Oxygen" ~ "DOXY",
        .data$PARAMETER == "E. coli" ~ "ECOL",
        .data$PARAMETER == "E. coli Field Blank" ~ "ECOLFB",
        .data$PARAMETER == "E. coli Lab Blank" ~ "ECOLB",
        .data$PARAMETER == "E. coli Replicate" ~ "ECOLR",
        .data$PARAMETER == "Nitrate" ~ "NO3",
        .data$PARAMETER == "Nitrate Replicate" ~ "NO3R",
        .data$PARAMETER == "Orthophosphate" ~ "PO4",
        .data$PARAMETER == "Orthophosphate Replicate" ~ "PO4R",
        .data$PARAMETER == "Turbidity" ~ "TURB1",
        .data$PARAMETER == "Turbidity Replicate" ~ "TURBR",
        .data$PARAMETER == "Water Temperature" ~ "TWC",
        TRUE ~ ""
      )
    ) |>
    dplyr::mutate(
      "UNIQUE_ID" = paste(
        .data$SITE_BRC_CODE, .data$DATE_TIME, .data$UNIQUE_ID,
        sep = "_"
      )
    ) |>
    dplyr::relocate("DATE_TIME", .after = "SITE_BRC_CODE") |>
    dplyr::select(
      !dplyr::any_of(
        c("DATE", "TIME", "ACTIVITY_TYPE", "DEPTH_CATEGORY", "PROJECT_ID")
      )
    )
}

# ME_FOCB -----

#' Preformat result data from Friends of Casco Bay
#'
#' @description
#' `prep_focb_results()` is a helper function for [format_results()] that
#' standardizes result data from Friends of Casco Bay (ME_FOCB).
#' \itemize{
#'  \item{Adds columns "Sample Depth Unit", "Detection Limit Unit"}
#'  \item{Pivots table from wide to long}
#' }
#'
#' @param .data Dataframe
#'
#' @inheritParams col_to_date
#'
#' @returns Dataframe matching the standard format used by [format_results()]
#'
#' @noRd
prep_focb_results <- function(.data, date_format = "m/d/y") {
  # Fix column names
  chk <- grepl("\\.", colnames(.data))
  if (any(chk)) {
    colnames(.data) <- gsub("_mg\\.L|_mg\\l|MG\\.L", "_mg/L", colnames(.data))
    colnames(.data) <- gsub("_ug\\.L|_ug\\l|UG\\.L", "_ug/L", colnames(.data))
    colnames(.data) <- gsub("_\\.", "_%", colnames(.data))
    colnames(.data) <- gsub("\\.", " ", colnames(.data))
  }

  # Add columns
  dat <- .data |>
    dplyr::mutate("Project" = "FRIENDS OF CASCO BAY ALL SITES") |>
    dplyr::mutate("Sampled By" = "FRIENDS OF CASCO BAY")

  chk <- grepl("Sample Depth", colnames(dat))
  if (any(chk) && !"Sample Depth Unit" %in% colnames(dat)) {
    dat[["Sample Depth Unit"]] <- "m"
  }

  if ("QC Type" %in% colnames(dat)) {
    dat <- dat |>
      dplyr::mutate(
        "QC Type" = dplyr::if_else(
          is.na(.data[["QC Type"]]),
          "Field Measurement",
          .data[["QC Type"]]
        )
      )
  } else {
    dat[["QC Type"]] <- "Field Measurement"
  }

  # Check if table is long, else make long
  if (!"Parameter" %in% colnames(dat)) {
    keep_col <- c(
      "SiteID", "Site ID", "Sample ID", "Date", "Time", "Sample Depth_m",
      "Sample Depth m", "Sample Depth Unit", "Project", "Sampled By",
      "Sample Type", "QC Type"
    )
    pivot_col <- setdiff(colnames(dat), keep_col)

    dat <- wide_param_to_long(dat, pivot_col)
  }

  # Calc gap between Sample Date & Analysis Date
  if ("Date" %in% colnames(dat) && !"Sample Date" %in% colnames(dat)) {
    dat <- dplyr::rename(dat, "Sample Date" = "Date")
  }

  if (all(c("Sample Date", "Analysis Date") %in% colnames(dat))) {
    dat <- dat |>
      col_to_date("Sample Date", date_format = date_format) |>
      col_to_date("Analysis Date", date_format = date_format) |>
      dplyr::mutate(
        "temp_gap" = as.numeric(
          .data[["Analysis Date"]] - .data[["Sample Date"]]
        )
      )
  } else {
    dat$temp_gap <- 0
  }

  # Add qualifiers, Detection Limit Unit
  dat |>
    dplyr::mutate(
      "Parameter" = dplyr::if_else(
        grepl("total nitrogen mixed forms", tolower(.data$Parameter)),
        "TN as N",
        .data$Parameter
      )
    ) |>
    dplyr::mutate(
      "Unit" = dplyr::if_else(
        tolower(.data$Parameter) == "ph",
        "STU",
        .data$Unit
      )
    ) |>
    dplyr::mutate(
      "Qualifier" = dplyr::case_when(
        tolower(.data$Result) == "bsv" ~ "G",
        tolower(.data$Parameter) == "tn as n" & .data$temp_gap > 28 ~ "J",
        TRUE ~ NA
      )
    ) |>
    dplyr::mutate(
      "Result" = dplyr::if_else(
        tolower(.data$Result) == "bsv",
        NA,
        .data$Result
      )
    ) |>
    col_to_numeric("Result") |>
    dplyr::mutate("Detection Limit Unit" = .data$Unit) |>
    dplyr::select(!"temp_gap")
}

#' Format result data for Friends of Casco Bay
#'
#' @description
#' `results_to_focb()` is a helper function for [format_results()] that
#' formats result data for Friends of Casco Bay (ME_FOCB).
#' \itemize{
#'  \item{Ensures MDL uses same units as Results}
#'  \item{Drops column "Detection Limit Unit"}
#' }
#'
#' @param .data Dataframe
#'
#' @returns Dataframe matching the format used by Friends of Casco Bay (ME_FOCB)
#'
#' @noRd
results_to_focb <- function(.data) {
  dat <- .data |>
    standardize_units_across(
      "Unit",
      "Detection Limit Unit",
      c("RL", "MDL"),
      "me_focb"
    )

  chk <- dat$Unit == dat[["Detection Limit Unit"]]
  if (all(chk)) {
    dat[["Detection Limit Unit"]] <- NULL
  }

  dat
}

# ME_DEP -----

#' Preformat result data from Maine DEP
#'
#' @description
#' `prep_me_dep_results()` is a helper function for [format_results()] that
#' standardizes result data from Maine DEP (ME_DEP).
#' \itemize{
#'  \item{Concatenates all comments in column "SAMPLE_COMMENTS"}
#'  \item{Sets "QC_TYPE" `NA` values to "NOT APPLICABLE (NORMAL ENVIRONMENTAL
#'  SAMPLE)"}
#'  \item{Adds column "DETECTION_LIMIT_UNIT}
#' }
#'
#' @param .data Dataframe
#'
#' @returns Dataframe matching the standard format used by [format_results()]
#'
#' @noRd
prep_me_dep_results <- function(.data) {
  .data |>
    concat_col(
      c("LAB_QUALIFIER", "VALIDATION_QUALIFIER"),
      "LAB_QUALIFIER"
    ) |>
    concat_col(
      c("LAB_COMMENT", "SAMPLE_COMMENTS", "VALIDATION_COMMENT"),
      "SAMPLE_COMMENTS",
      concat = TRUE
    ) |>
    dplyr::mutate(
      "QC_TYPE" = dplyr::if_else(
        is.na(.data$QC_TYPE),
        "NOT APPLICABLE (NORMAL ENVIRONMENTAL SAMPLE)",
        .data$QC_TYPE
      )
    ) |>
    dplyr::mutate("DETECTION_LIMIT_UNIT" = .data$PARAMETER_UNITS)
}

#' Format result data for Maine DEP
#'
#' @description
#' `results_to_focb()` is a helper function for [format_results()] that
#' formats result data for Maine DEP (ME_DEP).
#' \itemize{
#'  \item{Ensures MDL uses same units as Results}
#'  \item{Drops column "DETECTION_LIMIT_UNIT"}
#' }
#'
#' @param .data Dataframe
#'
#' @returns Dataframe matching the format used by Maine DEP (ME_DEP)
#'
#' @noRd
results_to_me_dep <- function(.data) {
  dat <- .data |>
    standardize_units_across(
      "PARAMETER_UNITS",
      "DETECTION_LIMIT_UNIT",
      c("REPORTING_LIMIT", "MDL"),
      "me_dep"
    ) |>
    dplyr::mutate(
      "LAB_QUALIFIER" = dplyr::if_else(
        is.na(.data$LAB_QUALIFIER) & .data$PARAMETER_NAME == "CHLOROPHYLL",
        "J", .data$LAB_QUALIFIER
      )
    )

  chk <- dat$PARAMETER_UNITS == dat$DETECTION_LIMIT_UNIT
  if (all(chk)) {
    dat$DETECTION_LIMIT_UNIT <- NULL
  }

  dat
}

# RI_DEM / RI_WW ----

#' Results to RI DEM/Watershed Watch
#'
#' @description
#' `results_to_wqd()` is a helper function for [format_results()] that
#' formats result data for RI DEM and/or Watershed Watch.
#' \itemize{
#'  \item{Converts "Depth" to meters}
#'  \item{Drops column "Depth Unit"}
#' }
#'
#' @param .data Dataframe
#'
#' @returns Dataframe matching the format used by RI DEM and RI Watershed Watch
#'
#' @noRd
results_to_ridem <- function(.data) {
  dat <- .data |>
    col_to_numeric("Depth", silent = FALSE) |>
    set_units("Depth", "Depth Unit", "m", unit_format = "ri_dem", silent = TRUE)

  chk <- dat[["Depth Unit"]] == "m"
  if (all(chk)) {
    dat[["Depth Unit"]] <- NULL
  } else {
    warning(
      "Unable to convert all Depth values to meters. Check rows: ",
      paste(which(!chk), collapse = ", ")
    )
  }

  dat
}
