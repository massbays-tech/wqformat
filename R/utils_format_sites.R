#' Preformat site data from the Blackstone River Coalition
#'
#' @description
#' `prep_brc_sites()` is a helper function for [format_sites()] that
#' pre-formats site data from the Blackstone River Coalition (MA_BRC).
#' \itemize{
#'  \item{Adds column "STATE" with each site's state}
#'  \item{Adds column "WATER_DEPTH_M", fills with values from "WATER_DEPTH_FT"
#'  that have been converted to meters}
#'  \item{Converts values in "CFR" from Yes, No to Coldwater, Warmwater}
#' }
#'
#' @param .data Dataframe
#'
#' @returns
#' Dataframe with adjusted columns and values so the data can be run through
#' [format_site()]
#'
#' @noRd
prep_brc_sites <- function(.data) {
  if (!"WATER_DEPTH_FT" %in% colnames(.data)) {
    .data$WATER_DEPTH_FT <- NA
  }

  .data <- .data |>
    dplyr::mutate(
      "STATE" = dplyr::case_when(
        .data$TOWN %in% c(
          "Burrillville", "Central Falls", "Cumberland", "Glocester", "Lincoln",
          "North Smithfield", "Pawtucket", "Scituate", "Woonsocket"
        ) ~ "RI",
        .data$TOWN %in% c(
          "Attleboro", "Auburn", "Bellingham", "Blackstone", "Boylston",
          "Douglas", "Franklin", "Grafton", "Holden", "Hopedale", "Leicester",
          "Mendon", "Milford", "Millbury", "Millville", "North Attleborough",
          "Northbridge", "Oxford", "Paxton", "Plainville", "Shrewsbury",
          "Smithfield", "Sutton", "Upton", "Uxbridge", "Webster",
          "West Boylston", "Westborough", "Worcester", "Wrentham"
        ) ~ "MA",
        TRUE ~ NA
      )
    ) |>
    dplyr::mutate(
      "WATER_DEPTH_M" = as.numeric(.data$WATER_DEPTH_FT) / 3.28084
    ) |>
    dplyr::mutate(
      "CFR" = dplyr::case_when(
        tolower(.data$CFR) == "no" ~ "Warmwater",
        tolower(.data$CFR) == "yes" ~ "Coldwater",
        TRUE ~ .data$CFR
      )
    )
}

#' Format site data for the Blackstone River Coalition
#'
#' @description
#' `sites_to_brc()` is a helper function for [format_sites()] that formats
#' site data for the Blackstone River Coalition (MA_BRC).
#' \itemize{
#'  \item{Fills empty values in column "WATER_DEPTH_FT" by converting
#'  "WATER_DEPTH_M" to feet}
#'  \item{Converts values in "CFR" from Coldwater, Warmwater to Yes, No}
#'  \item{Removes columns "STATE", "WATER_DEPTH_M"}
#' }
#'
#' @param .data Dataframe
#'
#' @returns
#' Dataframe with adjusted columns and values so it matches the standard format
#' used by the Blackstone River Coalition.
#'
#' @noRd
sites_to_brc <- function(.data) {
  .data |>
    dplyr::mutate(
      "WATER_DEPTH_FT" = dplyr::if_else(
        is.na(as.numeric(.data$WATER_DEPTH_FT)),
        as.numeric(.data$WATER_DEPTH_M) * 3.28084,
        .data$WATER_DEPTH_FT
      )
    ) |>
    dplyr::mutate(
      "CFR" = dplyr::case_when(
        tolower(.data$CFR) == "warmwater" ~ "No",
        tolower(.data$CFR) == "coldwater" ~ "Yes",
        TRUE ~ .data$CFR
      )
    ) |>
    dplyr::select(!dplyr::any_of(c("STATE", "WATER_DEPTH_M")))
}

#' Format site data for wqdashboard
#'
#' @description
#' `sites_to_wqdashboard()` is a helper function for [format_sites()] that
#' formats site data for wqdashboard.
#' \itemize{
#'  \item{Updates "Group" if "Location_Type" includes the string "Ocean"}
#'  \item{Removes column "Location_Type" if empty or `drop_extra_col` is `TRUE`}
#' }
#'
#' @param .data Dataframe
#' @param drop_extra_col Boolean. If `TRUE`, removes column "Location_Type".
#' Default `FALSE`.
#'
#' @returns
#' Updated dataframe
#'
#' @noRd
sites_to_wqdashboard <- function(.data, drop_extra_col = FALSE) {
  dat <- .data |>
    dplyr::mutate(
      "Group" = dplyr::case_when(
        !is.na(.data$Group) ~ .data$Group,
        stringr::str_detect(.data$Location_Type, "Ocean") ~ "Saltwater",
        TRUE ~ NA
      )
    )

  chk <- is.na(dat$Location_Type)
  if (all(chk) || drop_extra_col) {
    dat <- dplyr::select(dat, !"Location_Type")
  }

  dat
}
