#' Parse Indonesian Rupiah market value strings
#'
#' Converts Transfermarkt-style Rupiah strings such as \code{"Rp4,35Mlyr."}
#' or \code{"Rp434,54Jt."} into a numeric value expressed in Rupiah.
#' The Indonesian locale is used, where \code{.} is the thousands separator
#' and \code{,} is the decimal mark. Recognised magnitude suffixes are
#' \code{Mlyr} (miliar, 1e9), \code{Jt} (juta, 1e6) and \code{Rb} (ribu, 1e3).
#'
#' @param x A character vector of Rupiah market value strings.
#'
#' @return A numeric vector of market values in Rupiah. Unparseable or
#'   missing values become \code{NA}.
#'
#' @examples
#' parse_rupiah(c("Rp4,35Mlyr.", "Rp434,54Jt.", "-"))
#'
#' @export
parse_rupiah <- function(x) {

  x <- stringr::str_trim(as.character(x))
  x <- dplyr::na_if(x, "-")
  x <- dplyr::na_if(x, "")

  # Detect magnitude suffix (case-insensitive) before stripping it out.
  multiplier <- dplyr::case_when(
    stringr::str_detect(x, stringr::regex("mlyr", ignore_case = TRUE)) ~ 1e9,
    stringr::str_detect(x, stringr::regex("jt",   ignore_case = TRUE)) ~ 1e6,
    stringr::str_detect(x, stringr::regex("rb",   ignore_case = TRUE)) ~ 1e3,
    TRUE ~ 1
  )

  # Keep only the numeric core (digits, dots and commas) then parse using the
  # Indonesian locale so "4,35" -> 4.35 and "1.234" -> 1234.
  num_str <- stringr::str_extract(x, "[0-9.,]+")
  base <- suppressWarnings(
    readr::parse_number(
      num_str,
      locale = readr::locale(decimal_mark = ",", grouping_mark = ".")
    )
  )

  base * multiplier
}

#' Parse an age value from a raw Transfermarkt string
#'
#' Extracts the age from strings such as \code{"14 Mar 1994 (31)"} by reading
#' the number inside parentheses. Plain numeric strings such as \code{"21"}
#' are also handled.
#'
#' @param x A character vector of raw age strings.
#'
#' @return A numeric vector of ages. Unparseable or missing values become
#'   \code{NA}.
#'
#' @examples
#' parse_age(c("14 Mar 1994 (31)", "21", "-"))
#'
#' @export
parse_age <- function(x) {

  x <- stringr::str_trim(as.character(x))
  x <- dplyr::na_if(x, "-")

  # Prefer the value inside parentheses, e.g. "... (31)" -> 31.
  in_parens <- stringr::str_extract(x, "(?<=\\()\\s*\\d+\\s*(?=\\))")

  # Fall back to a bare number when there are no parentheses (e.g. "21").
  bare <- stringr::str_extract(x, "^\\s*\\d+\\s*$")

  out <- dplyr::coalesce(in_parens, bare)
  suppressWarnings(as.numeric(stringr::str_trim(out)))
}

#' Clean and standardize player database
#'
#' Standardises a raw player data frame scraped from Transfermarkt. The
#' \code{age} column is parsed from strings such as \code{"14 Mar 1994 (31)"}
#' and the \code{market_value_est} column from Rupiah strings such as
#' \code{"Rp4,35Mlyr."}. Rows with a missing or empty \code{name} are dropped.
#'
#' @param df A data frame containing raw player data. Must contain the columns
#'   \code{name}, \code{age} and \code{market_value_est}.
#'
#' @return A cleaned tibble with numeric \code{age} and \code{market_value_est}
#'   columns.
#'
#' @examples
#' df <- data.frame(
#'   name = c("Player A", "Player B"),
#'   age = c("14 Mar 1994 (31)", "24 Mei 2006 (19)"),
#'   market_value_est = c("Rp4,35Mlyr.", "Rp434,54Jt."),
#'   club = c("Club A", "Club B"),
#'   league_country = c("Indonesia", "Indonesia"),
#'   stringsAsFactors = FALSE
#' )
#'
#' clean_player_db(df)
#'
#' @export
clean_player_db <- function(df) {

  if (!is.data.frame(df)) {
    stop("`df` must be a data frame.", call. = FALSE)
  }

  required <- c("name", "age", "market_value_est")
  missing_cols <- setdiff(required, names(df))
  if (length(missing_cols) > 0) {
    stop(
      "`df` is missing required column(s): ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }

  df_clean <- df |>
    dplyr::mutate(
      # age: ambil angka umur dari string tanggal, mis. "... (31)" -> 31
      age = parse_age(age),

      # market value: parse angka Rupiah dengan suffix Mlyr/Jt/Rb
      market_value_est = parse_rupiah(market_value_est)
    )

  # JANGAN drop semuanya — hanya buang baris yang nama kosong
  df_clean |>
    dplyr::filter(!is.na(name), name != "")
}
