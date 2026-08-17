#' Initialize Real Scout directories
#'
#' Creates the \code{raw} and \code{processed} sub-directories used to store
#' scouting data. By default these are created under a per-user data directory
#' returned by \code{\link[tools]{R_user_dir}}, which is CRAN-compliant.
#'
#' @param base_dir Character. Base directory in which to create the
#'   \code{raw} and \code{processed} sub-directories. Defaults to
#'   \code{tools::R_user_dir("indonesiaFootballScoutR", "data")}.
#'
#' @return Invisibly, a named character vector with the created \code{raw} and
#'   \code{processed} paths.
#'
#' @examples
#' init_real_scout(base_dir = tempfile("scout"))
#'
#' @export
init_real_scout <- function(
    base_dir = tools::R_user_dir("indonesiaFootballScoutR", "data")
) {

  raw <- file.path(base_dir, "raw")
  processed <- file.path(base_dir, "processed")

  dir.create(raw, recursive = TRUE, showWarnings = FALSE)
  dir.create(processed, recursive = TRUE, showWarnings = FALSE)

  invisible(c(raw = raw, processed = processed))
}

# A small pool of desktop browser User-Agent strings. Rotating between them
# reduces the chance of a single fingerprint being blocked by the server.
.user_agents <- c(
  paste0(
    "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 ",
    "(KHTML, like Gecko) Chrome/122.0.0.0 Safari/537.36"
  ),
  paste0(
    "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/605.1.15 ",
    "(KHTML, like Gecko) Version/17.3 Safari/605.1.15"
  ),
  paste0(
    "Mozilla/5.0 (X11; Linux x86_64; rv:123.0) Gecko/20100101 Firefox/123.0"
  ),
  paste0(
    "Mozilla/5.0 (Windows NT 10.0; Win64; x64; rv:123.0) ",
    "Gecko/20100101 Firefox/123.0"
  )
)

#' Read an HTML page with a rotating User-Agent
#'
#' Internal helper that fetches a URL using a randomly chosen User-Agent
#' string and returns the parsed HTML document. Network and parsing errors
#' are caught and returned as \code{NULL} so that a single failing page does
#' not abort a whole scraping run.
#'
#' @param url Character. The URL to fetch.
#'
#' @return An \code{xml_document}, or \code{NULL} on failure.
#'
#' @keywords internal
read_html_rotating <- function(url) {

  ua <- sample(.user_agents, 1)

  tryCatch(
    {
      resp <- httr::GET(url, httr::user_agent(ua), httr::timeout(30))
      httr::stop_for_status(resp)
      rvest::read_html(resp)
    },
    error = function(e) {
      warning("Failed to read ", url, ": ", conditionMessage(e), call. = FALSE)
      NULL
    }
  )
}

#' Scrape one league from Transfermarkt
#'
#' @param league_url URL liga Transfermarkt
#' @param league_country Nama liga / negara
#'
#' @return A tibble of players across all clubs in the league. Clubs that fail
#'   to load are skipped with a warning.
#'
#' @examples
#' \dontrun{
#' scrape_league(
#'   "https://www.transfermarkt.co.id/super-league/startseite/wettbewerb/IN1L",
#'   league_country = "Indonesia - Liga 1"
#' )
#' }
#'
#' @export
scrape_league <- function(
    league_url,
    league_country = "Unknown League"
) {

  page <- read_html_rotating(league_url)
  if (is.null(page)) {
    warning("Could not load league page: ", league_url, call. = FALSE)
    return(tibble::tibble())
  }

  clubs <- page |>
    rvest::html_nodes("td.hauptlink a") |>
    rvest::html_attr("href")

  # Keep only genuine club links (Transfermarkt club URLs contain "/verein/").
  clubs <- unique(clubs[!is.na(clubs) & grepl("/verein/", clubs)])

  if (length(clubs) == 0) {
    warning("No club links found on league page: ", league_url, call. = FALSE)
    return(tibble::tibble())
  }

  club_links <- paste0("https://www.transfermarkt.co.id", clubs)

  purrr::map_dfr(club_links, function(club_url) {
    tryCatch(
      scrape_club(club_url = club_url, league_country = league_country),
      error = function(e) {
        warning(
          "Skipping club ", club_url, ": ", conditionMessage(e),
          call. = FALSE
        )
        tibble::tibble()
      }
    )
  })
}

#' Scrape all players from a club
#'
#' @param club_url URL of the club page
#' @param league_country Character. League or country name
#'
#' @return A tibble of players. Returns an empty tibble if the page cannot be
#'   loaded.
#'
#' @examples
#' \dontrun{
#' scrape_club(
#'   "https://www.transfermarkt.co.id/persib-bandung/startseite/verein/3958",
#'   league_country = "Indonesia - Liga 1"
#' )
#' }
#'
#' @export
scrape_club <- function(club_url, league_country = "Unknown League") {

  # Polite delay to avoid hammering the server.
  Sys.sleep(stats::runif(1, 2, 4))

  page <- read_html_rotating(club_url)
  if (is.null(page)) {
    return(tibble::tibble())
  }

  club_name <- page |>
    rvest::html_node("h1") |>
    rvest::html_text(trim = TRUE)

  players <- page |>
    rvest::html_nodes("tr.odd, tr.even")

  if (length(players) == 0) {
    return(tibble::tibble())
  }

  purrr::map_dfr(players, function(p) {
    scrape_player(p) |>
      dplyr::mutate(
        club = club_name,
        league_country = league_country
      )
  })
}


#' Scrape a single player row
#'
#' @param node HTML node corresponding to a player row
#'
#' @return A tibble with one row of player information (\code{name},
#'   \code{age}, \code{market_value_est}).
#'
#' @examples
#' node <- rvest::minimal_html(
#'   "<table><tr class='odd'>
#'      <td class='hauptlink'><a>Player A</a></td>
#'      <td class='zentriert'></td>
#'      <td class='zentriert'>14 Mar 1994 (31)</td>
#'      <td class='rechts hauptlink'>Rp4,35Mlyr.</td>
#'    </tr></table>"
#' ) |> rvest::html_node("tr.odd")
#' scrape_player(node)
#'
#' @export
scrape_player <- function(node) {

  tibble::tibble(
    name = node |>
      rvest::html_node(".hauptlink a") |>
      rvest::html_text(trim = TRUE),
    age  = node |>
      rvest::html_node("td.zentriert:nth-child(3)") |>
      rvest::html_text(trim = TRUE),
    market_value_est = node |>
      rvest::html_node(".rechts.hauptlink") |>
      rvest::html_text(trim = TRUE)
  )
}

#' Save raw scouting data to CSV
#'
#' Writes a data frame to a dated CSV file. By default the file is written to
#' the per-user data directory (see \code{\link{init_real_scout}}), which is
#' CRAN-compliant; supply \code{dir} to write elsewhere.
#'
#' @param df A data frame containing raw scouting results.
#' @param dir Character. Directory to write the CSV into. Defaults to the
#'   \code{raw} sub-directory of
#'   \code{tools::R_user_dir("indonesiaFootballScoutR", "data")}.
#'
#' @return The file path of the saved CSV, invisibly.
#'
#' @examples
#' df <- data.frame(name = "Player A", age = 21, market_value_est = 5e8)
#' save_raw_data(df, dir = tempdir())
#'
#' @export
save_raw_data <- function(
    df,
    dir = file.path(
      tools::R_user_dir("indonesiaFootballScoutR", "data"), "raw"
    )
) {

  if (!is.data.frame(df)) {
    stop("`df` must be a data frame.", call. = FALSE)
  }

  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  fname <- file.path(dir, paste0("real_scout_", Sys.Date(), ".csv"))
  readr::write_csv(df, fname)
  invisible(fname)
}
