#' Train similarity-based scout model
#'
#' Builds a lightweight scout model by scaling the numeric player features
#' (\code{age} and \code{market_value_est}). The centring and scaling
#' parameters are stored so that new players can later be projected into the
#' same feature space. Rows with a missing \code{age} or
#' \code{market_value_est} are dropped, as they cannot be compared.
#'
#' @param df A cleaned player data frame containing the columns \code{name},
#'   \code{age} and \code{market_value_est}.
#'
#' @return A scout brain model object: a list with the retained \code{data},
#'   the \code{features} matrix, and the \code{center}/\code{scale} vectors
#'   used to standardise them.
#'
#' @examples
#' df <- data.frame(
#'   name = c("Player A", "Player B", "Player C"),
#'   age = c(21, 23, 28),
#'   market_value_est = c(5e8, 7.5e8, 3e8)
#' )
#' model <- train_scout_brain(df)
#'
#' @export
train_scout_brain <- function(df) {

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

  # Drop players we cannot score (missing features break scale()/cosine).
  df <- df |>
    dplyr::filter(!is.na(age), !is.na(market_value_est))

  if (nrow(df) < 2) {
    stop(
      "At least 2 players with non-missing `age` and `market_value_est` ",
      "are required to train a model.",
      call. = FALSE
    )
  }

  features <- df |> dplyr::select(age, market_value_est)
  scaled <- scale(features)

  list(
    data = df,
    features = scaled,
    center = attr(scaled, "scaled:center"),
    scale = attr(scaled, "scaled:scale")
  )
}

#' Find similar players using cosine similarity
#'
#' @param model A trained scout brain model, as returned by
#'   \code{\link{train_scout_brain}}.
#' @param player_name Character. Name of the reference player. Must match
#'   exactly one player in the model.
#' @param top_n Integer. Number of similar players to return.
#'
#' @return A tibble of the \code{top_n} most similar players, ordered by
#'   descending cosine similarity, excluding the reference player.
#'
#' @examples
#' df <- data.frame(
#'   name = c("Player A", "Player B", "Player C"),
#'   age = c(21, 23, 28),
#'   market_value_est = c(5e8, 7.5e8, 3e8)
#' )
#' model <- train_scout_brain(df)
#' get_similar_players(model, "Player A", top_n = 2)
#'
#' @export
get_similar_players <- function(model, player_name, top_n = 5) {

  if (!is.list(model) || is.null(model$data) || is.null(model$features)) {
    stop(
      "`model` must be a scout brain model from `train_scout_brain()`.",
      call. = FALSE
    )
  }

  idx <- which(model$data$name == player_name)

  if (length(idx) == 0) {
    stop("Player not found: ", player_name, call. = FALSE)
  }
  if (length(idx) > 1) {
    warning(
      "Multiple players named '", player_name,
      "' found; using the first match.",
      call. = FALSE
    )
    idx <- idx[1]
  }

  sim <- proxy::simil(
    model$features,
    model$features[idx, , drop = FALSE],
    method = "cosine"
  )

  model$data |>
    dplyr::mutate(similarity = as.numeric(sim)) |>
    # Exclude the reference player himself rather than assuming he ranks #1.
    dplyr::filter(dplyr::row_number() != idx) |>
    dplyr::arrange(dplyr::desc(similarity)) |>
    dplyr::slice(seq_len(min(top_n, dplyr::n())))
}
