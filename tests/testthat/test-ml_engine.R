make_model <- function() {
  df <- data.frame(
    name = c("Player A", "Player B", "Player C", "Player D"),
    age = c(21, 22, 30, 31),
    market_value_est = c(5e8, 6e8, 2e8, 1.8e8),
    stringsAsFactors = FALSE
  )
  train_scout_brain(df)
}

test_that("train_scout_brain stores scaling parameters", {
  model <- make_model()
  expect_true(all(c("data", "features", "center", "scale") %in% names(model)))
  expect_length(model$center, 2)
  expect_length(model$scale, 2)
})

test_that("train_scout_brain drops rows with missing features", {
  df <- data.frame(
    name = c("A", "B", "C"),
    age = c(21, NA, 25),
    market_value_est = c(5e8, 6e8, NA),
    stringsAsFactors = FALSE
  )
  model <- train_scout_brain(df)
  expect_equal(nrow(model$data), 1)
})

test_that("train_scout_brain errors when too few players remain", {
  df <- data.frame(name = "A", age = 21, market_value_est = 5e8)
  expect_error(train_scout_brain(df), "At least 2 players")
})

test_that("get_similar_players excludes the reference player", {
  model <- make_model()
  res <- get_similar_players(model, "Player A", top_n = 2)
  expect_false("Player A" %in% res$name)
  expect_equal(nrow(res), 2)
  expect_true("similarity" %in% names(res))
})

test_that("get_similar_players errors on unknown player", {
  model <- make_model()
  expect_error(get_similar_players(model, "Nobody"), "Player not found")
})

test_that("get_similar_players warns on duplicate names", {
  df <- data.frame(
    name = c("Dup", "Dup", "Other"),
    age = c(21, 25, 30),
    market_value_est = c(5e8, 4e8, 2e8),
    stringsAsFactors = FALSE
  )
  model <- train_scout_brain(df)
  expect_warning(get_similar_players(model, "Dup", top_n = 1), "Multiple players")
})
