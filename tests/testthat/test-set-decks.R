# Tests for set_decks table (Connection layer - JSON column parsing)

test_that("mainBoard is parsed as array", {
  skip_on_cran()
  conn <- create_test_connection()
  on.exit(conn$close())
  rows <- conn$execute(
    "SELECT mainBoard FROM set_decks WHERE code = $1",
    params = list("A25_DECK1"))
  expect_equal(nrow(rows), 1)
  board <- rows$mainBoard[[1]]
  expect_true(is.data.frame(board) || is.list(board))
  expect_equal(board$uuid[1], "card-uuid-001")
  expect_equal(board$count[1], 4)
})

test_that("sideBoard is parsed as array", {
  skip_on_cran()
  conn <- create_test_connection()
  on.exit(conn$close())
  rows <- conn$execute(
    "SELECT sideBoard FROM set_decks WHERE code = $1",
    params = list("A25_DECK1"))
  expect_equal(nrow(rows), 1)
  board <- rows$sideBoard[[1]]
  expect_true(is.data.frame(board) || is.list(board))
})

test_that("tokens is parsed as array", {
  skip_on_cran()
  conn <- create_test_connection()
  on.exit(conn$close())
  rows <- conn$execute(
    "SELECT tokens FROM set_decks WHERE code = $1",
    params = list("A25_DECK1"))
  expect_equal(nrow(rows), 1)
  tokens <- rows$tokens[[1]]
  expect_equal(tokens$uuid[1], "token-uuid-001")
})

test_that("sealedProductUuids is parsed as array", {
  skip_on_cran()
  conn <- create_test_connection()
  on.exit(conn$close())
  rows <- conn$execute(
    "SELECT sealedProductUuids FROM set_decks WHERE code = $1",
    params = list("A25_DECK1"))
  expect_equal(nrow(rows), 1)
  uuids <- rows$sealedProductUuids[[1]]
  expect_equal(uuids[1], "sealed-uuid-001")
})

test_that("sourceSetCodes is parsed as array", {
  skip_on_cran()
  conn <- create_test_connection()
  on.exit(conn$close())
  rows <- conn$execute(
    "SELECT sourceSetCodes FROM set_decks WHERE code = $1",
    params = list("A25_DECK1"))
  expect_equal(nrow(rows), 1)
  codes <- rows$sourceSetCodes[[1]]
  expect_equal(codes[1], "A25")
})

test_that("commander is parsed as array", {
  skip_on_cran()
  conn <- create_test_connection()
  on.exit(conn$close())
  rows <- conn$execute(
    "SELECT commander FROM set_decks WHERE code = $1",
    params = list("A25_DECK1"))
  expect_equal(nrow(rows), 1)
  cmdr <- rows$commander[[1]]
  expect_true(is.list(cmdr) || length(cmdr) == 0)
})

test_that("filter by setCode works", {
  skip_on_cran()
  conn <- create_test_connection()
  on.exit(conn$close())
  rows <- conn$execute(
    "SELECT * FROM set_decks WHERE setCode = $1",
    params = list("MH2"))
  expect_equal(nrow(rows), 1)
})
