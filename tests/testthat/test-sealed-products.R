# Tests for sealed_products table (Connection layer - JSON column parsing)

test_that("contents is parsed as object", {
  skip_on_cran()
  conn <- create_test_connection()
  on.exit(conn$close())
  rows <- conn$execute(
    "SELECT contents FROM sealed_products WHERE uuid = $1",
    params = list("sealed-uuid-001"))
  expect_equal(nrow(rows), 1)
  expect_true(is.list(rows$contents[[1]]))
  expect_true("pack" %in% names(rows$contents[[1]]))
})

test_that("identifiers is parsed as object", {
  skip_on_cran()
  conn <- create_test_connection()
  on.exit(conn$close())
  rows <- conn$execute(
    "SELECT identifiers FROM sealed_products WHERE uuid = $1",
    params = list("sealed-uuid-001"))
  expect_equal(nrow(rows), 1)
  expect_true(is.list(rows$identifiers[[1]]))
  expect_equal(rows$identifiers[[1]]$tcgplayerProductId, "162583")
})

test_that("purchaseUrls is parsed as object", {
  skip_on_cran()
  conn <- create_test_connection()
  on.exit(conn$close())
  rows <- conn$execute(
    "SELECT purchaseUrls FROM sealed_products WHERE uuid = $1",
    params = list("sealed-uuid-001"))
  expect_equal(nrow(rows), 1)
  expect_true(is.list(rows$purchaseUrls[[1]]))
  expect_true("tcgplayer" %in% names(rows$purchaseUrls[[1]]))
})

test_that("filter by set code works", {
  skip_on_cran()
  conn <- create_test_connection()
  on.exit(conn$close())
  rows <- conn$execute(
    "SELECT * FROM sealed_products WHERE setCode = $1",
    params = list("A25"))
  expect_equal(nrow(rows), 2)
})

test_that("filter by category works", {
  skip_on_cran()
  conn <- create_test_connection()
  on.exit(conn$close())
  rows <- conn$execute(
    "SELECT * FROM sealed_products WHERE category = $1",
    params = list("booster_box"))
  expect_equal(nrow(rows), 2)
})
