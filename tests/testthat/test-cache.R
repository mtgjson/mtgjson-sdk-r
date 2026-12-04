# Per-file cache versioning tests.
#
# A fake CDN answers the Meta.json request (via httr2's response mocking) and
# stamps every "downloaded" file with the version that was current when it was
# served, so a test can tell exactly which files were refreshed.

VIEWS <- c("cards", "card_identifiers", "sets")

local_fake_cdn <- function(version, env = parent.frame()) {
  cdn <- new.env()
  cdn$version <- version
  cdn$hits    <- list()
  cdn$fail    <- character(0)
  cdn$hit <- function(path) {
    cdn$hits[[path]] <- cdn$count(path) + 1L
  }
  cdn$count <- function(path) {
    n <- cdn$hits[[path]]
    if (is.null(n)) 0L else n
  }
  cdn$downloads <- function(view) cdn$count(PARQUET_FILES[[view]])

  httr2::local_mocked_responses(function(req) {
    cdn$hit("Meta.json")
    httr2::response(
      status_code = 200,
      url         = req$url,
      headers     = list(`Content-Type` = "application/json"),
      body        = charToRaw(sprintf('{"data":{"version":"%s"}}', cdn$version))
    )
  }, env = env)
  cdn
}

fake_cache <- function(cdn, dir, offline = FALSE) {
  cache <- CacheManager$new(cache_dir = dir, offline = offline)
  # Replace the HTTP download with one served by the fake CDN.
  priv <- cache$.__enclos_env__$private
  unlockBinding("download_file", priv)
  priv$download_file <- function(filename, dest) {
    cdn$hit(filename)
    if (filename %in% cdn$fail) stop("HTTP 500 downloading ", filename)
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    writeLines(paste0(filename, "@", cdn$version), dest)
  }
  cache
}

new_cache_dir <- function() {
  dir <- tempfile("mtgjson-cache-")
  dir.create(dir)
  dir
}

cached <- function(cache, view) {
  readLines(file.path(cache$cache_dir, PARQUET_FILES[[view]]))
}

stamp <- function(view, version) paste0(PARQUET_FILES[[view]], "@", version)

ensure_all <- function(cache) {
  for (view in VIEWS) cache$ensure_parquet(view)
}

test_that("a stale cache re-downloads every file, not just the first", {
  cdn <- local_fake_cdn("5.2.0+20260101")
  dir <- new_cache_dir()
  ensure_all(fake_cache(cdn, dir))

  cdn$version <- "5.2.0+20260102"
  cache <- fake_cache(cdn, dir) # new session: no cached remote version
  expect_true(cache$is_stale())
  ensure_all(cache)

  for (view in VIEWS) {
    expect_equal(cached(cache, view), stamp(view, "5.2.0+20260102"))
    expect_equal(cdn$downloads(view), 2L)
  }
  expect_false(cache$is_stale())
})

test_that("each file is re-checked after the remote version is reset", {
  cdn <- local_fake_cdn("v1")
  cache <- fake_cache(cdn, new_cache_dir())
  ensure_all(cache)

  cdn$version <- "v2"
  expect_false(cache$is_stale()) # still comparing against cached "v1"
  cache$reset_remote_version()
  expect_true(cache$is_stale())

  # Refreshing one file must leave the others stale.
  cache$ensure_parquet("cards")
  expect_true(cache$is_stale())
  expect_equal(cached(cache, "cards"), stamp("cards", "v2"))
  expect_equal(cached(cache, "sets"), stamp("sets", "v1"))

  ensure_all(cache)
  ensure_all(cache) # already current: no extra downloads
  for (view in VIEWS) {
    expect_equal(cached(cache, view), stamp(view, "v2"))
    expect_equal(cdn$downloads(view), 2L)
  }
  expect_false(cache$is_stale())
})

test_that("the manifest is a flat filename -> version JSON object", {
  cdn <- local_fake_cdn("v1")
  dir <- new_cache_dir()
  ensure_all(fake_cache(cdn, dir))

  manifest <- jsonlite::fromJSON(file.path(dir, "versions.json"),
                                 simplifyVector = FALSE)
  expect_equal(manifest[order(names(manifest))], list(
    "parquet/cardIdentifiers.parquet" = "v1",
    "parquet/cards.parquet"           = "v1",
    "parquet/sets.parquet"            = "v1"
  ))
  expect_false(file.exists(file.path(dir, "versions.json.tmp")))
})

test_that("a legacy version.txt is not trusted", {
  cdn <- local_fake_cdn("v2")
  dir <- new_cache_dir()
  dir.create(file.path(dir, "parquet"))
  for (view in VIEWS) {
    writeLines(stamp(view, "v1"), file.path(dir, PARQUET_FILES[[view]]))
  }
  writeLines("v2", file.path(dir, "version.txt"))

  cache <- fake_cache(cdn, dir)
  ensure_all(cache)
  for (view in VIEWS) {
    expect_equal(cached(cache, view), stamp(view, "v2"))
  }
  # Left untouched for older SDK versions sharing the directory.
  expect_equal(readLines(file.path(dir, "version.txt")), "v2")
})

test_that("an empty cache is not stale", {
  cdn <- local_fake_cdn("v1")
  expect_false(fake_cache(cdn, new_cache_dir())$is_stale())
})

test_that("a corrupt manifest is treated as empty", {
  cdn <- local_fake_cdn("v1")
  dir <- new_cache_dir()
  cache <- fake_cache(cdn, dir)
  cache$ensure_parquet("cards")
  writeLines("{not json", file.path(dir, "versions.json"))

  expect_true(cache$is_stale())
  cache$ensure_parquet("cards")
  expect_equal(cdn$downloads("cards"), 2L)
  expect_false(cache$is_stale())
})

test_that("a file stays stale when its refresh fails", {
  cdn <- local_fake_cdn("v1")
  cache <- fake_cache(cdn, new_cache_dir())
  cache$ensure_parquet("cards")

  cdn$version <- "v2"
  cache$reset_remote_version()
  cdn$fail <- PARQUET_FILES[["cards"]]

  expect_error(cache$ensure_parquet("cards"), "HTTP 500")
  expect_true(cache$is_stale())
  expect_equal(cached(cache, "cards"), stamp("cards", "v1")) # old copy intact
})

test_that("offline mode uses cached files without contacting the CDN", {
  cdn <- local_fake_cdn("v1")
  dir <- new_cache_dir()
  fake_cache(cdn, dir)$ensure_parquet("cards")
  cdn$version <- "v2"

  cache <- fake_cache(cdn, dir, offline = TRUE)
  cache$ensure_parquet("cards")
  expect_equal(cached(cache, "cards"), stamp("cards", "v1"))
  expect_error(cache$ensure_parquet("sets"), "offline")
  expect_false(cache$is_stale())
  expect_equal(cdn$count("Meta.json"), 1L) # none while offline
})

test_that("a download that cannot be moved into place is an error", {
  cdn <- local_fake_cdn("v1")
  dir <- new_cache_dir()
  # Real download_file(): the mocked response stands in for the CDN.
  cache <- CacheManager$new(cache_dir = dir)

  # A non-empty directory where the file should go makes the rename fail.
  dest <- file.path(dir, PARQUET_FILES[["cards"]])
  dir.create(file.path(dest, "blocker"), recursive = TRUE)

  expect_error(cache$ensure_parquet("cards"), "could not move it into the cache")
  # No version was recorded for the file that was never written...
  expect_false(file.exists(file.path(dir, "versions.json")))
  expect_true(cache$is_stale())
  # ...and the partial download was cleaned up.
  expect_false(file.exists(paste0(dest, ".tmp")))
})
