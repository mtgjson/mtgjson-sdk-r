# Per-file version manifest kept in the cache directory. Maps each cached CDN
# filename to the MTGJSON version it was downloaded at.
VERSIONS_FILE <- "versions.json"

#' Version-aware CDN download and local file cache manager.
#'
#' Checks Meta.json for version changes and re-downloads each file whose
#' recorded version no longer matches the CDN.
#'
#' @noRd
CacheManager <- R6::R6Class("CacheManager",
  public = list(
    #' @field cache_dir Path to cache directory.
    cache_dir = NULL,

    #' @description Create a cache manager.
    #' @param cache_dir Directory for cached data files. NULL for default.
    #' @param offline If TRUE, never download from CDN.
    #' @param timeout HTTP request timeout in seconds.
    #' @param on_progress Optional callback function(filename, downloaded, total).
    initialize = function(cache_dir = NULL, offline = FALSE, timeout = 120,
                          on_progress = NULL) {
      self$cache_dir <- if (is.null(cache_dir)) default_cache_dir() else cache_dir
      dir.create(self$cache_dir, recursive = TRUE, showWarnings = FALSE)
      private$.offline     <- offline
      private$.timeout     <- timeout
      private$.on_progress <- on_progress
      private$.remote_ver  <- NULL
    },

    #' @description Close the cache manager (no-op, httr2 is stateless).
    close = function() {
      invisible(NULL)
    },

    #' @description Fetch the current MTGJSON version from Meta.json.
    #'   The result is cached until `reset_remote_version()` is called.
    #' @return Version string or NULL.
    remote_version = function() {
      if (!is.null(private$.remote_ver)) return(private$.remote_ver)
      if (private$.offline) return(NULL)
      tryCatch({
        resp <- httr2::request(META_URL) |>
          httr2::req_timeout(private$.timeout) |>
          httr2::req_perform()
        data <- httr2::resp_body_json(resp)
        ver <- data[["data"]][["version"]]
        if (is.null(ver)) ver <- data[["meta"]][["version"]]
        private$.remote_ver <- ver
        ver
      }, error = function(e) {
        warning("Failed to fetch MTGJSON version from CDN: ", conditionMessage(e))
        NULL
      })
    },

    #' @description Forget the cached CDN version so the next check
    #'   re-fetches it.
    reset_remote_version = function() {
      private$.remote_ver <- NULL
      invisible(NULL)
    },

    #' @description Check if any cached data file is out of date. Files that
    #'   are not cached are ignored (they are downloaded on demand), so an
    #'   empty cache is never stale.
    #' @return TRUE if a cached file is behind the CDN, FALSE if everything
    #'   cached is up to date or the CDN version cannot be determined.
    is_stale = function() {
      remote_ver <- self$remote_version()
      if (is.null(remote_ver)) return(FALSE)
      versions <- private$load_versions()
      for (filename in c(unlist(PARQUET_FILES), unlist(JSON_FILES))) {
        if (!identical(versions[[filename]], remote_ver) &&
            file.exists(file.path(self$cache_dir, filename))) {
          return(TRUE)
        }
      }
      FALSE
    },

    #' @description Ensure a parquet file is cached locally.
    #' @param view_name Logical view name (e.g. "cards").
    #' @return Local filesystem path to the cached parquet file.
    ensure_parquet = function(view_name) {
      filename <- PARQUET_FILES[[view_name]]
      if (is.null(filename)) stop(sprintf("Unknown parquet view: '%s'", view_name))
      private$ensure("Parquet", filename)
    },

    #' @description Ensure a JSON file is cached locally.
    #' @param name Logical file name (e.g. "meta").
    #' @return Local filesystem path.
    ensure_json = function(name) {
      filename <- JSON_FILES[[name]]
      if (is.null(filename)) stop(sprintf("Unknown JSON file: '%s'", name))
      private$ensure("JSON", filename)
    },

    #' @description Load and parse a JSON file (handles .gz transparently).
    #' @param name Logical file name.
    #' @return Parsed JSON as a list.
    load_json = function(name) {
      path <- self$ensure_json(name)
      tryCatch({
        if (grepl("\\.gz$", path)) {
          con <- gzfile(path, "rt", encoding = "UTF-8")
          on.exit(close(con))
          jsonlite::fromJSON(con, simplifyVector = TRUE, simplifyDataFrame = FALSE)
        } else {
          jsonlite::fromJSON(path, simplifyVector = TRUE, simplifyDataFrame = FALSE)
        }
      }, error = function(e) {
        warning(sprintf("Corrupt cache file %s: %s -- removing", basename(path),
                        conditionMessage(e)))
        unlink(path)
        stop(sprintf(
          "Cache file '%s' was corrupt and has been removed. Retry to re-download.",
          basename(path)))
      })
    },

    #' @description Remove all cached files and recreate the cache directory.
    clear = function() {
      if (dir.exists(self$cache_dir)) {
        unlink(self$cache_dir, recursive = TRUE)
        dir.create(self$cache_dir, recursive = TRUE, showWarnings = FALSE)
      }
    }
  ),

  private = list(
    .offline     = FALSE,
    .timeout     = 120,
    .on_progress = NULL,
    .remote_ver  = NULL,

    # Read the per-file version manifest. A missing or unreadable manifest
    # yields an empty list, so every file is treated as unversioned.
    load_versions = function() {
      path <- file.path(self$cache_dir, VERSIONS_FILE)
      if (!file.exists(path)) return(list())
      versions <- tryCatch(
        jsonlite::fromJSON(path, simplifyVector = FALSE),
        error = function(e) NULL
      )
      if (!is.list(versions) || is.null(names(versions))) return(list())
      versions
    },

    # Record the version a file was downloaded at. The manifest is re-read
    # first so entries written by other processes are preserved, and replaced
    # via a temp file so a reader never sees a partial write.
    save_file_version = function(filename, version) {
      path <- file.path(self$cache_dir, VERSIONS_FILE)
      tmp  <- paste0(path, ".tmp")
      versions <- private$load_versions()
      versions[[filename]] <- version
      ok <- tryCatch({
        jsonlite::write_json(versions, tmp, auto_unbox = TRUE, pretty = TRUE)
        file.rename(tmp, path)
      }, error = function(e) FALSE)
      if (!isTRUE(ok)) {
        unlink(tmp)
        warning("Failed to write cache version manifest")
      }
      invisible(NULL)
    },

    # Return the local path of a CDN file, downloading it when it is missing
    # or when its recorded version differs from the CDN's. Staleness is
    # tracked per file, so refreshing one file never marks the others as
    # current.
    ensure = function(kind, filename) {
      local_path <- file.path(self$cache_dir, filename)
      exists <- file.exists(local_path)

      if (private$.offline) {
        if (exists) return(local_path)
        stop(sprintf(
          "%s file '%s' not cached and offline mode is enabled", kind, filename))
      }

      # The version is captured before downloading: if the CDN publishes a new
      # build mid-download the file is recorded at the older version and simply
      # re-fetched on the next check, never mislabelled as newer.
      remote_ver <- self$remote_version()
      stale <- !is.null(remote_ver) &&
        !identical(private$load_versions()[[filename]], remote_ver)

      if (!exists || stale) {
        private$download_file(filename, local_path)
        if (!is.null(remote_ver)) private$save_file_version(filename, remote_ver)
      }
      local_path
    },

    download_file = function(filename, dest) {
      url <- paste0(CDN_BASE, "/", filename)
      dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
      tmp_dest <- paste0(dest, ".tmp")
      tryCatch({
        req <- httr2::request(url) |>
          httr2::req_timeout(private$.timeout)

        if (!is.null(private$.on_progress)) {
          req <- req |> httr2::req_progress()
        }

        httr2::req_perform(req, path = tmp_dest)
        # file.rename() reports failure by returning FALSE (with a warning),
        # not by raising. Turn that into an error so the caller never records
        # a new version for a file that was not actually replaced.
        if (!isTRUE(suppressWarnings(file.rename(tmp_dest, dest)))) {
          stop(sprintf(
            "Downloaded '%s' but could not move it into the cache at '%s'",
            filename, dest))
        }
      }, error = function(e) {
        unlink(tmp_dest)
        stop(e)
      })
    }
  )
)
