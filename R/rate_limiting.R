#' Sleep with jitter between requests
#'
#' Adds random variation to delays to appear more human-like.
#'
#' @param base_delay Base delay in seconds
#' @param jitter_factor Fraction of base_delay for random jitter (default: 0.5)
#' @return Invisible NULL
#' @keywords internal
delay_with_jitter <- function(base_delay = 1, jitter_factor = 0.3) {
  jitter <- stats::runif(1, -jitter_factor, jitter_factor) * base_delay
  actual_delay <- max(0.3, base_delay + jitter)  # Minimum 0.3 seconds
  Sys.sleep(actual_delay)
  invisible(NULL)
}

#' Fetch URL and parse as HTML
#'
#' Simple wrapper for fetching and parsing HTML with rate limiting.
#'
#' @param url URL to fetch
#' @param delay Delay in seconds before fetch
#' @return rvest html_document or NULL
#' @keywords internal
fetch_html <- function(url, delay = 1) {
  delay_with_jitter(delay, 0.3)

  tryCatch({
    httr2::request(url) |>
      httr2::req_user_agent(.boxoffice_env$user_agent) |>
      httr2::req_timeout(30) |>
      httr2::req_perform() |>
      httr2::resp_body_html()
  }, error = function(e) {
    cli::cli_alert_danger("Failed to fetch {url}: {e$message}")
    NULL
  })
}

#' Batch scrape daily data with checkpoint/resume support
#'
#' Shared implementation for scrape_bom_daily_batch and scrape_numbers_daily_batch.
#' Handles progress tracking, checkpoint saving, and skipping already-scraped items.
#'
#' @param ids Character vector of film identifiers to scrape
#' @param scrape_fn Function to call for each id (e.g., scrape_bom_daily)
#' @param use_cache Logical: pass through to scrape_fn
#' @param checkpoint_file Optional file path for checkpoint saves (NULL to disable)
#' @param save_every Save checkpoint every N films (default: 500)
#' @param progress Show progress bar
#' @return Named list of data frames
#' @keywords internal
batch_scrape_daily <- function(
    ids,
    scrape_fn,
    use_cache = TRUE,
    checkpoint_file = NULL,
    save_every = 500,
    progress = TRUE
) {
  n <- length(ids)
  if (n == 0) return(list())

  # Load existing checkpoint if available
  existing <- list()
  if (!is.null(checkpoint_file) && file.exists(checkpoint_file)) {
    existing <- readRDS(checkpoint_file)
    cli::cli_alert_info("Loaded {length(existing)} existing films from {checkpoint_file}")
  }

  # Skip already-scraped films
  to_scrape <- setdiff(ids, names(existing))

  if (length(to_scrape) == 0) {
    cli::cli_alert_success("All {n} films already scraped")
    return(existing[ids[ids %in% names(existing)]])
  }

  cli::cli_alert_info("Scraping {length(to_scrape)} new films ({length(existing)} already done)")

  if (progress) {
    cli::cli_progress_bar(
      format = "Scraping daily data [{cli::pb_current}/{cli::pb_total}] {cli::pb_bar} {cli::pb_percent}",
      total = length(to_scrape)
    )
  }

  results <- existing
  new_count <- 0

  for (i in seq_along(to_scrape)) {
    id <- to_scrape[i]
    results[[id]] <- tryCatch(
      scrape_fn(id, use_cache = use_cache),
      error = function(e) {
        cli::cli_alert_danger("Error scraping {id}: {e$message}")
        NULL
      }
    )

    new_count <- new_count + 1

    # Save checkpoint periodically
    if (!is.null(checkpoint_file) && save_every > 0 && new_count %% save_every == 0) {
      checkpoint_dir <- dirname(checkpoint_file)
      if (!dir.exists(checkpoint_dir)) dir.create(checkpoint_dir, recursive = TRUE)
      clean_results <- results[!vapply(results, is.null, logical(1))]
      saveRDS(clean_results, checkpoint_file)
      cli::cli_alert_success("Checkpoint: saved {length(clean_results)} films")
    }

    if (progress) cli::cli_progress_update()
  }

  if (progress) cli::cli_progress_done()

  # Remove NULL entries
  results <- results[!vapply(results, is.null, logical(1))]

  # Final save
  if (!is.null(checkpoint_file) && save_every > 0) {
    checkpoint_dir <- dirname(checkpoint_file)
    if (!dir.exists(checkpoint_dir)) dir.create(checkpoint_dir, recursive = TRUE)
    saveRDS(results, checkpoint_file)
    cli::cli_alert_success("Saved {length(results)} films to {checkpoint_file}")
  }

  cli::cli_alert_success("Successfully scraped {length(results)}/{n} films")
  results
}
