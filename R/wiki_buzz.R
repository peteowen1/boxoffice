#' Wikimedia REST Pageviews Pre-Release Buzz Features (`boxoffice` & `awards`)
#'
#' Zero-auth client for the free Wikimedia REST Pageviews API (daily pageviews
#' back to 2015) plus strictly-causal (`date < release_date`) Day-0 opening
#' weekend buzz & momentum features (`log_views_7d`, `log_views_28d`,
#' `buzz_accel`, `peak_day_views`).
#'
#' @name wiki-buzz
NULL

#' Fetch daily English Wikipedia user pageviews for an article
#'
#' @param article Exact Wikipedia article title (spaces converted to `_`, e.g.
#'   `"Dune: Part Two"`).
#' @param start_date,end_date Date or `"YYYY-MM-DD"` bounds (inclusive).
#' @param project Wikimedia project (default `"en.wikipedia"`).
#' @return A `data.frame` with columns `article`, `date`, and `views`.
#' @export
fetch_wiki_pageviews <- function(article,
                                 start_date,
                                 end_date,
                                 project = "en.wikipedia") {
  art_enc <- utils::URLencode(gsub(" ", "_", trimws(as.character(article)), fixed = TRUE), reserved = TRUE)
  sd <- format(as.Date(start_date), "%Y%m%d")
  ed <- format(as.Date(end_date), "%Y%m%d")
  url <- sprintf(
    "https://wikimedia.org/api/rest_v1/metrics/pageviews/per-article/%s/all-access/user/%s/daily/%s/%s",
    project, art_enc, sd, ed
  )
  req <- httr2::request(url) |>
    httr2::req_headers(`User-Agent` = "mediaverse-boxoffice/1.0 (https://github.com/peteowen1/boxoffice)") |>
    httr2::req_timeout(20) |>
    httr2::req_error(is_error = function(resp) FALSE)
  resp <- httr2::req_perform(req)
  if (httr2::resp_status(resp) != 200L) {
    return(data.frame(article = character(), date = as.Date(character()), views = numeric()))
  }
  js <- jsonlite::fromJSON(httr2::resp_body_string(resp))
  items <- js$items
  if (is.null(items) || nrow(items) == 0L) {
    return(data.frame(article = character(), date = as.Date(character()), views = numeric()))
  }
  data.frame(
    article = as.character(article),
    date = as.Date(substr(as.character(items$timestamp), 1L, 8L), format = "%Y%m%d"),
    views = as.numeric(items$views),
    stringsAsFactors = FALSE
  )
}

#' Compute strictly-causal pre-release Wikipedia buzz features
#'
#' Aggregates daily Wikipedia pageviews strictly **before** `asof_date`
#' (`date < asof_date`, zero release-day or post-release leakage!) into Day-0
#' buzz level and acceleration features for opening-weekend box office or
#' pre-nomination award forecasting.
#'
#' @param daily_views Data frame with columns `date` and `views`.
#' @param asof_date Release date or forecast cutoff date; strictly `< asof_date`
#'   is used.
#' @return A 1-row `data.frame` with `views_7d`, `views_28d`, `log_views_7d`,
#'   `log_views_28d`, `buzz_accel`, `peak_day_views_28d`, and `n_days_obs`.
#' @export
compute_pre_release_wiki_buzz <- function(daily_views, asof_date) {
  cutoff <- as.Date(asof_date)
  df <- as.data.frame(daily_views)
  if (nrow(df) == 0L) {
    return(data.frame(
      views_7d = NA_real_, views_28d = NA_real_,
      log_views_7d = NA_real_, log_views_28d = NA_real_,
      buzz_accel = NA_real_, peak_day_views_28d = NA_real_,
      n_days_obs = 0L
    ))
  }
  df$date <- as.Date(df$date)
  df$views <- as.numeric(df$views)
  pre <- df[!is.na(df$date) & df$date < cutoff & df$date >= (cutoff - 28L) & is.finite(df$views), , drop = FALSE]
  if (nrow(pre) == 0L) {
    return(data.frame(
      views_7d = 0.0, views_28d = 0.0,
      log_views_7d = 0.0, log_views_28d = 0.0,
      buzz_accel = 0.0, peak_day_views_28d = 0.0,
      n_days_obs = 0L
    ))
  }
  w7 <- pre[pre$date >= (cutoff - 7L), , drop = FALSE]
  w_prev21 <- pre[pre$date < (cutoff - 7L), , drop = FALSE]
  v7 <- sum(w7$views)
  v28 <- sum(pre$views)
  v_prev_weekly <- if (nrow(w_prev21) > 0L) sum(w_prev21$views) / 3.0 else 0.0

  data.frame(
    views_7d = v7,
    views_28d = v28,
    log_views_7d = log1p(v7),
    log_views_28d = log1p(v28),
    buzz_accel = log1p(v7) - log1p(v_prev_weekly),
    peak_day_views_28d = max(pre$views),
    n_days_obs = as.integer(nrow(pre))
  )
}
