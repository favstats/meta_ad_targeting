suppressPackageStartupMessages({
  library(tidyverse)
  library(arrow)
  library(jsonlite)
  library(metatargetr)
})

source("utils.R")

countries_raw <- Sys.getenv(
  "ADDITIONAL_COUNTRIES",
  "US,DE,NL,GB,FR,PL,ES,IT,BR,MX,CA,AU,IN,RO,CL,CO"
)
target_countries <- unique(toupper(trimws(unlist(strsplit(countries_raw, "[, ]+")))))
target_countries <- target_countries[nzchar(target_countries)]

max_per_country <- suppressWarnings(as.integer(Sys.getenv("MAX_PAGES_PER_COUNTRY", "75")))
if (is.na(max_per_country) || max_per_country <= 0L) {
  max_per_country <- 75L
}

polsample <- readRDS("data/polsample.rds")

safe_bind_rows <- function(df_a, df_b) {
  if (nrow(df_a) == 0) return(df_b)
  if (nrow(df_b) == 0) return(df_a)

  normalize_lists <- function(df) {
    dplyr::mutate(
      df,
      dplyr::across(
        dplyr::where(is.list),
        ~ vapply(.x, function(v) {
          if (is.null(v)) NA_character_ else as.character(jsonlite::toJSON(v, auto_unbox = TRUE))
        }, character(1))
      )
    )
  }

  df_a <- normalize_lists(df_a)
  df_b <- normalize_lists(df_b)

  common_cols <- intersect(names(df_a), names(df_b))
  for (col in common_cols) {
    if (!identical(class(df_a[[col]]), class(df_b[[col]]))) {
      df_a[[col]] <- as.character(df_a[[col]])
      df_b[[col]] <- as.character(df_b[[col]])
    }
  }

  dplyr::bind_rows(df_a, df_b)
}

flatten_row_lists <- function(df) {
  dplyr::mutate(
    df,
    dplyr::across(
      dplyr::where(is.list),
      ~ vapply(.x, function(v) {
        if (is.null(v)) NA_character_ else as.character(jsonlite::toJSON(v, auto_unbox = TRUE))
      }, character(1))
    )
  )
}

message("Starting shared headless browser session for AdditionalPageInfo...")
metatargetr::browser_session_start()
on.exit(try(metatargetr::browser_session_close(), silent = TRUE), add = TRUE)

for (cc in target_countries) {
  message(sprintf("=== AdditionalPageInfo: %s ===", cc))

  old_url <- sprintf(
    "https://github.com/favstats/meta_ad_targeting/releases/download/AdditionalPageInfo/%s-additional-page_info.parquet",
    cc
  )
  old_add <- tryCatch(arrow::read_parquet(old_url), error = function(e) tibble::tibble())
  if (nrow(old_add) > 0 && "page_id" %in% names(old_add)) {
    old_add <- old_add %>% dplyr::mutate(page_id = as.character(page_id))
  }

  report_seed <- tryCatch(get_latest_report_seed(cc), error = function(e) tibble::tibble())
  wtm_seed <- load_wtm_advertisers(cc)
  tep_seed <- polsample %>%
    dplyr::filter(cntry %in% cc) %>%
    dplyr::transmute(
      page_id = as.character(page_id),
      page_name = as.character(page_name),
      party = as.character(name_short),
      sources = "tep"
    )

  candidates <- dplyr::bind_rows(report_seed, wtm_seed, tep_seed) %>%
    dplyr::filter(!is.na(page_id), nzchar(page_id), page_id != "0")

  if (nrow(candidates) == 0) {
    message(sprintf("No candidate pages for %s; skipping.", cc))
    next
  }

  amt_cols <- grep("^amount_spent", names(candidates), value = TRUE)
  if (length(amt_cols) > 0) {
    candidates <- candidates %>%
      dplyr::mutate(
        .spend_sort = suppressWarnings(readr::parse_number(as.character(.data[[amt_cols[1]]])))
      ) %>%
      dplyr::arrange(dplyr::desc(dplyr::coalesce(.spend_sort, -1))) %>%
      dplyr::select(-.spend_sort)
  }

  seen_ids <- if ("page_id" %in% names(old_add)) unique(as.character(old_add$page_id)) else character(0)
  todo_ids <- setdiff(unique(as.character(candidates$page_id)), seen_ids)
  todo_ids <- head(todo_ids[!is.na(todo_ids) & nzchar(todo_ids)], max_per_country)

  if (length(todo_ids) == 0) {
    message(sprintf("No new pages needed for %s (already have %d pages).", cc, length(seen_ids)))
    next
  }

  message(sprintf("Fetching AdditionalPageInfo for %d new pages in %s (existing: %d)...", length(todo_ids), cc, nrow(old_add)))
  new_rows_list <- vector("list", length(todo_ids))

  for (idx in seq_along(todo_ids)) {
    pid <- todo_ids[[idx]]
    Sys.sleep(2)

    ads <- tryCatch(
      metatargetr::search_ad_library(
        page_id = pid,
        country = cc,
        ad_type = "political_and_issue_ads",
        active_status = "all",
        max_pages = 1,
        wait_sec = 6
      ),
      error = function(e) {
        message(sprintf("  [%s] search_ad_library failed for %s: %s", cc, pid, e$message))
        tibble::tibble()
      }
    )

    ad_id <- if (is.data.frame(ads) && nrow(ads) > 0 && "ad_archive_id" %in% names(ads)) {
      as.character(ads$ad_archive_id[[1]])
    } else {
      NA_character_
    }

    dl <- if (!is.na(ad_id) && nzchar(ad_id)) {
      tryCatch(
        metatargetr::get_deeplink(ad_id, wait_sec = 4),
        error = function(e) {
          message(sprintf("  [%s] get_deeplink(%s) failed for page %s: %s", cc, ad_id, pid, e$message))
          NULL
        }
      )
    } else {
      NULL
    }

    if (!is.null(dl) && is.data.frame(dl) && nrow(dl) > 0) {
      row_df <- flatten_row_lists(dl[1, , drop = FALSE]) %>%
        dplyr::mutate(
          page_id = pid,
          no_data = NA,
          tstamp = as.character(Sys.time())
        )
    } else {
      row_df <- tibble::tibble(
        page_id = pid,
        no_data = TRUE,
        tstamp = as.character(Sys.time())
      )
    }
    new_rows_list[[idx]] <- row_df
  }

  new_rows <- tibble::tibble()
  for (r in new_rows_list) {
    if (!is.null(r) && nrow(r) > 0) {
      new_rows <- safe_bind_rows(new_rows, r)
    }
  }

  if (nrow(new_rows) == 0) {
    message(sprintf("No rows produced for %s; skipping upload.", cc))
    next
  }

  combined <- safe_bind_rows(old_add, new_rows)
  out_file <- sprintf("%s-additional-page_info.parquet", cc)
  arrow::write_parquet(combined, out_file)

  ensure_and_upload_release_asset(
    file_path = out_file,
    repo = "favstats/meta_ad_targeting",
    tag = "AdditionalPageInfo",
    body = "Additional ad-library deeplink metadata per country."
  )
  unlink(out_file)
  gc()
}
