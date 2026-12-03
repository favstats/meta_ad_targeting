#' Parse the asset table of a GitHub release "expanded_assets" page
#'
#' Reads the filename, size and upload timestamp out of the DOM rather than out
#' of fixed line offsets in the row text. GitHub added a sha256 digest line to
#' these rows at the end of August 2026, which shifted the offsets this code
#' used to rely on (filename `x[3]`, size `x[6]`, timestamp `x[7]`). The parse
#' then silently produced empty filenames instead of failing, so every scraper
#' that looks up "the latest release asset" quietly stopped finding one.
#'
#' @param html_content A parsed HTML document, e.g. `httr::content(response)`.
#' @return A tibble with `filename`, `file_size` and `timestamp`. Rows that are
#'   not downloadable assets (the two "Source code" entries) get an `NA`
#'   filename, and are dropped by the callers' `filter(filename != ...)`.
parse_release_assets <- function(html_content) {
  rows <- rvest::html_elements(html_content, ".Box-row")

  if (length(rows) == 0) {
    return(tibble::tibble(
      filename = character(),
      file_size = character(),
      timestamp = character()
    ))
  }

  href <- rows %>%
    rvest::html_element("a[href*='/releases/download/']") %>%
    rvest::html_attr("href")

  # A release page always carries two non-asset "Source code" rows. If there are
  # more rows than that and not one of them is a download link, the selector no
  # longer matches GitHub's markup. Say so, rather than quietly returning
  # nothing and letting callers build a download URL with an empty filename -
  # that silent mode is what turned the August 2026 markup change into a
  # nine-day outage nobody noticed.
  if (length(rows) > 2 && !any(!is.na(href))) {
    stop(
      "Parsed ", length(rows), " release rows but found no download links. ",
      "GitHub's release asset markup has changed; parse_release_assets() needs updating.",
      call. = FALSE
    )
  }

  timestamp <- rows %>%
    rvest::html_element("relative-time") %>%
    rvest::html_attr("datetime")

  file_size <- rows %>%
    rvest::html_text() %>%
    strsplit("\n") %>%
    vapply(function(x) {
      x <- trimws(x)
      hit <- grep("^[0-9.,]+ ?(Bytes|KB|MB|GB|TB)$", x)
      if (length(hit)) x[[hit[[1]]]] else NA_character_
    }, character(1))

  tibble::tibble(
    filename = ifelse(is.na(href), NA_character_, basename(href)),
    file_size = file_size,
    timestamp = timestamp
  )
}

list_sharded_release_assets <- function(repo, base_tag, start_year = 2026L) {
  current_year <- max(as.integer(start_year), as.integer(format(Sys.Date(), "%Y")))
  shard_tags <- paste0(base_tag, "-", rev(seq.int(as.integer(start_year), current_year)))
  candidate_tags <- c(shard_tags, base_tag)

  rows <- purrr::map_dfr(candidate_tags, function(tag) {
    url <- paste0("https://github.com/", repo, "/releases/expanded_assets/", tag)
    resp <- httr::GET(url)
    if (httr::status_code(resp) != 200) {
      return(tibble::tibble())
    }
    html_doc <- xml2::read_html(httr::content(resp, as = "text", encoding = "UTF-8"))
    parsed <- parse_release_assets(html_doc) %>%
      dplyr::filter(!is.na(filename), grepl("^\\d{4}-\\d{2}-\\d{2}\\.(rds|zip|parquet)$", filename))
    if (nrow(parsed) == 0) {
      return(tibble::tibble())
    }
    parsed %>%
      dplyr::mutate(
        release = tag,
        base_tag = base_tag,
        day = lubridate::ymd(stringr::str_extract(filename, "\\d{4}-\\d{2}-\\d{2}"))
      ) %>%
      dplyr::mutate(dplyr::across(c(filename, file_size, timestamp, release, base_tag), as.character))
  })

  if (nrow(rows) == 0) {
    return(tibble::tibble(
      filename = character(),
      file_size = character(),
      timestamp = character(),
      release = character(),
      base_tag = character(),
      day = as.Date(character())
    ))
  }

  rows %>%
    dplyr::arrange(dplyr::desc(day), dplyr::desc(release))
}

#' Seed active advertiser list from the latest 90-day report or 90-day lifelong delta.
#'
#' When Meta freezes `last_90_days` reports (e.g. EU TTPA since 2025-10-04),
#' `lifelong` reports still update daily. Comparing the latest `lifelong` snapshot
#' against ~90 days earlier recovers active and newly launched advertisers.
get_latest_report_seed <- function(cntry, repo = "favstats/meta_ad_reports2") {
  dl_rds <- function(release, fname) {
    tf <- tempfile(fileext = ".rds")
    on.exit(if (file.exists(tf)) unlink(tf), add = TRUE)
    url <- paste0("https://github.com/", repo, "/releases/download/", release, "/", fname)
    download.file(url, destfile = tf, mode = "wb", quiet = TRUE)
    readRDS(tf)
  }

  r90 <- tryCatch(
    list_sharded_release_assets(repo, paste0(cntry, "-last_90_days")) %>%
      dplyr::filter(stringr::str_detect(filename, "\\.rds$")),
    error = function(e) tibble::tibble()
  )
  rlife <- tryCatch(
    list_sharded_release_assets(repo, paste0(cntry, "-lifelong")) %>%
      dplyr::filter(stringr::str_detect(filename, "\\.rds$")),
    error = function(e) tibble::tibble()
  )

  if (nrow(r90) > 0 && (nrow(rlife) == 0 || r90$day[1] >= rlife$day[1] - 14)) {
    dat <- tryCatch(dl_rds(r90$release[1], r90$filename[1]), error = function(e) tibble::tibble())
    if (nrow(dat) > 0 && "page_id" %in% names(dat)) {
      return(
        dat %>%
          dplyr::mutate(
            page_id = as.character(page_id),
            sources = "report",
            party = "unknown"
          )
      )
    }
    return(tibble::tibble())
  }

  if (nrow(rlife) > 0) {
    d1 <- tryCatch(dl_rds(rlife$release[1], rlife$filename[1]), error = function(e) tibble::tibble())
    if (nrow(d1) == 0 || !"page_id" %in% names(d1)) {
      return(tibble::tibble())
    }

    base_rows <- rlife %>% dplyr::filter(day <= rlife$day[1] - 90)
    base_row <- if (nrow(base_rows) > 0) base_rows[1, , drop = FALSE] else tail(rlife, 1)

    if (nrow(base_row) > 0 && base_row$day[1] < rlife$day[1]) {
      d0 <- tryCatch(dl_rds(base_row$release[1], base_row$filename[1]), error = function(e) tibble::tibble())
      if (nrow(d0) > 0 && "page_id" %in% names(d0)) {
        amt_col <- grep("^amount_spent", names(d1), value = TRUE)[1]
        if (is.na(amt_col)) amt_col <- "amount_spent_usd"

        agg_report <- function(df) {
          df <- df %>% dplyr::mutate(page_id = as.character(page_id))
          if (!amt_col %in% names(df)) df[[amt_col]] <- NA_character_
          if (!"page_name" %in% names(df)) df$page_name <- NA_character_
          if (!"disclaimer" %in% names(df)) df$disclaimer <- NA_character_
          if (!"number_of_ads_in_library" %in% names(df)) df$number_of_ads_in_library <- NA_character_

          df %>%
            dplyr::mutate(
              .spend = dplyr::coalesce(suppressWarnings(readr::parse_number(as.character(.data[[amt_col]]))), 0),
              .ads = suppressWarnings(readr::parse_number(as.character(.data$number_of_ads_in_library)))
            ) %>%
            dplyr::group_by(.data$page_id) %>%
            dplyr::summarise(
              page_name = dplyr::first(.data$page_name),
              disclaimer = dplyr::first(.data$disclaimer),
              .spend = sum(.data$.spend, na.rm = TRUE),
              .ads = if (all(is.na(.data$.ads))) NA_real_ else sum(.data$.ads, na.rm = TRUE),
              .groups = "drop"
            )
        }

        p1 <- agg_report(d1)
        p0 <- agg_report(d0) %>% dplyr::select("page_id", .spend0 = ".spend", .ads0 = ".ads")

        delta <- p1 %>%
          dplyr::left_join(p0, by = "page_id") %>%
          dplyr::filter(
            is.na(.data$.spend0) |
              .data$.spend > .data$.spend0 |
              (!is.na(.data$.ads) & !is.na(.data$.ads0) & .data$.ads > .data$.ads0)
          ) %>%
          dplyr::mutate(
            !!amt_col := as.character(pmax(0, .data$.spend - dplyr::coalesce(.data$.spend0, 0))),
            date = as.character(rlife$day[1]),
            cntry = cntry,
            sources = "report",
            party = "unknown"
          ) %>%
          dplyr::select(-dplyr::any_of(c(".spend", ".ads", ".spend0", ".ads0")))

        return(delta)
      }
    }

    return(
      d1 %>%
        dplyr::mutate(
          page_id = as.character(page_id),
          sources = "report",
          party = "unknown"
        )
    )
  }

  tibble::tibble()
}

#' Load WhoTargetsMe advertiser labels from the private shared release asset (with local fallback).
#' Never calls the WTM API directly; relies on the monthly snapshot stored in favstats/wtm_private.
load_wtm_advertisers <- function(cntry) {
  target_cc <- stringr::str_to_upper(as.character(cntry))
  cache_path <- file.path(tempdir(), "wtm_advertisers_release_cache.parquet")
  unavailable_flag <- file.path(tempdir(), "wtm_advertisers_unavailable")

  if (!file.exists(cache_path) && !file.exists(unavailable_flag)) {
    tmp_dl <- tempfile(fileext = ".parquet")
    tryCatch({
      token <- Sys.getenv("GITHUB_PAT", unset = "")
      if (!nzchar(token) && requireNamespace("gh", quietly = TRUE)) {
        token <- tryCatch(as.character(gh::gh_token()), error = function(e) "")
      }
      if (!nzchar(token)) {
        stop("GITHUB_PAT is empty; cannot download private WTM snapshot.")
      }

      rel <- gh::gh(
        "GET /repos/:owner/:repo/releases/tags/:tag",
        owner = "favstats",
        repo = "wtm_private",
        tag = "WTM",
        .token = token,
        .send_headers = c("Cache-Control" = "no-cache")
      )
      assets <- rel$assets %||% list()
      idx <- which(vapply(assets, function(a) identical(a$name, "wtm_advertisers.parquet"), logical(1)))
      if (length(idx) == 0) {
        stop("Asset wtm_advertisers.parquet not found in favstats/wtm_private release WTM.")
      }
      asset_id <- assets[[idx[1]]]$id
      asset_url <- paste0("https://api.github.com/repos/favstats/wtm_private/releases/assets/", asset_id)

      resp <- httr::GET(
        asset_url,
        httr::add_headers(
          Authorization = paste("token", token),
          Accept = "application/octet-stream"
        ),
        httr::write_disk(tmp_dl, overwrite = TRUE)
      )
      httr::stop_for_status(resp)
      file.copy(tmp_dl, cache_path, overwrite = TRUE)
    }, error = function(e) {
      message("Warning: could not download private WTM snapshot: ", conditionMessage(e))
      try(writeLines("1", unavailable_flag), silent = TRUE)
    }, finally = {
      if (file.exists(tmp_dl)) unlink(tmp_dl)
    })
  }

  raw_wtm <- tryCatch({
    if (file.exists(cache_path)) {
      arrow::read_parquet(cache_path)
    } else if (file.exists("data/wtm_advertisers.csv")) {
      readr::read_csv("data/wtm_advertisers.csv", show_col_types = FALSE)
    } else {
      NULL
    }
  }, error = function(e) NULL)

  if (is.null(raw_wtm) || nrow(raw_wtm) == 0) {
    return(tibble::tibble(no_data = TRUE))
  }

  out <- if (all(c("cntry", "page_id", "page_name", "party") %in% names(raw_wtm))) {
    raw_wtm %>%
      dplyr::mutate(
        cntry = stringr::str_to_upper(as.character(.data$cntry)),
        page_id = as.character(.data$page_id),
        page_name = as.character(.data$page_name),
        party = as.character(.data$party)
      ) %>%
      dplyr::filter(.data$cntry == target_cc) %>%
      dplyr::transmute(
        page_id = .data$page_id,
        page_name = .data$page_name,
        party = .data$party,
        sources = "wtm"
      )
  } else if ("countries.alpha2" %in% names(raw_wtm)) {
    raw_wtm %>%
      dplyr::mutate(cntry = stringr::str_to_upper(as.character(.data$countries.alpha2))) %>%
      dplyr::filter(.data$cntry == target_cc) %>%
      dplyr::transmute(
        page_id = as.character(.data$advertisers_platforms.advertiser_platform_ref),
        page_name = as.character(.data$name),
        party = as.character(.data$entities.short_name),
        sources = "wtm"
      )
  } else {
    tibble::tibble()
  }

  out <- out %>%
    dplyr::filter(!is.na(.data$page_id), nzchar(.data$page_id), .data$page_id != "0")

  if (nrow(out) == 0) {
    return(tibble::tibble(no_data = TRUE))
  }

  out
}
