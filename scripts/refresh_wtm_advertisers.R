suppressPackageStartupMessages({
  library(tidyverse)
  library(httr)
  library(jsonlite)
  library(arrow)
})

source("utils.R")

mode <- Sys.getenv("WTM_MODE", "full_refresh")
countries_arg <- trimws(Sys.getenv("WTM_COUNTRIES", "ALL"))

if (identical(mode, "verify_private_store")) {
  cat("=== Verify private WTM store mode (no WTM API call) ===\n")
  ensure_release(
    repo = "favstats/wtm_private",
    tag = "WTM",
    body = "Monthly WhoTargetsMe advertiser label snapshot shared across private scrapers."
  )
  d_de <- load_wtm_advertisers("DE")
  if (is.null(d_de) || nrow(d_de) <= 1000) {
    stop("Failed to verify private WTM snapshot load for DE (nrow = ", if (is.null(d_de)) "NULL" else nrow(d_de), ").")
  }
  cat("Verified private WTM store OK — DE rows:", nrow(d_de), "\n")
  quit(save = "no", status = 0)
}

token <- Sys.getenv("WHO_TARGETS_TOKEN")
if (!nzchar(token)) {
  stop("WHO_TARGETS_TOKEN is empty; cannot contact WhoTargetsMe API.")
}

default_countries <- c(
  "AD", "AL", "AM", "AR", "AT", "AU", "BA",
  "BE", "BG", "BR", "CA", "CH", "CL", "CO",
  "CY", "CZ", "DE", "DK", "EC", "EE", "ES",
  "FI", "FR", "GB", "GR", "GT", "HR", "HU",
  "IE", "IN", "IS", "IT", "LI", "LT", "LU",
  "LV", "MD", "ME", "MK", "MT", "MX", "NL",
  "NO", "NZ", "PL", "PT", "RO", "RS", "SE",
  "SI", "SK", "SM", "TR", "UA", "US", "VE",
  "ZA"
)

target_countries <- if (!nzchar(countries_arg) || toupper(countries_arg) == "ALL") {
  default_countries
} else {
  unique(toupper(trimws(unlist(strsplit(countries_arg, "[, ]+")))))
}
target_countries <- target_countries[nzchar(target_countries)]
if (length(target_countries) == 0) {
  stop("No valid target countries resolved.")
}

fetch_wtm_country <- function(cc, auth_mode = "x-access-token") {
  url <- "https://data-api.whotargets.me/advertisers-export-csv"
  auth_header <- if (identical(auth_mode, "bearer")) {
    httr::add_headers(
      accept = "application/json",
      `authorization` = paste("Bearer", token),
      `content-type` = "application/json"
    )
  } else {
    httr::add_headers(
      accept = "application/json",
      `x-access-token` = token,
      `content-type` = "application/json"
    )
  }

  resp <- httr::POST(
    url,
    auth_header,
    body = list(alpha2 = tolower(cc), should_be_emailed = FALSE),
    encode = "json",
    httr::timeout(30)
  )
  status <- httr::status_code(resp)
  parsed <- tryCatch(httr::content(resp, "parsed"), error = function(e) NULL)
  dl_url <- if (is.list(parsed) && !is.null(parsed$url) && nzchar(as.character(parsed$url))) {
    as.character(parsed$url)
  } else {
    NA_character_
  }
  err_msg <- if (!status %in% c(200L, 201L)) {
    tryCatch(httr::content(resp, as = "text", encoding = "UTF-8"), error = function(e) "")
  } else {
    ""
  }

  list(
    ok = (status %in% c(200L, 201L) && !is.na(dl_url) && nzchar(dl_url)),
    status = status,
    url = dl_url,
    err = err_msg
  )
}

download_and_normalize_wtm <- function(download_url, cc) {
  tmp_csv <- tempfile(fileext = ".dat")
  on.exit(if (file.exists(tmp_csv)) unlink(tmp_csv), add = TRUE)
  dl_resp <- httr::GET(download_url, httr::write_disk(tmp_csv, overwrite = TRUE), httr::timeout(60))
  httr::stop_for_status(dl_resp)
  magic <- readBin(tmp_csv, what = "raw", n = 2L)
  src <- if (identical(magic, as.raw(c(0x1f, 0x8b)))) gzfile(tmp_csv) else tmp_csv
  raw_df <- readr::read_csv(src, col_types = cols(.default = "c"), show_col_types = FALSE)
  if (nrow(raw_df) == 0) {
    return(tibble::tibble())
  }

  pid_col <- if ("advertisers_platforms.advertiser_platform_ref" %in% names(raw_df)) {
    raw_df$advertisers_platforms.advertiser_platform_ref
  } else {
    NA_character_
  }
  name_col <- if ("name" %in% names(raw_df)) raw_df$name else NA_character_
  party_col <- if ("entities.short_name" %in% names(raw_df)) raw_df$entities.short_name else NA_character_
  plat_col <- if ("platforms.name" %in% names(raw_df)) raw_df$platforms.name else NA_character_

  tibble::tibble(
    page_id = as.character(pid_col),
    page_name = as.character(name_col),
    party = as.character(party_col),
    platforms = as.character(plat_col),
    sources = "wtm",
    cntry = toupper(cc)
  ) %>%
    dplyr::filter(
      !is.na(page_id),
      nzchar(page_id),
      is.na(platforms) | platforms %in% c("Facebook", "Meta", "Instagram")
    ) %>%
    dplyr::select(-platforms) %>%
    dplyr::distinct(cntry, page_id, .keep_all = TRUE)
}

probe_cc <- if ("DE" %in% target_countries) "DE" else target_countries[1]
working_auth <- "x-access-token"
probe_res <- fetch_wtm_country(probe_cc, auth_mode = working_auth)
if (!probe_res$ok && probe_res$status %in% c(401L, 403L)) {
  Sys.sleep(2)
  working_auth <- "bearer"
  probe_res <- fetch_wtm_country(probe_cc, auth_mode = working_auth)
}

message(sprintf("WTM token probe (%s, auth=%s): HTTP %s", probe_cc, working_auth, probe_res$status))
if (!probe_res$ok) {
  stop(
    sprintf(
      "WHO_TARGETS_TOKEN check failed with HTTP %s (%s) -- stopping immediately without making further requests.",
      probe_res$status,
      substr(probe_res$err, 1, 200)
    ),
    call. = FALSE
  )
}

probe_df <- download_and_normalize_wtm(probe_res$url, probe_cc)
message(sprintf("Probe %s downloaded %d rows.", probe_cc, nrow(probe_df)))

if (identical(mode, "probe_only")) {
  message("WTM_MODE=probe_only; exiting cleanly after single probe.")
  quit(save = "no", status = 0)
}

all_chunks <- list()
all_chunks[[probe_cc]] <- probe_df

remaining_countries <- setdiff(target_countries, probe_cc)
for (cc in remaining_countries) {
  Sys.sleep(4)
  res <- tryCatch(fetch_wtm_country(cc, auth_mode = working_auth), error = function(e) {
    list(ok = FALSE, status = NA_integer_, url = NA_character_, err = e$message)
  })

  if (!is.na(res$status) && res$status %in% c(401L, 403L, 429L)) {
    stop(
      sprintf("Stopping WTM refresh cleanly on HTTP %s at country %s.", res$status, cc),
      call. = FALSE
    )
  }
  if (!res$ok) {
    message(sprintf("Skipping %s (HTTP %s)", cc, res$status))
    next
  }

  chunk <- tryCatch(download_and_normalize_wtm(res$url, cc), error = function(e) {
    message(sprintf("Parse failed for %s: %s", cc, e$message))
    tibble::tibble()
  })
  message(sprintf("Fetched %s: %d rows", cc, nrow(chunk)))
  if (nrow(chunk) > 0) {
    all_chunks[[cc]] <- chunk
  }
}

combined <- dplyr::bind_rows(all_chunks) %>%
  dplyr::distinct(cntry, page_id, .keep_all = TRUE)

if (nrow(combined) == 0) {
  stop("WTM refresh produced 0 rows across all countries; aborting upload.")
}

message(sprintf(
  "Combined WTM dataset: %d rows across %d countries.",
  nrow(combined),
  dplyr::n_distinct(combined$cntry)
))

arrow::write_parquet(combined, "wtm_advertisers.parquet")

ensure_and_upload_release_asset(
  file_path = "wtm_advertisers.parquet",
  repo = "favstats/wtm_private",
  tag = "WTM",
  body = "Monthly WhoTargetsMe advertiser label snapshot shared across private scrapers."
)
unlink("wtm_advertisers.parquet")
