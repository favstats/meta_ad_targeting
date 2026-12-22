# Builds the data behind the world dashboard (published at /world/ on GitHub Pages).
#
#   Rscript scripts/build_world_data.R <data dir> <coverage.json> [max files] [first date]
#
# Every run adds the newest report dates that are missing from <data dir>, newest
# first, and works its way back to [first date]. So the same command does the daily
# update, repairs gaps and fills in history. Only public release assets are read.
#
# GitHub refuses downloads (HTTP 403) after roughly 9,000 files in a few minutes. So a
# run stops after [max files], or at the first refusal, and the next one carries on.
#
#   r/<days>/<date>.json.gz  spend per advertiser in the 1, 7 or 30 days up to <date>
#   t/<date>.json.gz         targeting in the 30 days up to <date>: one a week, plus the latest
#   n/<block>.json.gz        advertiser names, 8192 per block
#   p/<block>.json.gz        page ids for the same blocks; only this script reads them
#   d/<year>.json.gz         spend per country and day, for the timeline
#   meta.json                what exists
#   health.json.gz            which files each scraper has archived, and its last runs
#
# Longer periods are put together from these pieces by the page. Three 30-day reports
# add up to 99.5% or more of a 90-day report in most countries, at a fraction of the size.
suppressPackageStartupMessages({library(data.table); library(jsonlite)})

HUB <- "https://github.com/favstats/"
WINDOWS <- c(`1` = "yesterday", `7` = "last_7_days", `30` = "last_30_days")
FIRST_RATES <- as.Date("2024-03-06")   # the exchange rate archive starts here
BLOCK <- 8192L   # advertisers per name file; changing it means rebuilding the data

write_gz <- function(x, file) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  con <- gzfile(file, "wb", compression = 9)
  on.exit(close(con))
  writeBin(charToRaw(enc2utf8(as.character(toJSON(x, auto_unbox = TRUE, digits = 4, null = "null", na = "null")))), con)
}
read_gz <- function(file) {
  con <- gzfile(file, "rb"); on.exit(close(con))
  fromJSON(paste(readLines(con, warn = FALSE, encoding = "UTF-8"), collapse = ""), simplifyVector = TRUE)
}

# Where a file can be, likeliest first: releases are split by year since November 2026,
# and reports moved to a new repository in July 2025.
places <- function(dataset, date) {
  repo <- if (dataset == "targeting") "meta_ad_targeting" else if (date >= "2025-07-05") "meta_ad_reports2" else "meta_ad_reports"
  c(if (date >= "2026-11-15") paste0(repo, "/releases/download/%s-%s-", substr(date, 1, 4)),
    paste0(repo, "/releases/download/%s-%s"),
    if (dataset == "reports" && date >= "2025-07-05" && date < "2025-07-15") "meta_ad_reports/releases/download/%s-%s")
}

budget <- new.env()
budget$left <- Inf
stop_run <- function(why) stop(structure(class = c("stop_run", "error", "condition"), list(message = why, call = NULL)))

download_assets <- function(dataset, country, window, date, dir) {
  if (budget$left < length(country)) stop_run("reached the file limit for one run")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  ext <- if (dataset == "targeting") "parquet" else "rds"
  out <- file.path(dir, paste0(country, ".", ext))
  for (place in places(dataset, date)) {
    todo <- !file.exists(out)
    if (!any(todo)) break
    cfg <- tempfile()
    writeLines(sprintf('url = "%s%s/%s.%s"\noutput = "%s"', HUB, sprintf(place, country[todo], window), date, ext, out[todo]), cfg)
    codes <- suppressWarnings(system2("curl", c("-sfL", "--parallel", "--parallel-max", "12", "--retry", "2", "--connect-timeout", "20",
      "--max-time", "120", "-w", shQuote("%{http_code}\\n"), "--config", shQuote(cfg)), stdout = TRUE, stderr = FALSE))
    unlink(cfg)
    budget$left <- budget$left - sum(todo)
    if (any(codes %in% c("403", "429"))) stop_run("GitHub is refusing downloads for now")
  }
  setNames(out, country)[file.exists(out)]
}

# Local currency per dollar on a date.
rates_on <- local({
  cache <- list()
  function(date) {
    date <- max(as.Date(date), FIRST_RATES)
    for (back in 0:10) {
      day <- as.character(date - back)
      if (is.null(cache[[day]])) {
        for (url in c("https://cdn.jsdelivr.net/npm/@fawazahmed0/currency-api@%s/v1/currencies/usd.json",
                      "https://%s.currency-api.pages.dev/v1/currencies/usd.json")) {
          got <- tryCatch(suppressWarnings(fromJSON(sprintf(url, day))$usd), error = function(e) NULL)
          if (!is.null(got)) { cache[[day]] <<- unlist(got); break }
        }
      }
      if (!is.null(cache[[day]])) return(cache[[day]])
    }
    stop("No exchange rates for ", date)
  }
})

# Meta writes small amounts as "≤100" in local currency. Those become `small`.
parse_amount <- function(x) {
  x <- trimws(as.character(x))
  small <- grepl("[^0-9.,eE+]", x)
  list(amount = ifelse(small, 0, suppressWarnings(as.numeric(gsub(",", "", x)))), small = small)
}

read_report <- function(country, file) {
  x <- tryCatch(as.data.table(readRDS(file)), error = function(e) NULL)
  col <- grep("^amount_spent", names(x), value = TRUE)[1]
  if (is.null(x) || !nrow(x) || is.na(col)) return(NULL)
  a <- parse_amount(x[[col]])
  cur <- sub("amount_spent_?", "", col)
  data.table(cc = country, pid = as.character(x$page_id), name = as.character(x$page_name), amount = a$amount, small = a$small,
             ads = as.numeric(x$number_of_ads_in_library), cur = if (nzchar(cur)) cur else NA_character_,
             end = if ("date" %in% names(x)) as.character(x$date) else NA_character_)[!is.na(pid)]
}

# One row per advertiser and country, in dollars.
read_reports <- function(files, asset_date) {
  d <- rbindlist(Map(read_report, names(files), files))
  if (!nrow(d)) return(NULL)
  d[is.na(end), end := as.character(as.Date(asset_date) - 1)]
  end_date <- d[, .(e = end[1]), by = cc][, .N, by = e][order(-N)]$e[1]
  d <- d[end == end_date]
  rate <- rates_on(end_date)
  rate[["vef"]] <- NA   # Meta still reports old bolivars, which no source prices correctly
  d[, usd := amount / rate[tolower(cur)]]
  list(end = end_date, pages = d[, .(name = name[which.max(amount)], usd = sum(usd), small = all(small), ads = sum(ads, na.rm = TRUE),
                                     cur = cur[1]), by = .(cc, pid)])
}

# Advertisers keep one number for good, so files from different days fit together.
number_pages <- function(state, pages) {
  new <- pages[!state$ids, on = .(cc, pid)][order(cc, -usd)]
  if (nrow(new)) {
    new[, id := nrow(state$ids) + seq_len(.N) - 1L]
    state$dirty <- union(state$dirty, unique(new$id %/% BLOCK))
    state$ids <- rbind(state$ids, new[, .(cc, pid, name, id)])
  }
  state$ids[pages, on = .(cc, pid), x.id]
}

# u: dollars, 0 for "100 or less", -1 when the currency has no rate.
pack_pages <- function(p) {
  p <- p[order(id)]
  p[, u := fifelse(small, 0, fifelse(is.na(usd), -1, pmax(1, round(usd))))]
  sapply(split(p, by = "cc"), function(d) list(i = I(c(d$id[1], diff(d$id))), u = I(d$u), a = I(d$ads)), simplify = FALSE)
}

# Highest-value method per advertiser, and spend-weighted shares per country.
read_targeting <- function(files, spend) {
  d <- rbindlist(Map(function(iso, file) {   # the files have a `country` column of their own
    x <- tryCatch(as.data.table(arrow::read_parquet(file)), error = function(e) NULL)
    if (is.null(x) || !all(c("page_id", "type", "value", "total_spend_pct") %in% names(x))) return(NULL)
    for (k in setdiff(c("is_exclusion", "custom_audience_type", "no_data"), names(x))) x[, (k) := NA_character_]
    x[, .(cc = iso, pid = as.character(page_id), type, value = as.character(value), pct = as.numeric(total_spend_pct),
          out = tolower(as.character(is_exclusion)) %in% "true", kind = as.character(custom_audience_type),
          none = toupper(as.character(no_data)) %in% "TRUE")]
  }, names(files), files))
  if (!nrow(d)) return(NULL)
  d <- unique(d[none == FALSE])
  top <- function(x) if (length(x)) max(x, na.rm = TRUE) else 0
  m <- d[, .(la = top(pct[type == "lookalike_audience" & !out & !is.na(pct)]),
             ca = top(pct[type == "custom_audience" & !out & kind %in% "HAS_CA_INCLUSION" & !is.na(pct)]),
             df = top(pct[type == "custom_audience" & !out & kind %in% "HAS_DFCA_INCLUSION" & !is.na(pct)]),
             de = top(pct[type == "detailed" & !out & !is.na(pct)])), by = .(cc, pid)]
  m[, g := fifelse(la > 0, 0L, fifelse(ca > 0 | df > 0, 1L, fifelse(de > 0, 2L, 3L)))]
  m <- spend[m, on = .(cc, pid), nomatch = NULL]
  paid <- m[!is.na(usd) & usd > 0]
  shares <- paid[, .(u = sum(usd), la = sum(usd * la), ca = sum(usd * ca), df = sum(usd * df), de = sum(usd * de)), by = cc]
  age <- d[type == "age"][paid[, .(cc, pid, usd)], on = .(cc, pid), nomatch = NULL][, .(s = sum(usd * pct, na.rm = TRUE)), by = .(cc, value)]
  int <- d[type == "detailed" & !out, .(pct = max(pct)), by = .(cc, pid, value)][paid[, .(cc, pid, usd)], on = .(cc, pid), nomatch = NULL]
  int <- rbind(int, copy(int)[, cc := "ZZ"])   # ZZ is the world: country lists are cut short, so they can't be added up
  int <- int[, .(s = sum(usd * pct), n = .N), by = .(cc, value)][n >= 2 & s >= 1][order(cc, -s)]
  int <- int[rowid(cc) <= fifelse(cc == "ZZ", 60L, 15L)]
  list(groups = m[, .(cc, id, g)], shares = shares, age = age, int = int)
}

in_ranges <- function(ranges, date) length(ranges) > 0 && any(ranges[, 1] <= date & ranges[, 2] >= date)
as_ranges <- function(r) if (length(r)) matrix(unlist(r), ncol = 2) else NULL

# Countries with a file for this date, and countries that should have one. A country
# stays due for a week after its last file, so a late one counts as missing.
countries_on <- function(coverage, dataset, window, date) {
  x <- coverage[coverage$dataset == dataset & coverage$window == window, ]
  ranges <- lapply(x$available_ranges, as_ranges)
  list(have = x$country[vapply(ranges, in_ranges, logical(1), date)],
       due = x$country[vapply(ranges, function(r) length(r) > 0 && min(r) <= date && max(r) >= as.character(as.Date(date) - 7), logical(1))])
}

load_state <- function(dir) {
  s <- new.env()
  s$ids <- data.table(cc = character(), pid = character(), name = character(), id = integer())
  s$done <- data.table(days = character(), asset = character(), end = character(), have = integer(), missing = character())
  s$snaps <- data.table(asset = character(), end = character())
  s$daily <- data.table(end = character(), cc = character(), usd = numeric())
  s$dirty <- s$years <- integer()
  file <- file.path(dir, "meta.json")
  if (!file.exists(file)) return(s)
  meta <- fromJSON(file)
  s$done <- as.data.table(meta$reports)
  if (length(meta$targeting)) s$snaps <- as.data.table(meta$targeting)
  blocks <- seq_len(ceiling(meta$pages / BLOCK)) - 1L
  s$ids <- rbindlist(lapply(blocks, function(b) {
    p <- read_gz(file.path(dir, "p", paste0(b, ".json.gz")))
    data.table(cc = substr(p, 1, 2), pid = substring(p, 3), name = read_gz(file.path(dir, "n", paste0(b, ".json.gz"))))
  }))
  s$ids[, id := seq_len(.N) - 1L]
  stopifnot(nrow(s$ids) == meta$pages)
  s$daily <- rbindlist(lapply(list.files(file.path(dir, "d"), full.names = TRUE), function(f) {
    d <- read_gz(f)
    rbindlist(lapply(names(d$usd), function(k) data.table(end = d$days, cc = k, usd = as.numeric(d$usd[[k]]))))[!is.na(usd)]
  }))
  s
}

save_state <- function(s, dir) {
  for (b in s$dirty) {
    x <- s$ids[id %/% BLOCK == b][order(id)]
    write_gz(I(fcoalesce(x$name, "")), file.path(dir, "n", paste0(b, ".json.gz")))
    write_gz(I(paste0(x$cc, x$pid)), file.path(dir, "p", paste0(b, ".json.gz")))
  }
  for (y in s$years) {
    d <- s$daily[substr(end, 1, 4) == y]
    days <- sort(unique(d$end))
    write_gz(list(days = I(days), usd = sapply(split(d, by = "cc"), function(x) I(x$usd[match(days, x$end)]), simplify = FALSE)),
             file.path(dir, "d", paste0(y, ".json.gz")))
  }
  s$dirty <- s$years <- integer()
  write(toJSON(list(built = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), pages = nrow(s$ids), block = BLOCK,
                    reports = s$done[order(days, end)], targeting = s$snaps[order(asset)]), auto_unbox = TRUE),
        file.path(dir, "meta.json"))
}

# The last four months get every report. Further back, the daily reports plus a 7-day
# report a week and a 30-day report every ten days still cover any period.
wanted <- function(date, latest) {
  n <- as.integer(as.Date(date))
  recent <- as.integer(as.Date(latest)) - n <= 120L
  c("1", if (recent || n %% 7L == 0L) "7", if (recent || n %% 10L == 0L) "30")
}

add_reports <- function(state, dir, coverage, date, latest, tmp) {
  added <- FALSE
  for (d in wanted(date, latest)) {
    on <- countries_on(coverage, "reports", WINDOWS[[d]], date)
    before <- state$done[days == d & asset == date]
    # Build a date once, and again only if more countries have arrived since.
    if (!length(on$have) || (nrow(before) && before$have >= length(on$have))) next
    added <- TRUE
    files <- download_assets("reports", on$have, WINDOWS[[d]], date, file.path(tmp, d))
    complete <- length(files) >= length(on$have) * .97
    if (!complete) message(date, " ", d, " days: only ", length(files), " of ", length(on$have), " files downloaded")
    got <- read_reports(files, date)
    unlink(file.path(tmp, d), recursive = TRUE)
    if (is.null(got)) next
    pages <- got$pages
    row <- data.table(days = d, asset = date, end = got$end, have = if (complete) length(on$have) else length(files), missing = paste(setdiff(on$due, pages$cc), collapse = " "))
    # When Meta stands still, several assets hold the same report. Keep the fullest.
    same <- state$done[days == d & end == row$end & asset != date]
    state$done <- rbind(state$done[!(days == d & asset == date)], row)
    if (nrow(same) && max(same$have) >= row$have) next
    pages[, id := number_pages(state, pages)]
    write_gz(pack_pages(pages), file.path(dir, "r", d, paste0(row$end, ".json.gz")))
    if (d == "1") {
      state$daily <- rbind(state$daily[end != row$end], pages[, .(end = row$end, usd = round(sum(usd, na.rm = TRUE))), by = cc][, .(end, cc, usd)])
      state$years <- union(state$years, substr(row$end, 1, 4))
    }
    message(sprintf("%s  %2s days to %s  %d countries, %d missing, %d advertisers", date, d, row$end, uniqueN(pages$cc),
                    length(setdiff(on$due, pages$cc)), nrow(pages)))
  }
  added
}

add_targeting <- function(state, dir, coverage, date, tmp) {
  if (date %in% state$snaps$asset) return(FALSE)
  on <- countries_on(coverage, "targeting", "last_30_days", date)
  ends <- state$done[days == "30" & abs(as.integer(as.Date(end) - as.Date(date))) <= 4]
  if (length(on$have) < .8 * length(on$due) || !nrow(ends)) return(FALSE)
  end_date <- ends[which.min(abs(as.integer(as.Date(end) - as.Date(date))))]$end
  r <- read_gz(file.path(dir, "r", "30", paste0(end_date, ".json.gz")))
  spend <- rbindlist(lapply(names(r), function(k) data.table(id = cumsum(r[[k]]$i), usd = as.numeric(r[[k]]$u))))
  spend <- cbind(state$ids[spend$id + 1L, .(cc, pid)], spend)
  files <- download_assets("targeting", on$have, "last_30_days", date, file.path(tmp, "t"))
  t <- read_targeting(files, spend)
  unlink(file.path(tmp, "t"), recursive = TRUE)
  if (is.null(t)) return(FALSE)
  out <- sapply(split(t$groups[order(id)], by = "cc"), function(d) list(i = I(c(d$id[1], diff(d$id))), g = paste(d$g, collapse = "")), simplify = FALSE)
  ages <- c(as.character(13:64), "65+")
  for (k in t$shares$cc) {
    s <- t$shares[cc == k]
    out[[k]]$u <- round(s$u)
    out[[k]]$m <- I(round(c(s$la, s$ca, s$df, s$de)))
    a <- t$age[cc == k]
    out[[k]]$age <- I(round(fcoalesce(a$s[match(ages, a$value)], 0)))
    n <- t$int[cc == k]
    if (nrow(n)) out[[k]]$int <- list(n = I(n$value), s = I(round(n$s)))
  }
  world <- t$int[cc == "ZZ"]
  out$ZZ <- list(int = list(n = I(world$value), s = I(round(world$s))))
  write_gz(out, file.path(dir, "t", paste0(date, ".json.gz")))
  state$snaps <- rbind(state$snaps, data.table(asset = date, end = end_date))
  message(sprintf("%s  targeting for %d countries, %d advertisers", date, length(out) - 1L, nrow(t$groups)))
  TRUE
}

# One snapshot a week on a fixed weekday, plus the newest one.
weekly <- function(date) as.integer(as.Date(date)) %% 7L == 0L
drop_old_latest <- function(state, dir) {
  old <- state$snaps[asset != max(asset) & !weekly(asset)]$asset
  unlink(file.path(dir, "t", paste0(old, ".json.gz")))
  state$snaps <- state$snaps[!asset %in% old]
}

write_health <- function(cov, dir) {
  x <- cov$coverage[cov$coverage$dataset == "targeting", ]
  n <- tapply(cov$coverage$dated_asset_count, cov$coverage$dataset, sum)
  files <- lapply(split(x, x$country), function(d) sapply(split(d, d$window), function(w)
    list(st = w$status, n = w$dated_asset_count, last = w$latest_data_date, r = as_ranges(w$available_ranges)), simplify = FALSE))
  runs <- lapply(seq_len(nrow(cov$workflows)), function(i) {
    r <- cov$workflows$recent_runs[[i]]
    list(label = cov$workflows$label[i], runs = if (length(r)) list(at = I(r$created_at), end = I(fcoalesce(r$conclusion, r$status))))
  })
  write_gz(list(checked = cov$generated_at, archive = list(targeting = n[["targeting"]], reports = n[["reports"]]), files = files, runs = runs),
           file.path(dir, "health.json.gz"))
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  dir <- args[1]
  budget$left <- if (length(args) > 2) as.numeric(args[3]) else 6000
  first <- if (length(args) > 3) args[4] else as.character(FIRST_RATES + 1)
  cov <- fromJSON(args[2], simplifyVector = TRUE)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  state <- load_state(dir)
  latest <- max(cov$coverage$latest_data_date[cov$coverage$dataset == "reports"], na.rm = TRUE)
  tmp <- tempfile()
  added <- 0L
  ended <- tryCatch({
    newest_targeting <- FALSE
    for (date in rev(as.character(seq(as.Date(first), as.Date(latest), by = "day")))) {
      new <- add_reports(state, dir, cov$coverage, date, latest, tmp)
      if (weekly(date) || !newest_targeting) {
        new <- add_targeting(state, dir, cov$coverage, date, tmp) || new
        newest_targeting <- newest_targeting || date %in% state$snaps$asset
      }
      added <- added + new
      if (new && added %% 25 == 0) save_state(state, dir)   # a crash keeps most of the work
    }
    "nothing left to add"
  }, stop_run = conditionMessage)
  unlink(tmp, recursive = TRUE)
  if (nrow(state$snaps)) drop_old_latest(state, dir)
  save_state(state, dir)
  write_health(cov, dir)
  message(added, " dates added, then ", ended, ". ", nrow(state$ids), " advertisers known.")
}
