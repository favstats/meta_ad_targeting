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
#   q/<block>.json.gz        what Facebook says about each advertiser's page: followers, age, kind
#   m.json.gz                spend per country in the 30 days up to each month's end, since 2022
#   d/<year>.json.gz         spend per country and day, for the timeline
#   l/<block>.json.gz        what each advertiser has spent since Meta's archive began
#   l.json.gz                the same added up per country and for the world, with the biggest spenders
#   a.json.gz                sample ads per country: button, format and app, as counts
#   repos.json.gz            public GitHub repositories of the author, per year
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
FORMAT <- 2L     # raise this when r/ or t/ files gain a field: older ones are then built again
FIRST_MONTH <- "2022-09-30"   # from here on nearly every country has reports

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

# Downloads what exists. Files that are missing on the server are simply not there afterwards.
fetch <- function(urls, out) {
  cfg <- tempfile()
  on.exit(unlink(cfg))
  writeLines(sprintf('url = "%s"\noutput = "%s"', urls, out), cfg)
  codes <- suppressWarnings(system2("curl", c("-sfL", "--parallel", "--parallel-max", "12", "--retry", "2", "--connect-timeout", "20",
    "--max-time", "120", "-w", shQuote("%{http_code}\\n"), "--config", shQuote(cfg)), stdout = TRUE, stderr = FALSE))
  budget$left <- budget$left - length(urls)
  if (any(codes %in% c("403", "429"))) stop_run("GitHub is refusing downloads for now")
}

download_assets <- function(dataset, country, window, date, dir) {
  if (budget$left < length(country)) stop_run("reached the file limit for one run")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  ext <- if (dataset == "targeting") "parquet" else "rds"
  out <- file.path(dir, paste0(country, ".", ext))
  for (place in places(dataset, date)) {
    todo <- !file.exists(out)
    if (!any(todo)) break
    fetch(sprintf("%s%s/%s.%s", HUB, sprintf(place, country[todo], window), date, ext), out[todo])
  }
  setNames(out, country)[file.exists(out)]
}

# Local currency per dollar on a date.
rates_on <- local({
  cache <- list()
  function(date) {
    date <- as.Date(date)
    if (date < FIRST_RATES) {   # older days come from another free source; the two agree to about 1%
      day <- as.character(date)
      if (is.null(cache[[day]])) {
        got <- fromJSON(sprintf("https://api.frankfurter.dev/v2/rates?date=%s&base=USD", day))
        cache[[day]] <<- c(usd = 1, setNames(got$rate, tolower(got$quote)))
      }
      return(cache[[day]])
    }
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
             ads = as.numeric(x$number_of_ads_in_library),
             bare = if ("disclaimer" %in% names(x)) x$disclaimer %in% "These ads ran without a disclaimer" else NA, cur = if (nzchar(cur)) cur else NA_character_,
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
                                     cur = cur[1], bare = any(bare) + all(bare)), by = .(cc, pid)])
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
# d: ran ads without a disclaimer 0 never, 1 partly, 2 always, 9 unknown.
pack_pages <- function(p) {
  p <- p[order(id)]
  p[, u := fifelse(small, 0, fifelse(is.na(usd), -1, pmax(1, round(usd))))]
  if (!"bare" %in% names(p)) p[, bare := NA_integer_]
  sapply(split(p, by = "cc"), function(d) list(i = I(c(d$id[1], diff(d$id))), u = I(d$u), a = I(d$ads),
                                                  d = paste(fcoalesce(d$bare, 9L), collapse = "")), simplify = FALSE)
}

# Highest-value method per advertiser, and spend-weighted shares per country. Then, per advertiser:
#   s  gender   0 everyone, 1 at least half of the spend on women only, 2 on men only, 3 unknown
#   l  place    the finest level used: 0 country or wider, 1 region, 2 town, 3 postcode, 9 unknown
#   o  ages     0 all adults, 1 nobody over 44, 2 nobody under 45, 3 another cut, 9 unknown
#   x  keeps out  1 people on its own lists, 2 people in some places, 3 both
#   h  the interest behind most of its spend, as a place in `cloud`; -1 for none of those
read_targeting <- function(files, spend, least = 30L) {
  d <- rbindlist(Map(function(iso, file) {   # the files have a `country` column of their own
    x <- tryCatch(as.data.table(arrow::read_parquet(file)), error = function(e) NULL)
    if (is.null(x) || !all(c("page_id", "type", "value", "total_spend_pct") %in% names(x))) return(NULL)
    for (k in setdiff(c("is_exclusion", "custom_audience_type", "no_data", "location_type"), names(x))) x[, (k) := NA_character_]
    x[, .(cc = iso, pid = as.character(page_id), type, value = as.character(value), pct = as.numeric(total_spend_pct),
          out = tolower(as.character(is_exclusion)) %in% "true", kind = as.character(custom_audience_type), where = as.character(location_type),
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
  sex <- d[type == "gender", .(w = top(pct[value == "Women" & !is.na(pct)]), m = top(pct[value == "Men" & !is.na(pct)])), by = .(cc, pid)]
  m[sex, on = .(cc, pid), s := fifelse(i.w >= .5, 1L, fifelse(i.m >= .5, 2L, 0L))]
  loc <- d[type == "location" & !out & pct > 0 & !where %in% c("Unknown", NA)]
  loc[, level := fifelse(where %in% c("countries", "country_groups"), 0L, fifelse(where == "regions", 1L, fifelse(where == "zips", 3L, 2L)))]
  m[, c("l", "o", "x") := NA_integer_]
  if (nrow(loc)) m[loc[, .(level = max(level)), by = .(cc, pid)], on = .(cc, pid), l := i.level]
  span <- d[type == "age" & pct >= .5]
  if (nrow(span)) span <- span[, .(lo = min(as.integer(sub("\\D.*", "", value))), hi = max(as.integer(sub("\\D.*", "", value)))), by = .(cc, pid)]
  if (nrow(span)) m[span, on = .(cc, pid), o := fifelse(i.lo >= 45L, 2L, fifelse(i.hi <= 44L, 1L, fifelse(i.lo <= 18L & i.hi >= 65L, 0L, 3L)))]
  not <- d[out & pct > 0, .(x = any(type == "custom_audience") + 2L * any(type == "location")), by = .(cc, pid)]
  if (nrow(not)) m[not, on = .(cc, pid), x := i.x]
  setnafill(m, fill = 3L, cols = "s"); setnafill(m, fill = 9L, cols = c("l", "o")); setnafill(m, fill = 0L, cols = "x")
  m <- spend[m, on = .(cc, pid), nomatch = NULL]
  paid <- m[!is.na(usd) & usd > 0]
  shares <- paid[, .(u = sum(usd), la = sum(usd * la), ca = sum(usd * ca), df = sum(usd * df), de = sum(usd * de)), by = cc]
  age <- d[type == "age"][paid[, .(cc, pid, usd)], on = .(cc, pid), nomatch = NULL][, .(s = sum(usd * pct, na.rm = TRUE)), by = .(cc, value)]
  int <- d[type == "detailed" & !out, .(pct = max(pct)), by = .(cc, pid, value)][paid[, .(cc, pid, usd)], on = .(cc, pid), nomatch = NULL]
  # The cloud: common interests, so that one big advertiser cannot put its own taste on the map.
  # Meta lists some twice, as "Charity (social cause)" and "Charity (social causes)", so the part in brackets goes.
  plain <- function(x) { x <- sub(" *\\([^()]*\\)$", "", x); paste0(toupper(substr(x, 1, 1)), substring(x, 2)) }
  likes <- d[type == "detailed" & !out & pct > 0, .(pct = max(pct)), by = .(cc, pid, name = plain(value))]
  cloud <- likes[paid[, .(cc, pid, usd)], on = .(cc, pid), nomatch = NULL][, .(s = sum(usd * pct), n = .N), by = name][n >= least][order(-s)][seq_len(min(.N, 26L))]$name
  main <- likes[name %in% cloud][order(-pct, match(name, cloud))][, .(h = match(name[1], cloud) - 1L), by = .(cc, pid)]
  m[, h := -1L]
  if (nrow(main)) m[main, on = .(cc, pid), h := i.h]
  zips <- loc[level == 3L, .(n = uniqueN(value)), by = .(cc, pid)][m[, .(cc, pid, id)], on = .(cc, pid), nomatch = NULL][order(-n, id)]
  zips <- zips[seq_len(min(.N, 3L)), .(id, n)]
  int <- rbind(int, copy(int)[, cc := "ZZ"])   # ZZ is the world: country lists are cut short, so they can't be added up
  int <- int[, .(s = sum(usd * pct), n = .N), by = .(cc, value)][n >= 2 & s >= 1][order(cc, -s)]
  int <- int[rowid(cc) <= fifelse(cc == "ZZ", 60L, 15L)]
  list(groups = m[, .(cc, id, g, s, l, o, x, h)], shares = shares, age = age, int = int, cloud = cloud, zips = as.list(zips))
}

# Page events look like "CREATION: 2010-02-15 08:00:00". Born counts months since January 2004.
page_events <- function(x) {
  x <- as.matrix(x)
  made <- startsWith(x, "CREATION: ") & !is.na(x)
  at <- apply(made, 1, function(r) which(r)[1])
  day <- as.Date(substr(x[cbind(seq_len(nrow(x)), at)], 11, 20), optional = TRUE)
  born <- (as.integer(format(day, "%Y")) - 2004L) * 12L + as.integer(format(day, "%m")) - 1L
  list(born = fcoalesce(as.integer(born), -1L),
       renames = fifelse(is.na(at), -1L, as.integer(rowSums(startsWith(x, "NAME_CHANGE: ") & !is.na(x)))))
}

# Facebook has over 500 page categories. The first pattern that fits wins; 6 is everything commercial, 9 no category.
KINDS <- c(`0` = "politician|political candidate|government official|elected official",
           `1` = "political|^politics$",
           `4` = "news|media/|^media$|newspaper|magazine|^tv|radio|broadcasting|journalist|publisher|editorial|podcast",
           `3` = "government|public service|city hall|town hall|town/city|^city$|consulate|embassy",
           `2` = "non-?profit|non-governmental|charit|^cause$|community|environmental conservation|social service|religious|youth organi|trade union|labou?r union|^organi[sz]ation$",
           `5` = "public figure|creator|blog|artist|writer|author|musician|entrepreneur|sportsperson|athlete|comedian|actor|^profile$|fan page|personality|speaker|^interest$|just for fun")
page_kind <- function(x) {
  k <- fifelse(is.na(x) | !nzchar(x), 9L, 6L)
  for (i in rev(seq_along(KINDS))) k[grepl(KINDS[i], tolower(x))] <- as.integer(names(KINDS)[i])
  k
}

# Page info of the advertisers we know. Addresses and phone numbers in these files are never read.
read_page_info <- function(files, wanted) {
  d <- rbindlist(lapply(files, function(f) {
    keep <- c("page_id", "likes", "page_category", "page_verification", "tstamp")
    x <- tryCatch(as.data.table(arrow::read_parquet(f, col_select = tidyselect::any_of(c(keep, paste0("event", c("", 1:20)))))), error = function(e) NULL)
    if (is.null(x) || !"page_id" %in% names(x)) return(NULL)
    x <- x[as.character(page_id) %in% wanted]
    if (!nrow(x)) return(NULL)
    for (k in setdiff(keep, names(x))) x[, (k) := NA]
    e <- grep("^event", names(x), value = TRUE)
    ev <- if (length(e)) page_events(x[, ..e]) else list(born = -1L, renames = -1L)
    x[, .(pid = as.character(page_id), likes = suppressWarnings(as.numeric(likes)), kind = page_kind(as.character(page_category)),
          blue = page_verification %in% "BLUE_VERIFIED", at = as.numeric(as.POSIXct(tstamp)), born = ev$born, renames = ev$renames)]
  }))
  if (!nrow(d)) return(d)
  d[, likes := signif(likes, 2)]   # two digits are plenty, and then the files rarely change
  unique(d[order(-at, -likes)], by = "pid")
}

# Lines page info up with advertiser numbers. p has the same number for one page in several countries, else 0.
pack_info <- function(ids, info) {
  x <- info[ids, on = "pid"]
  multi <- ids[pid != "0", .(n = .N, first = min(id)), by = pid][n > 1][order(first)]$pid
  list(f = fcoalesce(x$likes, -1), b = fcoalesce(x$born, -1L), r = fcoalesce(x$renames, -1L),
       k = paste(fcoalesce(x$kind, 9L), collapse = ""), v = paste(fcoalesce(as.integer(x$blue), 9L), collapse = ""),
       p = fcoalesce(match(ids$pid, multi), 0L))
}

# Two releases hold page info: one refreshed daily for a few thousand pages, and a large one of May 2025.
# Both are read again every week, and sooner while the list of advertisers still grows quickly.
add_page_info <- function(state, dir, countries, tmp) {
  old <- state$info
  if (length(old) && as.Date(old$date) > Sys.Date() - 7 && nrow(state$ids) < old$pages * 1.05) return(FALSE)
  if (budget$left < 2 * length(countries)) stop_run("reached the file limit for one run")
  dir.create(tmp, recursive = TRUE, showWarnings = FALSE)
  info <- rbindlist(lapply(c("PageInfo", "MetaPageInfos"), function(release) {
    out <- file.path(tmp, paste0(countries, ".parquet"))
    fetch(sprintf("%smeta_ad_targeting/releases/download/%s/%s-page_info.parquet", HUB, release, countries), out)
    d <- read_page_info(out[file.exists(out)], unique(state$ids$pid))
    unlink(tmp, recursive = TRUE); dir.create(tmp, recursive = TRUE)
    d
  }))
  if (!nrow(info)) return(FALSE)
  info <- unique(info[order(-at)], by = "pid")
  ids <- state$ids[order(id)]
  q <- pack_info(ids, info)
  for (b in unique(ids$id %/% BLOCK)) {
    from <- b * BLOCK + 1L; to <- min(nrow(ids), from + BLOCK - 1L)
    write_gz(list(f = I(q$f[from:to]), b = I(q$b[from:to]), r = I(q$r[from:to]), k = substr(q$k, from, to), v = substr(q$v, from, to), p = I(q$p[from:to])),
             file.path(dir, "q", paste0(b, ".json.gz")))
  }
  state$info <- list(date = as.character(Sys.Date()), pages = nrow(ids), known = sum(q$f >= 0))
  message(sprintf("Page info for %d of %d advertisers", state$info$known, nrow(ids)))
  TRUE
}

# Lifelong reports: one row per advertiser and country, everything it has spent since the archive began.
# Each country's amounts are turned into dollars at the rate of one day, because the reports don't say when
# the money was spent. Where prices rose fast (Argentina, Turkey) older spending comes out too low.
read_lifelong <- function(files, date) {
  rate <- rates_on(date)
  rate[["vef"]] <- NA
  rbindlist(Map(function(cc, file) {
    d <- read_report(cc, file)
    if (is.null(d)) return(NULL)
    d <- d[pid != "0"]
    d[, usd := amount / rate[tolower(cur)]]
    setorder(d, pid, -amount)
    d[, .(name = name[1], usd = sum(usd), small = all(small), end = end[1]), by = .(cc, pid)]
  }, names(files), files))
}

# Dollars per advertiser number; -1 unknown, 0 "100 or less". Three digits, so that files rarely change.
pack_life <- function(ids, life) {
  x <- life[ids, on = .(cc, pid)]
  fifelse(is.na(x$usd), -1, signif(round(x$usd), 3))
}

STEPS <- c(1e3, 1e4, 1e5, 1e6)   # bins: "100 or less", then up to each of these, then more
life_part <- function(d, tops) {
  bin <- fifelse(d$usd > 0, findInterval(d$usd, STEPS) + 2L, 1L)
  bin[is.na(d$usd)] <- NA
  paid <- sort(d$usd[d$usd > 0 & !is.na(d$usd)], decreasing = TRUE)
  first <- d[usd > 0][order(-usd)][seq_len(min(.N, tops))]
  list(u = round(sum(paid)), n = nrow(d), one = round(sum(head(paid, max(1, round(sum(!is.na(d$usd)) / 100))))),
       bins = list(n = I(tabulate(bin, 6L)), u = I(round(vapply(1:6, function(b) sum(d$usd[bin %in% b]), 0)))),
       top = list(name = I(first$name), u = I(round(first$usd)), pid = first$pid))
}
life_summary <- function(life, ids) {
  mine <- ids[pid %in% life$pid]
  numbers <- function(p) lapply(p, function(k) I(mine[pid == k]$id))
  countries <- sapply(split(life, by = "cc"), function(d) {
    x <- life_part(d, 10L)
    x$end <- d$end[1]
    x$top$id <- I(fcoalesce(mine[cc == d$cc[1]][match(x$top$pid, pid)]$id, -1L))
    x$top$pid <- NULL
    x
  }, simplify = FALSE)
  life <- life[order(pid, -usd)]
  world <- life_part(life[, .(name = name[1], usd = if (all(is.na(usd))) NA_real_ else sum(usd, na.rm = TRUE)), by = pid], 12L)
  world$top$ids <- numbers(world$top$pid)
  world$top$pid <- NULL
  list(world = world, countries = countries)
}

add_lifelong <- function(state, dir, coverage, tmp) {
  old <- state$life
  if (length(old) && as.Date(old$date) > Sys.Date() - 7 && nrow(state$ids) < old$pages * 1.05) return(FALSE)
  x <- coverage[coverage$dataset == "reports" & coverage$window == "lifelong" & !is.na(coverage$latest_data_date), ]
  if (nrow(x) < 100) return(FALSE)
  if (budget$left < nrow(x)) stop_run("reached the file limit for one run")
  files <- unlist(lapply(split(x, x$latest_data_date), function(d)
    as.list(download_assets("reports", d$country, "lifelong", d$latest_data_date[1], tmp))), recursive = FALSE)
  files <- setNames(unlist(files), sub(".*[.]", "", names(files)))
  if (length(files) < nrow(x) * .97) { message("Lifelong reports: only ", length(files), " of ", nrow(x), " files downloaded"); return(FALSE) }
  day <- max(x$latest_data_date)
  life <- read_lifelong(files, as.Date(day) - 1)
  unlink(tmp, recursive = TRUE)
  ids <- state$ids[order(id)]
  l <- pack_life(ids, life)
  for (b in unique(ids$id %/% BLOCK)) write_gz(I(l[(b * BLOCK + 1L):min(nrow(ids), (b + 1L) * BLOCK)]), file.path(dir, "l", paste0(b, ".json.gz")))
  z <- life_summary(life, ids)
  z$end <- as.character(as.Date(day) - 1)
  write_gz(z, file.path(dir, "l.json.gz"))
  state$life <- list(date = as.character(Sys.Date()), pages = nrow(ids), end = z$end)
  message(sprintf("Lifelong spending to %s: %d countries, %d advertisers, $%s", z$end, length(z$countries), z$world$n, format(z$world$u, big.mark = ",")))
  TRUE
}

# Sample ads: one per page, nearly all from 2020 to 2022, for the countries where a large sample was drawn.
# Only counts are kept. The files also hold phone numbers and addresses, which are never read.
AD_COUNTRIES <- c("US", "BR", "MX", "CO", "RO", "CL")
BUTTONS <- list(1, "LEARN_MORE", "VIEW_INSTAGRAM_PROFILE", c("MESSAGE_PAGE", "INSTAGRAM_MESSAGE"), "WHATSAPP_MESSAGE", "LIKE_PAGE",
                c("SHOP_NOW", "BUY_NOW", "ORDER_NOW", "GET_OFFER", "GET_OFFER_VIEW", "BUY_TICKETS"), c("SIGN_UP", "SUBSCRIBE", "APPLY_NOW"), c("DONATE_NOW", "DONATE"))
FORMATS <- list(c("image", "multi_images"), c("video", "multi_videos"), "carousel", "dco", "text")
one_of <- function(x, groups, none) { k <- rep(length(groups) + 1L, length(x)); for (i in seq_along(groups)) k[x %in% groups[[i]]] <- i; k[x %in% none] <- 1L; k }
read_ads <- function(file) {
  x <- as.data.table(arrow::read_parquet(file, col_select = tidyselect::any_of(c("page_id", "tstamp", "startDate", "snapshot_cta_type", "snapshot_display_format", "publisherPlatform"))))
  x[, at := suppressWarnings(as.numeric(startDate))]
  x <- unique(x[!is.na(at)][order(-tstamp)], by = "page_id")
  fb <- grepl("facebook", x$publisherPlatform); ig <- grepl("instagram", x$publisherPlatform)
  year <- table(format(as.POSIXct(x$at, origin = "1970-01-01", tz = "UTC"), "%Y"))
  list(n = nrow(x), button = I(tabulate(one_of(x$snapshot_cta_type, BUTTONS, c("null", "NO_BUTTON", NA)), 10L)),
       format = I(tabulate(one_of(x$snapshot_display_format, FORMATS, character()), 6L)),
       app = I(c(sum(fb & ig), sum(fb & !ig), sum(ig & !fb))), years = as.list(setNames(as.integer(year), names(year))))
}
add_ads <- function(state, dir, tmp) {
  if (length(state$ads) && as.Date(state$ads$date) > Sys.Date() - 30) return(FALSE)
  if (budget$left < length(AD_COUNTRIES)) stop_run("reached the file limit for one run")
  dir.create(tmp, recursive = TRUE, showWarnings = FALSE)
  out <- file.path(tmp, paste0(AD_COUNTRIES, ".parquet"))
  fetch(sprintf("%smeta_ad_targeting/releases/download/AdditionalPageInfo/%s-additional-page_info.parquet", HUB, AD_COUNTRIES), out)
  if (!all(file.exists(out))) { message("Sample ads: some files did not arrive"); return(FALSE) }
  a <- setNames(lapply(out, read_ads), AD_COUNTRIES)
  unlink(tmp, recursive = TRUE)
  write_gz(a, file.path(dir, "a.json.gz"))
  state$ads <- list(date = as.character(Sys.Date()), n = sum(vapply(a, function(x) x$n, 0L)))
  message(sprintf("Sample ads of %d pages in %d countries", state$ads$n, length(a)))
  TRUE
}

# How many public repositories the author started each year. Forks don't count.
add_repos <- function(dir, user = "favstats") {
  file <- file.path(dir, "repos.json.gz")
  if (file.exists(file) && as.Date(read_gz(file)$date) > Sys.Date() - 7) return(FALSE)
  y <- tryCatch(suppressWarnings(system2("gh", c("api", "--paginate", shQuote(sprintf("users/%s/repos?per_page=100&type=owner", user)), "-q",
    shQuote(".[] | select(.fork | not) | .created_at[0:4]")), stdout = TRUE, stderr = FALSE)), error = function(e) character())
  if (length(attr(y, "status")) || !length(y) || !all(grepl("^20\\d\\d$", y))) { message("No list of repositories this time"); return(FALSE) }
  n <- table(y)
  write_gz(list(date = as.character(Sys.Date()), years = as.list(setNames(as.integer(n), names(n)))), file)
  TRUE
}

month_ends <- function(first, latest) {
  d <- seq(as.Date(format(as.Date(first), "%Y-%m-01")), as.Date(latest), by = "month")
  ends <- as.character(seq(d[1], by = "month", length.out = length(d) + 1L)[-1] - 1L)
  ends[ends < as.character(latest)]
}

# The report files closest to a month's end, on the day most countries have one. Files are named a day after their report.
month_asset <- function(coverage, end) {
  days <- as.character(as.Date(end) + c(1, 0, 2, -1, -2, 3, -3))
  have <- lapply(days, function(d) countries_on(coverage, "reports", WINDOWS[["30"]], d)$have)
  best <- which.max(lengths(have))
  list(date = days[best], have = have[[best]])
}

month_row <- function(end, pages) {
  by_cc <- pages[, .(usd = round(sum(usd, na.rm = TRUE)), n = .N), by = cc]
  big <- pages[usd > 0][order(-usd)][seq_len(min(.N, 3L))]
  list(end = end, usd = as.list(setNames(by_cc$usd, by_cc$cc)), n = as.list(setNames(by_cc$n, by_cc$cc)),
       top = list(name = I(big$name), cc = I(big$cc), usd = I(round(big$usd))))
}

add_months <- function(state, dir, coverage, latest, tmp) {
  file <- file.path(dir, "m.json.gz")
  rows <- if (file.exists(file)) { con <- gzfile(file, "rb"); x <- fromJSON(readLines(con, warn = FALSE, encoding = "UTF-8"), simplifyVector = FALSE); close(con); x } else list()
  added <- FALSE
  for (end in setdiff(rev(month_ends(FIRST_MONTH, latest)), names(rows))) {
    on <- month_asset(coverage, end)
    if (length(on$have) < 100) next
    got <- read_reports(download_assets("reports", on$have, WINDOWS[["30"]], on$date, tmp), on$date)
    unlink(tmp, recursive = TRUE)
    if (is.null(got)) next
    rows[[end]] <- month_row(got$end, got$pages)
    write_gz(rows[order(names(rows))], file)   # each month is kept as soon as it is there
    message(sprintf("Month to %s: %d countries, $%s", got$end, uniqueN(got$pages$cc), format(round(sum(got$pages$usd, na.rm = TRUE)), big.mark = ",")))
    added <- TRUE
  }
  added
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
  s$done <- data.table(days = character(), asset = character(), end = character(), have = integer(), missing = character(), v = integer())
  s$snaps <- data.table(asset = character(), end = character(), v = integer())
  s$daily <- data.table(end = character(), cc = character(), usd = numeric())
  s$dirty <- s$years <- integer()
  file <- file.path(dir, "meta.json")
  if (!file.exists(file)) return(s)
  meta <- fromJSON(file)
  s$done <- as.data.table(meta$reports)
  if (length(meta$targeting)) s$snaps <- as.data.table(meta$targeting)
  for (x in list(s$done, s$snaps)) if (!"v" %in% names(x)) x[, v := 1L]
  s$info <- meta$info; s$life <- meta$life; s$ads <- meta$ads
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
                    reports = s$done[order(days, end)], targeting = s$snaps[order(asset)], info = s$info, life = s$life, ads = s$ads), auto_unbox = TRUE),
        file.path(dir, "meta.json"))
}

# The last four months get every report. Further back, the daily reports plus a 7-day
# report a week and a 30-day report every ten days still cover any period.
wanted <- function(date, latest) {
  n <- as.integer(as.Date(date))
  recent <- as.integer(as.Date(latest)) - n <= 120L
  c("1", if (recent || n %% 7L == 0L) "7", if (recent || n %% 10L == 0L) "30")
}

# Build a date once, and again only if more countries have arrived since or the files have gained a field.
is_due <- function(before, have) !nrow(before) || before$have < have || before$v < FORMAT

add_reports <- function(state, dir, coverage, date, latest, tmp) {
  added <- FALSE
  for (d in wanted(date, latest)) {
    on <- countries_on(coverage, "reports", WINDOWS[[d]], date)
    before <- state$done[days == d & asset == date]
    if (!length(on$have) || !is_due(before, length(on$have))) next
    added <- TRUE
    files <- download_assets("reports", on$have, WINDOWS[[d]], date, file.path(tmp, d))
    complete <- length(files) >= length(on$have) * .97
    if (!complete) message(date, " ", d, " days: only ", length(files), " of ", length(on$have), " files downloaded")
    got <- read_reports(files, date)
    unlink(file.path(tmp, d), recursive = TRUE)
    if (is.null(got)) next
    pages <- got$pages
    row <- data.table(days = d, asset = date, end = got$end, have = if (complete) length(on$have) else length(files), missing = paste(setdiff(on$due, pages$cc), collapse = " "), v = FORMAT)
    # When Meta stands still, several assets hold the same report. Keep the fullest.
    same <- state$done[days == d & end == row$end & asset != date & v == FORMAT]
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
  if (date %in% state$snaps[v >= FORMAT]$asset) return(FALSE)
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
  # h uses letters, so that every advertiser takes one character: a is the first interest, "." none
  out <- sapply(split(t$groups[order(id)], by = "cc"), function(d) c(list(i = I(c(d$id[1], diff(d$id)))),
    lapply(d[, .(g, s, l, o, x)], paste, collapse = ""), list(h = paste(c(".", letters)[d$h + 2L], collapse = ""))), simplify = FALSE)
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
  out$ZZ <- list(int = list(n = I(world$value), s = I(round(world$s))), cloud = I(t$cloud), zips = lapply(t$zips, I))
  write_gz(out, file.path(dir, "t", paste0(date, ".json.gz")))
  state$snaps <- rbind(state$snaps[asset != date], data.table(asset = date, end = end_date, v = FORMAT))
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

shelves <- function(coverage) {
  n <- tapply(coverage$dated_asset_count, paste(coverage$dataset, coverage$window), sum, na.rm = TRUE)
  as.list(setNames(as.integer(n), names(n)))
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
  write_gz(list(checked = cov$generated_at, archive = list(targeting = n[["targeting"]], reports = n[["reports"]], shelves = shelves(cov$coverage)), files = files, runs = runs),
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
    newest_targeting <- extras <- FALSE
    for (date in rev(as.character(seq(as.Date(first), as.Date(latest), by = "day")))) {
      new <- add_reports(state, dir, cov$coverage, date, latest, tmp)
      if (weekly(date) || !newest_targeting) {
        new <- add_targeting(state, dir, cov$coverage, date, tmp) || new
        newest_targeting <- newest_targeting || date %in% state$snaps$asset
      }
      added <- added + new
      if (!extras && newest_targeting) {   # the newest day first, then what the stories need, then history
        extras <- TRUE
        save_state(state, dir)
        add_page_info(state, dir, unique(cov$coverage$country), file.path(tmp, "q"))
        add_lifelong(state, dir, cov$coverage, file.path(tmp, "l"))
        add_ads(state, dir, file.path(tmp, "a"))
        add_repos(dir)
        save_state(state, dir)
        add_months(state, dir, cov$coverage, latest, file.path(tmp, "m"))
      }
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
