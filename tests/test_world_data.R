# Run from the repository root: Rscript tests/test_world_data.R
# Everything here works on small made-up files; nothing is downloaded.
source("scripts/build_world_data.R")
plain <- function(x) if (inherits(x, "AsIs")) unclass(x) else x
same <- function(a, b) stopifnot(isTRUE(all.equal(plain(a), plain(b), check.attributes = FALSE)))
dir <- tempfile(); dir.create(dir)
rates_on <- function(date) c(usd = 1, eur = 0.5, vef = 9e7)

# Amounts as Meta writes them.
a <- parse_amount(c("\u2264100", "1,234", "250", "1e+05"))
same(a$amount, c(0, 1234, 250, 1e5)); same(a$small, c(TRUE, FALSE, FALSE, FALSE))

report <- function(cc, col, id, amount, ads = 1, end = "2026-05-01") {
  x <- data.frame(page_id = id, page_name = paste("Page", id), amount, number_of_ads_in_library = ads, date = end)
  names(x)[3] <- col
  f <- file.path(dir, paste0(cc, ".rds")); saveRDS(x, f); setNames(f, cc)
}
files <- c(report("US", "amount_spent_usd", c("1", "1", "2"), c("300", "\u2264100", "\u2264100"), c(2, 3, 1)),
           report("DE", "amount_spent_eur", "1", "200"),
           report("VE", "amount_spent_vef", "9", "5000000"),
           report("FR", "amount_spent_eur", "7", "900", end = "2026-04-20"))
r <- read_reports(files, "2026-05-02")
p <- r$pages[order(cc, pid)]
same(r$end, "2026-05-01")
same(p$cc, c("DE", "US", "US", "VE"))        # France sent an old report, so it is left out
same(p$usd, c(400, 300, 0, NA))              # euros converted, one page's rows added up, Venezuela unknown
same(p$small, c(FALSE, FALSE, TRUE, FALSE)); same(p$ads, c(1, 5, 1, 1))

# Advertisers keep their number when more days are added.
s <- load_state(dir)
p[, id := number_pages(s, p)]
later <- data.table(cc = c("US", "AT", "US"), pid = c("2", "5", "8"), name = "x", usd = 1)
first <- p[cc == "US" & pid == "2"]$id
ids <- number_pages(s, later)
same(ids[1], first); stopifnot(!anyDuplicated(s$ids$id), nrow(s$ids) == 6)
u <- pack_pages(p)
same(cumsum(u$US$i), p[cc == "US"][order(id)]$id); same(as.numeric(u$VE$u), -1); same(as.numeric(u$DE$u), 400)

# What is saved can be loaded again.
s$done <- data.table(days = "1", asset = "2026-05-02", end = "2026-05-01", have = 3L, missing = "FR")
s$daily <- data.table(end = c("2026-05-01", "2026-05-01", "2025-12-31"), cc = c("US", "DE", "US"), usd = c(300, 400, 7)); s$years <- c("2025", "2026")
save_state(s, dir); b <- load_state(dir)
same(as.data.frame(b$ids), as.data.frame(s$ids[order(id)])); same(b$daily[order(end, cc)]$usd, c(7, 400, 300)); same(b$done$missing, "FR")

# Older days take fewer reports, but never lose the daily one.
same(wanted("2026-12-01", "2026-12-20"), c("1", "7", "30"))
old <- lapply(as.character(as.Date("2025-01-01") + 0:69), wanted, "2026-12-20")
same(sum(vapply(old, function(x) "1" %in% x, NA)), 70); same(sum(vapply(old, function(x) "7" %in% x, NA)), 10); same(sum(vapply(old, function(x) "30" %in% x, NA)), 7)

# A late country counts as missing for a week, then as gone.
cov <- data.frame(dataset = "reports", window = "yesterday", country = c("US", "MS", "DE"))
cov$available_ranges <- list(list(c("2026-01-01", "2026-05-10")), list(c("2026-01-01", "2026-05-08")), list(c("2025-01-01", "2025-10-04")))
on <- countries_on(cov, "reports", "yesterday", "2026-05-10")
same(on$have, "US"); same(on$due, c("US", "MS"))

# Targeting: exclusions do not count, and shares are weighted by spend.
row <- function(id, type, value, pct, out = "FALSE", kind = NA) data.frame(page_id = id, type = type, value = value, total_spend_pct = as.character(pct),
  is_exclusion = out, custom_audience_type = kind, no_data = NA_character_, country = "United States")
t <- rbind(row("1", "lookalike_audience", "all", .5), row("1", "age", "18", 1), row("2", "custom_audience", "all", .4, kind = "HAS_CA_INCLUSION"),
           row("2", "lookalike_audience", "all", .9, "TRUE"), row("3", "detailed", "Cats", 1), row("4", "gender", "All", 1))
f <- file.path(dir, "US.parquet"); arrow::write_parquet(t, f)
t <- read_targeting(c(US = f), data.table(cc = "US", pid = as.character(1:4), id = 0:3, usd = c(300, 100, 0, 100)))
same(t$groups[order(id)]$g, 0:3); same(unlist(t$shares[, .(u, la, ca)]), c(500, 150, 40))

# Ads without a disclaimer: 0 never, 1 partly, 2 always. "Without" in a real name does not count.
bare <- "These ads ran without a disclaimer"
x <- data.frame(page_id = c("1", "1", "2", "3"), page_name = "P", disclaimer = c("Me", bare, bare, "Doctors Without Borders"),
                amount_spent_usd = c("500", "200", "\u2264100", "150"), number_of_ads_in_library = 1, date = "2026-05-01")
f <- file.path(dir, "AU.rds"); saveRDS(x, f)
b <- read_reports(c(AU = f), "2026-05-02")$pages[order(pid)]
same(b$bare, c(1L, 2L, 0L))
b[, id := 0:2]; same(pack_pages(b)$AU$d, "120")

# A report in an old format is due again; one in the current format is not.
same(is_due(data.table(have = 5L, v = 1L), 5), TRUE); same(is_due(data.table(have = 5L, v = FORMAT), 5), FALSE)
same(is_due(data.table(have = 4L, v = FORMAT), 5), TRUE); same(is_due(data.table(have = integer(), v = integer()), 5), TRUE)

# Page info: creation month, renames, followers, kind of page. The newest record of a page wins.
e <- page_events(data.frame(event = c("CREATION: 2010-02-15 08:00:00", "NAME_CHANGE: 2020-01-01 00:00:00", NA),
                            event1 = c("NAME_CHANGE: 2019-05-05 00:00:00", "CREATION: 2004-01-02 00:00:00", NA), event2 = c("NAME_CHANGE: 2021-05-05 00:00:00", NA, NA)))
same(e$born, c(73L, 0L, -1L)); same(e$renames, c(2L, 1L, -1L))
same(page_kind(c("Politician", "Political party", "Non-profit organisation", "Nonprofit organization", "Government organisation", "News & media website", "Digital creator", "Clothing (brand)", "Community centre", "", NA)),
     c(0L, 1L, 2L, 2L, 3L, 4L, 5L, 6L, 2L, 9L, 9L))
info <- function(id, likes, at) data.frame(page_id = id, likes = as.character(likes), page_category = "Politician", page_verification = "BLUE_VERIFIED", event = "CREATION: 2010-02-15 08:00:00", tstamp = as.POSIXct(at, tz = "UTC"), phone_number = "123")
f1 <- file.path(dir, "new.parquet"); f2 <- file.path(dir, "old.parquet")
arrow::write_parquet(rbind(info("1", 29060, "2026-05-01"), info("99", 5, "2026-05-01")), f1); arrow::write_parquet(rbind(info("1", 11, "2025-05-01"), info("2", 12, "2025-05-01")), f2)
i <- read_page_info(c(f1, f2), c("1", "2", "3"))
same(i[order(pid)]$likes, c(29000, 12)); stopifnot(!"phone_number" %in% names(i))
s$ids <- data.table(cc = c("US", "CA", "US", "FR", "FR", "US"), pid = c("1", "1", "3", "2", "0", "0"), name = "x", id = 0:5)
q <- pack_info(s$ids, i)
same(q$f, c(29000, 29000, -1, 12, -1, -1)); same(q$k, "009099"); same(q$v, "119199")
same(q$p, c(1L, 1L, 0L, 0L, 0L, 0L))   # p links one page across countries; page 0 is every Instagram account without a page

# Months: the day near the month's end with the most countries.
cov <- data.frame(dataset = "reports", window = "last_30_days", country = c("US", "BR", "FR"))
cov$available_ranges <- list(list(c("2026-01-01", "2026-05-10")), list(c("2026-01-01", "2026-04-29")), list(c("2026-01-01", "2026-04-29")))
same(month_asset(cov, "2026-04-30")$date, "2026-04-29"); same(month_asset(cov, "2026-03-31")$date, "2026-04-01")
same(month_ends("2026-01-31", "2026-04-12"), c("2026-01-31", "2026-02-28", "2026-03-31"))
m <- month_row("2026-05-01", p); same(m$usd$DE, 400); same(m$n$US, 2L); same(as.numeric(m$top$usd), c(400, 300)); same(as.character(m$top$cc), c("DE", "US"))

# Who the ads were meant for.
t <- rbind(row("1", "gender", "Women", .8), row("1", "gender", "All", .2), row("2", "gender", "Men", .5), row("3", "gender", "All", 1),
           row("1", "age", "18", 1), row("1", "age", "30", .9), row("1", "age", "31", .1), row("2", "age", "45", 1), row("2", "age", "65+", 1), row("3", "age", "18", 1), row("3", "age", "65+", 1),
           row("1", "detailed", "Cats", .5), row("2", "detailed", "cats (animals)", .1), row("2", "detailed", "Dogs", .9), row("3", "detailed", "Rare", 1), row("4", "detailed", "Cats", 1, "TRUE"),
           row("1", "custom_audience", "all", .3, "TRUE", "HAS_CA_EXCLUSION"))
place <- function(id, kind, value, pct, out = "FALSE") cbind(row(id, "location", value, pct, out), location_type = kind)
t$location_type <- NA
t <- rbind(t, place("1", "zips", "10001", .1), place("1", "zips", "10002", .1), place("1", "countries", "US", 1), place("2", "TOWN", "Springfield", 1), place("2", "regions", "Ohio", .2, "TRUE"),
           place("3", "regions", "Ohio", 1), place("4", "countries", "US", 1))
f <- file.path(dir, "US.parquet"); arrow::write_parquet(t, f)
t <- read_targeting(c(US = f), data.table(cc = "US", pid = as.character(1:5), id = 0:4, usd = c(300, 100, 50, 100, 5)), least = 2)
g <- t$groups[order(id)]
same(g$s, c(1L, 2L, 0L, 3L)); same(g$l, c(3L, 2L, 1L, 0L)); same(g$o, c(1L, 2L, 0L, 9L)); same(g$x, c(1L, 2L, 0L, 0L))
same(t$cloud, "Cats"); same(g$h, c(0L, 0L, -1L, -1L)); same(t$zips, list(id = 0L, n = 2L))

# Lifelong reports: rows of one page are added up, small amounts stay small, old bolivars stay unknown.
life <- function(cc, col, id, amount, end = "2026-12-18") { f <- report(cc, col, id, amount, end = end); f }
lf <- c(life("US", "amount_spent_usd", c("1", "1", "2", "3"), c("900000", "200000", "\u2264100", "5000")), life("DE", "amount_spent_eur", c("1", "8"), c("200", "\u2264100"), end = "2026-11-30"),
        life("VE", "amount_spent_vef", "9", "5000000"))
l <- read_lifelong(lf, "2026-12-19")
same(l[order(cc, pid)]$usd, c(400, 0, 1100000, 0, 5000, NA)); same(l[order(cc, pid)]$small, c(FALSE, TRUE, FALSE, TRUE, FALSE, FALSE))
known <- data.table(cc = c("US", "US", "VE", "FR"), pid = c("2", "1", "9", "1"), name = "x", id = 0:3)
same(pack_life(known, l), c(0, 1100000, -1, -1))
z <- life_summary(l, known)
same(z$world$n, 5); same(z$world$u, 1105400)                 # page 1 advertises in two countries and counts once
same(z$world$bins$n, c(2, 0, 1, 0, 0, 1)); same(z$world$bins$u, c(0, 0, 5000, 0, 0, 1100400))   # Venezuela is in no bin
same(z$countries$DE$n, 2); same(z$countries$DE$u, 400); same(z$countries$DE$end, "2026-11-30")
same(z$world$top$u[1], 1100400); same(unlist(z$world$top$ids[[1]]), c(1, 3)); stopifnot(length(z$world$top$ids[[2]]) == 0)
same(z$countries$US$top$u, c(1100000, 5000))

# Sample ads: the newest one of each page, without anything that identifies a person.
ads <- data.frame(page_id = c("1", "1", "2", "3", "4"), tstamp = c("2025-05-01", "2026-12-01", "2025-05-01", "2025-05-01", "2025-05-01"), startDate = c("1600498800", "1664694000", "1600066800", "null", "1598079600"),
  snapshot_cta_type = c("SHOP_NOW", "WHATSAPP_MESSAGE", "null", NA, "DONATE_NOW"), snapshot_display_format = c("image", "video", "multi_images", NA, "dco"),
  publisherPlatform = c("facebook", '[["facebook","instagram"]]', "instagram", NA, 'c("facebook", "messenger")'), fevInfo_phone = "secret")
f <- file.path(dir, "BR.parquet"); arrow::write_parquet(ads, f)
a <- read_ads(f)
same(a$n, 3); same(a$button, c(1, 0, 0, 0, 1, 0, 0, 0, 1, 0)); same(a$format, c(1, 1, 0, 1, 0, 0)); same(a$app, c(1, 1, 1)); same(a$years, c(`2020` = 2, `2022` = 1))
stopifnot(!grepl("secret", toJSON(a)))

# What is on the shelves, per kind of file.
sh <- shelves(data.frame(dataset = c("reports", "reports", "targeting"), window = c("lifelong", "lifelong", "last_7_days"), dated_asset_count = c(3, 4, 5)))
same(sh[["reports lifelong"]], 7); same(sh[["targeting last_7_days"]], 5)

cat("All tests passed\n")
