# Run from the repository root: Rscript tests/test_world_data.R
# Everything here works on small made-up files; nothing is downloaded.
source("scripts/build_world_data.R")
same <- function(a, b) stopifnot(isTRUE(all.equal(a, b, check.attributes = FALSE)))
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
cat("All tests passed\n")
