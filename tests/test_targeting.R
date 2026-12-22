# Run from the repository root: Rscript -e 'testthat::test_file("tests/test_targeting.R")'
# Meta is replaced by a stand-in; nothing is sent over the network.
library(testthat)
suppressPackageStartupMessages({ library(dplyr); library(purrr) })

repo_file <- function(name) normalizePath(file.path(if (file.exists("utils.R")) "." else "..", name))

# get_audiences.R starts collecting as soon as it is loaded, so take only its scraper function.
load_scraper <- function(env) {
  exprs <- as.list(parse(repo_file("get_audiences.R"), keep.source = FALSE))
  main <- Find(function(e) is.call(e) && identical(e[[1]], as.name("try")), exprs)
  for (e in as.list(main[[2]])[-1]) {
    if (is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("scraper"))) eval(e, env)
  }
  env$scraper
}

# Collects a country with `n` pages, as the script does, and returns the ids that came back.
collect <- function(n) {
  env <- new.env(parent = globalenv())
  env$tf <- "7"
  env$the_cntry <- "PW"
  env$tstamp <- Sys.time()
  env$scrape_dat <- tibble(page_id = as.character(seq_len(n)), page_name = paste("Page", page_id))
  env$get_page_insights <- function(pageid, ...) tibble(page_id = pageid, ds = "2026-12-20")
  scraper <- load_scraper(env)
  withr::local_dir(withr::local_tempdir())   # it saves a file per page
  utils::capture.output(suppressMessages(
    out <- env$scrape_dat %>% split(1:nrow(.)) %>% map_dfr(scraper)
  ))
  as.character(out[["page_id"]])
}

test_that("every page is collected, however few a country has", {
  for (n in c(1, 2, 6, 20, 21, 45, 100)) {
    expect_setequal(collect(n), as.character(seq_len(n)))
  }
})
