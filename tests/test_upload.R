# Run from the repository root: Rscript -e 'testthat::test_file("tests/test_upload.R")'
# Uses an in-memory stand-in for GitHub; nothing is sent over the network.
library(testthat)

repo_file <- function(name) normalizePath(file.path(if (file.exists("utils.R")) "." else "..", name))

# utils.R loads code from the internet, so take only the functions under test.
load_functions <- function(names, env) {
  for (e in parse(repo_file("utils.R"), keep.source = FALSE)) {
    if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]])[1] %in% names) {
      eval(e, env)
    }
  }
  env
}

fake_response <- function(status, body) {
  structure(
    list(
      status_code = as.integer(status),
      headers = structure(list(`content-type` = "application/json"), class = c("insensitive", "list")),
      content = charToRaw(as.character(jsonlite::toJSON(body, auto_unbox = TRUE)))
    ),
    class = "response"
  )
}

# `on_delete` / `on_post` get the call number and return "ok", "fail" (nothing
# happened), "fail_but_done" (error reported, change made), "no_connection" or
# "odd_422" (a 422 whose error list has no codes).
with_github <- function(code, existing = "old", on_delete = function(n) "ok", on_post = function(n) "ok") {
  gh_state <- new.env()
  gh_state$assets <- list()
  gh_state$next_id <- 100
  gh_state$deletes <- 0
  gh_state$posts <- 0
  put <- function(name, content) {
    gh_state$next_id <- gh_state$next_id + 1
    gh_state$assets[[length(gh_state$assets) + 1]] <- list(name = name, id = gh_state$next_id, content = content)
  }
  if (!is.null(existing)) put("2026-12-20.parquet", existing)

  fake_gh <- function(endpoint, ..., .token = NULL, .params = list()) {
    args <- list(...)
    if (startsWith(endpoint, "DELETE")) {
      gh_state$deletes <- gh_state$deletes + 1
      what <- on_delete(gh_state$deletes)
      keep <- vapply(gh_state$assets, function(a) as.character(a$id) != as.character(args$id), logical(1))
      if (what != "fail") {
        if (all(keep)) stop("GitHub API error (404): Not Found")
        gh_state$assets <- gh_state$assets[keep]
      }
      if (what != "ok") stop("GitHub API error (502): Server Error")
      return(invisible(list()))
    }
    if (grepl("/assets$", endpoint)) {
      return(if (.params$page == 1) gh_state$assets else list())
    }
    if (grepl("/releases/tags/", endpoint)) {
      return(list(id = 1, upload_url = "https://uploads.test/assets{?name,label}", assets = gh_state$assets))
    }
    stop("unexpected endpoint ", endpoint)
  }

  fake_post <- function(url, query, config, body) {
    gh_state$posts <- gh_state$posts + 1
    what <- on_post(gh_state$posts)
    if (what == "no_connection") stop("Connection reset by peer")
    if (what == "odd_422") return(fake_response(422, list(errors = list("Validation failed"))))
    if (what == "fail") return(fake_response(502, list(message = "Server Error")))
    if (query$name %in% vapply(gh_state$assets, `[[`, "", "name")) {
      return(fake_response(422, list(errors = list(list(code = "already_exists")))))
    }
    put(query$name, readLines(body$path))
    if (what == "fail_but_done") return(fake_response(502, list(message = "Server Error")))
    fake_response(201, list(state = "uploaded"))
  }

  local_mocked_bindings(gh = fake_gh, .package = "gh")
  local_mocked_bindings(POST = fake_post, .package = "httr")
  env <- new.env(parent = globalenv())
  env$Sys.sleep <- function(time) NULL
  load_functions(c("get_all_assets", "ensure_release", "ensure_and_upload_release_asset"), env)

  file <- file.path(withr::local_tempdir(), "2026-12-20.parquet")
  writeLines("new", file)
  upload <- function(...) {
    suppressMessages(utils::capture.output(
      out <- env$ensure_and_upload_release_asset(file, tag = "MW-last_30_days-2026", .token = "x", ...)
    ))
    out
  }
  stored <- function() vapply(gh_state$assets, `[[`, "", "content")
  code(upload, stored)
}

test_that("a file that does not exist yet is uploaded", {
  with_github(existing = NULL, function(upload, stored) {
    expect_equal(httr::status_code(upload()), 201)
    expect_equal(stored(), "new")
  })
})

test_that("an existing file is replaced", {
  with_github(function(upload, stored) {
    upload()
    expect_equal(stored(), "new")
  })
})

test_that("overwrite = FALSE leaves the existing file alone", {
  with_github(function(upload, stored) {
    expect_equal(httr::status_code(upload(overwrite = FALSE)), 422)
    expect_equal(stored(), "old")
  })
})

test_that("the file survives a delete that reports 502 but went through", {
  with_github(on_delete = function(n) "fail_but_done", function(upload, stored) {
    try(upload(), silent = TRUE)
    expect_equal(stored(), "new")
  })
})

test_that("a delete that really failed is tried again", {
  with_github(on_delete = function(n) if (n == 1) "fail" else "ok", function(upload, stored) {
    try(upload(), silent = TRUE)
    expect_equal(stored(), "new")
  })
})

test_that("the file survives a failed upload after the delete", {
  for (problem in c("fail", "no_connection", "fail_but_done", "odd_422")) {
    with_github(on_post = function(n) if (n == 2) problem else "ok", function(upload, stored) {
      try(upload(), silent = TRUE)
      expect_equal(stored(), "new", info = problem)
    })
  }
})

test_that("the old file is kept when there is no upload attempt left to replace it", {
  with_github(on_delete = function(n) "fail", function(upload, stored) {
    expect_error(upload(), "delete")
    expect_equal(stored(), "old")
  })
  # Whichever attempt first gets through to GitHub, a file must be left.
  for (first_ok in 2:12) {
    with_github(on_post = function(n) if (n < first_ok) "no_connection" else "ok", function(upload, stored) {
      try(upload(), silent = TRUE)
      expect_length(stored(), 1)
    })
  }
})

test_that("an upload that never works is an error", {
  with_github(on_post = function(n) if (n == 1) "ok" else "fail", function(upload, stored) {
    expect_error(upload(), "502")
  })
  with_github(on_post = function(n) "no_connection", function(upload, stored) {
    expect_error(upload(), "Connection reset")
  })
})

# Runs a scraper script from `from` (a variable assigned just before the upload)
# to its end, in its own R process, and returns the exit status.
run_script_end <- function(script, from, setup, upload) {
  exprs <- as.list(parse(repo_file(script), keep.source = FALSE))
  is_try <- vapply(exprs, function(e) is.call(e) && identical(e[[1]], as.name("try")), logical(1))
  main <- which(is_try)[1]
  body <- as.list(exprs[[main]][[2]])[-1]
  start <- which(vapply(body, function(e) {
    is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name(from))
  }, logical(1)))
  stopifnot(length(start) == 1)
  exprs[[main]][[2]] <- as.call(c(as.name("{"), body[start:length(body)]))

  dir <- withr::local_tempdir()
  stub <- bquote(ensure_and_upload_release_asset <- function(...) .(upload))
  file <- file.path(dir, "run.R")
  writeLines(unlist(lapply(c(list(quote(suppressPackageStartupMessages(library(dplyr))), stub), setup,
                             exprs[main:length(exprs)]), deparse)), file)
  withr::local_dir(dir)
  withr::local_envvar(TELEGRAM_BOT_ID = "", TELEGRAM_GROUP_ID = "")
  out <- suppressWarnings(system2("Rscript", c("--vanilla", "run.R"), stdout = TRUE, stderr = TRUE))
  if (!any(grepl("VERY END", out))) stop("script did not reach its end:\n", paste(out, collapse = "\n"))
  status <- attr(out, "status")
  if (is.null(status)) 0L else status
}

upload_fails <- quote(stop("GitHub upload failed"))
upload_works <- quote(structure(list(status_code = 201L), class = "response"))

run_targeting <- function(upload, unchanged = FALSE) {
  setup <- list(
    quote(the_cntry <- "MW"), quote(tf <- "30"),
    quote(new_ds <- "2026-12-20"), quote(current_date <- "current"),
    quote(full_cntry_list <- tibble(iso2c = "MW", country = "Malawi")),
    quote(election_dat <- tibble(page_id = "1")),
    bquote(latest_elex <- tibble(page_id = .(if (unchanged) "1" else "2")))
  )
  run_script_end("get_audiences.R", "the_date", setup, upload)
}

run_info <- function(upload) {
  setup <- list(
    quote(sets <- list(cntry = "MW")),
    quote(info_file <- "MW-page_info.parquet"),
    quote(full_cntry_list <- tibble(iso2c = "MW", country = "Malawi")),
    quote(infodat <- tibble(page_id = "1")), quote(old_info <- tibble(page_id = "2"))
  )
  run_script_end("get_audiences_info.R", "cntry_name", setup, upload)
}

test_that("a lost upload turns the job red", {
  expect_equal(run_targeting(upload_fails), 1)
  expect_equal(run_info(upload_fails), 1)
})

test_that("the job stays green when the upload works or nothing changed", {
  expect_equal(run_targeting(upload_works), 0)
  expect_equal(run_targeting(upload_fails, unchanged = TRUE), 0)
  expect_equal(run_info(upload_works), 0)
})
