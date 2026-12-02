# Get command-line arguments
# tf <- commandArgs(trailingOnly = TRUE)
# rate_limit <<- F
try({
  
  outcome <- commandArgs(trailingOnly = TRUE)
  
  sets <- list()
  tf <- outcome[1]
  sets$cntry <- outcome[2]
  # here::i_am("wtm_mx.Rproj")
  
  print(outcome)
  
  # setwd("template")
  # getwd()
  source("utils.R")
  # ?get_targeting
  # get_targeting("41459763029", timeframe = "LAST_90_DAYS")
  # debugonce(get_targeting)
  
  library(httr)
  library(httr2)
  library(tidyverse)
  library(lubridate)
  library(rvest)
  library(piggyback)
  library(openssl)
  # library(metatargetr)
  
  try({
    
    # Step 3: Decrypt the file and read content
    decrypted_content <- decrypt_file("data/ips-targeting.enc")
    ips_targeting <- str_split(decrypted_content, "\n", simplify = F)
    
    ips_targeting <- unlist(ips_targeting)[-1:-2]
  })
  
  if(!exists("ips_targeting")){
    ips_targeting <- c("o")
  }
  # sets <- jsonlite::fromJSON("settings.json")
  #
  # title_txt <- read_lines("_site/_quarto.yml")
  # title_txt[which(str_detect(title_txt, "title"))[1]] <-  glue::glue('  title: "{sets$dashboard}"')
  # write_lines(title_txt, "_site/_quarto.yml")
  
  
  eu_countries <- c("AT", "BE", "BG", "CY", "CZ", "DE", "DK", "EE", "ES", "FI", 
                    "FR", "GR", "HR", "HU", "IE", "IT", "LT", "LU", "LV", "MT", 
                    "NL", "PL", "PT", "RO", "SE", "SI", "SK", "US", "MX", "NZ", 
                    "CA", "AU")
  
  full_cntry_list <-
    read_rds("https://github.com/favstats/meta_ad_reports/raw/main/cntry_list.rds") %>%
    rename(iso2c = iso2,
           country = cntry) %>%
    sample_n(n()) %>% 
    mutate(iso2c = fct_relevel(iso2c, eu_countries)) %>% 
    arrange(iso2c) 
  # filter(iso2c %in% c("MT", "NP", "AM", "FR", "XK"))
  # slice(1:5)
  
  # full_cntry_list$iso2c %>% dput()
  
  if (Sys.info()[["effective_user"]] %in% c("fabio", "favstats")) {
    ### CHANGE ME WHEN LOCAL!
    tf <- "30"
    sets$cntry <- "HR"
    print(paste0("TF: ", tf))
    print(paste0("cntry: ", sets))
    
  }
  
  targeting <- F

  
  unlink("targeting", recursive = T, force = T)
  unlink("historic", recursive = T, force = T)
  unlink("info", recursive = T, force = T)
  
  tstamp <- Sys.time()
  
  write_lines(lubridate::as_date(tstamp), "tstamp.txt")
  
  country_codes <- c(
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
  
  print("################ WTM DATA ################")
  
  
  # try({
  #   download.file(
  #     paste0(
  #       "https://data-api.whotargets.me/advertisers-export-csv?countries.alpha2=",
  #       str_to_lower(sets$cntry)
  #     ),
  #     destfile = "data/wtm_advertisers.csv"
  #   )
  #   
  #   thedat <- read_csv("data/wtm_advertisers.csv")
  #   
  # })
  
  if (!exists("thedat")) {
    thedat <- tibble(no_data = NULL)
  }
  
  
  if (sets$cntry %in% country_codes & nrow(thedat) != 0) {
    wtm_data <- read_csv("data/wtm_advertisers.csv") %>% #names
      select(page_id = advertisers_platforms.advertiser_platform_ref,
             page_name = name,
             party = entities.short_name)  %>%
      mutate(page_id = as.character(page_id)) %>%
      mutate(sources = "wtm")
    
  } else {
    wtm_data <-  tibble(no_data = T)
  }
  
  polsample <- readRDS("data/polsample.rds")
  
  tep_dat <- polsample %>%
    filter(cntry %in% sets$cntry) %>%
    mutate(sources = "tep") %>%
    rename(party = name_short)
  
  print("################ CHECK LATEST REPORT ################")
  
  
  try({
    latest <- list_sharded_release_assets("favstats/meta_ad_reports2", paste0(sets$cntry, "-last_90_days")) %>%
      filter(str_detect(filename, "\\.rds$")) %>%
      mutate(country = sets$cntry, timeframe = "last_90_days", file_name = filename) %>%
      slice(1)

    if (nrow(latest) > 0) {
      download.file(
        paste0(
          "https://github.com/favstats/meta_ad_reports2/releases/download/",
          latest$release[1],
          "/",
          latest$file_name[1]
        ),
        destfile = "report.rds",
        mode = "wb",
        quiet = TRUE
      )

      last7 <- readRDS("report.rds") %>%
        mutate(sources = "report") %>%
        mutate(party = "unknown")

      file.remove("report.rds")
    }
  })
  
  if (!exists("last7")) {
    last7 <- tibble()
  }
  
  
  all_dat <- #read_csv("nl_advertisers.csv") %>%
    # mutate(page_id = as.character(page_id)) %>%
    # bind_rows(internal_page_ids) %>%
    bind_rows(wtm_data) %>%
    bind_rows(tep_dat) %>%
    bind_rows(last7)

  if (!all(c("page_id", "page_name") %in% names(all_dat)) || nrow(all_dat) == 0) {
    all_dat <- tibble(page_id = character(), page_name = character())
  } else {
    all_dat <- all_dat %>%
      distinct(page_id, .keep_all = T) %>%
      add_count(page_name, sort  = T) %>%
      mutate(remove_em = n >= 2 & str_ends(page_id, "0")) %>%
      filter(!remove_em) %>%
      select(-n,-contains("no_data"))
  }
  
  
  # all_dat %>% filter(str_detect(page_name, "GroenLinks-PvdA"))
  
  saveRDS(all_dat, "data/all_dat.rds")
  
  # all_dat <- readRDS("data/all_dat.rds")
  
  # source("cntry.R")
  
  # all_dat %>% filter(page_id == "492150400807824")
  
  
  
  scraper <- function(.x, time = tf, cntry = "US") {
    if (nrow(.x) == 0) return(tibble(targeting_info = NULL, page_info = NULL))
    
    raw_resp <- get_page_insights(.x$page_id, include_info = "page_info")
    if (is.null(raw_resp)) {
      return(NULL)
    }
    
    fin2 <- raw_resp %>%
      mutate(tstamp = tstamp)
    
    if (nrow(fin2) != 0) {
      if (!dir.exists(glue::glue("info"))) {
        dir.create(glue::glue("info"), recursive = T)
      }
      
      path <- paste0(glue::glue("info/"), .x$page_id, ".rds")
      saveRDS(fin2, file = path)
    } else {
      fin2 <- tibble(internal_id = .x$page_id, no_data = T) %>%
        mutate(tstamp = tstamp)
    }
    
    return(list(page_info = fin2))
  }
  
  scraper <- possibly(scraper, otherwise = NULL, quiet = F)
  
  
  print("################ RETRIEVE PAGE INFO ################")
  old_info <- tibble()
  for (info_tag in c("PageInfo", "MetaPageInfos")) {
    loaded <- tryCatch(
      arrow::read_parquet(glue::glue("https://github.com/favstats/meta_ad_targeting/releases/download/{info_tag}/{sets$cntry}-page_info.parquet")),
      error = function(e) NULL
    )
    if (!is.null(loaded) && nrow(loaded) > 0) {
      old_info <- loaded
      break
    }
  }

  benny <- list()
  try({
    current_date <- lubridate::today()
    existing_page_ids <- if (nrow(old_info) > 0 && all(c("tstamp", "page_id") %in% names(old_info))) {
      old_info %>%
        filter(lubridate::as_date(tstamp) == current_date) %>%
        pull(page_id)
    } else {
      character(0)
    }
    
    pages_to_retrieve <- all_dat %>%
      filter(!page_id %in% existing_page_ids)
    
    if (nrow(pages_to_retrieve) == 0) {
      message("No new pages to retrieve for the current day.")
    } else {
      benny <- pages_to_retrieve %>%
        arrange(page_id) %>%
        split(1:nrow(.)) %>%
        map_progress(scraper)
    }
  })

  the_tag <- paste0(sets$cntry, "-", "last_", tf, "_days")

  infodat <- benny %>% map_dfr(~pluck(.x, "page_info")) %>% as_tibble()

  try({
    infodat <- infodat %>%
      bind_rows(old_info) %>%
      distinct(page_name, about, likes, .keep_all = T) %>%
      drop_na(page_id)
  })

  info_file <- paste0(sets$cntry, "-page_info", ".parquet")
  arrow::write_parquet(infodat, info_file)

  cntry_name <- full_cntry_list %>%
    filter(iso2c == sets$cntry) %>%
    pull(country)

  if (nrow(infodat) != 0) {
    if (!(identical(old_info, infodat))) {
      print("################ UPLOAD INFO FILE ################")

      ensure_and_upload_release_asset(
        file_path = info_file,
        repo = "favstats/meta_ad_targeting",
        tag = "PageInfo",
        body = "Page Info dataset",
        overwrite = TRUE
      )

      print(paste0("################ UPLOADED INFO FILE ################: ", sets$cntry))
    } else {
      print("Info File is identical, will not be uploaded")
    }
  }

  rm(old_info)
  gc()
  suppressWarnings(file.remove(info_file))
  
  
  ### END FOR LOOP
  # }
  # # .[1:7] %>%
  # walk_progress( ~ {
  #
  #
  # })
  
  # unzip("report/TN/2023-11-28.zip", exdir = "extracted", overwrite = T)
  
  # unzip(dir(paste0("report/",cntry_str), full.names = T, recursive = T), exdir = "extracted")
  
  
  
  unlink("targeting", recursive = T, force = T)
  unlink("historic", recursive = T, force = T)
  unlink("info", recursive = T, force = T)
  
  print("################ FIN ################")
  
  # }
  
  # unlink("node_modules", recursive = T, force = T)
  # unlink("out", recursive = T, force = T)
  
  
})


print("################ VERY END ################")

# arrow::read_parquet("https://github.com/favstats/meta_ad_targeting/releases/download/PageInfo/DK-page_info.parquet")
# 
# arrow::read_parquet("https://github.com/favstats/meta_ad_targeting/releases/download/PageInfo/FI-page_info.parquet") %>% View()
