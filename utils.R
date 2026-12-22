source("release_assets.R")

calc_targeting <- function(only_tags, exclude = NULL) {
  
  if(sets$cntry=="TW"){
    age_limit <- 46
  } else {
    age_limit <- 48
  }
  
  # only_tags <- election_dat30 %>%
  # mutate(total_spend = total_spend_formatted) %>%
  #   filter(main_currency == the_currency)
  # only_tags <- election_dat30  %>%
  #   # left_join(all_dat) %>%
  #   # rename(internal_id = page_id) %>%
  #   filter(party != "And")  %>%
  #   filter(is.na(no_data)) %>%
  #   mutate(party = ifelse(party %in% c("GroenLinks", "PvdA"), "GroenLinks-PvdA", party)) %>%
  #   mutate(total_spend = total_spend_formatted) %>%
  #   filter(is.na(no_data)) %>%
  #   filter(page_name == "Partij voor de Dieren Gemeente Groningen")
  # filter(party == "Volt Nederland")
  
  total_sppppeen <- only_tags %>%
    distinct(internal_id, .keep_all = T)  %>%
    # mutate(total_spend = readr::parse_number(total_spend_formatted)) %>%
    mutate(total_spend = ifelse(total_spend == 100, 50, total_spend)) %>%
    select(internal_id, total_spend, total_num_ads) %>%
    arrange(desc(total_spend)) %>%
    summarize(total_spend = sum(total_spend),
              num_ads = sum(total_num_ads))
  
  if(!is.null(exclude)){
    if(exclude){
      only_tags <- only_tags %>% filter(is_exclusion)
    } else if(!exclude){
      only_tags <- only_tags %>% filter(!is_exclusion)      
    }
  }
  
  
  howmuchisinterest <- only_tags %>%
    filter(type == "detailed") %>%
    group_by(internal_id) %>%
    filter(total_spend_pct == max(total_spend_pct)) %>%
    slice(1) %>%
    ungroup() %>%
    # mutate(total_spend = readr::parse_number(total_spend_formatted)) %>%
    mutate(total_spend = ifelse(total_spend == 100, 50, total_spend)) %>%
    mutate(spend_per = total_spend * total_spend_pct) %>%
    select(internal_id, spend_per, num_ads) %>%
    arrange(desc(spend_per)) %>%
    summarize(spend_per = sum(spend_per),
              ads_per = sum(num_ads)) %>%
    mutate(target = "interest")
  
  howmuchislocation <- only_tags %>%
    filter(type == "location") %>%
    group_by(internal_id, location_type) %>%
    filter(total_spend_pct == max(total_spend_pct)) %>%
    slice(1) %>%
    ungroup() %>%
    # mutate(total_spend = readr::parse_number(total_spend_formatted)) %>%
    mutate(total_spend = ifelse(total_spend == 100, 50, total_spend)) %>%
    mutate(spend_per = total_spend * total_spend_pct) %>%
    select(internal_id, spend_per, location_type, num_ads) %>%
    arrange(desc(spend_per)) %>%
    group_by(location_type) %>%
    summarize(spend_per = sum(spend_per),
              ads_per = sum(num_ads)) %>%
    rename(target = location_type)
  
  # only_tags <- only_tags %>% filter(party == "Volt Nederland")
  howmuchisage <- only_tags %>%
    filter(type == "age") %>%
    filter(total_spend_pct != 0) %>%
    group_by(internal_id) %>%
    mutate(n_ages = n()) %>% #count(n_ages, sort = T)
    ungroup() %>%
    mutate(spending_age = sum(total_spend_pct)) 
  
  if(nrow(howmuchisage)==0){
    howmuchisage <- tibble(spend_per = 0, ads_per = 0,  target = "age")
  } else if(howmuchisage %>% slice(1) %>% pull(spending_age) >= age_limit){
    howmuchisage <- tibble(spend_per = 0, ads_per = 0,  target = "age")
  } else if (nrow(howmuchisage)<age_limit) {
    
    howmuchisage <- howmuchisage %>% mutate(spend_per = total_spend, ads_per = total_num_ads, target = "age") %>% select(spend_per, target, ads_per) %>% slice(1)
    
    
    
    ## TODO: BUT WHYYYYY?
  } else if (!all(howmuchisage$total_spend_pct==1)){
    howmuchisage <- howmuchisage %>% 
      # filter(n_ages <= 47) %>%
      group_by(internal_id) %>%
      filter(total_spend_pct == min(total_spend_pct)) %>%
      slice(1) %>%
      ungroup() %>%
      # mutate(total_spend = readr::parse_number(total_spend_formatted)) %>%
      mutate(total_spend = ifelse(total_spend == 100, 50, total_spend)) %>%
      mutate(spend_per = total_spend * (1-total_spend_pct)) %>%
      select(internal_id, spend_per, num_ads) %>%
      summarize(spend_per = sum(spend_per),
                ads_per = sum(num_ads)) %>%
      mutate(ads_per = total_sppppeen$num_ads-ads_per) %>% 
      mutate(target = "age")
  } else if (all(howmuchisage$total_spend_pct==1)){
    
    howmuchisage <- howmuchisage %>% mutate(spend_per = total_spend, ads_per = total_num_ads, target = "age") %>% select(spend_per, target, ads_per) %>% slice(1)
    
  } else {
    
    howmuchisage <- tibble(spend_per = 0, ads_per = 0, target = "age")
    
  }
  
  
  
  
  
  # howmuchisgender <- only_tags %>%
  #     filter(type == "gender") %>%
  #     filter(total_spend_pct != 0) %>%
  #     filter(value != "All") %>%
  #     # group_by(internal_id) %>%
  #     # summarize()
  #     # # filter(total_spend_pct == max(total_spend_pct)) %>%
  #     # slice(1) %>%
  #     # ungroup() %>%
  #     # mutate(total_spend = readr::parse_number(total_spend_formatted)) %>%
  #     mutate(total_spend = ifelse(total_spend == 100, 50, total_spend)) %>%
  #     mutate(spend_per = total_spend * total_spend_pct) %>%
  #     select(internal_id, spend_per) %>%
  #     summarize(spend_per = sum(spend_per))  %>%
  #     mutate(target = "gender")
  
  howmuchisgender <- only_tags %>%
    filter(type == "gender") %>%
    filter(value != "All") %>%
    group_by(internal_id, value) %>%
    filter(total_spend_pct == max(total_spend_pct)) %>%
    slice(1) %>%
    ungroup() %>%
    # mutate(total_spend = readr::parse_number(total_spend_formatted)) %>%
    mutate(total_spend = ifelse(total_spend == 100, 50, total_spend)) %>%
    mutate(spend_per = total_spend * total_spend_pct) %>%
    select(internal_id, spend_per, value, num_ads) %>%
    arrange(desc(spend_per)) %>%
    group_by(value) %>%
    summarize(spend_per = sum(spend_per),
              ads_per = sum(num_ads)) %>%
    ungroup() %>% 
    mutate(target = paste0("Gender: ", value)) %>% 
    select(-value)
  
  howmuchcustom <- only_tags %>%
    filter(type == "custom_audience") %>%
    filter(total_spend_pct != 0) %>%
    # filter(value != "All") %>%
    group_by(internal_id) %>%
    filter(total_spend_pct == max(total_spend_pct)) %>%
    slice(1) %>%
    ungroup() %>%
    # mutate(total_spend = readr::parse_number(total_spend_formatted)) %>%
    mutate(total_spend = ifelse(total_spend == 100, 50, total_spend)) %>%
    mutate(spend_per = total_spend * total_spend_pct) %>%
    select(internal_id, spend_per, num_ads) %>%
    summarize(spend_per = sum(spend_per),
              ads_per = sum(num_ads)) %>%
    mutate(target = "custom_audience")
  
  
  howmuchlookalike <- only_tags %>%
    filter(type == "lookalike_audience") %>%
    filter(total_spend_pct != 0) %>%
    # filter(value != "All") %>%
    group_by(internal_id) %>%
    filter(total_spend_pct == max(total_spend_pct)) %>%
    slice(1) %>%
    ungroup() %>%
    # mutate(total_spend = readr::parse_number(total_spend_formatted)) %>%
    mutate(total_spend = ifelse(total_spend == 100, 50, total_spend)) %>%
    mutate(spend_per = total_spend * total_spend_pct) %>%
    select(internal_id, spend_per, num_ads) %>%
    summarize(spend_per = sum(spend_per),
              ads_per = sum(num_ads)) %>%    
    mutate(target = "lookalike_audience")
  
  howmuchlanguage <- only_tags %>%
    filter(type == "language") %>%
    filter(total_spend_pct != 0) %>%
    drop_na(value) %>%
    # filter(value != "All") %>%
    group_by(internal_id) %>%
    filter(total_spend_pct == max(total_spend_pct)) %>%
    slice(1) %>%
    ungroup() %>%
    # mutate(total_spend = readr::parse_number(total_spend_formatted)) %>%
    mutate(total_spend = ifelse(total_spend == 100, 50, total_spend)) %>%
    mutate(spend_per = total_spend * total_spend_pct) %>%
    select(internal_id, spend_per, num_ads) %>%
    summarize(spend_per = sum(spend_per),
              ads_per = sum(num_ads)) %>%
    mutate(target = "language")
  
  targeting_on_each <- howmuchisinterest %>%
    bind_rows(howmuchislocation) %>%
    bind_rows(howmuchisage) %>%
    bind_rows(howmuchisgender) %>%
    bind_rows(howmuchcustom) %>%
    bind_rows(howmuchlookalike) %>%
    bind_rows(howmuchlanguage) %>%
    mutate(total = total_sppppeen$total_spend) %>%
    mutate(total_ads = total_sppppeen$num_ads) %>%
    mutate(perc = spend_per/total*100) %>%
    mutate(perc_ads = ads_per/total_ads*100) %>%
    arrange(desc(perc))
  
  return(targeting_on_each)
}

relationshipstuff <- "Widowed|Recently moved|Away|[r|R]elationship|Parents|Partner|Separated|Divorced|Single|Complicated|Married|Engaged|Newlywed|Civil Union|Unspecified|Newly engaged"


add_ribbons <- function(x, adv, col) {
  x %>%
    tab_options(table.width = pct(100)) %>%
    tab_style(
      style = cell_borders(
        sides = c("left"),
        color = col,
        weight = px(18.5),
        style = "solid"
      ),
      locations = cells_body(
        columns = `Number of Advertisers`,
        rows = adv
      ))
}




get_targeting <- function(id, timeframe = "LAST_30_DAYS") {
  
  url <- "https://www.facebook.com/api/graphql/"
  
  heads_up <- httr::add_headers(`User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64; rv:93.0) Gecko/20100101 Firefox/93.0",
                                Accept = "*/*",
                                `Accept-Language` = 'en-GB,en;q=0.5',
                                `X-FB-Friendly-Name` = "AdLibraryPageAudienceTabQuery",
                                `X-FB-LSD`= "AVrNiQCSUnA",
                                `Alt-Used`= "www.facebook.com",
                                `Sec-Fetch-Dest`= "empty",
                                `Sec-Fetch-Mode`= "cors",
                                `Sec-Fetch-Site`= "same-origin",
                                # `Accept-Encoding` = "gzip, deflate, br",
                                `Content-Type` = "application/x-www-form-urlencoded",
                                Connection = "keep-alive"
  )
  
  
  if(timeframe == "LAST_30_DAYS"){
    
    # audienceTimeframe <- "%7B%22audienceTimeframe%22%3A%22LAST_30_DAYS%22%2C%22"
    da_body <- glue::glue("av=0&__user=0&__a=1&__dyn=7xeUmxa3-Q8zo5ObwKBWobVo9E4a2i5U4e1FxebzEdF8ixy7EiwvoWdwJwCwAwgU2lxS6Ehwem0nCqbwgE3awbG78b87C1xwEwgolzUO0n2US2G3i1ywa-2l0Fwwwi831wnFokwyx2cw8WfK6E5i3e4U3mxOu2S2W2K7o725U4q0HUkyE9E11EbodEGdw46wbLwiU8U6C2-&__csr=&__req=m&__hs=19237.BP%3ADEFAULT.2.0.0.0.0&dpr=1&__ccg=EXCELLENT&__rev=1006139712&__s=ll61s1%3Axn89ey%3Admpplc&__hsi=7138774996758193009&__comet_req=0&lsd=AVrNiQCSYrc&jazoest=2981&__spin_r=1006139712&__spin_b=trunk&__spin_t=1662125577&__jssesw=1&fb_api_caller_class=RelayModern&fb_api_req_friendly_name=AdLibraryPageAudienceTabQuery&variables=%7B%22audienceTimeframe%22%3A%22LAST_30_DAYS%22%2C%22viewAllPageID%22%3A%22{id}%22%7D&server_timestamps=true&doc_id=4756112137823411") %>% as.character()
    
  } else if (timeframe == "LAST_7_DAYS"){
    
    # audienceTimeframe <- "%7B%22"
    da_body <- glue::glue("av=0&__user=0&__a=1&__dyn=7xeUmxa3-Q8zo5ObwKBWobVo9E4a2i5U4e1FxebzEdF8aUuxa1ZzES2S2q2i13w9m7oqx60Vo1upEK12wcG0KEswIwuo662y11xmfz81sbzoaEd86a0HU9k2C2218wc61uBxi2a48O0zE-Uqwl8cUjwdq79UbobEaUtws8nwhE2LxiawCw46wJwSyES0gq0K-1bwzwqobU&__csr=&__req=f&__hs=19245.BP%3ADEFAULT.2.0.0.0.0&dpr=1&__ccg=EXCELLENT&__rev=1006179750&__s=njkc5w%3A6o847a%3A9gcoa8&__hsi=7141736891942848978&__comet_req=0&lsd=AVrbeuAiHJg&jazoest=21000&__spin_r=1006179750&__spin_b=trunk&__spin_t=1662815197&__jssesw=1&fb_api_caller_class=RelayModern&fb_api_req_friendly_name=AdLibraryPageAudienceTabQuery&variables=%7B%22audienceTimeframe%22%3A%22LAST_7_DAYS%22%2C%22viewAllPageID%22%3A%22{id}%22%7D&server_timestamps=true&doc_id=4756112137823411") %>% as.character()
    
  } else if (timeframe == "LAST_90_DAYS"){
    
    da_body <- glue::glue("av=0&__user=0&__a=1&__dyn=7xeUmxa3-Q8zo5ObwKBWobVo9E4a2i5U4e1FxebzEdF8aUuxa1ZzES2S2q2i13w9m7oqx60Vo1upEK12wcG0KEswIwuo662y11xmfz81sbzoaEd86a0HU9k2C2218wc61uBxi2a48O3u1mzXxG1kwPxe3C0D8sDwJwKwHxS1Mxu16wa-58G2q0gq2S3qazo11E2XU4K2e1FwLw8O2i&__csr=&__req=h&__hs=19301.BP%3ADEFAULT.2.0.0.0.0&dpr=1&__ccg=EXCELLENT&__rev=1006553893&__s=20shv5%3A62a2bj%3A6goj90&__hsi=7162612241770415577&__comet_req=0&lsd=AVohzhTn68E&jazoest=2965&__spin_r=1006553893&__spin_b=trunk&__spin_t=1667675618&__jssesw=1&fb_api_caller_class=RelayModern&fb_api_req_friendly_name=AdLibraryPageAudienceTabQuery&variables=%7B%22audienceTimeframe%22%3A%22LAST_90_DAYS%22%2C%22viewAllPageID%22%3A%22{id}%22%7D&server_timestamps=true&doc_id=4756112137823411") %>% as.character()
    
    url <- "https://www.facebook.com/api/graphql/"
    
    heads_up <- httr::add_headers(`User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64; rv:93.0) Gecko/20100101 Firefox/93.0",
                                  Accept = "*/*",
                                  `Accept-Language` = 'en-US,en;q=0.5',
                                  `X-FB-Friendly-Name` = "AdLibraryPageAudienceTabQuery",
                                  `X-FB-LSD`= "AVrNiQCSUnA",
                                  `Alt-Used`= "www.facebook.com",
                                  `Sec-Fetch-Dest`= "empty",
                                  `Sec-Fetch-Mode`= "cors",
                                  `Sec-Fetch-Site`= "same-origin",
                                  # `Accept-Encoding` = "gzip, deflate, br",
                                  `Content-Type` = "application/x-www-form-urlencoded",
                                  Connection = "keep-alive"
    )
    
  }
  
  
  
  
  
  posted = httr::POST(url, heads_up, body = da_body)
  
  contentwise <- httr::content(posted)
  
  rate_limit <<- str_detect(as.character(contentwise), "Rate limit exceeded")
  if(rate_limit){
    stop(as.character(contentwise))
  }
  
  
  
  out_raw <- contentwise %>%
    rvest::html_nodes("body") %>%
    rvest::html_nodes("p") %>%
    as.character() %>% str_remove_all("</p>|<p>") %>%
    jsonlite::fromJSON()  %>%
    purrr::pluck("data") %>%
    purrr::pluck("page") %>%
    purrr::pluck("ad_library_page_targeting_insight")
  
  
  summary_dat <- out_raw %>%
    purrr::pluck("ad_library_page_targeting_summary") %>%
    dplyr::bind_rows()
  
  if(nrow(summary_dat) > 1){
    
    summary_dat <- summary_dat %>%
      dplyr::slice(which(summary_dat$detailed_spend$currency == summary_dat$main_currency)) %>%
      dplyr::select(-detailed_spend)
    
  }
  
  targeting_details_raw <- out_raw[!(names(out_raw) %in% c("ad_library_page_targeting_summary", "ad_library_page_has_siep_ads"))]
  
  # names(targeting_details_raw)
  
  res <- targeting_details_raw %>%
    purrr::discard(purrr::is_empty) %>%
    purrr::imap_dfr(~{.x %>% dplyr::mutate(type = .y %>% stringr::str_remove("ad_library_page_targeting_"))}) %>%
    dplyr::bind_cols(summary_dat) %>%
    dplyr::mutate(internal_id = id)
  
  return(res)
  
}

get_targeting <- suppressWarnings(get_targeting)

append_date_suffix <- function(dates){
  dayy <- lubridate::day(dates)
  suff <- case_when(dayy %in% c(11,12,13) ~ "th",
                    dayy %% 10 == 1 ~ 'st',
                    dayy %% 10 == 2 ~ 'nd',
                    dayy %% 10 == 3 ~'rd',
                    TRUE ~ "th")
  paste0(dayy, suff)
}

create_date <- function(x) {
  the_date <- format(x, "%b %d")
  the_date <- ifelse(str_detect(the_date, " 0"),
                     str_remove(the_date, "0"),
                     the_date)
  str_replace(the_date, 
              as.character(lubridate::day(x)), 
              append_date_suffix(x))
}


scale_fill_parties <- function(...){
  ggplot2:::manual_scale(
    'fill', 
    values = setNames(color_dat$colors, color_dat$party), 
    ...
  )
}
scale_color_parties <- function(...){
  ggplot2:::manual_scale(
    'color', 
    values = setNames(color_dat$colors, color_dat$party), 
    ...
  )
}


walk_progress <- function(.x, .f, ...) {
  .f <- purrr::as_mapper(.f, ...)
  pb <- progress::progress_bar$new(
    total = length(.x), 
    format = " (:spin) [:bar] :percent | :current / :total | eta: :eta",
    # format = " downloading [:bar] :percent eta: :eta",
    force = TRUE)
  
  f <- function(...) {
    pb$tick()
    .f(...)
  }
  purrr::walk(.x, f, ...)
}

map_progress <- function(.x, .f, ...) {
  .f <- purrr::as_mapper(.f, ...)
  pb <- progress::progress_bar$new(
    total = length(.x), 
    format = " (:spin) [:bar] :percent | :current / :total | eta: :eta",
    # format = " downloading [:bar] :percent eta: :eta",
    force = TRUE)
  
  f <- function(...) {
    pb$tick()
    .f(...)
  }
  purrr::map(.x, f, ...)
}

map_dfr_progress <- function(.x, .f, ...) {
  .f <- purrr::as_mapper(.f, ...)
  pb <- progress::progress_bar$new(
    total = length(.x), 
    format = glue::glue(" (:spin) [:bar] :percent | :current / :total | eta: :eta"),
    # format = " downloading [:bar] :percent eta: :eta",
    force = TRUE)
  
  f <- function(...) {
    pb$tick()
    .f(...)
  }
  purrr::map_dfr(.x, f, ...)
}

map_chr_progress <- function(.x, .f, ...) {
  .f <- purrr::as_mapper(.f, ...)
  pb <- progress::progress_bar$new(
    total = length(.x), 
    format = " (:spin) [:bar] :percent | :current / :total | eta: :eta",
    # format = " downloading [:bar] :percent eta: :eta",
    force = TRUE)
  
  f <- function(...) {
    pb$tick()
    .f(...)
  }
  purrr::map_chr(.x, f, ...)
}


library(gh)
get_all_assets <- function(owner, repo, release_id, token) {
  page <- 1
  all_assets <- list()
  
  repeat {
    assets <- gh::gh("GET /repos/:owner/:repo/releases/:release_id/assets",
                     owner = owner, repo = repo, release_id = release_id, 
                     .token = token, .params = list(page = page, per_page = 100))
    
    if (length(assets) == 0) {
      break
    }
    
    all_assets <- c(all_assets, assets)
    page <- page + 1
  }
  
  return(all_assets)
}

# Function to delete a release asset by filename
delete_asset_by_filename <- function(owner, repo, release_id, filename, .token  = gh::gh_token()) {
  # Retrieve all assets for the specified release
  

  # Use the function
  assets <- get_all_assets(owner, repo, release_id, .token)
  
  # assets <- gh::gh("GET /repos/:owner/:repo/releases/:release_id/assets",
  #              owner = owner, repo = repo, release_id = release_id, .token = .token)
  # 
  # print(all_assets)
  
  # Find the asset by filename
  asset <- purrr::keep(assets, ~ .x$name == filename)
  
  print(glimpse(asset))
  
  # Check if the asset was found
  if (length(asset) == 1) {
    # Extract the asset ID
    asset_id <- asset[[1]]$id
    
    # Delete the asset
    gh::gh("DELETE /repos/:owner/:repo/releases/assets/:id",
       owner = owner, repo = repo, id = asset_id, .token = .token)
    
    message("Asset deleted successfully.")
  } else {
    stop("Asset not found or multiple assets with the same name exist.")
  }
}

# Example usage
# Note: Replace 'owner', 'repo', 'release_id', 'filename', and '.token' with actual values
# delete_asset_by_filename(owner = "your_username", repo = "your_repo", release_id = "your_release_id", filename = "your_filename", .token = "your_token")

# df <- releases[releases$tag == "DE-last_90_days",]
# 
# assets <- gh::gh("GET /repos/:owner/:repo/releases/:release_id/assets",
#                  owner = "favstats", repo = "meta_ad_targeting", release_id = df$release_id)
# 
# asset <- purrr::keep(assets, ~ .x$name == "2024-03-16.parquet")


ensure_release <- function(repo, tag, body = "Data release", .token = Sys.getenv("GITHUB_PAT", unset = gh::gh_token())) {
  r <- piggyback:::parse_repo(repo)
  release <- tryCatch(
    gh::gh(
      "/repos/:owner/:repo/releases/tags/:tag",
      owner = r[[1]],
      repo = r[[2]],
      tag = tag,
      .token = .token
    ),
    error = function(e) {
      if (!grepl("404", conditionMessage(e), fixed = TRUE)) {
        stop(e)
      }
      NULL
    }
  )

  if (!is.null(release)) {
    return(release)
  }

  message("Creating missing release ", tag, " in ", repo)
  tryCatch(
    gh::gh(
      "POST /repos/:owner/:repo/releases",
      owner = r[[1]],
      repo = r[[2]],
      tag_name = tag,
      name = tag,
      body = body,
      draft = FALSE,
      prerelease = FALSE,
      .token = .token
    ),
    error = function(e) {
      if (grepl("422", conditionMessage(e), fixed = TRUE)) {
        return(
          gh::gh(
            "/repos/:owner/:repo/releases/tags/:tag",
            owner = r[[1]],
            repo = r[[2]],
            tag = tag,
            .token = .token
          )
        )
      }
      stop(e)
    }
  )
}

ensure_and_upload_release_asset <- function(file_path,
                                            repo = "favstats/meta_ad_targeting",
                                            tag,
                                            body = "Data release",
                                            overwrite = TRUE,
                                            .token = Sys.getenv("GITHUB_PAT", unset = gh::gh_token())) {
  if (!file.exists(file_path)) {
    stop("File does not exist: ", file_path)
  }
  if (!nzchar(.token)) {
    .token <- gh::gh_token()
  }

  r <- piggyback:::parse_repo(repo)
  release <- ensure_release(repo = repo, tag = tag, body = body, .token = .token)
  upload_base <- sub("\\{.+$", "", release$upload_url)
  asset_name <- basename(file_path)

  post_asset <- function() {
    httr::POST(
      url = upload_base,
      query = list(name = asset_name),
      httr::add_headers(Authorization = paste("token", .token)),
      body = httr::upload_file(file_path)
    )
  }

  name_is_taken <- function(rsd) {
    if (httr::status_code(rsd) != 422) return(FALSE)
    tryCatch(
      any(vapply(httr::content(rsd)$errors, function(e) identical(e$code, "already_exists"), logical(1))),
      error = function(e) FALSE
    )
  }

  delete_existing <- function(assets) {
    matched <- purrr::keep(assets, ~ identical(.x$name, asset_name))
    if (length(matched) == 0) {
      assets <- get_all_assets(owner = r[[1]], repo = r[[2]], release_id = release$id, token = .token)
      matched <- purrr::keep(assets, ~ identical(.x$name, asset_name))
    }
    if (length(matched) == 0) {
      stop("Could not locate existing asset ID for ", asset_name, " on ", tag)
    }
    gh::gh(
      "DELETE /repos/:owner/:repo/releases/assets/:id",
      owner = r[[1]], repo = r[[2]], id = as.character(matched[[1]]$id), .token = .token
    )
  }

  # GitHub can't replace an asset in place: the old one is deleted first, and from
  # then on this process holds the only copy. So an error must not end the loop
  # early. A delete can even report an error and still go through (HTTP 502), so
  # after every delete the upload is tried again, whatever the delete reported.
  waits <- if (isTRUE(overwrite)) c(0, 2, 4, 8, 16, 32) else numeric(0)
  attempts <- length(waits) + 1

  for (attempt in seq_len(attempts)) {
    problem <- NULL
    rsd <- tryCatch(post_asset(), error = function(e) {
      problem <<- conditionMessage(e)
      NULL
    })

    if (!is.null(rsd)) {
      if (!httr::http_error(rsd)) {
        print(paste0("Status CODE: ", httr::status_code(rsd)))
        return(rsd)
      }
      problem <- sprintf(
        "HTTP %s: %s", httr::status_code(rsd),
        tryCatch(httr::content(rsd, as = "text", encoding = "UTF-8"), error = function(e) "")
      )
      if (name_is_taken(rsd)) {
        if (!isTRUE(overwrite)) {
          message("Asset already exists on ", tag, ": ", asset_name, " — skipping.")
          return(rsd)
        }
        # Never delete on the last attempt: no upload would follow.
        if (attempt < attempts) {
          tryCatch(
            delete_existing(if (attempt == 1) release$assets else list()),
            error = function(e) message("Deleting the old ", asset_name, " reported: ", conditionMessage(e))
          )
        } else {
          problem <- paste("could not delete the old file.", problem)
        }
      }
    }

    if (attempt < attempts) {
      message("Upload attempt ", attempt, " of ", attempts, " for ", asset_name, " on ", tag, ": ", problem)
      Sys.sleep(waits[attempt])
    }
  }

  stop(sprintf("GitHub upload failed for %s on %s after %d attempt(s): %s", asset_name, tag, attempts, problem))
}

pb_upload_file_fr <- function (file, repo, tag, .token = gh::gh_token(), releases = NULL, dir = NULL, skip = FALSE) {
  file_path <- do.call(file.path, compact(list(dir, file)))
  ensure_and_upload_release_asset(
    file_path = file_path,
    repo = repo,
    tag = tag,
    overwrite = !isTRUE(skip),
    .token = .token
  )
}




pb_release_create_fr <- function (repo, tag, commit = NULL, name = tag, 
                                  body = "Data release", draft = FALSE, prerelease = FALSE, releases,
                                  .token = gh::gh_token()) {
  if(is.null(releases)){
    releases <- pb_releases(repo = repo, .token = .token, verbose = FALSE)
  }
  
  if (nrow(releases) > 0 && tag %in% releases$tag) {
    cli::cli_warn("Failed to create release: {.val {tag}} already exists!")
    return(invisible(releases[tag %in% releases$tag, 
    ]))
  }
  r <- piggyback:::parse_repo(repo)
  payload <- compact(list(tag_name = tag, target_commitish = commit, 
                          name = name, body = body, draft = draft, prerelease = prerelease))
  resp <- httr::RETRY(verb = "POST", url = glue::glue("https://api.github.com/repos/{r[[1]]}/{r[[2]]}/releases"), 
                      httr::add_headers(Authorization = paste("token", .token)), 
                      body = jsonlite::toJSON(payload, auto_unbox = TRUE), 
                      terminate_on = c(400, 401, 403, 404, 422))
  if (httr::http_error(resp)) {
    cli::cli_warn(c(`!` = "Failed to create release: HTTP error {.val {httr::status_code(resp)}}.", 
                    "See returned error messages for more details"))
    # httr::content(resp)$errors[[1]]$code=="already_exists"
    return(httr::content(resp))
  }
  piggyback:::.pb_cache_clear()
  release <- httr::content(resp)
  cli::cli_alert_success("Created new release {.val {name}}.")
  return(invisible(release))
}




pb_info_fr <- function(repo = guess_repo(),
                       tag = NULL,
                       .token = gh::gh_token()) {
  
  r <- piggyback:::parse_repo(repo)
  
  # get all releases
  releases <- piggyback::pb_releases(repo = repo, .token = .token, verbose = FALSE)
  
  # if no releases return empty df
  if(nrow(releases) == 0) {
    return(
      data.frame(
        file_name = "",
        size = 0L,
        timestamp = .as_datetime(0),
        tag = "",
        owner = r[[1]],
        repo = r[[2]],
        upload_url = "",
        browser_download_url = "",
        api_download_url = "",
        id = "",
        state = "",
        stringsAsFactors = FALSE
      ))
  }
  
  # if tag is "latest" (and no tag is literally named "latest"), set tag to
  # GitHub's idea of latest release tag
  if(identical(tag, "latest") && !"latest" %in% releases$tag_name) {
    tag <- releases$tag_name[releases$latest]
  }
  
  # if tag is present, filter the releases to search to just the tags requested
  if(!is.null(tag)) releases <- releases[releases$tag_name %in% tag,]
  
  # get release assets and metadata for each release
  info <- piggyback:::get_release_assets(releases = releases, r = r, .token = .token)  %>% 
    bind_rows(releases %>% 
                select(tag = release_name,
                       id = release_id,
                       upload_url)) %>% 
    distinct(tag, id, upload_url, .keep_all = T)
  
  return(info)
}


# Define a function to perform the operation
get_full_release <- function() {
  # tryCatch({
    # Your original operation
    full_repos <- pb_info_fr("favstats/meta_ad_targeting") %>% as_tibble()
    
    return(full_repos)  # return the result
  # }, error = function(e) {
  #   # Print the error message
  #   print(paste("Error occurred: ", e$message))
  #   
  #   # Wait for an hour (3600 seconds)
  #   # print("Waiting for 1 hour before retrying...")
  #   # Sys.sleep(3600)
  #   
  #   # Retry the operation
  #   return(get_full_release())
  # })
}



source("https://raw.githubusercontent.com/favstats/appendornot/master/R/save.R")

# Function to generate and save an encryption key to the environment
generate_and_store_key <- function() {
  key <- openssl::rand_bytes(32) # Generate a 32-byte encryption key
  Sys.setenv("ENCRYPTION_KEY" = base64_enc(key)) # Save as base64 to environment
}

# Function to encrypt a file
encrypt_file <- function(input_file, output_file) {
  print("check key")
  key <- base64_dec(Sys.getenv("ENCRYPTION_KEY")) # Retrieve the encryption key securely
  print("key checked")
  data <- read_lines(input_file) %>% paste(collapse = "\n") # Read file content
  encrypted_data <- aes_cbc_encrypt(charToRaw(data), key) # Encrypt the data
  writeBin(as.raw(encrypted_data), output_file) # Ensure encrypted data is written as raw binary
  message("File encrypted and saved to: ", output_file)
}
# Function to decrypt a file and return its content
decrypt_file <- function(input_file) {
  key <- base64_dec(Sys.getenv("ENCRYPTION_KEY")) # Retrieve the encryption key securely
  encrypted_data <- readBin(input_file, what = "raw", n = file.info(input_file)$size) # Read encrypted data
  decrypted_data <- aes_cbc_decrypt(encrypted_data, key) # Decrypt the data
  
  # Remove NULL characters and convert back to character
  cleaned_data <- rawToChar(decrypted_data[decrypted_data != as.raw(0)])
  
  return(cleaned_data)
}




#' Get Page Insights
#'
#' Retrieves insights for a given Facebook page within a specified timeframe, language, and country. 
#' It allows for fetching specific types of information and optionally joining page info with targeting info.
#'
#' @param pageid A string specifying the unique identifier of the Facebook page.
#' @param timeframe A string indicating the timeframe for the insights. Valid options include predefined 
#'        timeframes such as "LAST_30_DAYS". The default value is "LAST_30_DAYS".
#' @param lang A string representing the language locale to use for the request, formatted as language 
#'        code followed by country code (e.g., "en-GB" for English, United Kingdom). The default is "en-GB".
#' @param iso2c A string specifying the ISO-3166-1 alpha-2 country code for which insights are requested. 
#'        The default is "US".
#' @param include_info A character vector specifying the types of information to include in the output. 
#'        Possible values are "page_info" and "targeting_info". By default, both types of information are included.
#' @param join_info A logical value indicating whether to join page info and targeting info into a single 
#'        data frame (if TRUE) or return them as separate elements in a list (if FALSE). The default is TRUE.
#'
#' @return If \code{join_info} is TRUE, returns a data frame combining page and targeting information for 
#'         the specified Facebook page. If \code{join_info} is FALSE, returns a list with two elements: 
#'         \code{page_info} and \code{targeting_info}, each containing the respective data as a data frame.
#'         In case of errors or no data available, the function may return a simplified data frame or list 
#'         indicating the absence of data.
#'
#' @examples
#' insights <- get_page_insights(pageid="123456789", timeframe="LAST_30_DAYS", lang="en-GB", iso2c="US", 
#'                               include_info=c("page_info", "targeting_info"), join_info=TRUE)
#'
#' @export
#'
#' @importFrom httr2 request req_headers req_body_raw req_perform
#' @importFrom jsonlite fromJSON
#' @importFrom rvest html_element html_text
#' @importFrom dplyr mutate_all select bind_cols left_join slice
#' @importFrom purrr set_names flatten discard imap_dfr is_empty
#' @importFrom stringr str_split str_remove
#' @importFrom tibble as_tibble




get_proxy <- function(prxs) {
  stringr::str_split_1(prxs[[1]][1], ":")
}

get_proxy_user <- function(prxs) {
  stringr::str_split_1(prxs[[1]][2], ":")
}


# Initialize a global counter in the environment
if (!exists("consecutive_error_count", envir = .GlobalEnv)) {
  assign("consecutive_error_count", 0, envir = .GlobalEnv)
}

get_page_insights <- function (pageid, timeframe = "LAST_30_DAYS", lang = "en-GB",
                               iso2c = "US", include_info = c("page_info", "targeting_info"),
                               join_info = T, proxy = F, max_consecutive_errors = 5)
{
  
  
  proxy <- sample(c(T,F), 1)
  
  # Terminate R session if the maximum error count is reached
  if (consecutive_error_count >= max_consecutive_errors) {
    # message("Max consecutive errors reached. Exiting session.")
    return(tibble())
  }
  
  
  try({
    
  ips_targeting <- readr::read_lines("data/ips-targeting.txt")
    
  }, silent = T)
  
  # prx <- sample(ips_targeting, 1)
  # prxs <- stringr::str_split(prx, "(?<=\\d)\\:", n = 2)
  
  
  ua_list <- c("Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/58.0.3029.110 Safari/537.3",
               "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/89.0.4389.82 Safari/537.36",
               "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/91.0.4472.77 Safari/537.36")
  
  ua <- sample(ua_list, 1)
  
  
  
  if("page_info" %in% include_info ){
    include_page_info <- T
  } else {
    include_page_info <- F
    
  }
  
  # Define static parameters
  static_params <- list(
    av = "0",                        # Likely application version; may not change often. Optional.
    "_aaid" = "0",                   # Anonymous Advertising ID; unique to the visitor. Required for tracking purposes.
    user = "0",                      # User identifier; likely session-based or placeholder. Required.
    a = "1",                         # Arbitrary request parameter; purpose unclear but likely required.
    req = "3",                       # Request parameter; often a sequence or batch request identifier. Likely required.
    hs = "19797.BP%3ADEFAULT.2.0..0.0", # Host session or configuration metadata; required for server-side routing.
    ccg = "EXCELLENT",               # Connection grade; describes network quality. Optional but useful for server-side optimizations.
    csr = "",                        # CSRF token; placeholder here, likely required in some contexts.
    `_jssesw` = "1",                 # Encoded session value. Required for session management.
    fb_api_caller_class = "RelayModern", # API metadata describing the client. Required.
    fb_api_req_friendly_name = "AdLibraryMobileFocusedStateProviderQuery", # API-friendly name for request logging. Optional.
    server_timestamps = "true",      # Flag indicating server timestamps should be included. Likely required.
    doc_id = "7193625857423421"      # Unique document ID for the query. Required for identifying the request schema.
  )
  
  # Construct variables
  variables <- jsonlite::toJSON(
    list(
      adType = "POLITICAL_AND_ISSUE_ADS",      # Type of ads to query. Required.
      audienceTimeframe = timeframe,          # Timeframe for audience data (e.g., LAST_30_DAYS). Required.
      country = iso2c,                        # Country ISO code (e.g., "DE"). Required.
      viewAllPageID = pageid,                 # Page ID for which data is being queried. Required.
      fetchPageInfo = include_page_info,      # Boolean flag to fetch page-specific information. Optional.
      fetchSharedDisclaimers = TRUE,          # Boolean flag to include shared disclaimers. Optional but useful.
      active_status = "ALL",                  # Filter for active/inactive ads. Required.
      ad_type = "POLITICAL_AND_ISSUE_ADS",    # Type of ads (repeated for clarity). Required.
      bylines = list(),                       # List of bylines to filter ads. Optional.
      content_languages = list(),             # Filter for content languages. Optional.
      count = 30,                             # Number of results to fetch. Optional but usually required for pagination.
      countries = list(iso2c),                # List of countries for filtering (repeated for clarity). Required.
      excluded_ids = list(),                  # IDs to exclude from results. Optional.
      full_text_search_field = "ALL",         # Full-text search field filter. Optional.
      group_by_modes = list(),                # Grouping modes for results. Optional.
      search_type = "PAGE",                   # Type of search (e.g., by page). Required.
      sort_data = list(
        mode = "SORT_BY_RELEVANCY_MONTHLY_GROUPED", # Sorting mode. Required.
        direction = "ASCENDING"                    # Sorting direction. Required.
      )
    ),
    auto_unbox = TRUE
  )
  
  static_params$variables <- URLencode(variables)
  body <- paste(names(static_params), static_params, sep = "=", collapse = "&")
  
  
  if(!proxy){
    
    resp <- httr2::request("https://www.facebook.com/api/graphql/") %>%
      httr2::req_headers(
        `Accept-Language` = paste0(
          lang, ",", stringr::str_split(lang, "-") %>% unlist() %>% .[1], ";q=0.5"
        ),
        `sec-fetch-site` = "same-origin",
        `user-agent` = ua
      ) %>%
      httr2::req_body_raw(body, "application/x-www-form-urlencoded") %>%
      httr2::req_perform()
    
    out <- resp %>%
      httr2::resp_body_html() %>%
      rvest::html_element("p") %>%
      rvest::html_text() %>%
      stringr::str_split_1('(?<=\\})\\s*(?=\\{)') %>%
      purrr::map(jsonlite::fromJSON)
    
  } else if (proxy) {
  
    resp <- httr2::request("https://www.facebook.com/api/graphql/") %>%
      httr2::req_headers(
        `Accept-Language` = paste0(
          lang, ",", stringr::str_split(lang, "-") %>% unlist() %>% .[1], ";q=0.5"
        ),
        `sec-fetch-site` = "same-origin",
        `user-agent` = ua
      ) %>%
      httr2::req_body_raw(body, "application/x-www-form-urlencoded") %>%
        # httr2::req_proxy(
        #   url = get_proxy(prxs)[1],
        #   port = as.numeric(get_proxy(prxs)[2]),
        #   username = get_proxy_user(prxs)[1],
        #   password = get_proxy_user(prxs)[2]
        # ) %>%
      httr2::req_perform()
    
    out <- resp %>%
      httr2::resp_body_html() %>%
      rvest::html_element("p") %>%
      rvest::html_text() %>%
      stringr::str_split_1('(?<=\\})\\s*(?=\\{)') %>%
      purrr::map(jsonlite::fromJSON)
    

  }
  
  if (!is.null(out[[1]][["errors"]][["description"]])) {
    message(out[[1]][["errors"]][["description"]])
    # Increment global error counter
    consecutive_error_count <- get("consecutive_error_count", envir = .GlobalEnv)
    consecutive_error_count <- consecutive_error_count + 1
    assign("consecutive_error_count", consecutive_error_count, envir = .GlobalEnv)
    
    message(sprintf("Encountered error %d/%d: %s", 
                    consecutive_error_count, max_consecutive_errors, 
                    out[[1]][["errors"]][["description"]]))
    
    
    # Return early or continue logic if needed
    return(NULL)
  }
  
  # Reset the global error counter on success
  assign("consecutive_error_count", 0, envir = .GlobalEnv)
  
  if ("page_info" %in% include_info) {
    page_info1 <- out[[1]][["data"]][["ad_library_page_info"]][["page_info"]]
    if (is.null(page_info1)) {
      if ("page_info" %in% include_info & "targeting_info" %in%
          include_info) {
        if (join_info) {
          return(tibble(page_id = pageid, no_data = T))
        }
        else {
          return(list(page_info = tibble(page_id = pageid,
                                         no_data = T), targeting_info = tibble(page_id = pageid,
                                                                               no_data = T)))
        }
      }
      else {
        return(tibble(page_id = pageid, no_data = T))
      }
    }
    my_dataframe <- as.data.frame(t(unlist(page_info1)),
                                  stringsAsFactors = FALSE) %>% dplyr::mutate_all(as.character)
    page_info2_raw <- out[[2]][["data"]][["page"]][["shared_disclaimer_info"]][["shared_disclaimer_pages"]][["page_info"]]
    if (!is.null(page_info2_raw)) {
      page_info2 <- page_info2_raw %>% tibble::as_tibble() %>%
        dplyr::mutate_all(as.character) %>% dplyr::mutate(shared_disclaimer_info = pageid[1])
    }
    else {
      page_info2 <- tibble(no_shared_disclaimer = T)
    }
    creat_times <- out[[1]][["data"]][["page"]][["pages_transparency_info"]][["history_items"]] %>%
      dplyr::mutate(event = paste0(item_type, ": ", as.POSIXct(event_time,
                                                               origin = "1970-01-01", tz = "UTC"))) %>% dplyr::select(event) %>%
      unlist() %>% t() %>% as.data.frame()
    about_text <- out[[1]][["data"]][["page"]][["about"]] %>%
      purrr::set_names("about")
    address_raw <- out[[1]][["data"]][["page"]][["confirmed_page_owner"]][["information"]]
    if (!is.null(address_raw)) {
      address <- address_raw %>% purrr::flatten()
    }
    else {
      address <- tibble(no_address = T)
    }
    sdis_raw <- out[[2]][["data"]][["page"]][["shared_disclaimer_info"]][["shared_disclaimer_pages"]][["page_info"]]
    if (!is.null(sdis_raw)) {
      sdis <- sdis_raw %>% dplyr::mutate_all(as.character) %>%
        dplyr::mutate(shared_disclaimer_page_id = pageid[1]) %>%
        jsonlite::toJSON() %>% as.character()
    }
    else {
      sdis <- "[]"
    }
    page_info <- my_dataframe %>% dplyr::mutate(shared_disclaimer_info = sdis) %>%
      dplyr::bind_cols(about_text) %>% dplyr::bind_cols(creat_times) %>%
      dplyr::bind_cols(address)
  }
  if ("targeting_info" %in% include_info) {
    out_raw <- out[[1]][["data"]][["page"]][["ad_library_page_targeting_insight"]]
    summary_dat <- out_raw %>% purrr::pluck("ad_library_page_targeting_summary") %>%
      dplyr::bind_rows()
    if (nrow(summary_dat) > 1) {
      summary_dat <- summary_dat %>% dplyr::slice(which(summary_dat$detailed_spend$currency ==
                                                          summary_dat$main_currency)) %>% dplyr::select(-detailed_spend)
    }
    targeting_details_raw <- out_raw[!(names(out_raw) %in%
                                         c("ad_library_page_targeting_summary", "ad_library_page_has_siep_ads"))]
    targeting_info <- targeting_details_raw %>% purrr::discard(purrr::is_empty) %>%
      purrr::imap_dfr(~{
        .x %>% dplyr::mutate(type = .y %>% stringr::str_remove("ad_library_page_targeting_"))
      }) %>% dplyr::bind_cols(summary_dat) %>% dplyr::mutate(page_id = pageid)
  }
  if ("page_info" %in% include_info & "targeting_info" %in%
      include_info) {
    if (join_info) {
      fin <- page_info %>% left_join(targeting_info, by = "page_id")
    }
    else {
      fin <- list(page_info, targeting_info)
    }
  }
  else if ("page_info" %in% include_info) {
    return(page_info)
  }
  else if ("targeting_info" %in% include_info) {
    return(targeting_info)
  }
  
  # Reset the global error counter on success
  assign("consecutive_error_count", 0, envir = .GlobalEnv)
  
  return(fin)
}


# fin <- arrow::read_parquet("https://github.com/favstats/meta_ad_targeting/releases/download/TW-last_30_days/2024-07-01.parquet")
# 
# fin %>% count(page_id)
