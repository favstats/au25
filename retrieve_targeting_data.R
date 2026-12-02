source("utils.R")
source("R/meta-insights.R")
source("R/dashboard-targeting.R")
source("R/snapshot.R")


# ?get_targeting
# get_targeting("41459763029", timeframe = "LAST_90_DAYS")
# debugonce(get_targeting)

library(httr)
library(tidyverse)
library(lubridate)
library(httr2)

inspck <- installed.packages() %>% 
  as_tibble() %>% 
  pull(Package)

if(!("metatargetr" %in% inspck)){
  remotes::install_github('favstats/metatargetr')
}

thecntry <- "AU"


thepkgs <-  installed.packages() %>% as_tibble() %>% pull(Package)


if(!("arrow" %in% thepkgs)){
  
  if (!(Sys.info()[["effective_user"]] %in% c("fabio", "favstats"))) {
    remove.packages("arrow")
  }
  
  Sys.setenv(LIBARROW_MINIMAL = "false")
  Sys.setenv("NOT_CRAN" = "true")
  
  print("##### please install arrow #####")
  
  options(
    HTTPUserAgent =
      sprintf(
        "R/%s R (%s)",
        getRversion(),
        paste(getRversion(), R.version["platform"], R.version["arch"], R.version["os"])
      )
  )
  if (!(Sys.info()[["effective_user"]] %in% c("fabio", "favstats"))) {
    suppressMessages(
      suppressWarnings(
        install.packages(
          "arrow",
          repos = "https://packagemanager.rstudio.com/all/__linux__/focal/latest",
          quiet = TRUE
        )
      )
    )
    arrow::install_arrow(verbose = F) # verbose output to debug install errors
  }
  
}





source("R/page-insights.R")

release_day <- as.Date("2025-05-04")

# wtm_data <-
#   openxlsx::read.xlsx("data/Presidential candidates, last 30 days.xlsx", sheet = 2) %>% janitor::clean_names()


library(httr)
csv_candidate <- tempfile(fileext = ".csv")
tryCatch({
  
  url <- "https://data-api.whotargets.me/advertisers-export-csv"
  
  token <- Sys.getenv("WHO_TARGETS_TOKEN")
  
  headers <- add_headers(
    accept = "application/json",
    `accept-language` = "en-US,en;q=0.9,de-DE;q=0.8,de;q=0.7,nl;q=0.6,it;q=0.5,sv;q=0.4,is;q=0.3",
    authorization = paste("Bearer", token),
    `content-type` = "application/json",
    priority = "u=1, i",
    `sec-ch-ua` = '"Chromium";v="134", "Not:A-Brand";v="24", "Google Chrome";v="134"',
    `sec-ch-ua-mobile` = "?0",
    `sec-ch-ua-platform` = '"macOS"',
    `sec-fetch-dest` = "empty",
    `sec-fetch-mode` = "cors",
    `sec-fetch-site` = "same-site"
  )
  
  body <- list(
    alpha2 = stringr::str_to_lower(thecntry),
    should_be_emailed = FALSE
  )
  
  response <- POST(url, headers, body = body, encode = "json")
  
  # library(tidyverse)
  
  # vroom::vroom(url(content(response, "parsed")$url))
  
  httr::stop_for_status(response)
  download.file(content(response, "parsed")$url, destfile = csv_candidate, mode = "wb")
}, error = function(e) {
  message("Advertiser refresh unavailable; using the committed advertiser CSV")
  if (!file.exists("wtmdata.csv")) stop("No cached advertiser CSV")
  csv_candidate <<- NULL
})
uswtm <- readr::read_csv(if (is.null(csv_candidate)) "wtmdata.csv" else csv_candidate)

# count(enti)

wtm_data <-
  uswtm %>% 
  # filter(entities.short_name %in% c("Harris", "Trump", "Dems", "DemPAC", "RepPAC", "Prog", "Con", "GOP")) %>%
  # mutate(entities.short_name = fct_relevel(entities.short_name, c("Harris", "Trump", "Dems", "DemPAC", "RepPAC", "Prog", "Con", "GOP"))) %>% 
  #   arrange(entities.short_name) %>% 
  # distinct(advertisers_platforms.advertiser_platform_ref, .keep_all = T) %>% 
  mutate(party = entities.short_name) %>% 
  # mutate(party = case_when(
  #   entities.short_name == "Dems" ~ "Democrats",
  #   entities.short_name == "GOP" ~ "Republicans",
  #   entities.short_name == "Harris" ~ "Kamala Harris",
  #   entities.short_name == "Trump" ~ "Donald Trump",
  #   T ~ entities.name
  #  )) %>% 
  #     mutate(affiliation = case_when(
  #       entities.short_name == "Harris" ~ "Democratic",
  #       entities.short_name == "Trump" ~ "Republican",
  #       T ~ "Other"
  #     )) %>% 
  mutate(page_id = advertisers_platforms.advertiser_platform_ref) %>% 
  # distinct(entities.color) %>% 
  mutate(color = entities.color) %>% 
  filter(platforms.name == "Meta") %>% 
  mutate(page_name = name)
# View()


# uswtm %>% count(entities.short_name, platforms.name, sort = T) %>% View()

# rommeta <- readr::read_csv("data/Romania 2024 - meta.csv") %>% 
#   select(page_id, party) %>% 
#   drop_na() %>% 
#   distinct(page_id, .keep_all = T)  %>%
#   mutate_all(as.character) %>% 
#   filter(party != "-") %>% 
#   left_join(wtm_data %>% mutate(party = entities.short_name) %>% select(party, entities.name))

# rommeta %>% count(party) %>% View()

all_dat <- bind_rows(wtm_data) %>%
  distinct(page_id, .keep_all = T) %>%
  add_count(page_name, sort  = T) %>%
  mutate(remove_em = n >= 2 & str_ends(page_id, "0")) %>%
  filter(!remove_em) %>%
  # filter(n >= 2) %>%
  # filter(n >= 2 & str_ends(page_id, "0", negate = T)) %>%
  select(-n)  %>%
  mutate_all(as.character)



# all_dat %>% count(party)

# wtm_data %>% 
#   filter(party == "Donald Trump") %>% View()
#   count(party)
# #   
#   uswtm %>% 
#     count(entities.short_name, sort = T) %>% View()

# all_dat %>% count(party, sort = T)
# all_dat %>% nrow

da30 <- metatargetr::get_targeting_db(thecntry, 30, as.character(release_day))
da7 <- metatargetr::get_targeting_db(thecntry, 7, as.character(release_day))
publish_targeting(da7, da30, all_dat, thecntry, release_day,
                  archive = TRUE, advertiser_csv = csv_candidate)
