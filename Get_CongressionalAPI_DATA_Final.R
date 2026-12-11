# =============================================================================
# SURV 727 Final Project
# Josh Cohn and Ethan Rosier
# Collects House and Senate bills from the 115th-118th Congresses (2017-2024)
# from the Congress.gov API, along with CRS summaries for a random sample of
# 20,000 of those bills, and saves the results to data/.
# Every API result is also saved in data/raw/, so a stopped run resumes
# where it left off.
# =============================================================================

library(httr2)
library(dplyr)
library(purrr)
library(tidyr)
library(stringr)
library(lubridate)
library(readr)

# Set Up

CONGRESSES  <- 115:118        # the four Congresses covering 2017-2024
BILL_TYPES  <- c("hr", "s")   # House bills (H.R.) and Senate bills (S.)
N_SUMMARIES <- 20000          # number of bills to get summaries for

# The API key is read from the .Renviron file
api_key <- Sys.getenv("CONGRESS_API_KEY")

# Folders for the saved API results
for (d in c("members", "sponsored", "bill_summaries")) {
  dir.create(file.path("data/raw", d), recursive = TRUE, showWarnings = FALSE)
}

# Reuses a saved result if there is one; otherwise runs the code and saves it
cached <- function(file, code) {
  if (file.exists(file)) return(readRDS(file))
  result <- code
  saveRDS(result, file)
  result
}


# ---- 1. API helpers ------------------------------------------------------------

# Sends one request to the API. It waits between requests to stay under the
# limit of 5,000 per hour. If the server has a temporary error or the internet
# connection drops, it waits and tries again, up to 10 times.
cg_get <- function(path, ...) {
  request("https://api.congress.gov/v3") |>
    req_url_path_append(path) |>
    req_url_query(api_key = api_key, format = "json", ...) |>
    req_throttle(rate = 4500 / 3600) |>
    req_retry(
      max_tries        = 10,
      is_transient     = function(resp) resp_status(resp) %in% c(429, 500, 502, 503, 504),
      retry_on_failure = TRUE
    ) |>
    req_perform() |>
    resp_body_json()
}

# The API returns long lists in pages of 250. This keeps asking for the next
# page until there are none left, or until stop_fn says to stop early.
cg_get_all <- function(path, key, stop_fn = function(items) FALSE, ...) {
  out <- list()
  offset <- 0
  repeat {
    res <- cg_get(path, limit = 250, offset = offset, ...)
    out <- c(out, res[[key]])
    if (is.null(res$pagination[["next"]]) || length(res[[key]]) == 0 ||
        stop_fn(res[[key]])) break
    offset <- offset + 250
  }
  out
}


# ---- 2. Members of each Congress -------------------------------------------------

# Gets every member who served in a Congress, with their party and state
get_members <- function(congress) {
  cached(paste0("data/raw/members/members_", congress, ".rds"), {
    cg_get_all(paste0("member/congress/", congress), "members",
               currentMember = "false") |>
      map_dfr(function(m) tibble(
        bioguide_id = m$bioguideId,
        name        = m$name       %||% NA_character_,
        party_name  = m$partyName  %||% NA_character_,
        state       = m$state      %||% NA_character_,
        district    = as.character(m$district %||% NA)
      )) |>
      mutate(congress = congress)
  })
}

members <- map_dfr(CONGRESSES, get_members)


# ---- 3. Bills each member sponsored ----------------------------------------------

# Turns one bill from the API into a row of a table.
# Amendments also appear in these lists; they have no bill type, so they are skipped.
parse_sponsored <- function(x) {
  if (is.null(x$type)) return(NULL)
  tibble(
    congress           = as.integer(x$congress),
    bill_type          = tolower(x$type),
    bill_number        = as.character(x$number),
    title              = x$title %||% x$latestTitle %||% NA_character_,
    introduced_date    = x$introducedDate %||% NA_character_,
    policy_area        = x$policyArea$name %||% NA_character_,
    latest_action_date = x$latestAction$actionDate %||% NA_character_,
    latest_action      = x$latestAction$text %||% NA_character_
  )
}

# Bills come back newest first. Once a whole page is from before 2017,
# the rest are too, so there is no need to keep paging.
older_than_window <- function(items) {
  all(map_int(items, function(x) as.integer(x$congress %||% 0)) < min(CONGRESSES))
}

# Gets all bills one member sponsored
get_sponsored <- function(bioguide) {
  cached(file.path("data/raw/sponsored", paste0(bioguide, ".rds")), {
    cg_get_all(paste0("member/", bioguide, "/sponsored-legislation"),
               "sponsoredLegislation", stop_fn = older_than_window) |>
      map_dfr(parse_sponsored) |>
      mutate(sponsor_bioguide_id = bioguide)
  })
}

# Each member is pulled once, even if they served in several Congresses
sponsored <- map_dfr(unique(members$bioguide_id), get_sponsored, .progress = TRUE)


# ---- 4. Bill-level table ---------------------------------------------------------

# The sponsor's party, name, and state in the Congress the bill was introduced
party_by_congress <- members |>
  distinct(bioguide_id, congress, .keep_all = TRUE) |>
  select(bioguide_id, congress, party_name, sponsor_name = name, sponsor_state = state)

# Backup: the sponsor's most recent record, for anyone missing from that Congress's list
party_any <- members |>
  arrange(desc(congress)) |>
  distinct(bioguide_id, .keep_all = TRUE) |>
  select(bioguide_id, party_any = party_name, name_any = name, state_any = state)

bills <- sponsored |>
  # Keep only House and Senate bills from 2017-2024, each listed once
  filter(congress %in% CONGRESSES, bill_type %in% BILL_TYPES) |>
  distinct(congress, bill_type, bill_number, .keep_all = TRUE) |>
  # Add the sponsor's party, name, and state
  left_join(party_by_congress, by = c("sponsor_bioguide_id" = "bioguide_id", "congress")) |>
  left_join(party_any, by = c("sponsor_bioguide_id" = "bioguide_id")) |>
  mutate(
    party_name      = coalesce(party_name, party_any),
    sponsor_name    = coalesce(sponsor_name, name_any),
    sponsor_state   = coalesce(sponsor_state, state_any),
    # A unique ID for each bill, e.g. "118-hr-1234"
    bill_id         = paste(congress, bill_type, bill_number, sep = "-"),
    chamber         = if_else(bill_type == "hr", "House", "Senate"),
    introduced_date = ymd(introduced_date),
    year            = year(introduced_date),
    # Even years are election years (the 2nd session of each Congress)
    election_year   = as.integer(year %% 2 == 0),
    session         = if_else(election_year == 1, "Election year", "Non-election year"),
    # D, R, or Other (Independents and minor parties)
    party = case_when(
      party_name %in% c("Democratic", "Democrat") ~ "D",
      party_name == "Republican"                  ~ "R",
      TRUE                                        ~ "Other"
    ),
    # TRUE if the bill's latest action says it became law
    became_law = str_detect(coalesce(latest_action, ""),
                            regex("became public law", ignore_case = TRUE))
  ) |>
  select(bill_id, congress, bill_type, bill_number, chamber, title,
         introduced_date, year, election_year, session, policy_area,
         sponsor_bioguide_id, sponsor_name, sponsor_state, party_name, party,
         latest_action_date, latest_action, became_law)


# ---- 5. CRS summaries for a random sample of bills -------------------------------

# Gets all summaries for one bill. A bill can have several (one per stage it
# reaches); bills without a summary give an empty table.
get_bill_summaries <- function(congress, bill_type, bill_number) {
  cached(paste0("data/raw/bill_summaries/", congress, "_", bill_type, "_", bill_number, ".rds"), {
    items <- cg_get(paste0("bill/", congress, "/", bill_type, "/", bill_number,
                           "/summaries"))$summaries
    tibble(
      congress     = congress,
      bill_type    = bill_type,
      bill_number  = bill_number,
      version_code = map_chr(items, function(x) as.character(x$versionCode %||% NA)),
      action_date  = map_chr(items, function(x) x$actionDate %||% NA_character_),
      action_desc  = map_chr(items, function(x) x$actionDesc %||% NA_character_),
      summary_html = map_chr(items, function(x) x$text %||% NA_character_)
    )
  })
}

# Picks the same random 20,000 bills every time the script runs
set.seed(727)
sample_bills <- slice_sample(bills, n = min(N_SUMMARIES, nrow(bills)))

# If one bill still fails after all retries, it is skipped instead of stopping
# the whole run. Skipped bills are not saved, so the next run tries them again.
failed_bills <- character(0)
summaries_raw <- sample_bills |>
  select(congress, bill_type, bill_number) |>
  pmap_dfr(function(congress, bill_type, bill_number) {
    tryCatch(get_bill_summaries(congress, bill_type, bill_number),
             error = function(e) {
               failed_bills <<- c(failed_bills,
                                  paste(congress, bill_type, bill_number, sep = "-"))
               NULL
             })
  }, .progress = TRUE)
message(length(failed_bills), " of ", nrow(sample_bills),
        " sampled bills failed and were skipped")
saveRDS(failed_bills, "data/failed_summary_bills.rds")

# Summaries come as HTML; this removes the tags and special characters
strip_html <- function(x) {
  x |>
    str_replace_all("<[^>]+>", " ") |>
    str_replace_all("&amp;", "&") |>
    str_replace_all("&quot;", "\"") |>
    str_replace_all("&#39;|&rsquo;|&lsquo;", "'") |>
    str_replace_all("&lt;", "<") |>
    str_replace_all("&gt;", ">") |>
    str_replace_all("&nbsp;|&[a-z]+;", " ") |>
    str_squish()
}

# Keeps one summary per bill: the earliest one, which describes the bill
# as it was introduced
summaries <- summaries_raw |>
  filter(!is.na(summary_html)) |>
  mutate(bill_id      = paste(congress, bill_type, bill_number, sep = "-"),
         action_date  = ymd(substr(action_date, 1, 10)),
         summary_text = strip_html(summary_html)) |>
  arrange(bill_id, action_date, version_code) |>
  distinct(bill_id, .keep_all = TRUE) |>
  select(bill_id, version_code, action_date, action_desc, summary_text)


# ---- 6. Save ---------------------------------------------------------------------

saveRDS(members,   "data/members.rds")
saveRDS(bills,     "data/bills.rds")
saveRDS(summaries, "data/summaries.rds")
write_csv(bills,   "data/bills.csv")
