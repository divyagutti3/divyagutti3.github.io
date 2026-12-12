library(tuber)
library(tidyverse)
library(httr2)
library(jsonlite)

set.seed(6302)

stopifnot(nzchar(Sys.getenv("YOUTUBE_KEY")))

dir_yt <- "data/youtube"

dir.create(
  dir_yt,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "results/assign07",
  recursive = TRUE,
  showWarnings = FALSE
)

# QUOTA PLAN: prepared before API calls

quota_plan <- tribble(
  ~operation, ~search_calls, ~data_units_allowance,
  "Before relevance", 2, 0,
  "Before view count", 2, 0,
  "After relevance", 2, 0,
  "After view count", 2, 0,
  "Channel details", 0, 3,
  "Channel uploads (original plan)", 0, 360,
  "Video statistics", 0, 40,
  "Comments and replies", 0, 3600
)

write_csv(
  quota_plan,
  "results/assign07/quota_plan.csv"
)

quota_plan

quota_before <- yt_get_quota_usage()
# Initial collection began with zero units and zero searches; this is the resume snapshot.

print(quota_before)

# COLLECTION SETTINGS

collection_date <- Sys.Date()

collected_at <- format(
  Sys.time(),
  tz = "UTC",
  usetz = TRUE
)

delete_by <- collection_date + 30

search_term <- "US midterm election"

before_start <- "2026-09-01T00:00:00Z"
before_end <- "2026-10-28T00:00:00Z"

after_start <- "2026-11-04T00:00:00Z"

after_end <- format(
  Sys.time(),
  "%Y-%m-%dT%H:%M:%SZ",
  tz = "UTC"
)

title_pattern <-
  "midterm|election|senate|house race|ballot"

# SEARCH FUNCTION

collect_search <- function(
    period,
    start,
    end,
    ordering
) {
  
  cache <- file.path(
    dir_yt,
    paste0(
      "search_",
      period,
      "_",
      ordering,
      ".rds"
    )
  )
  
  if (file.exists(cache)) {
    
    return(readRDS(cache))
  }
  
  x <- yt_search(
    term = search_term,
    published_after = start,
    published_before = end,
    order = ordering,
    max_results = 100
  )
  
  total <- attr(
    x,
    "total_results"
  )
  
  result <- list(
    
    data = x |>
      mutate(
        period = period,
        ordering = ordering
      ),
    
    log = tibble(
      period = period,
      ordering = ordering,
      search_term = search_term,
      published_after = start,
      published_before = end,
      
      total_reported =
        if (is.null(total)) NA_real_
      else as.numeric(total),
      
      returned = nrow(x),
      
      duplicate_ids =
        sum(duplicated(x$video_id)),
      
      unique_videos =
        n_distinct(x$video_id)
    )
  )
  
  saveRDS(result, cache)
  
  Sys.sleep(1)
  
  result
}

# FOUR SEARCH COLLECTIONS

before_relevance <- collect_search(
  "before",
  before_start,
  before_end,
  "relevance"
)

before_views <- collect_search(
  "before",
  before_start,
  before_end,
  "viewCount"
)

after_relevance <- collect_search(
  "after",
  after_start,
  after_end,
  "relevance"
)

after_views <- collect_search(
  "after",
  after_start,
  after_end,
  "viewCount"
)

search_log <- bind_rows(
  before_relevance$log,
  before_views$log,
  after_relevance$log,
  after_views$log
)

# Use the actual cached search window in the manifests.
after_end <- after_relevance$log$published_before[[1]]
cache_dates <- file.info(list.files(dir_yt, pattern = "\\.rds$", full.names = TRUE))$mtime
if (length(cache_dates) && any(!is.na(cache_dates))) {
  delete_by <- min(as.Date(cache_dates, tz = "UTC"), as.Date(collection_date), na.rm = TRUE) + 30
}
print(search_log)

write_csv(
  search_log,
  "results/assign07/search_log.csv"
)

# SEARCH OVERLAP

search_overlap <- tibble(
  
  period = c(
    "before",
    "after"
  ),
  
  overlap = c(
    
    length(intersect(
      before_relevance$data$video_id,
      before_views$data$video_id
    )),
    
    length(intersect(
      after_relevance$data$video_id,
      after_views$data$video_id
    ))
  )
)

print(search_overlap)

write_csv(
  search_overlap,
  "results/assign07/search_overlap.csv"
)

all_search <- bind_rows(
  before_relevance$data,
  before_views$data,
  after_relevance$data,
  after_views$data
)

channel_dominance <- all_search |>
  distinct(
    period,
    ordering,
    video_id,
    .keep_all = TRUE
  ) |>
  count(
    period,
    ordering,
    channel_title,
    sort = TRUE
  )

write_csv(
  channel_dominance,
  "results/assign07/channel_dominance.csv"
)

search_unique <- all_search |>
  distinct(
    video_id,
    .keep_all = TRUE
  )

# SELECT THREE CHANNELS

channels <- tribble(
  
  ~channel_id, ~channel_title, ~channel_type,
  
  "UCeY0bbntWzzVIaj2z3QigXg",
  "NBC News",
  "National broadcast",
  
  "UCXIJgqnII2ZOINSWNOGFThA",
  "Fox News",
  "Cable news",
  
  "UC16niRr50-MSBwiO3YDb3RA",
  "BBC News",
  "International broadcaster"
)

channel_details <- get_channel_details(
  channel_ids = channels$channel_id
)

print(
  channel_details |>
    select(
      title,
      subscriber_count,
      video_count
    )
)

# CHANNEL UPLOADS COLLECTION

collect_uploads <- function(id, label) {
  cache <- file.path(dir_yt, paste0("uploads_", id, ".rds"))
  if (file.exists(cache)) {
    message("Using cached uploads: ", label)
    return(readRDS(cache))
  }
  message("Collecting uploads: ", label)
  checkpoint <- file.path(dir_yt, paste0("partial_", id, ".rds"))
  state <- if (file.exists(checkpoint)) readRDS(checkpoint) else
    list(pages = list(), token = NULL, seen = character(), done = FALSE)
  cutoff <- as.Date("2026-09-01")
  # Use the documented raw playlist response; simplified tables omit the token.
  while (!state$done && length(state$pages) < 120L) {
    raw <- list_channel_videos(channel_id = id, max_results = 50,
                               page_token = state$token, simplify = FALSE)
    if (is.null(raw$items)) stop("Unexpected raw playlist response; inspect names(raw).")
    if (!length(raw$items)) break
    scalar <- function(z) if (length(z)) as.character(z[[1]]) else NA_character_
    x <- map_dfr(raw$items, function(item) {
      tibble(video_id = scalar(item$contentDetails$videoId),
             title = scalar(item$snippet$title),
             video_published_at = scalar(item$contentDetails$videoPublishedAt))
    }) |> mutate(channel_id = id, channel_title = label,
                 date = as.Date(video_published_at)) |>
      filter(!is.na(date), !is.na(video_id))
    earliest <- if (nrow(x)) min(x$date) else as.Date(NA)
    token <- raw$nextPageToken
    state$pages <- append(state$pages, list(x))
    message(label, " | Page ", length(state$pages), " | Earliest: ", earliest)
    state$done <- !is.na(earliest) && earliest < cutoff
    if (!state$done) {
      if (is.null(token) || !length(token) || is.na(token) || token == "")
        stop("No further page token before September coverage. Inspect the raw response.")
      if (token %in% state$seen) stop("Repeated pagination token.")
      state$seen <- c(state$seen, token)
      state$token <- token
    }
    saveRDS(state, checkpoint)
    Sys.sleep(2)
  }
  uploads <- bind_rows(state$pages) |> distinct(video_id, .keep_all = TRUE)
  if (!nrow(uploads) || min(uploads$date) >= cutoff)
    stop("September coverage incomplete; partial pages preserved.")
  attr(uploads, "pages_collected") <- length(state$pages)
  saveRDS(uploads, cache)
  unlink(checkpoint)
  uploads
}

# COMBINE CHANNEL UPLOADS
uploads <- map2_dfr(channels$channel_id, channels$channel_title, collect_uploads)

# CHECK UPLOAD COVERAGE
upload_coverage <- uploads |>
  group_by(channel_title) |>
  summarise(videos_retrieved = n(), earliest_date = min(date, na.rm = TRUE),
            latest_date = max(date, na.rm = TRUE),
            estimated_pages = ceiling(n()/50),
            reached_september = earliest_date < as.Date("2026-09-01"),
            .groups = "drop")
print(upload_coverage)
write_csv(upload_coverage, "results/assign07/upload_coverage.csv")

# APPLY DOCUMENTED TITLE FILTER

uploads_window <- uploads |>
  mutate(
    
    period = case_when(
      
      date >= as.Date("2026-09-01") &
        date <= as.Date("2026-10-27") ~
        "before",
      
      date >= as.Date("2026-11-04") &
        date <= collection_date ~
        "after",
      
      TRUE ~ NA_character_
    ),
    
    title_match = str_detect(
      title,
      regex(
        title_pattern,
        ignore_case = TRUE
      )
    )
  ) |>
  filter(!is.na(period))

election_uploads <- uploads_window |>
  filter(title_match)

# COMPARE CHANNEL UPLOADS TO SEARCH

route_comparison <- election_uploads |>
  mutate(
    
    found_in_search =
      video_id %in%
      search_unique$video_id
    
  ) |>
  group_by(
    channel_title,
    period
  ) |>
  summarise(
    
    matching_uploads = n(),
    
    also_in_search =
      sum(found_in_search),
    
    missed_by_search =
      sum(!found_in_search),
    
    .groups = "drop"
  )

print(route_comparison)

write_csv(
  route_comparison,
  "results/assign07/route_comparison.csv"
)

# TITLE FILTER MANUAL AUDIT
# This file stays private.

title_review <- uploads_window |>
  group_by(
    channel_title,
    title_match
  ) |>
  group_modify(
    ~ slice_sample(
      .x,
      n = min(
        20,
        nrow(.x)
      )
    )
  ) |>
  ungroup() |>
  select(
    channel_title,
    title,
    title_match
  ) |>
  mutate(
    actually_election_related = NA_character_
  )

if (!file.exists(file.path(dir_yt, "title_review.csv"))) write_csv(
  title_review,
  file.path(
    dir_yt,
    "title_review.csv"
  )
)

# VIDEO STATISTICS

candidate_videos <- election_uploads |>
  select(
    video_id,
    title,
    channel_id,
    channel_title,
    date,
    period
  ) |>
  distinct(
    video_id,
    .keep_all = TRUE
  )

# Bound the candidate pool before
# retrieving video statistics.

candidate_videos <- candidate_videos |>
  group_by(
    channel_title,
    period
  ) |>
  arrange(
    desc(date),
    video_id
  ) |>
  slice_head(n = 300) |>
  ungroup()

stats_cache <- file.path(
  dir_yt,
  "video_stats.rds"
)

if (file.exists(stats_cache)) {
  
  video_stats <- readRDS(
    stats_cache
  )
  
} else {
  
  video_stats <- map_dfr(split(candidate_videos$video_id, ceiling(seq_len(nrow(candidate_videos))/50)), function(ids) {
    x <- get_video_stats(ids, include_content_details = TRUE)
    Sys.sleep(2)
    x
  })
  
  saveRDS(
    video_stats,
    stats_cache
  )
}

video_info <- candidate_videos |>
  left_join(
    
    video_stats |>
      distinct(
        video_id,
        .keep_all = TRUE
      ),
    
    by = "video_id",
    
    relationship = "many-to-one"
  ) |>
  mutate(
    
    view_count = as.numeric(
      view_count
    ),
    
    comment_count = as.numeric(
      comment_count
    )
  )

# TWO VIDEOS PER CHANNEL PER PERIOD

targets <- video_info |>
  group_by(
    channel_title,
    period
  ) |>
  arrange(
    desc(view_count),
    video_id
  ) |>
  slice_head(n = 2) |>
  ungroup()

print(
  targets |>
    select(
      channel_title,
      period,
      title,
      view_count,
      comment_count
    )
)

# COLLECT COMMENTS
# Adapted from Dr. Ho's Part 5c.

collect_comments <- function(
    video_id,
    n_max = 300
) {
  
  cache <- file.path(
    dir_yt,
    paste0(
      "comments_",
      video_id,
      ".rds"
    )
  )
  
  if (file.exists(cache)) {
    
    return(readRDS(cache))
  }
  
  status <- "ok"
  
  out <- tryCatch(
    
    withCallingHandlers(
      
      get_all_comments(
        video_id,
        max_results = n_max
      ),
      
      tuber_comments_disabled =
        function(w) {
          
          status <<- "disabled"
          
          invokeRestart(
            "muffleWarning"
          )
        },
      
      tuber_no_comments =
        function(w) {
          
          status <<- "none"
          
          invokeRestart(
            "muffleWarning"
          )
        }
    ),
    
    error = function(e) e
  )
  
  Sys.sleep(1)
  
  if (inherits(out, "error")) {
    
    return(list(
      
      data = NULL,
      
      log = tibble(
        video_id = video_id,
        status = "error",
        received = 0L,
        retrieved_at_utc = format(Sys.time(), tz = "UTC", usetz = TRUE)
      )
    ))
  }
  
  out <- as_tibble(out) |>
    slice_head(n = n_max)
  
  if (
    nrow(out) == 0 &&
    status == "ok"
  ) {
    
    status <- "none"
  }
  
  result <- list(
    
    data = out,
    
    log = tibble(
      video_id = video_id,
      status = status,
      received = nrow(out),
      retrieved_at_utc = format(Sys.time(), tz = "UTC", usetz = TRUE)
    )
  )
  
  saveRDS(
    result,
    cache
  )
  
  result
}

runs <- map(
  
  targets$video_id,
  
  collect_comments,
  
  .progress = TRUE
)

yt_log <- map_dfr(
  runs,
  "log"
)

yt_log <- yt_log |>
  left_join(
    
    targets |>
      select(
        video_id,
        channel_title,
        period,
        comment_count
      ),
    
    by = "video_id",
    
    relationship = "many-to-one"
    
  ) |>
  mutate(
    
    collected_at = collected_at,
    
    delete_by = delete_by
  )

print(yt_log)

write_csv(
  yt_log,
  "results/assign07/collection_log.csv"
)

yt_comments <- map_dfr(
  runs,
  "data"
)

stopifnot(
  nrow(yt_comments) > 0
)

duplicate_comments <- sum(
  duplicated(
    yt_comments$comment_id
  )
)

yt_comments <- yt_comments |>
  select(-any_of(c("channel_title", "video_title", "video_period"))) |>
  distinct(
    comment_id,
    .keep_all = TRUE
  ) |>
  left_join(
    
    targets |>
      transmute(
        video_id,
        channel_title,
        video_title = title,
        video_period = period
      ),
    
    by = "video_id",
    
    relationship = "many-to-one"
    
  ) |>
  mutate(
    
    is_reply =
      !is.na(parent_id) &
      parent_id != "",
    
    date = as.Date(
      published_at
    ),
    
    period = case_when(
      
      video_period == "before" &
        date < as.Date("2026-11-03") ~
        "before",
      
      video_period == "after" &
        date >= as.Date("2026-11-04") ~
        "after",
      
      TRUE ~ "outside_window"
    )
  )

# SAVE RAW DATA LOCALLY ONLY

saveRDS(
  yt_comments,
  file.path(
    dir_yt,
    "comments.rds"
  )
)

saveRDS(
  targets,
  file.path(
    dir_yt,
    "targets.rds"
  )
)

# COLLECTION MANIFESTS

for (p in c("before", "after")) {
  
  manifest <- list(
    
    source =
      "YouTube Data API v3 via tuber",
    
    tuber_version =
      as.character(
        packageVersion("tuber")
      ),
    
    collection_design =
      "Retrospective collection",
    
    collected_at =
      collected_at,
    
    delete_by =
      as.character(delete_by),
    
    period = p,
    
    search_term = search_term,
    
    published_after =
      if (p == "before")
        before_start
    else
      after_start,
    
    published_before =
      if (p == "before")
        before_end
    else
      after_end,
    
    orderings = c(
      "relevance",
      "viewCount"
    ),
    
    channels = channels$channel_title,
    
    title_filter = title_pattern,
    
    video_selection =
      paste(
        "Two most-viewed eligible videos",
        "per channel within the candidate pool"
      ),
    
    max_comments_per_video = 300,
    
    video_ids = targets |>
      filter(period == p) |>
      pull(video_id),
    
    received_comments = sum(
      yt_comments$video_period == p
    ),
    
    analytical_comments = sum(
      yt_comments$period == p
    ),
    
    retention =
      "Delete temporary API data within 30 days"
  )
  
  write_json(
    
    manifest,
    
    file.path(
      "results/assign07",
      paste0(
        "manifest_",
        p,
        ".json"
      )
    ),
    
    auto_unbox = TRUE,
    
    pretty = TRUE
  )
}

# ACTUAL QUOTA USAGE

quota_after <- yt_get_quota_usage()

print(quota_after)
# These counters are session-local, not necessarily full project totals across restarts.

capture.output(
  quota_before,
  quota_after,
  file = "results/assign07/quota_usage.txt"
)

# FINAL COLLECTION SUMMARY

collection_summary <- tibble(
  
  selected_videos = nrow(targets),
  
  collected_comments = nrow(
    yt_comments
  ),
  
  duplicate_comment_ids =
    duplicate_comments,
  
  before_comments = sum(
    yt_comments$period == "before"
  ),
  
  after_comments = sum(
    yt_comments$period == "after"
  ),
  
  outside_window = sum(
    yt_comments$period ==
      "outside_window"
  ),
  
  exact_duplicate_texts = sum(
    duplicated(
      yt_comments$text_original
    )
  ),
  
  delete_by = delete_by
)

print(collection_summary)

write_csv(
  collection_summary,
  "results/assign07/collection_summary.csv"
)

cat(
  "\nCollection complete.\n",
  "Raw data stored in data/youtube/.\n",
  "Delete by:",
  as.character(delete_by),
  "\n"
)