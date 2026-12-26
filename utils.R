library(httr)
library(tidyverse)
library(lubridate)
library(rvest)
library(xml2)

`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0) b else a
}

# Store active special-schedule / holiday notices collected during scraping
pool_notices_env <- new.env(parent = emptyenv())
pool_notices_env$notices <- list()

reset_pool_notices <- function() {
  pool_notices_env$notices <- list()
}

add_pool_notice <- function(pool, title, summary = "", url = "", type = "holiday") {
  title <- str_squish(as.character(title %||% ""))
  summary <- str_squish(as.character(summary %||% ""))
  url <- str_squish(as.character(url %||% ""))
  if (!nzchar(pool) || !nzchar(title)) return(invisible(NULL))

  key <- paste0(pool, "|", tolower(title))
  pool_notices_env$notices[[key]] <- list(
    pool = pool,
    title = title,
    summary = summary,
    url = url,
    type = type
  )
  invisible(NULL)
}

get_pool_notices <- function() {
  unname(pool_notices_env$notices)
}

# Resilient HTTP helpers (timeout + retry + honest-UA/HTTP1.1 fallback so SiteGround/JA3 & HTTP/2 hosts never fail)
safe_get <- function(url, query = NULL, headers_vec = NULL, timeout_sec = 15, retries = 1, use_default_ua = FALSE) {
  browser_ua <- user_agent("Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/125.0.0.0 Safari/537.36")
  for (attempt in seq_len(retries + 1)) {
    res <- tryCatch(
      {
        # On retry (or when use_default_ua is TRUE), omit spoofed Chrome UA so SiteGround/JA3 WAFs accept honest libcurl UA
        # Also fall back to HTTP/1.1 (http_version = 2L) on retry to recover HTTP/2 PROTOCOL_ERROR hosts
        cfg <- if (attempt > 1) config(connecttimeout = 10, ipresolve = 1L, http_version = 2L) else config(connecttimeout = 10, ipresolve = 1L)
        args <- list(url = url, timeout(timeout_sec), cfg)
        if (!use_default_ua && attempt == 1) args <- c(args, list(browser_ua))
        if (!is.null(query)) args$query <- query
        if (!is.null(headers_vec)) args <- c(args, list(add_headers(.headers = headers_vec)))
        do.call(GET, args)
      },
      error = function(e) {
        if (attempt > retries) {
          message(paste("HTTP GET failed for", url, ":", e$message))
        }
        NULL
      }
    )
    if (!is.null(res) && status_code(res) < 500 && !(status_code(res) == 403 && !use_default_ua && attempt == 1)) {
      return(res)
    }
    if (attempt <= retries) Sys.sleep(0.5 * attempt)
  }
  NULL
}

safe_head <- function(url, timeout_sec = 10, retries = 1, use_default_ua = FALSE) {
  browser_ua <- user_agent("Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36")
  for (attempt in seq_len(retries + 1)) {
    res <- tryCatch(
      {
        cfg <- if (attempt > 1) config(connecttimeout = 8, ipresolve = 1L, http_version = 2L) else config(connecttimeout = 8, ipresolve = 1L)
        args <- list(url = url, timeout(timeout_sec), cfg)
        if (!use_default_ua && attempt == 1) args <- c(args, list(browser_ua))
        do.call(HEAD, args)
      },
      error = function(e) NULL
    )
    if (!is.null(res) && status_code(res) < 500) {
      return(res)
    }
    if (attempt <= retries) Sys.sleep(0.4 * attempt)
  }
  NULL
}

safe_post <- function(url, body, encode = "raw", content_type_hdr = NULL, headers_vec = NULL, timeout_sec = 15, retries = 1, use_default_ua = FALSE) {
  browser_ua <- user_agent("Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36")
  for (attempt in seq_len(retries + 1)) {
    res <- tryCatch(
      {
        cfg <- if (attempt > 1) config(connecttimeout = 10, ipresolve = 1L, http_version = 2L) else config(connecttimeout = 10, ipresolve = 1L)
        args <- list(url = url, body = body, encode = encode, timeout(timeout_sec), cfg)
        if (!use_default_ua && attempt == 1) args <- c(args, list(browser_ua))
        if (!is.null(content_type_hdr)) args <- c(args, list(content_type(content_type_hdr)))
        if (!is.null(headers_vec)) args <- c(args, list(add_headers(.headers = headers_vec)))
        do.call(POST, args)
      },
      error = function(e) {
        if (attempt > retries) {
          message(paste("HTTP POST failed for", url, ":", e$message))
        }
        NULL
      }
    )
    if (!is.null(res) && status_code(res) < 500 && !(status_code(res) == 403 && !use_default_ua && attempt == 1)) {
      return(res)
    }
    if (attempt <= retries) Sys.sleep(0.5 * attempt)
  }
  NULL
}

# Helper to aggregate timeframes if needed (optional for all activities)
aggregate_timeframes <- function(df) {
  df %>%
    arrange(start) %>%
    group_by(bad, dag, activity, extra) %>%
    summarise(
      start = min(start),
      end = max(end),
      .groups = "drop"
    )
}

zwemsterdam_day_names <- c("Maandag", "Dinsdag", "Woensdag", "Donderdag", "Vrijdag", "Zaterdag", "Zondag")

dutch_months_map <- c(
  "januari" = 1, "jan" = 1,
  "februari" = 2, "feb" = 2,
  "maart" = 3, "mrt" = 3,
  "april" = 4, "apr" = 4,
  "mei" = 5,
  "juni" = 6, "jun" = 6,
  "juli" = 7, "jul" = 7,
  "augustus" = 8, "aug" = 8,
  "september" = 9, "sep" = 9, "sept" = 9,
  "oktober" = 10, "okt" = 10,
  "november" = 11, "nov" = 11,
  "december" = 12, "dec" = 12
)

get_dutch_day_name <- function(date) {
  zwemsterdam_day_names[wday(as.Date(date), week_start = 1)]
}

# Target date window: today through the Sunday of next week (always covers both "Deze week" & "Volgende week")
get_target_dates <- function(include_current_week_start = FALSE) {
  today <- Sys.Date()
  current_week_start <- floor_date(today, "week", week_start = 1)
  next_week_end <- current_week_start + days(13)
  start_date <- if (include_current_week_start) current_week_start else today
  seq(start_date, next_week_end, by = "1 day")
}

parse_pool_time <- function(time_str) {
  clean_time <- str_replace_all(as.character(time_str), "\\.", ":")
  parts <- str_split(clean_time, ":", simplify = TRUE)
  as.numeric(parts[, 1]) + as.numeric(parts[, 2]) / 60
}

# Compute Gregorian Easter Sunday (Meeus/Jones/Butcher) for dynamic Dutch public holiday dates
get_easter_sunday <- function(year) {
  a <- year %% 19
  b <- year %/% 100
  c <- year %% 100
  d <- b %/% 4
  e <- b %% 4
  f <- (b + 8) %/% 25
  g <- (b - f + 1) %/% 3
  h <- (19 * a + b - d - g + 15) %% 30
  i <- c %/% 4
  k <- c %% 4
  l <- (32 + 2 * e + 2 * i - h - k) %% 7
  m <- (a + 11 * h + 22 * l) %/% 451
  month <- (h + l - 7 * m + 114) %/% 31
  day <- ((h + l - 7 * m + 114) %% 31) + 1
  as.Date(sprintf("%04d-%02d-%02d", year, month, day))
}

get_dutch_holidays_for_year <- function(year) {
  easter <- get_easter_sunday(year)
  tibble(
    key = c(
      "nieuwjaarsdag", "goede vrijdag", "eerste paasdag", "tweede paasdag",
      "koningsdag", "bevrijdingsdag", "hemelvaartsdag", "eerste pinksterdag",
      "tweede pinksterdag", "kerstavond", "eerste kerstdag", "tweede kerstdag",
      "oudjaarsdag"
    ),
    date = c(
      as.Date(sprintf("%04d-01-01", year)),
      easter - days(2),
      easter,
      easter + days(1),
      as.Date(sprintf("%04d-04-27", year)),
      as.Date(sprintf("%04d-05-05", year)),
      easter + days(39),
      easter + days(49),
      easter + days(50),
      as.Date(sprintf("%04d-12-24", year)),
      as.Date(sprintf("%04d-12-25", year)),
      as.Date(sprintf("%04d-12-26", year)),
      as.Date(sprintf("%04d-12-31", year))
    )
  )
}

# Resolve a Dutch day + month (with optional year) closest to a reference window
resolve_dutch_date <- function(day_num, month_str, year_num = NA_integer_, ref_date = Sys.Date()) {
  m <- dutch_months_map[tolower(str_trim(month_str))]
  if (is.na(m) || is.na(day_num)) return(as.Date(NA))
  day_num <- as.integer(day_num)

  if (!is.na(year_num)) {
    return(tryCatch(as.Date(sprintf("%04d-%02d-%02d", as.integer(year_num), as.integer(m), day_num)), error = function(e) as.Date(NA)))
  }

  ref_year <- year(ref_date)
  candidates <- as.Date(character())
  for (yr in c(ref_year - 1, ref_year, ref_year + 1)) {
    cand <- tryCatch(as.Date(sprintf("%04d-%02d-%02d", yr, as.integer(m), day_num)), error = function(e) as.Date(NA))
    if (!is.na(cand)) candidates <- c(candidates, cand)
  }
  if (length(candidates) == 0) return(as.Date(NA))
  candidates[which.min(abs(as.numeric(candidates - ref_date)))]
}

# Extract all explicit Dutch dates from text like "25 en 26 december en 1 januari" or "24 en 31 december"
extract_dutch_dates_from_text <- function(text, ref_date = Sys.Date()) {
  month_regex <- paste(names(dutch_months_map), collapse = "|")
  # Match sequences like "25 en 26 december 2026" or "24, 25 en 26 december" or "1 januari 2027"
  pattern <- paste0(
    "(\\d{1,2}(?:\\s*(?:,|en|&)\\s*\\d{1,2})*)\\s+(",
    month_regex,
    ")(?:\\s+(20\\d{2}))?"
  )
  matches <- str_match_all(tolower(text), pattern)[[1]]
  if (nrow(matches) == 0) return(as.Date(character()))

  dates <- as.Date(character())
  for (r in seq_len(nrow(matches))) {
    day_nums <- as.integer(str_extract_all(matches[r, 2], "\\d{1,2}")[[1]])
    month_name <- matches[r, 3]
    yr <- suppressWarnings(as.integer(matches[r, 4]))
    for (dn in day_nums) {
      d <- resolve_dutch_date(dn, month_name, yr, ref_date = ref_date)
      if (!is.na(d)) dates <- c(dates, d)
    }
  }
  unique(dates)
}

# Extract a Dutch date range like "21 december 2026 tot en met 3 januari 2027" or "21 december t/m 3 januari"
extract_dutch_date_range <- function(text, ref_date = Sys.Date()) {
  month_regex <- paste(names(dutch_months_map), collapse = "|")
  pattern <- paste0(
    "(\\d{1,2})\\s+(", month_regex, ")(?:\\s+(20\\d{2}))?",
    "\\s*(?:tot en met|t/m|t\\.m\\.|tm|-|\\u2013)\\s*",
    "(?:(?:maandag|dinsdag|woensdag|donderdag|vrijdag|zaterdag|zondag)\\s+)?",
    "(\\d{1,2})\\s+(", month_regex, ")(?:\\s+(20\\d{2}))?"
  )
  m <- str_match(tolower(text), pattern)
  if (is.na(m[1, 1])) return(NULL)

  end_yr <- suppressWarnings(as.integer(m[1, 7]))
  start_yr <- suppressWarnings(as.integer(m[1, 4]))
  end_month <- dutch_months_map[m[1, 6]]
  start_month <- dutch_months_map[m[1, 3]]

  if (is.na(start_yr) && !is.na(end_yr)) {
    start_yr <- if (!is.na(start_month) && !is.na(end_month) && start_month > end_month) end_yr - 1L else end_yr
  }
  if (!is.na(start_yr) && is.na(end_yr)) {
    end_yr <- if (!is.na(start_month) && !is.na(end_month) && end_month < start_month) start_yr + 1L else start_yr
  }

  start_date <- resolve_dutch_date(m[1, 2], m[1, 3], start_yr, ref_date = ref_date)
  end_date <- resolve_dutch_date(m[1, 5], m[1, 6], end_yr, ref_date = ref_date)
  if (is.na(start_date) || is.na(end_date)) return(NULL)
  if (end_date < start_date) {
    end_date <- tryCatch(end_date + years(1), error = function(e) end_date)
  }
  list(start = start_date, end = end_date)
}

# Extract text from a PDF URL via pdftotext (if installed); layout = TRUE preserves table columns
extract_pdf_text_from_url <- function(pdf_url, layout = FALSE) {
  if (!nzchar(Sys.which("pdftotext")) || is.null(pdf_url) || !nzchar(pdf_url)) {
    return(NULL)
  }
  res <- safe_get(pdf_url, timeout_sec = 25, retries = 2)
  if (is.null(res) || status_code(res) != 200) return(NULL)

  tmp_pdf <- tempfile(fileext = ".pdf")
  on.exit(unlink(tmp_pdf), add = TRUE)
  writeBin(content(res, "raw"), tmp_pdf)

  txt <- tryCatch(
    {
      pdf_args <- c(if (isTRUE(layout)) "-layout", "-enc", "UTF-8", tmp_pdf, "-")
      out <- system2("pdftotext", pdf_args, stdout = TRUE, stderr = FALSE)
      Encoding(out) <- "UTF-8"
      paste(out, collapse = "\n")
    },
    error = function(e) NULL
  )
  if (is.null(txt) || !nzchar(str_squish(txt))) return(NULL)
  txt
}

# Helper to resolve Dutch holiday label mentions in a line to concrete dates near target_dates
match_holiday_label_dates <- function(line_lower, target_dates) {
  years_to_check <- unique(c(year(target_dates) - 1L, year(target_dates), year(target_dates) + 1L))
  hols <- map_dfr(years_to_check, get_dutch_holidays_for_year)

  matched <- as.Date(character())
  patterns <- list(
    "nieuwjaarsdag" = "nieuwjaarsdag|1\\s*januari",
    "goede vrijdag" = "goede\\s*vrijdag",
    "eerste paasdag" = "(?:1e|eerste)\\s*paasdag",
    "tweede paasdag" = "(?:2e|tweede)\\s*paasdag",
    "koningsdag" = "koningsdag",
    "bevrijdingsdag" = "bevrijdingsdag",
    "hemelvaartsdag" = "hemelvaart",
    "eerste pinksterdag" = "(?:1e|eerste)\\s*pinksterdag",
    "tweede pinksterdag" = "(?:2e|tweede)\\s*pinksterdag",
    "kerstavond" = "kerstavond",
    "eerste kerstdag" = "(?:1e|eerste)\\s*(?:en\\s*(?:2e|tweede)\\s*)?kerstdag",
    "tweede kerstdag" = "(?:2e|tweede)\\s*kerstdag",
    "oudjaarsdag" = "oudjaars(?:avond|dag)|oudejaars(?:avond|dag)"
  )

  for (k in names(patterns)) {
    if (str_detect(line_lower, patterns[[k]])) {
      matched <- c(matched, hols$date[hols$key == k])
    }
  }
  # Also handle "eerste en tweede kerstdag"
  if (str_detect(line_lower, "(?:1e|eerste)\\s*(?:en|&)\\s*(?:2e|tweede)\\s*kerstdag")) {
    matched <- c(matched, hols$date[hols$key %in% c("eerste kerstdag", "tweede kerstdag")])
  }
  if (str_detect(line_lower, "(?:1e|eerste)\\s*(?:en|&)\\s*(?:2e|tweede)\\s*paasdag")) {
    matched <- c(matched, hols$date[hols$key %in% c("eerste paasdag", "tweede paasdag")])
  }
  if (str_detect(line_lower, "(?:1e|eerste)\\s*(?:en|&)\\s*(?:2e|tweede)\\s*pinksterdag")) {
    matched <- c(matched, hols$date[hols$key %in% c("eerste pinksterdag", "tweede pinksterdag")])
  }

  matched <- unique(matched)
  matched[matched %in% target_dates]
}

expand_weekly_pool_schedule <- function(pool_name, schedule, target_dates = get_target_dates()) {
  if (length(target_dates) == 0) {
    return(tibble(
      bad = character(),
      dag = character(),
      date = character(),
      activity = character(),
      extra = character(),
      start = numeric(),
      end = numeric()
    ))
  }

  map_dfr(target_dates, function(slot_date) {
    day_name <- get_dutch_day_name(slot_date)
    day_schedule <- schedule %>%
      filter(.data$dag == day_name)

    if (nrow(day_schedule) == 0) return(NULL)

    day_schedule %>%
      mutate(
        bad = pool_name,
        date = as.character(slot_date),
        start = parse_pool_time(.data$start_time),
        end = parse_pool_time(.data$end_time),
        .before = "dag"
      )
  }) %>%
    select(all_of(c("bad", "dag", "date", "activity", "extra", "start", "end")))
}

# Apply a set of closure / early-close / override rules onto a pool's dataframe
apply_holiday_overrides <- function(df, pool_name, closed_dates = as.Date(character()),
                                    closed_reasons = list(), early_close_map = list(),
                                    custom_day_sessions = list()) {
  if (is.null(df)) {
    df <- tibble(
      bad = character(), dag = character(), date = character(),
      activity = character(), crowd = character(), extra = character(),
      start = numeric(), end = numeric()
    )
  }
  if (!"crowd" %in% names(df)) df$crowd <- ""

  # 1. Replace custom day sessions (e.g. Tweede kerstdag 10:00-13:00 banenzwemmen)
  if (length(custom_day_sessions) > 0) {
    for (d_str in names(custom_day_sessions)) {
      df <- df %>% filter(.data$date != d_str)
      df <- bind_rows(df, custom_day_sessions[[d_str]])
    }
  }

  # 2. Apply early closures (e.g. closed from 16:00 or 18:00)
  if (length(early_close_map) > 0) {
    for (d_str in names(early_close_map)) {
      rule <- early_close_map[[d_str]]
      cutoff <- rule$cutoff
      reason <- rule$reason %||% sprintf("Aangepaste sluitingstijd (%02d:%02d uur)", floor(cutoff), round((cutoff %% 1) * 60))
      df <- df %>%
        filter(.data$date != d_str | .data$start < cutoff) %>%
        mutate(
          end = ifelse(.data$date == d_str & .data$end > cutoff, cutoff, .data$end),
          extra = ifelse(
            .data$date == d_str & !str_detect(.data$extra, fixed(reason)),
            ifelse(nzchar(.data$extra), paste(.data$extra, reason, sep = " - "), reason),
            .data$extra
          )
        ) %>%
        filter(.data$end > .data$start | str_detect(tolower(.data$activity), "gesloten"))
    }
  }

  # 3. Apply full-day closures
  if (length(closed_dates) > 0) {
    closed_strs <- as.character(unique(closed_dates))
    df <- df %>% filter(!.data$date %in% closed_strs)
    closed_rows <- map_dfr(closed_strs, function(d_str) {
      reason <- closed_reasons[[d_str]] %||% "Aangepaste openingstijden (feestdag)"
      tibble(
        bad = pool_name,
        dag = get_dutch_day_name(as.Date(d_str)),
        date = d_str,
        activity = "Gesloten",
        crowd = "",
        extra = reason,
        start = 0,
        end = 24
      )
    })
    df <- bind_rows(df, closed_rows)
  }

  df %>% arrange(.data$date, .data$start)
}

# ==============================================================================
# 1. Amsterdam Municipal Pools (Amsterdam.nl API)
# ==============================================================================
get_amsterdam_timetables <- function(pool_slug) {
  dates <- get_target_dates(include_current_week_start = FALSE)

  all_schedules <- map_dfr(dates, ~{
    slot_date <- .x
    date_str <- format(slot_date, "%Y-%m-%d")
    url <- paste0("https://zwembaden.api-amsterdam.nl/nl/api/", pool_slug, "/date/", date_str, "/")

    response <- safe_get(url, timeout_sec = 15, retries = 2)
    if (is.null(response) || status_code(response) != 200) return(NULL)

    res_content <- tryCatch(content(response, "parsed"), error = function(e) NULL)
    if (is.null(res_content$schedule) || length(res_content$schedule) == 0) return(NULL)

    fallback_day <- get_dutch_day_name(slot_date)

    map_dfr(res_content$schedule, ~{
      parse_time_dec <- function(t_str) {
        if (is.null(t_str) || !nzchar(as.character(t_str))) return(NA_real_)
        parts <- str_split(str_replace(as.character(t_str), ":", "."), "\\.")[[1]]
        h <- suppressWarnings(as.numeric(parts[1]))
        m <- if (length(parts) > 1) suppressWarnings(as.numeric(parts[2])) else 0
        if (is.na(h)) return(NA_real_)
        if (is.na(m)) m <- 0
        h + m / 60
      }

      dow_val <- if (!is.null(.x$dow) && nzchar(as.character(.x$dow))) as.character(.x$dow) else fallback_day
      start_val <- parse_time_dec(.x$start)
      end_val <- parse_time_dec(.x$end)
      if (is.na(start_val)) start_val <- 0
      if (is.na(end_val)) end_val <- 0

      tibble(
        bad = res_content$pool,
        dag = dow_val,
        date = date_str,
        activity = str_squish(as.character(.x$activity %||% "")),
        extra = str_squish(as.character(.x$extra %||% "")),
        start = start_val,
        end = end_val
      )
    })
  })

  all_schedules
}

# ==============================================================================
# 2. Het Marnix (Live AJAX API - full 2 weeks including holidays & closures)
# ==============================================================================
get_marnix_timetable <- function() {
  url <- "https://hetmarnix.nl/wp-admin/admin-ajax.php"

  start_date <- floor_date(Sys.Date(), "week", week_start = 1)
  end_date <- start_date + days(13)

  params <- list(
    action = "getlessons",
    start = format(start_date, "%Y-%m-%dT00:00:00Z"),
    end = format(end_date, "%Y-%m-%dT23:59:59Z")
  )

  response <- safe_get(url, query = params, timeout_sec = 25, retries = 2)
  if (is.null(response) || status_code(response) != 200) return(NULL)

  marnixres <- tryCatch(content(response, "parsed"), error = function(e) NULL)
  if (is.null(marnixres) || length(marnixres) == 0) return(NULL)

  map_dfr(marnixres, ~{
    item <- purrr::flatten(.x)
    if (is.null(item$start) || is.null(item$title)) return(NULL)

    start_time <- suppressWarnings(ymd_hms(item$start))
    end_time <- suppressWarnings(ymd_hms(item$end))
    if (is.na(start_time) || is.na(end_time)) return(NULL)

    title_str <- str_squish(as.character(item$title))
    extra_str <- ""
    if (str_detect(tolower(title_str), "gesloten") && !is.null(item$content)) {
      clean_content <- str_squish(str_replace_all(as.character(item$content), "<[^>]+>", " "))
      if (nzchar(clean_content) && nchar(clean_content) <= 140) {
        extra_str <- clean_content
      }
    }

    slot_date <- as.Date(start_time)

    tibble(
      bad = "Het Marnix",
      dag = get_dutch_day_name(slot_date),
      date = as.character(slot_date),
      activity = title_str,
      extra = extra_str,
      start = hour(start_time) + minute(start_time) / 60,
      end = hour(end_time) + minute(end_time) / 60
    )
  })
}

# ==============================================================================
# 3. Duranbad (Diemen) - Plain HTML + full Roosterwijzigingen table & date parser
# ==============================================================================
get_duranbad_timetable <- function() {
  base_url <- "https://www.diemen.nl/zwembad"
  main_url <- paste0(base_url, "/Openingstijden")
  changes_url <- paste0(base_url, "/Roosterwijzigingen")

  message("Fetching Duranbad (Diemen)...")
  target_dates <- get_target_dates(include_current_week_start = TRUE)
  today <- Sys.Date()

  # Extract clean line-by-line text preserving <br> inside <p>, <td>, <th>, <li>, <h*>
  extract_html_lines <- function(html_doc, css_selector = "main p, main td, main th, main h2, main h3, main h4, main li") {
    nodes <- html_doc %>% html_elements(css_selector)
    if (length(nodes) == 0) {
      nodes <- html_doc %>% html_elements("p, td, th, h2, h3, h4")
    }
    lines <- unlist(map(nodes, function(node) {
      raw_html <- as.character(node)
      raw_html <- str_replace_all(raw_html, "(?i)<br\\s*/?>", "\n")
      raw_html <- str_replace_all(raw_html, "(?i)</p>", "\n")
      txt <- tryCatch(
        read_html(paste0("<div>", raw_html, "</div>")) %>% html_text(),
        error = function(e) str_replace_all(raw_html, "<[^>]+>", " ")
      )
      str_split(txt, "\n")[[1]]
    }))
    lines <- str_replace_all(lines, "\\u00a0", " ")
    lines <- str_squish(lines)
    lines[nzchar(lines)]
  }

  # Split a single Duranbad slot line into 1 or 2 sessions (handles combined Banenzwemmen + Recreatie zwemmen)
  parse_duranbad_slot_line <- function(line, current_day, slot_date) {
    # Match "HH:MM-HH:MM uur ...", "HH.MM-HH.MM uur ...", or missing hyphen typo "12.15 15.00 uur ..."
    time_pattern <- "^(\\d{1,2})[:\\.](\\d{2})\\s*(?:-|\\u2013|\\s+)\\s*(\\d{1,2})[:\\.](\\d{2})\\s*uur\\s*(.+)$"
    tm <- str_match(line, time_pattern)
    if (is.na(tm[1, 1])) return(NULL)

    start_val <- as.numeric(tm[1, 2]) + as.numeric(tm[1, 3]) / 60
    end_val <- as.numeric(tm[1, 4]) + as.numeric(tm[1, 5]) / 60
    act_raw <- str_squish(tm[1, 6])

    # Split if both Banenzwemmen and Recreatie(f) zwemmen appear on the same time line
    dual_match <- str_match(
      act_raw,
      "(?i)^(Banen\\s*zwemmen(?:\\s*\\([^)]*\\))?)\\s+(Recreatie(?:f)?\\s*zwemmen.*)$"
    )
    dual_match_rev <- str_match(
      act_raw,
      "(?i)^(Recreatie(?:f)?\\s*zwemmen(?:\\s*\\([^)]*\\))?)\\s+(Banen\\s*zwemmen.*)$"
    )

    segments <- if (!is.na(dual_match[1, 1])) {
      c(str_squish(dual_match[1, 2]), str_squish(dual_match[1, 3]))
    } else if (!is.na(dual_match_rev[1, 1])) {
      c(str_squish(dual_match_rev[1, 2]), str_squish(dual_match_rev[1, 3]))
    } else {
      act_raw
    }

    map_dfr(segments, function(seg) {
      activity <- seg
      extra <- ""

      paren_match <- str_match(seg, "^([^(]+)\\(([^)]+)\\)(.*)$")
      if (!is.na(paren_match[1, 1])) {
        activity <- str_squish(paren_match[1, 2])
        extra <- str_squish(paste(paren_match[1, 3], paren_match[1, 4]))
      }

      if (str_detect(seg, "(?i)Let op")) {
        letop_match <- str_match(seg, "(?i)(.+?)\\s*Let op:?\\s*(.+)")
        if (!is.na(letop_match[1, 1])) {
          activity <- str_squish(letop_match[1, 2])
          extra <- str_squish(paste(extra, "Let op:", str_squish(letop_match[1, 3])))
        }
      }

      activity <- str_replace(activity, "(?i)Banen\\s+zwemmen", "Banenzwemmen")
      activity <- str_replace(activity, "(?i)Recreatie\\s+zwemmen", "Recreatief zwemmen")

      tibble(
        bad = "Duranbad (Diemen)",
        dag = current_day,
        date = as.character(slot_date),
        activity = str_squish(activity),
        extra = str_squish(extra),
        start = start_val,
        end = end_val
      )
    })
  }

  # 1) Parse regular weekly schedule from /Openingstijden
  main_resp <- safe_get(main_url, timeout_sec = 20, retries = 2)
  regular_schedule <- NULL
  if (!is.null(main_resp) && status_code(main_resp) == 200) {
    main_html <- read_html(content(main_resp, "text", encoding = "UTF-8"))
    lines <- extract_html_lines(main_html, "main p, main td")
    day_pat <- paste0("^(", paste(zwemsterdam_day_names, collapse = "|"), ")\\b")

    current_day <- NULL
    reg_slots <- list()
    for (line in lines) {
      dm <- str_match(line, day_pat)
      if (!is.na(dm[1, 1]) && nchar(line) <= 25) {
        current_day <- dm[1, 2]
        next
      }
      if (is.null(current_day)) next
      # Expand this weekday across all matching dates in target_dates
      matching_dates <- target_dates[get_dutch_day_name(target_dates) == current_day]
      for (md_str in as.character(matching_dates)) {
        parsed <- parse_duranbad_slot_line(line, current_day, as.Date(md_str))
        if (!is.null(parsed) && nrow(parsed) > 0) {
          reg_slots[[length(reg_slots) + 1]] <- parsed
        }
      }
    }
    if (length(reg_slots) > 0) {
      regular_schedule <- bind_rows(reg_slots)
    }
  } else {
    message("Could not fetch Duranbad main Openingstijden page")
  }

  # 2) Proactively fetch /Roosterwijzigingen and parse date-specific holiday/special overrides
  changes_schedule <- NULL
  override_dates <- as.Date(character())
  changes_resp <- safe_get(changes_url, timeout_sec = 20, retries = 2)
  if (!is.null(changes_resp) && status_code(changes_resp) == 200) {
    changes_html <- read_html(content(changes_resp, "text", encoding = "UTF-8"))
    lines <- extract_html_lines(changes_html, "main table td, main table th, main p, main h4")

    # Detect overall notice / range header
    full_text <- paste(lines, collapse = " ")
    changes_range <- extract_dutch_date_range(full_text, ref_date = today)
    header_line <- lines[str_detect(tolower(lines), "openingstijden|roosterwijziging|vakantie|feestdag")][1]

    month_pat <- paste(names(dutch_months_map), collapse = "|")
    # Matches single-date ("Maandag 21 december") and multi-date ("Maandag 22 en 29 december", "Vrijdag 25 & 26 december") headers
    day_date_pat <- paste0(
      "(?i)^(", paste(zwemsterdam_day_names, collapse = "|"), ")\\s+",
      "(\\d{1,2}(?:\\s*(?:,|en|&)\\s*\\d{1,2})*)\\s+(",
      month_pat, ")(?:\\s+(20\\d{2}))?(.*)$"
    )

    current_day <- NULL
    current_dates <- as.Date(character())
    current_day_has_slots <- FALSE
    day_notes <- character()
    change_slots <- list()

    flush_closed_if_needed <- function() {
      if (length(current_dates) > 0 && !current_day_has_slots && length(day_notes) > 0) {
        note_str <- str_squish(paste(day_notes, collapse = " - "))
        if (str_detect(tolower(note_str), "gesloten|kerstdag|nieuwjaar|paasdag|pinkster|koningsdag|hemelvaart|feestdag")) {
          for (cd_str in as.character(current_dates)) {
            cd_obj <- as.Date(cd_str)
            change_slots[[length(change_slots) + 1]] <<- tibble(
              bad = "Duranbad (Diemen)",
              dag = get_dutch_day_name(cd_obj),
              date = cd_str,
              activity = "Gesloten",
              extra = note_str,
              start = 0,
              end = 24
            )
          }
        }
      }
    }

    for (line in lines) {
      ddm <- str_match(line, day_date_pat)
      if (!is.na(ddm[1, 1])) {
        flush_closed_if_needed()
        current_day <- str_to_title(ddm[1, 2])
        yr <- suppressWarnings(as.integer(ddm[1, 5]))
        # Use detected range year context when year is omitted on the day header
        ref_d <- if (!is.null(changes_range)) changes_range$start else today
        day_nums <- as.integer(str_extract_all(ddm[1, 3], "\\d{1,2}")[[1]])
        resolved_vec <- as.Date(character())
        for (dn in day_nums) {
          rd <- resolve_dutch_date(dn, ddm[1, 4], yr, ref_date = ref_d)
          if (!is.na(rd)) resolved_vec <- c(resolved_vec, rd)
        }
        current_dates <- unique(resolved_vec)
        current_day_has_slots <- FALSE
        day_notes <- character()
        if (length(current_dates) > 0) {
          override_dates <- c(override_dates, current_dates)
        }
        trailing <- str_squish(ddm[1, 6])
        if (nzchar(trailing)) day_notes <- c(day_notes, trailing)
        next
      }

      if (length(current_dates) == 0) next

      matched_any <- FALSE
      for (cd_str in as.character(current_dates)) {
        cd_obj <- as.Date(cd_str)
        parsed <- parse_duranbad_slot_line(line, get_dutch_day_name(cd_obj), cd_obj)
        if (!is.null(parsed) && nrow(parsed) > 0) {
          change_slots[[length(change_slots) + 1]] <- parsed
          matched_any <- TRUE
        }
      }
      if (matched_any) {
        current_day_has_slots <- TRUE
      } else if (str_detect(tolower(line), "gesloten|kerstdag|nieuwjaar|paasdag|pinkster|koningsdag|hemelvaart")) {
        day_notes <- c(day_notes, line)
      }
    }
    flush_closed_if_needed()

    if (length(change_slots) > 0) {
      changes_schedule <- bind_rows(change_slots) %>%
        filter(as.Date(.data$date) %in% target_dates)

      # Check whether the override dates overlap our target window
      override_dates <- unique(override_dates[override_dates %in% target_dates])
      if (length(override_dates) > 0) {
        message(paste("Applied", nrow(changes_schedule), "Duranbad Roosterwijzigingen slots across", length(override_dates), "dates"))
        add_pool_notice(
          pool = "Duranbad (Diemen)",
          title = if (!is.na(header_line) && nzchar(header_line)) str_trunc(header_line, 90) else "Aangepast rooster (Roosterwijzigingen)",
          summary = "Aangepaste openingstijden zijn verwerkt vanuit de pagina Roosterwijzigingen.",
          url = changes_url,
          type = "holiday"
        )
      }
    }
  }

  # Combine: Roosterwijzigingen takes precedence on every date it covers
  combined <- regular_schedule
  if (length(override_dates) > 0) {
    override_strs <- as.character(override_dates)
    if (!is.null(combined) && nrow(combined) > 0) {
      combined <- combined %>% filter(!.data$date %in% override_strs)
    }
    combined <- bind_rows(combined, changes_schedule)
  }

  if (!is.null(combined) && nrow(combined) > 0) {
    combined <- combined %>%
      distinct(date, activity, extra, start, end, .keep_all = TRUE) %>%
      arrange(date, start)
    message(paste("Found", nrow(combined), "slots for Duranbad"))
  }

  combined
}

# ==============================================================================
# 4. Zwembad De Meerkamp (Amstelveen) - Modern Events Calendar + holiday closures
# ==============================================================================
get_meerkamp_timetable <- function() {
  main_url <- "https://amstelveensport.nl/zwembad-de-meerkamp/"
  ajax_url <- "https://amstelveensport.nl/wp-admin/admin-ajax.php"

  message("Fetching De Meerkamp (Amstelveen)...")

  # amstelveensport.nl runs SiteGround Anti-Bot AI which rejects spoofed Chrome UAs paired with libcurl TLS;
  # using default httr/libcurl UA succeeds cleanly on attempt 1.
  response <- safe_get(main_url, timeout_sec = 25, retries = 2, use_default_ua = TRUE)
  if (is.null(response) || status_code(response) != 200) {
    message("Could not fetch De Meerkamp schedule")
    return(NULL)
  }

  page_content <- content(response, "text", encoding = "UTF-8")
  page_html <- read_html(page_content)
  target_dates <- get_target_dates(include_current_week_start = FALSE)

  # Check for "Aangepaste openingstijden" notice block on the page (only emit if active for target_dates)
  notice_blocks <- page_html %>% html_elements(".elementor-widget-text-editor") %>% html_text2()
  adj_block <- notice_blocks[str_detect(tolower(notice_blocks), "aangepaste openingstijden")][1]
  if (!is.na(adj_block) && nzchar(adj_block)) {
    clean_notice <- str_squish(str_replace_all(adj_block, "\\u2013|\\u2014", "-"))
    mentioned_dates <- unique(c(
      extract_dutch_dates_from_text(clean_notice, ref_date = Sys.Date()),
      match_holiday_label_dates(tolower(clean_notice), target_dates)
    ))
    if (length(mentioned_dates) == 0 || any(mentioned_dates %in% target_dates)) {
      add_pool_notice(
        pool = "De Meerkamp (Amstelveen)",
        title = "Aangepaste openingstijden",
        summary = str_trunc(clean_notice, 220),
        url = main_url,
        type = "holiday"
      )
    }
  }

  parse_time_dec <- function(hours, minutes) {
    as.numeric(hours) + as.numeric(minutes) / 60
  }

  parse_meerkamp_events <- function(html_content) {
    articles <- html_content %>% html_elements("article.mec-timetable-event")
    if (length(articles) == 0) return(NULL)

    map_dfr(articles, function(article) {
      class_attr <- html_attr(article, "class") %||% ""
      date_match <- str_match(class_attr, "mec-timetable-day-[^-]+-(\\d{8})")
      if (is.na(date_match[1, 2])) return(NULL)

      slot_date <- as.Date(date_match[1, 2], "%Y%m%d")
      time_text <- article %>%
        html_element(".mec-timetable-event-time span") %>%
        html_text2() %||% ""

      title_text <- article %>%
        html_element(".mec-timetable-event-title") %>%
        html_text2() %||% ""
      title_text <- title_text %>%
        str_replace_all("\\u00a0", " ") %>%
        str_replace_all("\\u2013|\\u2014|\\u2212", "-") %>%
        str_replace_all("\\r", "\n")

      title_lines <- str_split(title_text, "\n+")[[1]] %>%
        str_squish()
      title_lines <- title_lines[nzchar(title_lines) & !str_detect(tolower(title_lines), "^meer informatie")]
      if (length(title_lines) == 0) return(NULL)

      full_title <- paste(title_lines, collapse = " ")
      time_match <- str_match(time_text, "(\\d{1,2}):(\\d{2})\\s*[-\\u2013]\\s*(\\d{1,2}):(\\d{2})")

      # Handle all-day closure notices like "Tweede Kerstdag: het zwembad is gesloten"
      if (is.na(time_match[1, 1])) {
        if (str_detect(tolower(full_title), "gesloten")) {
          return(tibble(
            bad = "De Meerkamp (Amstelveen)",
            dag = get_dutch_day_name(slot_date),
            date = as.character(slot_date),
            activity = "Gesloten",
            extra = full_title,
            start = 0,
            end = 24
          ))
        }
        # Skip non-session all-day banners such as "Kerstvakantie"
        return(NULL)
      }

      start <- parse_time_dec(time_match[1, 2], time_match[1, 3])
      end <- parse_time_dec(time_match[1, 4], time_match[1, 5])
      if (end < start) end <- end + 24

      tibble(
        bad = "De Meerkamp (Amstelveen)",
        dag = get_dutch_day_name(slot_date),
        date = as.character(slot_date),
        activity = title_lines[1],
        extra = if (length(title_lines) > 1) paste(title_lines[-1], collapse = " ") else "",
        start = start,
        end = end
      )
    })
  }

  all_sessions <- parse_meerkamp_events(page_html)

  # Load next month via MEC AJAX endpoint if the target window crosses a month boundary
  atts <- str_match(page_content, 'atts:\\s*"([^"]+)"')[1, 2]
  if (!is.na(atts) && !is.null(all_sessions)) {
    loaded_months <- unique(format(as.Date(all_sessions$date), "%Y-%m"))
    target_months <- unique(format(target_dates, "%Y-%m"))
    missing_months <- setdiff(target_months, loaded_months)

    for (month_id in missing_months) {
      year_str <- str_sub(month_id, 1, 4)
      month_str <- str_sub(month_id, 6, 7)
      body <- paste0(
        "action=mec_timetable_load_month",
        "&mec_year=", year_str,
        "&mec_month=", month_str,
        "&mec_week=1&",
        atts,
        "&apply_sf_date=0"
      )

      ajax_response <- safe_post(
        ajax_url,
        body = body,
        encode = "raw",
        content_type_hdr = "application/x-www-form-urlencoded; charset=UTF-8",
        headers_vec = c(
          "Accept" = "application/json, text/javascript, */*; q=0.01",
          "Referer" = main_url,
          "X-Requested-With" = "XMLHttpRequest"
        ),
        timeout_sec = 25,
        retries = 2,
        use_default_ua = TRUE
      )

      if (!is.null(ajax_response) && status_code(ajax_response) == 200) {
        ajax_content <- content(ajax_response, "text", encoding = "UTF-8")
        ajax_data <- tryCatch(jsonlite::fromJSON(ajax_content), error = function(e) NULL)
        if (!is.null(ajax_data$month)) {
          month_html <- read_html(paste0("<div>", ajax_data$month, "</div>"))
          all_sessions <- bind_rows(all_sessions, parse_meerkamp_events(month_html))
        }
      }
    }
  }

  if (!is.null(all_sessions) && nrow(all_sessions) > 0) {
    all_sessions <- all_sessions %>%
      distinct(date, activity, start, end, .keep_all = TRUE) %>%
      filter(as.Date(date) %in% target_dates) %>%
      arrange(date, start)

    message(paste("Found", nrow(all_sessions), "slots for De Meerkamp"))
  }

  all_sessions
}

# ==============================================================================
# Helper: Fetch Sportfondsen __NEXT_DATA__ JSON + active holiday articles/PDFs
# ==============================================================================
fetch_sportfondsen_next_data <- function(url) {
  res <- safe_get(url, timeout_sec = 25, retries = 2)
  if (is.null(res) || status_code(res) != 200) return(NULL)

  page_content <- content(res, "text", encoding = "UTF-8")
  next_data <- str_extract(page_content, '<script id="__NEXT_DATA__" type="application/json">[^<]+</script>')
  if (is.na(next_data)) return(NULL)

  json_str <- str_replace_all(next_data, '<script id="__NEXT_DATA__" type="application/json">|</script>', '')
  tryCatch(jsonlite::fromJSON(json_str, simplifyVector = FALSE), error = function(e) NULL)
}

# Parse Sportfondsen holiday notice text (HTML body or PDF text) into concrete date rules
parse_sportfondsen_holiday_rules <- function(text, pool_name, target_dates, base_sessions) {
  clean_text <- str_replace_all(as.character(text %||% ""), "(?i)</(p|li|div|h[1-6]|tr)>|<br\\s*/?>", "\n")
  # Only strip real HTML tags (starting with <letter or </letter), never unicode escapes
  clean_text <- str_replace_all(clean_text, "</?[a-zA-Z][^>]*>", " ")
  clean_text <- str_replace_all(clean_text, "\\u00a0|&nbsp;", " ")
  # Normalize Unicode dashes to ASCII hyphen so time-range matching is locale-proof
  clean_text <- str_replace_all(clean_text, "\\u2013|\\u2014|\\u2212", "-")
  lines <- str_squish(str_split(clean_text, "\n")[[1]])
  lines <- lines[nzchar(lines)]
  full_text <- paste(lines, collapse = "\n")
  full_lower <- tolower(full_text)

  closed_dates <- as.Date(character())
  closed_reasons <- list()
  early_close_map <- list()
  custom_day_sessions <- list()

  # Check if article specifies an overall active period (e.g. "21 december 2026 t/m 3 januari 2027")
  period_range <- extract_dutch_date_range(full_text, ref_date = Sys.Date())
  period_dates <- if (!is.null(period_range)) {
    target_dates[target_dates >= period_range$start & target_dates <= period_range$end]
  } else {
    as.Date(character())
  }

  # 1) Parse line-pair format (common in Feestdagen PDFs like Mercator) AND multi-sentence prose
  #    Split multi-sentence paragraphs first so rules on sentence 2 don't bleed into sentence 1 dates!
  expanded_lines <- unlist(map(lines, function(ln) {
    sents <- str_squish(str_split(ln, "(?<=[\\.!\\?])\\s+(?=[A-Z0-9])")[[1]])
    sents[nzchar(sents)]
  }))
  expanded_lines <- expanded_lines[nzchar(expanded_lines)]

  in_closed_list <- FALSE
  i <- 1
  while (i <= length(expanded_lines)) {
    cur_line <- expanded_lines[i]
    cur_lower <- tolower(cur_line)

    # Track bulleted closure lists introduced by headings like "Op de volgende dagen is ... volledig gesloten:"
    if (str_detect(cur_lower, "gesloten\\s*:$")) {
      in_closed_list <- TRUE
      i <- i + 1
      next
    }

    # Check if this line mentions concrete holiday/date labels
    label_dates <- unique(c(
      match_holiday_label_dates(cur_lower, target_dates),
      extract_dutch_dates_from_text(cur_line, ref_date = Sys.Date())
    ))
    label_dates <- label_dates[label_dates %in% target_dates]

    # If inside a bulleted "volledig gesloten:" list and line is a short date item (e.g. "25 december 2026;")
    if (in_closed_list && length(label_dates) > 0 && nchar(cur_line) <= 35 &&
        !str_detect(cur_lower, "open|uur|t/m|tot en met")) {
      for (d_str in as.character(label_dates)) {
        closed_dates <- c(closed_dates, as.Date(d_str))
        closed_reasons[[d_str]] <- paste0("Volledig gesloten (", str_remove(cur_line, "[;\\.]+$"), ")")
      }
      i <- i + 1
      next
    } else if (in_closed_list && length(label_dates) == 0) {
      in_closed_list <- FALSE
    }

    if (length(label_dates) > 0) {
      # Skip prose lines that merely mention an overall vacation date range ("21 december t/m 3 januari")
      # without stating a closure/time rule on the same sentence
      is_range_intro <- str_detect(cur_lower, "t/m|tot en met") &&
        !str_detect(cur_lower, "gesloten|vervallen|sluiten|\\d{1,2}[:\\.]\\d{2}")
      if (is_range_intro) {
        i <- i + 1
        next
      }

      next_line <- if (i < length(expanded_lines)) expanded_lines[i + 1] else ""
      next_lower <- tolower(next_line)
      next_is_label <- length(match_holiday_label_dates(next_lower, target_dates)) > 0
      # Only pair with next line when current line is a short standalone label (like "Tweede kerstdag")
      # and next line is a concrete rule (not a list header ending with ":")
      has_rule_on_cur <- str_detect(cur_lower, "gesloten|vervallen|sluiten|\\d{1,2}[:\\.]\\d{2}")
      can_lookahead <- !has_rule_on_cur &&
        nchar(cur_line) <= 45 &&
        !str_detect(cur_line, "[\\.:]$") &&
        nzchar(next_line) &&
        !next_is_label &&
        !str_detect(next_line, ":$")

      rule_text <- if (can_lookahead) {
        i <- i + 1
        next_line
      } else {
        cur_line
      }
      rule_lower <- tolower(rule_text)

      # Case A: Early close ("vanaf 16.00 uur gesloten" / "sluiten we om 13.00 uur" / "open tot 16:00 uur")
      early_m <- str_match(rule_lower, "(?:vanaf|sluiten\\s+we\\s+om|open\\s+tot|tot)\\s+(\\d{1,2})[:\\.](\\d{2})\\s*uur")
      if (!is.na(early_m[1, 1]) && str_detect(rule_lower, "gesloten|sluiten|open\\s+tot")) {
        cutoff <- as.numeric(early_m[1, 2]) + as.numeric(early_m[1, 3]) / 60
        for (d_str in as.character(label_dates)) {
          early_close_map[[d_str]] <- list(
            cutoff = cutoff,
            reason = if (cur_line == rule_text) cur_line else str_squish(paste0(cur_line, ": ", rule_text))
          )
        }
      } else if (str_detect(rule_lower, "in de avond|avond\\s+gesloten") && str_detect(rule_lower, "gesloten|vervallen")) {
        # Evening closure (e.g. Sporthoeve "Op 24 en 31 december vervallen ... in de avond")
        for (d_str in as.character(label_dates)) {
          early_close_map[[d_str]] <- list(
            cutoff = 18.0,
            reason = "Avondprogramma vervalt (feestdag)"
          )
        }
      } else if (str_detect(rule_lower, "(\\d{1,2})[:\\.](\\d{2})\\s*(?:-|tot)\\s*(\\d{1,2})[:\\.](\\d{2})") &&
                 !str_detect(rule_lower, "zwemles")) {
        # Case B: Specific replacement opening hours on that holiday (e.g. "10.00 - 13.00 uur banenzwemmen + fitness")
        tm <- str_match(rule_text, "(\\d{1,2})[:\\.](\\d{2})\\s*(?:-|tot)\\s*(\\d{1,2})[:\\.](\\d{2})\\s*(?:uur)?\\s*(.*)")
        if (!is.na(tm[1, 1])) {
          s_t <- as.numeric(tm[1, 2]) + as.numeric(tm[1, 3]) / 60
          e_t <- as.numeric(tm[1, 4]) + as.numeric(tm[1, 5]) / 60
          act_desc <- str_squish(tm[1, 6])
          act_label <- if (str_detect(tolower(act_desc), "banen")) "Banenzwemmen" else if (nzchar(act_desc)) str_to_sentence(act_desc) else "Aangepaste openingstijden"
          for (d_str in as.character(label_dates)) {
            d_obj <- as.Date(d_str)
            custom_day_sessions[[d_str]] <- tibble(
              bad = pool_name,
              dag = get_dutch_day_name(d_obj),
              date = d_str,
              activity = act_label,
              crowd = "",
              extra = paste0("Feestdagenrooster (", cur_line, if (nzchar(act_desc)) paste0(": ", act_desc) else "", ")"),
              start = s_t,
              end = e_t
            )
          }
        }
      } else if (str_detect(rule_lower, "gesloten") && !str_detect(rule_lower, "vanaf|tot\\s+\\d|avond")) {
        # Case C: Full-day closure (including multi-day closed ranges like "gesloten van 25 december t/m 1 januari")
        closed_range <- extract_dutch_date_range(cur_line, ref_date = Sys.Date())
        if (!is.null(closed_range)) {
          rng_days <- seq(closed_range$start, closed_range$end, by = "1 day")
          rng_days <- rng_days[rng_days %in% target_dates]
          if (length(rng_days) > 0) label_dates <- unique(c(label_dates, rng_days))
        }
        for (d_str in as.character(label_dates)) {
          closed_dates <- c(closed_dates, as.Date(d_str))
          closed_reasons[[d_str]] <- if (cur_line == rule_text) cur_line else str_squish(paste0(cur_line, " - ", rule_text))
        }
      }
    }

    i <- i + 1
  }

  # 2) Handle vacation-wide daily banenzwemmen override (e.g. Sportfondsenbad Oost Kerstvakantie:
  #    "Je bent in deze periode dagelijks welkom voor banenzwemmen tussen 08:30 tot 13:00 uur."
  #    + broader Dutch phrasings like "elke dag banenzwemmen van 08:30 tot 13:00 uur")
  if (length(period_dates) > 0) {
    daily_banen <- str_match(
      full_lower,
      "(?:dagelijks|elke\\s+dag|iedere\\s+dag)[^\\.\\n]{0,45}banenzwemmen[^\\.\\n]{0,25}(?:tussen|van)\\s+(\\d{1,2})[:\\.](\\d{2})\\s*(?:tot|en|t/m|-)\\s*(\\d{1,2})[:\\.](\\d{2})\\s*uur"
    )
    cancels_groups <- str_detect(full_lower, "vervallen.*groepsactiviteiten|geen\\s+groepsactiviteiten|groepslessen\\s+vervallen")
    if (!is.na(daily_banen[1, 1])) {
      s_t <- as.numeric(daily_banen[1, 2]) + as.numeric(daily_banen[1, 3]) / 60
      e_t <- as.numeric(daily_banen[1, 4]) + as.numeric(daily_banen[1, 5]) / 60
      for (d_str in as.character(period_dates)) {
        d_obj <- as.Date(d_str)
        if (d_obj %in% closed_dates || !is.null(custom_day_sessions[[d_str]])) next
        day_df <- tibble(
          bad = pool_name,
          dag = get_dutch_day_name(d_obj),
          date = d_str,
          activity = "Banenzwemmen",
          crowd = "",
          extra = "Vakantierooster (aangepaste openingstijden)",
          start = s_t,
          end = e_t
        )
        # Keep non-cancelled recreational sessions (e.g. Vrijzwemmen) from base_sessions if any
        if (!is.null(base_sessions) && nrow(base_sessions) > 0 && cancels_groups) {
          rec_rows <- base_sessions %>%
            filter(.data$date == d_str, str_detect(tolower(.data$activity), "vrijzwem|recreat|familie"))
          day_df <- bind_rows(day_df, rec_rows)
        }
        custom_day_sessions[[d_str]] <- day_df
      }
    }
  }

  list(
    closed_dates = unique(closed_dates),
    closed_reasons = closed_reasons,
    early_close_map = early_close_map,
    custom_day_sessions = custom_day_sessions
  )
}

# Inspect a Sportfondsen site for active urgentarticle AND holiday latestNews articles (deduplicated)
check_sportfondsen_holiday_articles <- function(base_url, pool_name, page_data, target_dates, base_sessions) {
  pp <- page_data$props$pageProps
  article_urls <- character()
  article_titles <- character()
  article_is_urgent <- logical()

  add_candidate <- function(u, title, is_urg) {
    norm_u <- str_remove(as.character(u %||% ""), paste0("^", str_replace_all(base_url, "([\\W])", "\\\\\\1")))
    if (!nzchar(norm_u) || norm_u %in% article_urls) return(invisible(NULL))
    article_urls <<- c(article_urls, norm_u)
    article_titles <<- c(article_titles, as.character(title %||% "Aangepast rooster"))
    article_is_urgent <<- c(article_is_urgent, isTRUE(is_urg))
  }

  # 1) Check urgentarticle banner
  urgent <- pp$urgentarticle
  if (!is.null(urgent) && isTRUE(urgent$live) && !is.null(urgent$urgentArticle$url)) {
    u_title <- as.character(urgent$urgentArticle$title %||% "Aangepast rooster")
    u_url <- as.character(urgent$urgentArticle$url)
    if (str_detect(tolower(u_title), "feest|kerst|vakantie|rooster|openingstijd|gesloten|paas|pinkster|hemelvaart|zomer|herfst|voorjaar|mei")) {
      add_candidate(u_url, u_title, TRUE)
    }
  }

  # 2) Also check homepage latestNews (even if urgentarticle exists, deduplicated by URL)
  home_data <- fetch_sportfondsen_next_data(paste0(base_url, "/"))
  if (!is.null(home_data)) {
    home_json <- jsonlite::toJSON(home_data$props$pageProps, auto_unbox = TRUE)
    news_urls <- str_extract_all(
      home_json,
      '"url":"(/nieuws/[^"]*(?:kerst|feest|vakantie|aangepast-rooster|openingstijd|gesloten)[^"]*)"'
    )[[1]]
    if (length(news_urls) > 0) {
      extracted <- unique(str_match(news_urls, '"url":"([^"]+)"')[, 2])
      # Skip zwemles-only posts if we already found general schedule posts
      extracted <- extracted[order(str_detect(tolower(extracted), "zwemles"))]
      for (nu in head(extracted, 2)) {
        if (!str_detect(tolower(nu), "zwemles")) {
          add_candidate(nu, "Aangepast vakantierooster", FALSE)
        }
      }
    }
  }

  if (length(article_urls) == 0) return(base_sessions)

  updated_sessions <- base_sessions
  for (idx in seq_along(article_urls)) {
    rel_url <- article_urls[idx]
    full_art_url <- if (str_starts(rel_url, "http")) rel_url else paste0(base_url, rel_url)
    art_data <- fetch_sportfondsen_next_data(full_art_url)
    if (is.null(art_data)) next

    art_page <- art_data$props$pageProps$page
    art_title <- as.character(art_page$title %||% article_titles[idx])
    art_body <- as.character(art_page$body %||% "")

    # Check if the article links to a holiday schedule PDF (like Mercator's Feestdagen_rooster_2026.pdf)
    pdf_text <- ""
    if (!is.null(art_page$button) && length(art_page$button) > 0) {
      for (btn in art_page$button) {
        if (!is.null(btn$link) && length(btn$link) > 0) {
          for (lnk in btn$link) {
            u <- as.character(lnk$url %||% "")
            if (str_detect(tolower(u), "\\.pdf$")) {
              extracted_pdf <- extract_pdf_text_from_url(u)
              if (!is.null(extracted_pdf)) {
                pdf_text <- paste(pdf_text, extracted_pdf, sep = "\n")
              }
            }
          }
        }
      }
    }

    combined_text <- paste(art_title, art_body, pdf_text, sep = "\n")
    # Also include page.introduction if it mentions the date range (like Oost's "21 december 2026 t/m 3 januari 2027")
    if (!is.null(art_page$introduction)) {
      combined_text <- paste(as.character(art_page$introduction), combined_text, sep = "\n")
    }

    # Check if the article is actually relevant to our current 2-week target window
    rules <- parse_sportfondsen_holiday_rules(combined_text, pool_name, target_dates, updated_sessions)
    has_active_override <- length(rules$closed_dates) > 0 ||
      length(rules$early_close_map) > 0 ||
      length(rules$custom_day_sessions) > 0

    period_range <- extract_dutch_date_range(combined_text, ref_date = Sys.Date())
    in_period <- !is.null(period_range) && any(target_dates >= period_range$start & target_dates <= period_range$end)
    # Only emit notice when active now (or an urgent banner without an expired period range)
    urgent_without_expired_range <- isTRUE(article_is_urgent[idx]) && (is.null(period_range) || in_period)

    if (has_active_override || in_period || urgent_without_expired_range) {
      clean_summary <- str_squish(str_replace_all(paste(art_body, pdf_text), "</?[a-zA-Z][^>]*>", " "))
      clean_summary <- str_replace_all(clean_summary, "\\u2013|\\u2014|\\u2212", "-")
      add_pool_notice(
        pool = pool_name,
        title = art_title,
        summary = str_trunc(clean_summary, 200),
        url = full_art_url,
        type = "holiday"
      )
    }

    if (has_active_override) {
      message(paste(
        "Applied holiday overrides for", pool_name, "from", art_title,
        sprintf("(closed=%d, early=%d, custom=%d)",
                length(rules$closed_dates), length(rules$early_close_map), length(rules$custom_day_sessions))
      ))
      updated_sessions <- apply_holiday_overrides(
        updated_sessions,
        pool_name = pool_name,
        closed_dates = rules$closed_dates,
        closed_reasons = rules$closed_reasons,
        early_close_map = rules$early_close_map,
        custom_day_sessions = rules$custom_day_sessions
      )
    }
  }

  updated_sessions
}

# ==============================================================================
# 5. Sportfondsen Pools (Oost, Mercator) - Live __NEXT_DATA__ + holiday parser
# ==============================================================================
get_sportfondsen_timetable <- function(base_url, pool_name, schedule_path = "/tijden-tarieven/") {
  full_url <- paste0(base_url, schedule_path)
  message(paste("Fetching", pool_name, "from", full_url))

  data <- fetch_sportfondsen_next_data(full_url)
  if (is.null(data)) {
    message(paste("Could not fetch/parse __NEXT_DATA__ for", pool_name))
    return(NULL)
  }

  tryCatch({
    epp <- data$props$pageProps$extraPageProps
    slots <- epp$scheduleData$timeSlots
    if (is.null(slots)) slots <- data$props$pageProps$scheduleData$timeSlots

    if (is.null(slots) || length(slots) == 0) {
      message(paste("No schedule data found for", pool_name))
      return(NULL)
    }

    message(paste("Found", length(slots), "weekly time slots for", pool_name))

    target_dates <- get_target_dates(include_current_week_start = TRUE)

    weekly_df <- map_dfr(slots, ~{
      use_alt <- isTRUE(.x$unusualOpeningTimes) && !is.null(.x$alternateStartTime) && !is.null(.x$alternateEndTime)
      s_raw <- if (use_alt) .x$alternateStartTime else .x$startTime
      e_raw <- if (use_alt) .x$alternateEndTime else .x$endTime
      if (is.null(s_raw) || is.null(e_raw)) return(NULL)

      tibble(
        dag = str_to_title(as.character(.x$day)),
        activity = if (!is.null(.x$activitySchedule$activity$title)) as.character(.x$activitySchedule$activity$title) else "Onbekend",
        crowd = if (!is.null(.x$occupationDisplay)) as.character(.x$occupationDisplay) else "",
        extra = if (use_alt) "Aangepaste openingstijden" else "",
        start = parse_pool_time(s_raw),
        end = parse_pool_time(e_raw)
      )
    })

    # Expand across both current week & next week
    expanded <- map_dfr(target_dates, function(slot_date) {
      day_name <- get_dutch_day_name(slot_date)
      day_rows <- weekly_df %>% filter(.data$dag == day_name)
      if (nrow(day_rows) == 0) return(NULL)
      day_rows %>%
        mutate(bad = pool_name, date = as.character(slot_date), .before = "dag")
    })

    # Apply any live holiday/special schedule overrides from urgentarticle / latestNews / PDFs
    expanded <- check_sportfondsen_holiday_articles(base_url, pool_name, data, target_dates, expanded)
    expanded
  }, error = function(e) {
    message(paste("Error parsing data for", pool_name, ":", e$message))
    NULL
  })
}

# ==============================================================================
# 6. De Sporthoeve (Badhoevedorp) - Live Openingstijden PDF parser + holiday parser
# ==============================================================================
parse_sporthoeve_openingstijden_pdf <- function(pdf_url) {
  raw_txt <- extract_pdf_text_from_url(pdf_url, layout = TRUE)
  if (is.null(raw_txt)) return(NULL)

  raw_txt <- str_replace_all(raw_txt, "\\u2013|\\u2014|\\u2212", "-")
  raw_txt <- str_replace_all(raw_txt, "\\u2018|\\u2019", "'")
  lines <- str_split(raw_txt, "\n")[[1]]

  # Locate header row containing Dutch weekday names
  hdr_idx <- which(str_detect(lines, "Maandag") & str_detect(lines, "Dinsdag") & str_detect(lines, "Zondag"))[1]
  if (is.na(hdr_idx)) return(NULL)

  hdr_line <- lines[hdr_idx]
  col_centers <- numeric(length(zwemsterdam_day_names))
  names(col_centers) <- zwemsterdam_day_names
  first_col_start <- NA_real_

  for (dn in zwemsterdam_day_names) {
    loc <- str_locate(hdr_line, fixed(dn))
    if (is.na(loc[1, 1])) return(NULL)
    col_centers[[dn]] <- (loc[1, 1] + loc[1, 2]) / 2
    if (dn == "Maandag") first_col_start <- loc[1, 1]
  }
  label_cutoff <- max(10L, as.integer(first_col_start) - 4L)

  # Collect footnotes like "**Uitzwemmen tot 10:00 mogelijk"
  footnote_lines <- str_squish(lines[(hdr_idx + 1):length(lines)])
  dbl_star_note <- footnote_lines[str_starts(footnote_lines, fixed("**"))][1]
  dbl_star_note <- if (!is.na(dbl_star_note)) str_squish(str_remove(dbl_star_note, "^\\*+\\s*")) else ""

  time_re <- "(\\d{1,2})[:\\.](\\d{2})\\s*-\\s*(\\d{1,2})[:\\.](\\d{2})(\\*+)?"
  parsed_rows <- list()
  current_activity <- ""
  last_row_indices <- integer()

  for (idx in seq(hdr_idx + 1, length(lines))) {
    ln <- lines[idx]
    trimmed <- str_squish(ln)
    if (!nzchar(trimmed)) next
    if (str_detect(trimmed, "^DE SPORTHOEVE$|^\\*|^Snelliuslaan")) break

    left_part <- str_squish(if (nchar(ln) >= label_cutoff) substr(ln, 1, label_cutoff) else ln)
    # Strip trailing time text if a wide label ever gets close
    left_part <- str_squish(str_remove(left_part, "\\d{1,2}[:\\.]\\d{2}.*$"))

    locs <- str_locate_all(ln, time_re)[[1]]
    matches <- str_match_all(ln, time_re)[[1]]

    if (nrow(matches) == 0) {
      # Wrapped continuation of an activity label (e.g. "Baby-Peuter" + "vrijzwemmen*")
      if (nzchar(left_part) && length(last_row_indices) > 0) {
        clean_cont <- str_squish(str_remove_all(left_part, "\\*+"))
        if (nzchar(clean_cont)) {
          current_activity <- str_squish(paste(current_activity, clean_cont))
          for (ri in last_row_indices) {
            parsed_rows[[ri]]$activity <- current_activity
          }
        }
      }
      next
    }

    if (nzchar(left_part)) {
      current_activity <- str_squish(str_remove_all(left_part, "\\*+"))
      last_row_indices <- integer()
    }
    if (!nzchar(current_activity)) next

    for (m_i in seq_len(nrow(matches))) {
      mid_x <- (locs[m_i, 1] + locs[m_i, 2]) / 2
      nearest_day <- names(col_centers)[which.min(abs(col_centers - mid_x))]
      s_str <- sprintf("%02d:%02d", as.integer(matches[m_i, 2]), as.integer(matches[m_i, 3]))
      e_str <- sprintf("%02d:%02d", as.integer(matches[m_i, 4]), as.integer(matches[m_i, 5]))
      stars <- matches[m_i, 6]
      extra_txt <- if (!is.na(stars) && stars == "**" && nzchar(dbl_star_note)) dbl_star_note else ""

      parsed_rows[[length(parsed_rows) + 1]] <- tibble(
        dag = nearest_day,
        activity = current_activity,
        extra = extra_txt,
        start_time = s_str,
        end_time = e_str
      )
      last_row_indices <- c(last_row_indices, length(parsed_rows))
    }
  }

  if (length(parsed_rows) < 12) return(NULL)
  out_df <- bind_rows(parsed_rows) %>%
    distinct(dag, activity, start_time, end_time, .keep_all = TRUE)
  if (!any(str_detect(tolower(out_df$activity), "banen"))) return(NULL)
  out_df
}

get_sporthoeve_timetable <- function() {
  base_url <- "https://sporthoeve.sportfondsen.nl"
  page_url <- paste0(base_url, "/tijden-en-tarieven/")
  message("Fetching De Sporthoeve (Badhoevedorp)...")

  target_dates <- get_target_dates(include_current_week_start = FALSE)

  fallback_schedule <- tribble(
    ~dag, ~activity, ~extra, ~start_time, ~end_time,
    "Maandag", "Banenzwemmen", "", "07:00", "08:50",
    "Maandag", "Banenzwemmen", "", "11:30", "13:25",
    "Maandag", "Aqua Power diep/ondiep", "", "09:00", "09:45",
    "Maandag", "Aqua Power diep/ondiep", "", "10:00", "10:45",
    "Maandag", "Aquavitaal", "", "11:00", "11:30",
    "Dinsdag", "Banenzwemmen", "", "12:00", "13:25",
    "Dinsdag", "Banenzwemmen", "", "20:45", "21:50",
    "Dinsdag", "Aqua Power diep/ondiep", "", "20:00", "20:45",
    "Woensdag", "Banenzwemmen", "", "07:00", "08:50",
    "Woensdag", "Banenzwemmen", "", "11:30", "13:25",
    "Woensdag", "Baby- peuterzwemmen", "", "09:00", "10:30",
    "Woensdag", "Aquavitaal", "Uitzwemmen tot 10:00 mogelijk", "09:00", "09:30",
    "Donderdag", "Banenzwemmen", "", "12:00", "13:25",
    "Donderdag", "Banenzwemmen", "", "20:45", "21:50",
    "Donderdag", "Aqua Power diep/ondiep", "", "20:00", "20:45",
    "Vrijdag", "Banenzwemmen", "", "11:30", "13:25",
    "Vrijdag", "Baby- peuterzwemmen", "", "09:00", "10:30",
    "Vrijdag", "Aqua Power diep/ondiep", "", "09:00", "09:45",
    "Vrijdag", "Aqua Dance (ondiep)", "", "10:00", "10:45",
    "Vrijdag", "Aquavitaal", "", "11:00", "11:30",
    "Zaterdag", "Banenzwemmen", "", "08:00", "10:50",
    "Zondag", "Banenzwemmen", "", "09:00", "10:25",
    "Zondag", "Familiezwemmen", "", "10:30", "13:50",
    "Zondag", "Baby-Peuter vrijzwemmen", "", "09:15", "10:30",
    "Zondag", "Vrijzwemmen", "", "11:30", "13:50",
    "Zondag", "Jip's oefenuur", "", "10:30", "11:30"
  )

  schedule <- fallback_schedule

  # Dynamically fetch live page body, parse linked Openingstijden PDF, and apply holiday closures/adjustments
  page_data <- fetch_sportfondsen_next_data(page_url)
  body_html <- ""
  if (!is.null(page_data)) {
    body_blocks <- page_data$props$pageProps$page$body
    if (is.list(body_blocks)) {
      body_html <- paste(map_chr(body_blocks, ~as.character(.x$value %||% "")), collapse = "\n")
    }

    # Discover the official Openingstijden PDF URL dynamically from __NEXT_DATA__ and parse live!
    full_json_str <- tryCatch(jsonlite::toJSON(page_data$props$pageProps, auto_unbox = TRUE), error = function(e) body_html)
    pdf_links <- unique(str_extract_all(full_json_str, "https://[^\"'<> \\\\]+Openingstijden[^\"'<> \\\\]+\\.pdf")[[1]])
    if (length(pdf_links) > 0) {
      live_pdf_sched <- tryCatch(parse_sporthoeve_openingstijden_pdf(pdf_links[1]), error = function(e) NULL)
      if (!is.null(live_pdf_sched) && nrow(live_pdf_sched) >= 12) {
        schedule <- live_pdf_sched
        message(paste("Parsed", nrow(schedule), "live weekly slots from De Sporthoeve PDF:", basename(pdf_links[1])))
      } else if (!any(str_detect(pdf_links, "Openingstijden_2026_k4nxl8a\\.pdf"))) {
        message(paste("IMPORTANT: De Sporthoeve new Openingstijden PDF could not be parsed:", pdf_links[1]))
        add_pool_notice(
          pool = "De Sporthoeve (Badhoevedorp)",
          title = "Nieuw openingstijdenoverzicht beschikbaar",
          summary = "Bekijk het nieuwste openingstijden-PDF op de website van De Sporthoeve voor eventuele wijzigingen.",
          url = page_url,
          type = "info"
        )
      }
    }
  }

  sessions <- expand_weekly_pool_schedule("De Sporthoeve (Badhoevedorp)", schedule, target_dates)

  if (!is.null(page_data)) {
    if (nzchar(body_html)) {
      body_rules <- parse_sportfondsen_holiday_rules(body_html, "De Sporthoeve (Badhoevedorp)", target_dates, sessions)
      if (length(body_rules$closed_dates) > 0 || length(body_rules$early_close_map) > 0 || length(body_rules$custom_day_sessions) > 0) {
        message(paste(
          "Applied live page holiday overrides for De Sporthoeve",
          sprintf("(closed=%d, early=%d, custom=%d)",
                  length(body_rules$closed_dates), length(body_rules$early_close_map), length(body_rules$custom_day_sessions))
        ))
        sessions <- apply_holiday_overrides(
          sessions,
          pool_name = "De Sporthoeve (Badhoevedorp)",
          closed_dates = body_rules$closed_dates,
          closed_reasons = body_rules$closed_reasons,
          early_close_map = body_rules$early_close_map,
          custom_day_sessions = body_rules$custom_day_sessions
        )
      }
    }

    # Also inspect urgentarticle & latestNews (e.g. Kerstvakantie rooster) for notices & extra rules
    sessions <- check_sportfondsen_holiday_articles(base_url, "De Sporthoeve (Badhoevedorp)", page_data, target_dates, sessions)
  }

  message(paste("Found", nrow(sessions), "slots for De Sporthoeve"))
  sessions
}

# ==============================================================================
# 7. Zwembad De Waterlelie (Aalsmeer) - Live ESA dataduiker AJAX API
# ==============================================================================
get_waterlelie_timetable <- function() {
  main_url <- "https://sportinaalsmeer.nl/zwembad-de-waterlelie"
  ajax_url <- "https://sportinaalsmeer.nl/php/xhr/ajax.php"
  message("Fetching De Waterlelie (Aalsmeer) via live ESA API...")

  target_dates <- get_target_dates(include_current_week_start = FALSE)
  start_str <- format(min(target_dates), "%Y-%m-%d")
  # API EndDate is exclusive, so add 1 day
  end_str <- format(max(target_dates) + days(1), "%Y-%m-%d")

  # Default swimming pool (Warehouse ZB) activity IDs; refreshed dynamically from page HTML
  zb_activity_ids <- c(
    "AFZWEMMEN", "AQUAENERGY", "AQUAJOGGEN", "AQUAVITAAL", "00000130",
    "BABYPEUTERZWEMMEN", "BANENZWEMMEN", "BORSTCRAWLLES", "00000123",
    "00000124", "00000125", "00000126", "CLINICZEEMEERMINZWEMMEN",
    "00000103", "00000109", "OEFENUURTJE", "PEUTERKLEUTERDISCO",
    "PRIVELES", "RECREATIEFZWEMMEN", "SCHOOLZWEMMEN", "SNORKELEN",
    "SURVIVAL", "VOLWASSENLES", "ZOMERLESGROEP", "LES"
  )

  # Fetch main page to discover any newly added ZB activities & active banner notice
  page_resp <- safe_get(main_url, timeout_sec = 20, retries = 2)
  if (!is.null(page_resp) && status_code(page_resp) == 200) {
    page_html_text <- content(page_resp, "text", encoding = "UTF-8")
    page_doc <- tryCatch(read_html(page_html_text), error = function(e) NULL)
    if (!is.null(page_doc)) {
      tt_node <- page_doc %>% html_element("#timetable")
      if (!is.na(tt_node)) {
        act_json <- html_attr(tt_node, "data-activities")
        if (!is.na(act_json) && nzchar(act_json)) {
          acts <- tryCatch(jsonlite::fromJSON(act_json, simplifyVector = FALSE), error = function(e) NULL)
          if (is.list(acts) && length(acts) > 0) {
            discovered <- map_chr(acts, function(a) {
              wh <- unlist(a$warehouses)
              if ("ZB" %in% wh) as.character(a$id %||% "") else ""
            })
            discovered <- unique(discovered[nzchar(discovered)])
            if (length(discovered) > 0) zb_activity_ids <- discovered
          }
        }
      }

      # Check top alert banner (e.g. "Kerstvakantie: aangepaste openingstijden!")
      alert_txt <- page_doc %>% html_elements(".alert, .banner, [class*='melding'], [class*='notice']") %>% html_text2()
      alert_txt <- str_squish(str_replace_all(alert_txt, "\u00d7", ""))
      alert_hit <- alert_txt[str_detect(tolower(alert_txt), "vakantie|feestdag|aangepaste openingstijden|gesloten")][1]
      if (!is.na(alert_hit) && nzchar(alert_hit)) {
        add_pool_notice(
          pool = "De Waterlelie (Aalsmeer)",
          title = str_trunc(alert_hit, 90),
          summary = "Actuele vakantietijden en speciale activiteiten zijn direct uit het ESA-rooster geladen.",
          url = main_url,
          type = "holiday"
        )
      }
    }
  }

  api_resp <- safe_get(
    ajax_url,
    query = list(
      `function` = "dataduiker/fcSubscriptionAgenda",
      Timetable = "true",
      StartDate = start_str,
      EndDate = end_str,
      WarehouseID = "ZB",
      ActivityID = paste(zb_activity_ids, collapse = ",")
    ),
    headers_vec = c(
      "Referer" = main_url,
      "X-Requested-With" = "XMLHttpRequest",
      "Accept" = "application/json"
    ),
    timeout_sec = 25,
    retries = 2
  )

  if (is.null(api_resp) || status_code(api_resp) != 200) {
    message("Could not fetch De Waterlelie live API timetable")
    return(NULL)
  }

  payload <- tryCatch(jsonlite::fromJSON(content(api_resp, "text", encoding = "UTF-8"), simplifyVector = FALSE), error = function(e) NULL)
  items <- payload$items
  if (is.null(items) || length(items) == 0) {
    message("No items returned by De Waterlelie live API")
    return(NULL)
  }

  sessions <- map_dfr(items, function(item) {
    ep <- item$extendedProps %||% list()
    if (isTRUE(ep$CancelYN)) return(NULL)

    # Ensure it belongs to Zwembad (ZB), not Sporthal (WH)
    wh_id <- as.character(ep$WarehouseID %||% "ZB")
    if (nzchar(wh_id) && wh_id != "ZB") return(NULL)

    start_dt <- suppressMessages(suppressWarnings(ymd_hms(item$start, tz = "Europe/Amsterdam")))
    end_dt <- suppressMessages(suppressWarnings(ymd_hms(item$end, tz = "Europe/Amsterdam")))
    if (is.na(start_dt) || is.na(end_dt)) return(NULL)

    slot_date <- as.Date(start_dt, tz = "Europe/Amsterdam")
    if (!slot_date %in% target_dates) return(NULL)

    item_type <- toupper(as.character(ep$Type %||% "PLANNING"))
    raw_name <- str_squish(as.character(ep$Name %||% item$title %||% ""))
    loc_name <- str_squish(as.character(ep$Location$Name %||% ep[["Location.Name"]] %||% ""))

    if (item_type == "CLOSURE" || str_detect(tolower(raw_name), "gesloten")) {
      return(tibble(
        bad = "De Waterlelie (Aalsmeer)",
        dag = get_dutch_day_name(slot_date),
        date = as.character(slot_date),
        activity = "Gesloten",
        extra = if (nzchar(raw_name) && tolower(raw_name) != "gesloten") raw_name else "Zwembad De Waterlelie gesloten",
        start = 0,
        end = 24
      ))
    }

    # Add capacity/reservation note if full
    extra_parts <- loc_name
    max_q <- suppressWarnings(as.integer(ep$MaxEntryQuantity %||% NA))
    cur_q <- suppressWarnings(as.integer(ep$CurrentEntryQuantity %||% NA))
    if (!is.na(max_q) && !is.na(cur_q) && max_q > 0 && cur_q >= max_q) {
      extra_parts <- c(extra_parts, "Vol (reserveren verplicht)")
    }
    extra_parts <- extra_parts[nzchar(extra_parts)]

    tibble(
      bad = "De Waterlelie (Aalsmeer)",
      dag = get_dutch_day_name(slot_date),
      date = as.character(slot_date),
      activity = raw_name,
      extra = paste(extra_parts, collapse = " - "),
      start = hour(start_dt) + minute(start_dt) / 60,
      end = hour(end_dt) + minute(end_dt) / 60
    )
  }) %>%
    distinct(date, activity, extra, start, end, .keep_all = TRUE) %>%
    arrange(date, start)

  message(paste("Found", nrow(sessions), "live slots for De Waterlelie"))
  sessions
}

# ==============================================================================
# 8. De Slag (Zaandam) - Sportbedrijf Zaanstad SBZRoosters engine + holiday melding
# ==============================================================================
get_de_slag_timetable <- function() {
  main_url <- "https://www.sportbedrijfzaanstad.nl/zwembaden/de-slag/"
  message("Fetching De Slag (Zaandam)...")

  response <- safe_get(main_url, timeout_sec = 25, retries = 2)
  if (is.null(response) || status_code(response) != 200) {
    message("Could not fetch De Slag schedule")
    return(NULL)
  }

  page_content <- content(response, "text", encoding = "UTF-8")
  page_html <- read_html(page_content)
  target_dates <- get_target_dates(include_current_week_start = FALSE)

  # Extract <section data-sbz-rooster data-rooster-config="...">
  rooster_nodes <- page_html %>% html_elements("[data-sbz-rooster]")
  if (length(rooster_nodes) == 0) {
    message("Could not find De Slag [data-sbz-rooster] section")
    return(NULL)
  }

  in_wrap_range <- function(val, from_val, to_val) {
    if (from_val <= to_val) {
      val >= from_val && val <= to_val
    } else {
      val >= from_val || val <= to_val
    }
  }

  # Exact port of SBZRoosters.applies(exception, date) from roosters.js
  sbz_exception_applies <- function(exc, slot_date) {
    date_key <- format(slot_date, "%Y-%m-%d")
    herhaling <- as.character(exc$herhaling %||% "")
    periode <- as.character(exc$periode %||% "")
    eenmalig_op <- as.character(exc$eenmalig_op %||% "")

    if (herhaling == "jaarlijks") {
      if (periode == "weken") {
        w_van <- suppressWarnings(as.integer(exc$week_van))
        w_tot <- suppressWarnings(as.integer(exc$week_tot))
        if (is.na(w_van) || is.na(w_tot)) return(FALSE)
        return(in_wrap_range(isoweek(slot_date), w_van, w_tot))
      } else {
        md <- substr(date_key, 6, 10)
        van_md <- substr(as.character(exc$van %||% ""), 6, 10)
        tot_md <- substr(as.character(exc$tot %||% ""), 6, 10)
        if (!nzchar(van_md) || !nzchar(tot_md)) return(FALSE)
        return(in_wrap_range(md, van_md, tot_md))
      }
    } else if (eenmalig_op == "weken") {
      yr <- suppressWarnings(as.integer(exc$jaar))
      w_van <- suppressWarnings(as.integer(exc$week_van))
      w_tot <- suppressWarnings(as.integer(exc$week_tot))
      if (is.na(yr) || is.na(w_van) || is.na(w_tot)) return(FALSE)
      end_yr <- yr + if (w_tot < w_van) 1L else 0L
      jan4_start <- as.Date(sprintf("%04d-01-04", yr))
      mon_start <- floor_date(jan4_start, "week", week_start = 1) + days(7L * (w_van - 1L))
      jan4_end <- as.Date(sprintf("%04d-01-04", end_yr))
      sun_end <- floor_date(jan4_end, "week", week_start = 1) + days(7L * w_tot - 1L)
      return(slot_date >= mon_start && slot_date <= sun_end)
    } else {
      van_s <- as.character(exc$van %||% "")
      tot_s <- as.character(exc$tot %||% "")
      if (!nzchar(van_s) || !nzchar(tot_s)) return(FALSE)
      return(date_key >= van_s && date_key <= tot_s)
    }
  }

  sbz_exception_targets <- function(exc, lesson) {
    bereik <- as.character(exc$bereik %||% "")
    if (bereik == "rooster") return(TRUE)
    same_group <- identical(as.character(exc$groep_id %||% ""), as.character(lesson$groep_id %||% ""))
    if (!same_group) return(FALSE)
    if (bereik != "les") return(TRUE)
    identical(as.character(exc$les_id %||% ""), as.character(lesson$les_id %||% ""))
  }

  all_rosters <- list()
  for (node in rooster_nodes) {
    cfg_str <- html_attr(node, "data-rooster-config")
    if (is.na(cfg_str) || !nzchar(cfg_str)) {
      data_node <- node %>% html_element("[data-rooster-data]")
      if (!is.na(data_node)) cfg_str <- html_text(data_node)
    }
    if (is.na(cfg_str) || !nzchar(cfg_str)) next
    cfg <- tryCatch(jsonlite::fromJSON(cfg_str, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(cfg$rosters) && is.list(cfg$rosters)) {
      all_rosters <- c(all_rosters, cfg$rosters)
    }
  }

  if (length(all_rosters) == 0) {
    message("No rosters parsed from De Slag data-rooster-config")
    return(NULL)
  }

  closed_dates_from_rooster <- as.Date(character())
  closed_reasons_from_rooster <- list()

  sessions <- map_dfr(target_dates, function(slot_date) {
    dow_num <- wday(slot_date, week_start = 1)
    wk_num <- isoweek(slot_date)
    day_name <- get_dutch_day_name(slot_date)
    d_str <- as.character(slot_date)

    day_rows <- map_dfr(all_rosters, function(roster) {
      if (!isTRUE(as.logical(roster$actief))) return(NULL)

      uitz <- if (is.list(roster$uitzonderingen)) roster$uitzonderingen else list()
      active_uitz <- keep(uitz, ~sbz_exception_applies(.x, slot_date))
      vervalt <- keep(active_uitz, ~identical(as.character(.x$type %||% ""), "vervalt"))
      vervangen <- keep(active_uitz, ~identical(as.character(.x$type %||% ""), "vervangen"))
      extra_or_repl <- keep(active_uitz, ~as.character(.x$type %||% "") %in% c("vervangen", "extra"))

      # Track full-roster closures
      for (v in vervalt) {
        if (identical(as.character(v$bereik %||% ""), "rooster") &&
            str_detect(tolower(as.character(v$opmerking %||% "")), "gesloten")) {
          closed_dates_from_rooster <<- c(closed_dates_from_rooster, slot_date)
          closed_reasons_from_rooster[[d_str]] <<- str_squish(as.character(v$opmerking))
        }
      }

      groepen <- if (is.list(roster$groepen)) roster$groepen else list()
      group_map <- list()
      for (g in groepen) {
        group_map[[as.character(g$groep_id)]] <- g
      }

      candidate_lessons <- list()

      # Regular lessons (not replaced)
      for (g in groepen) {
        g_lessen <- if (is.list(g$lessen)) g$lessen else list()
        for (l in g_lessen) {
          l_dag <- suppressWarnings(as.integer(l$dag))
          w_van <- suppressWarnings(as.integer(l$week_van %||% 1))
          w_tot <- suppressWarnings(as.integer(l$week_tot %||% 53))
          if (is.na(l_dag) || l_dag != dow_num) next
          if (!in_wrap_range(wk_num, w_van, w_tot)) next

          lesson_obj <- list(
            groep_id = as.character(g$groep_id %||% ""),
            les_id = as.character(l$les_id %||% ""),
            groep = str_squish(as.character(g$naam %||% "Zwemmen")),
            locatie = str_squish(as.character(g$locatie %||% "")),
            starttijd = as.character(l$starttijd %||% ""),
            eindtijd = as.character(l$eindtijd %||% ""),
            opmerking = ""
          )

          is_replaced <- any(map_lgl(vervangen, ~sbz_exception_targets(.x, lesson_obj)))
          if (!is_replaced) {
            candidate_lessons[[length(candidate_lessons) + 1]] <- lesson_obj
          }
        }
      }

      # Replacement or extra special lessons
      for (er in extra_or_repl) {
        er_lessen <- if (is.list(er$lessen)) er$lessen else list()
        for (l in er_lessen) {
          l_dag <- suppressWarnings(as.integer(l$dag))
          if (is.na(l_dag) || l_dag != dow_num) next
          g <- group_map[[as.character(l$groep_id %||% "")]]
          if (is.null(g)) next
          candidate_lessons[[length(candidate_lessons) + 1]] <- list(
            groep_id = as.character(l$groep_id %||% ""),
            les_id = if (identical(as.character(er$bereik %||% ""), "les")) as.character(er$les_id %||% "") else paste0("extra_", l$starttijd),
            groep = str_squish(as.character(g$naam %||% "Zwemmen")),
            locatie = str_squish(as.character(g$locatie %||% "")),
            starttijd = as.character(l$starttijd %||% ""),
            eindtijd = as.character(l$eindtijd %||% ""),
            opmerking = str_squish(as.character(er$opmerking %||% ""))
          )
        }
      }

      # Filter out cancelled (vervalt) lessons
      map_dfr(candidate_lessons, function(lesson_obj) {
        is_cancelled <- any(map_lgl(vervalt, ~sbz_exception_targets(.x, lesson_obj)))
        if (is_cancelled) return(NULL)
        if (!nzchar(lesson_obj$starttijd) || !nzchar(lesson_obj$eindtijd)) return(NULL)

        extra_parts <- c(lesson_obj$locatie, lesson_obj$opmerking)
        extra_parts <- extra_parts[nzchar(extra_parts)]

        tibble(
          bad = "De Slag (Zaandam)",
          dag = day_name,
          date = d_str,
          activity = lesson_obj$groep,
          extra = paste(extra_parts, collapse = " - "),
          start = parse_pool_time(lesson_obj$starttijd),
          end = parse_pool_time(lesson_obj$eindtijd)
        )
      })
    })

    day_rows
  })

  # Parse holiday alert block ("AANGEPASTE OPENINGSTIJDEN FEESTDAGEN") for early closings (e.g. Dec 24 & Dec 31 from 18:00)
  melding_nodes <- page_html %>% html_elements(".melding, [class*='melding']")
  early_close_map <- list()
  closed_dates <- unique(closed_dates_from_rooster)
  closed_reasons <- closed_reasons_from_rooster

  for (mnode in melding_nodes) {
    m_txt <- str_squish(html_text2(mnode))
    if (!str_detect(tolower(m_txt), "aangepaste openingstijden|feestdag")) next

    # Extract individual lines from paragraphs inside the melding
    p_lines <- mnode %>% html_elements("p") %>% html_text2()
    p_lines <- str_squish(unlist(str_split(p_lines, "\n")))
    p_lines <- p_lines[nzchar(p_lines)]

    has_relevant <- FALSE
    for (pl in p_lines) {
      pl_low <- tolower(pl)
      pl_dates <- extract_dutch_dates_from_text(pl, ref_date = Sys.Date())
      pl_dates <- pl_dates[pl_dates %in% target_dates]
      if (length(pl_dates) == 0) next
      has_relevant <- TRUE

      early_m <- str_match(pl_low, "gesloten\\s+vanaf\\s+(\\d{1,2})[:\\.](\\d{2})\\s*uur")
      if (!is.na(early_m[1, 1])) {
        cutoff <- as.numeric(early_m[1, 2]) + as.numeric(early_m[1, 3]) / 60
        for (d_str in as.character(pl_dates)) {
          early_close_map[[d_str]] <- list(
            cutoff = cutoff,
            reason = str_to_sentence(tolower(pl))
          )
        }
      } else if (str_detect(pl_low, "gesloten")) {
        for (d_str in as.character(pl_dates)) {
          closed_dates <- c(closed_dates, as.Date(d_str))
          closed_reasons[[d_str]] <- str_to_sentence(tolower(pl))
        }
      }
    }

    if (has_relevant) {
      add_pool_notice(
        pool = "De Slag (Zaandam)",
        title = "Aangepaste openingstijden feestdagen",
        summary = str_trunc(paste(p_lines, collapse = " | "), 220),
        url = main_url,
        type = "holiday"
      )
    }
  }

  sessions <- apply_holiday_overrides(
    sessions,
    pool_name = "De Slag (Zaandam)",
    closed_dates = closed_dates,
    closed_reasons = closed_reasons,
    early_close_map = early_close_map
  ) %>%
    distinct(date, activity, extra, start, end, .keep_all = TRUE) %>%
    arrange(date, start)

  message(paste("Found", nrow(sessions), "slots for De Slag"))
  sessions
}

# ==============================================================================
# 9. Zwembad De Breek (Landsmeer) - Seasonal outdoor pool (2026 official poster)
# ==============================================================================
# IMPORTANT FOR FUTURE AI/CODEX: De Breek publishes the actual schedule as a
# PNG poster, not as structured HTML or API data. Do not pretend these times
# are scraped dynamically. The check below warns when the source poster on
# the official page appears to have changed by filename or response metadata;
# the timetable rows are intentionally encoded from the official 2026 poster to
# avoid brittle OCR.
get_de_breek_timetable <- function() {
  message("Fetching De Breek (Landsmeer)...")

  source_url <- "https://www.debreek.nl/openingstijden/"
  expected_poster <- "Poster-Entree-A1-2.png"
  expected_poster_length <- "187287"
  expected_poster_last_modified <- "Tue, 17 Mar 2026 09:06:50 GMT"
  target_dates <- get_target_dates(include_current_week_start = FALSE)
  activity <- "Banenzwemmen / recreatief zwemmen"
  extra <- "Openluchtzwembad. Banenzwemmen mogelijk tijdens reguliere openingstijden (zonder reservering)."

  source_response <- safe_get(source_url, timeout_sec = 20, retries = 1)
  poster_changed <- FALSE
  if (!is.null(source_response) && status_code(source_response) == 200) {
    source_content <- content(source_response, "text", encoding = "UTF-8")
    poster_urls <- str_extract_all(
      source_content,
      "https://www\\.debreek\\.nl/wp-content/uploads/[0-9]{4}/[0-9]{2}/[^\"'<> ]+\\.(png|jpg|jpeg|pdf)"
    )[[1]]
    matching_poster <- poster_urls[str_detect(poster_urls, fixed(expected_poster))]

    if (length(matching_poster) == 0) {
      poster_changed <- TRUE
      message(paste("IMPORTANT: De Breek source poster may have changed. Re-check:", source_url))
    } else {
      poster_head <- safe_head(matching_poster[[1]], timeout_sec = 15, retries = 1)
      if (!is.null(poster_head) && status_code(poster_head) == 200) {
        poster_headers <- headers(poster_head)
        poster_length <- poster_headers[["content-length"]]
        poster_last_modified <- poster_headers[["last-modified"]]
        if (
          is.null(poster_length) ||
            is.null(poster_last_modified) ||
            poster_length != expected_poster_length ||
            poster_last_modified != expected_poster_last_modified
        ) {
          poster_changed <- TRUE
          message(paste("IMPORTANT: De Breek source poster metadata changed. Re-check:", source_url))
        }
      }
    }
  } else {
    message("IMPORTANT: Could not check De Breek source page")
  }

  # Surface a visible notice if De Breek publishes a new seasonal poster (e.g. 2027) before manual update
  if (poster_changed && month(Sys.Date()) %in% 4:9) {
    add_pool_notice(
      pool = "De Breek (Landsmeer)",
      title = "Nieuwe seizoensposter gedetecteerd",
      summary = "De Breek heeft een bijgewerkte openingstijdenposter geplaatst. Controleer debreek.nl voor de actuele tijden.",
      url = source_url,
      type = "info"
    )
  }

  make_schedule <- function(...) {
    tribble(
      ~dag, ~activity, ~extra, ~start_time, ~end_time,
      ...
    )
  }

  roster_1 <- make_schedule(
    "Dinsdag", activity, extra, "07:00", "11:00",
    "Dinsdag", activity, extra, "14:00", "19:00",
    "Woensdag", activity, extra, "09:00", "11:00",
    "Woensdag", activity, extra, "14:00", "19:00",
    "Donderdag", activity, extra, "07:00", "11:00",
    "Donderdag", activity, extra, "14:00", "19:00",
    "Vrijdag", activity, extra, "09:00", "11:00",
    "Vrijdag", activity, extra, "14:00", "19:00",
    "Zaterdag", activity, extra, "11:00", "18:00",
    "Zondag", activity, extra, "11:00", "18:00"
  )

  roster_2 <- make_schedule(
    "Dinsdag", activity, extra, "07:00", "11:00",
    "Dinsdag", activity, extra, "14:00", "17:00",
    "Dinsdag", activity, extra, "19:00", "20:00",
    "Woensdag", activity, extra, "09:00", "11:00",
    "Woensdag", activity, extra, "14:00", "20:00",
    "Donderdag", activity, extra, "07:00", "11:00",
    "Donderdag", activity, extra, "14:00", "20:00",
    "Vrijdag", activity, extra, "09:00", "11:00",
    "Vrijdag", activity, extra, "14:00", "20:00",
    "Zaterdag", activity, extra, "11:00", "18:00",
    "Zondag", activity, extra, "11:00", "18:00"
  )

  roster_3 <- make_schedule(
    "Maandag", activity, extra, "10:00", "17:00",
    "Dinsdag", activity, extra, "07:00", "17:00",
    "Dinsdag", activity, extra, "19:00", "20:00",
    "Woensdag", activity, extra, "09:00", "20:00",
    "Donderdag", activity, extra, "07:00", "20:00",
    "Vrijdag", activity, extra, "09:00", "20:00",
    "Zaterdag", activity, extra, "11:00", "18:00",
    "Zondag", activity, extra, "11:00", "18:00"
  )

  roster_4 <- roster_2

  seasons <- list(
    list(start = as.Date("2026-05-02"), end = as.Date("2026-06-01"), schedule = roster_1),
    list(start = as.Date("2026-06-02"), end = as.Date("2026-07-05"), schedule = roster_2),
    list(start = as.Date("2026-07-06"), end = as.Date("2026-08-16"), schedule = roster_3),
    list(start = as.Date("2026-08-17"), end = as.Date("2026-08-30"), schedule = roster_4)
  )

  sessions <- map_dfr(seasons, function(season) {
    season_dates <- target_dates[target_dates >= season$start & target_dates <= season$end]
    expand_weekly_pool_schedule("De Breek (Landsmeer)", season$schedule, season_dates)
  }) %>%
    distinct(date, activity, extra, start, end, .keep_all = TRUE) %>%
    arrange(date, start)

  message(paste("Found", nrow(sessions), "slots for De Breek"))
  sessions
}

# ==============================================================================
# 10. Het Amstelbad (Ouderkerk aan de Amstel) - Live HTML seasonal parser
# ==============================================================================
get_amstelbad_timetable <- function() {
  main_url <- "https://www.amstelbad.nl/praktische-info/openingstijden/"
  message("Fetching Amstelbad (Ouderkerk aan de Amstel)...")

  target_dates <- get_target_dates(include_current_week_start = FALSE)

  # Default fallback schedule (updated dynamically from the website table below)
  season_year <- year(max(target_dates))
  season_start <- as.Date(sprintf("%04d-04-25", season_year))
  ext_start <- as.Date(sprintf("%04d-09-14", season_year))
  season_end <- as.Date(sprintf("%04d-09-20", season_year))

  regular_schedule <- tribble(
    ~dag, ~activity, ~extra, ~start_time, ~end_time,
    "Maandag", "Banenzwemmen / recreatief zwemmen", "Openluchtzwembad. Tenminste een baan open voor banenzwemmen.", "08:00", "20:00",
    "Dinsdag", "Banenzwemmen / recreatief zwemmen", "Openluchtzwembad. Tenminste een baan open voor banenzwemmen.", "08:00", "20:00",
    "Woensdag", "Banenzwemmen / recreatief zwemmen", "Openluchtzwembad. Tenminste een baan open voor banenzwemmen.", "08:00", "19:00",
    "Donderdag", "Banenzwemmen / recreatief zwemmen", "Openluchtzwembad. Tenminste een baan open voor banenzwemmen.", "08:00", "20:00",
    "Vrijdag", "Banenzwemmen / recreatief zwemmen", "Openluchtzwembad. Tenminste een baan open voor banenzwemmen.", "08:00", "19:00",
    "Zaterdag", "Banenzwemmen / recreatief zwemmen", "Openluchtzwembad. Tenminste een baan open voor banenzwemmen.", "10:00", "18:00",
    "Zondag", "Banenzwemmen / recreatief zwemmen", "Openluchtzwembad. Tenminste een baan open voor banenzwemmen.", "10:00", "18:00"
  )

  # Dynamically read year, table hours, and extended-season dates from amstelbad.nl
  resp <- safe_get(main_url, timeout_sec = 20, retries = 1)
  if (!is.null(resp) && status_code(resp) == 200) {
    doc <- tryCatch(read_html(content(resp, "text", encoding = "UTF-8")), error = function(e) NULL)
    if (!is.null(doc)) {
      headings <- doc %>% html_elements("h1, h2, h3, h4, h5") %>% html_text2() %>% str_squish()
      yr_match <- str_match(paste(headings, collapse = " "), "Openingstijden\\s+(20\\d{2})")
      if (!is.na(yr_match[1, 2])) {
        season_year <- as.integer(yr_match[1, 2])
        season_start <- as.Date(sprintf("%04d-04-25", season_year))
      }

      ext_heading <- headings[str_detect(tolower(headings), "verlengd seizoen")][1]
      if (!is.na(ext_heading) && nzchar(ext_heading)) {
        ext_m <- str_match(tolower(ext_heading), "(\\d{1,2})\\s*t/m\\s*(\\d{1,2})\\s+([a-z]+)(?:\\s+(20\\d{2}))?")
        if (!is.na(ext_m[1, 1])) {
          ext_yr <- suppressWarnings(as.integer(ext_m[1, 5]))
          if (is.na(ext_yr)) ext_yr <- season_year
          s_d <- resolve_dutch_date(ext_m[1, 2], ext_m[1, 4], ext_yr)
          e_d <- resolve_dutch_date(ext_m[1, 3], ext_m[1, 4], ext_yr)
          if (!is.na(s_d) && !is.na(e_d)) {
            ext_start <- s_d
            season_end <- e_d
          }
        }
      }

      # Parse live weekly table rows (e.g. "Maandag 8.00 - 20.00 uur")
      tr_texts <- doc %>% html_elements("table tr") %>% html_text2() %>% str_squish()
      parsed_rows <- map_dfr(tr_texts, function(tr) {
        m <- str_match(
          tr,
          paste0("(?i)^(", paste(zwemsterdam_day_names, collapse = "|"), ")\\s+(\\d{1,2})[:\\.](\\d{2})\\s*[-\\u2013]\\s*(\\d{1,2})[:\\.](\\d{2})")
        )
        if (is.na(m[1, 1])) return(NULL)
        tibble(
          dag = str_to_title(m[1, 2]),
          activity = "Banenzwemmen / recreatief zwemmen",
          extra = "Openluchtzwembad. Tenminste een baan open voor banenzwemmen.",
          start_time = sprintf("%02d:%02d", as.integer(m[1, 3]), as.integer(m[1, 4])),
          end_time = sprintf("%02d:%02d", as.integer(m[1, 5]), as.integer(m[1, 6]))
        )
      })
      if (nrow(parsed_rows) >= 5) {
        regular_schedule <- parsed_rows
      }
    }
  }

  active_dates <- target_dates[target_dates >= season_start & target_dates <= season_end]
  if (length(active_dates) == 0) {
    message(paste("Amstelbad is outside its", season_year, "outdoor season"))
    return(NULL)
  }

  extended_season_schedule <- tibble(
    dag = zwemsterdam_day_names,
    activity = "Banenzwemmen / recreatief zwemmen",
    extra = "Verlengde seizoensweek. Openluchtzwembad.",
    start_time = "10:00",
    end_time = "18:00"
  )

  sessions <- bind_rows(
    expand_weekly_pool_schedule(
      "Amstelbad (Ouderkerk aan de Amstel)",
      regular_schedule,
      active_dates[active_dates < ext_start]
    ),
    expand_weekly_pool_schedule(
      "Amstelbad (Ouderkerk aan de Amstel)",
      extended_season_schedule,
      active_dates[active_dates >= ext_start]
    )
  )

  message(paste("Found", nrow(sessions), "slots for Amstelbad"))
  sessions
}

# ==============================================================================
# 11. Optisport Pools (Bijlmer Sportcentrum, Sloterparkbad) - Playwright JSON
# ==============================================================================
get_optisport_data <- function(json_path = "data/optisport_data.json") {
  if (!file.exists(json_path)) {
    message("Optisport data not found. Run 'node explore_optisport.js' first.")
    return(NULL)
  }

  data <- tryCatch(jsonlite::fromJSON(json_path, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(data)) return(NULL)

  all_sessions <- map_dfr(names(data), function(pool_name) {
    pool_data <- data[[pool_name]]
    events <- pool_data$events
    if (is.null(events) || length(events) == 0) return(NULL)

    map_dfr(events, function(event) {
      tryCatch({
        start_dt <- suppressMessages(ymd_hms(event$start, tz = "Europe/Amsterdam"))
        end_dt <- suppressMessages(ymd_hms(event$end, tz = "Europe/Amsterdam"))
        slot_date <- as.Date(start_dt, tz = "Europe/Amsterdam")

        tibble(
          bad = pool_name,
          dag = get_dutch_day_name(slot_date),
          date = as.character(slot_date),
          activity = str_squish(as.character(event$title %||% "")),
          extra = str_squish(as.character(event$internalLocation %||% "")),
          start = hour(start_dt) + minute(start_dt) / 60,
          end = hour(end_dt) + minute(end_dt) / 60
        )
      }, error = function(e) NULL)
    })
  })

  if (!is.null(all_sessions) && nrow(all_sessions) > 0) {
    current_week_start <- floor_date(Sys.Date(), "week", week_start = 1)
    next_week_end <- current_week_start + days(13)
    all_sessions <- all_sessions %>%
      filter(
        !is.na(date),
        as.Date(date) >= current_week_start,
        as.Date(date) <= next_week_end
      )
  }

  message(paste("Loaded", if (!is.null(all_sessions)) nrow(all_sessions) else 0, "Optisport sessions in the current/next week"))
  all_sessions
}
