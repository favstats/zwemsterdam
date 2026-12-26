library(tidyverse)
library(jsonlite)
source("utils.R", encoding = "UTF-8")

reset_pool_notices()

# Create directories if they don't exist
if (!dir.exists("data")) dir.create("data")
if (!dir.exists("frontend/public")) dir.create("frontend/public", recursive = TRUE)

previous_data <- if (file.exists("frontend/public/data.json")) {
  tryCatch(
    jsonlite::fromJSON("frontend/public/data.json"),
    error = function(e) {
      message(paste("Could not load previous data cache:", e$message))
      NULL
    }
  )
} else {
  NULL
}

empty_swimming_data <- function() {
  tibble(
    bad = character(),
    dag = character(),
    date = character(),
    activity = character(),
    crowd = character(),
    extra = character(),
    start = numeric(),
    end = numeric()
  )
}

append_cached_pool_rows <- function(current_data, required_pools, source_name, backfill_missing_dates = FALSE) {
  found_pools <- if (!is.null(current_data) && nrow(current_data) > 0) {
    unique(current_data$bad)
  } else {
    character()
  }

  missing_pools <- setdiff(required_pools, found_pools)
  target_dates <- as.character(get_target_dates(include_current_week_start = FALSE))

  if (!is.null(previous_data) && nrow(previous_data) > 0) {
    cached_pool_data <- empty_swimming_data()

    if (length(missing_pools) > 0) {
      cached_pool_data <- bind_rows(
        cached_pool_data,
        previous_data %>%
          filter(bad %in% missing_pools, date %in% target_dates) %>%
          select(any_of(c("bad", "dag", "date", "activity", "crowd", "extra", "start", "end")))
      )
    }

    if (backfill_missing_dates && !is.null(current_data) && nrow(current_data) > 0) {
      for (pool_name in intersect(required_pools, found_pools)) {
        present_dates <- unique(current_data$date[current_data$bad == pool_name])
        missed_dates <- setdiff(target_dates, present_dates)
        if (length(missed_dates) > 0) {
          cached_pool_data <- bind_rows(
            cached_pool_data,
            previous_data %>%
              filter(bad == pool_name, date %in% missed_dates) %>%
              select(any_of(c("bad", "dag", "date", "activity", "crowd", "extra", "start", "end")))
          )
        }
      }
    }

    if (nrow(cached_pool_data) > 0) {
      message(
        paste(
          source_name,
          "source incomplete for:",
          paste(unique(cached_pool_data$bad), collapse = ", "),
          "- backfilling", nrow(cached_pool_data), "rows from last committed cache."
        )
      )

      cache_note <- paste(
        "Laatste succesvolle",
        source_name,
        "update; offici\u00eble site tijdelijk niet bereikbaar"
      )

      cached_pool_data <- cached_pool_data %>%
        mutate(
          extra = case_when(
            is.na(extra) | extra == "" ~ cache_note,
            str_detect(extra, fixed(cache_note)) ~ extra,
            TRUE ~ paste(extra, cache_note, sep = " - ")
          )
        )

      current_data <- bind_rows(current_data, cached_pool_data)
    } else if (length(missing_pools) > 0) {
      message(
        paste(
          source_name,
          "source unavailable or incomplete for:",
          paste(missing_pools, collapse = ", "),
          "- no cached rows available for the current date window."
        )
      )
    }
  }

  if (!is.null(current_data) && nrow(current_data) > 0) {
    if (!"crowd" %in% names(current_data)) current_data$crowd <- ""
    current_data %>%
      distinct(bad, date, activity, crowd, extra, start, end, .keep_all = TRUE)
  } else {
    empty_swimming_data()
  }
}

safe_scrape <- function(expr, label) {
  tryCatch(
    expr,
    error = function(e) {
      message(paste("Error scraping", label, ":", e$message))
      empty_swimming_data()
    }
  )
}

# Pool website URLs for linking
pool_websites <- list(
  "Zuiderbad" = "https://www.amsterdam.nl/zuiderbad/zwembadrooster-zuiderbad/",
  "Noorderparkbad" = "https://www.amsterdam.nl/noorderparkbad/rooster/",
  "De Mirandabad" = "https://www.amsterdam.nl/demirandabad/rooster/",
  "Flevoparkbad" = "https://www.amsterdam.nl/flevoparkbad/rooster/",
  "Brediusbad" = "https://www.amsterdam.nl/brediusbad/rooster/",
  "Het Marnix" = "https://hetmarnix.nl/schedule/tijden/",
  "Sportfondsenbad Oost" = "https://amsterdamoost.sportfondsen.nl/tijden-en-tarieven/",
  "Sportplaza Mercator" = "https://mercator.sportfondsen.nl/tijden-tarieven-van-mercator/",
  "Bijlmer Sportcentrum" = "https://www.optisport.nl/zwembad-bijlmer-amsterdam-zuidoost",
  "Sloterparkbad" = "https://www.optisport.nl/zwembad-het-sloterparkbad-amsterdam",
  "Duranbad (Diemen)" = "https://www.diemen.nl/zwembad/Openingstijden",
  "De Meerkamp (Amstelveen)" = "https://amstelveensport.nl/zwembad-de-meerkamp/",
  "De Sporthoeve (Badhoevedorp)" = "https://sporthoeve.sportfondsen.nl/tijden-en-tarieven/",
  "De Waterlelie (Aalsmeer)" = "https://sportinaalsmeer.nl/zwembad-de-waterlelie",
  "De Slag (Zaandam)" = "https://www.sportbedrijfzaanstad.nl/zwembaden/de-slag/",
  "De Breek (Landsmeer)" = "https://www.debreek.nl/openingstijden/",
  "Amstelbad (Ouderkerk aan de Amstel)" = "https://www.amstelbad.nl/praktische-info/openingstijden/"
)

# 1. Municipal Pools (Amsterdam.nl API)
municipal_pools <- c("zuiderbad", "noorderparkbad", "de-mirandabad", "flevoparkbad", "brediusbad")

print("Fetching municipal pools...")
muni_data <- safe_scrape(
  municipal_pools %>% map_dfr(get_amsterdam_timetables),
  "Gemeente Amsterdam"
)
muni_data <- append_cached_pool_rows(
  muni_data,
  c("Zuiderbad", "Noorderparkbad", "De Mirandabad", "Flevoparkbad", "Brediusbad"),
  "Gemeente Amsterdam",
  backfill_missing_dates = TRUE
)

# 2. Het Marnix
print("Fetching Het Marnix...")
marnix_data <- safe_scrape(get_marnix_timetable(), "Het Marnix")
marnix_data <- append_cached_pool_rows(marnix_data, "Het Marnix", "Het Marnix")

# 3. Sportfondsen Pools (with live holiday/special schedule awareness)
print("Fetching Sportfondsen pools...")
sportfondsen_pools <- list(
  list(url = "https://amsterdamoost.sportfondsen.nl", name = "Sportfondsenbad Oost", path = "/tijden-en-tarieven/"),
  list(url = "https://mercator.sportfondsen.nl", name = "Sportplaza Mercator", path = "/tijden-tarieven-van-mercator/")
)

sportfondsen_data <- safe_scrape(
  sportfondsen_pools %>% map_dfr(~get_sportfondsen_timetable(.x$url, .x$name, .x$path)),
  "Sportfondsen"
)
sportfondsen_data <- append_cached_pool_rows(
  sportfondsen_data,
  c("Sportfondsenbad Oost", "Sportplaza Mercator"),
  "Sportfondsen"
)

# 4. Optisport Pools (Bijlmer, Sloterparkbad)
print("Loading Optisport pools (requires 'node explore_optisport.js' to be run first)...")
optisport_data <- safe_scrape(get_optisport_data(), "Optisport")
optisport_data <- append_cached_pool_rows(
  optisport_data,
  c("Bijlmer Sportcentrum", "Sloterparkbad"),
  "Optisport"
)

# 5. Duranbad (Diemen) - regular schedule + live Roosterwijzigingen
print("Fetching Duranbad (Diemen)...")
duranbad_data <- safe_scrape(get_duranbad_timetable(), "Duranbad")
duranbad_data <- append_cached_pool_rows(duranbad_data, "Duranbad (Diemen)", "Duranbad")

# 6. De Meerkamp (Amstelveen)
print("Fetching De Meerkamp (Amstelveen)...")
meerkamp_data <- safe_scrape(get_meerkamp_timetable(), "De Meerkamp")
meerkamp_data <- append_cached_pool_rows(meerkamp_data, "De Meerkamp (Amstelveen)", "De Meerkamp")

# 7. Nearby regional pools around Amsterdam
print("Fetching nearby regional pools...")
sporthoeve_data <- safe_scrape(get_sporthoeve_timetable(), "De Sporthoeve")
sporthoeve_data <- append_cached_pool_rows(sporthoeve_data, "De Sporthoeve (Badhoevedorp)", "De Sporthoeve")

waterlelie_data <- safe_scrape(get_waterlelie_timetable(), "De Waterlelie")
waterlelie_data <- append_cached_pool_rows(waterlelie_data, "De Waterlelie (Aalsmeer)", "De Waterlelie")

de_slag_data <- safe_scrape(get_de_slag_timetable(), "De Slag")
de_slag_data <- append_cached_pool_rows(de_slag_data, "De Slag (Zaandam)", "De Slag")

de_breek_data <- safe_scrape(get_de_breek_timetable(), "De Breek")
amstelbad_data <- safe_scrape(get_amstelbad_timetable(), "Amstelbad")

# Combine all data safely
all_swimming_data <- bind_rows(
  muni_data,
  marnix_data,
  sportfondsen_data,
  optisport_data,
  duranbad_data,
  meerkamp_data,
  sporthoeve_data,
  waterlelie_data,
  de_slag_data,
  de_breek_data,
  amstelbad_data
) %>%
  mutate(
    dag = if_else(
      is.na(dag) | !nzchar(str_squish(dag)),
      get_dutch_day_name(as.Date(date)),
      str_to_title(str_squish(dag))
    ),
    crowd = replace_na(as.character(crowd), ""),
    extra = replace_na(as.character(extra), ""),
    activity = str_squish(as.character(activity)),
    website = unname(vapply(bad, function(b) pool_websites[[b]] %||% "", character(1)))
  ) %>%
  filter(!is.na(start), !is.na(end), !is.na(date), nzchar(activity)) %>%
  distinct(bad, date, activity, crowd, extra, start, end, .keep_all = TRUE) %>%
  arrange(date, bad, start) %>%
  mutate(id = row_number())

# Export as RDS for legacy and JSON for the new frontend
saveRDS(all_swimming_data, "data/fin.rds")
write_json(all_swimming_data, "frontend/public/data.json", pretty = TRUE)

# Create metadata with last update time, data sources (always JSON arrays), and live pool notices
metadata <- list(
  lastUpdated = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  lastUpdatedLocal = format(Sys.time(), "%d-%m-%Y %H:%M"),
  totalSessions = nrow(all_swimming_data),
  pools = I(unique(all_swimming_data$bad)),
  poolNotices = I(get_pool_notices()),
  dataSources = list(
    list(
      name = "Gemeente Amsterdam",
      description = "Gemeentelijke zwembaden van Amsterdam",
      url = "https://www.amsterdam.nl/sport/zwembaden/",
      pools = I(c("Zuiderbad", "Noorderparkbad", "De Mirandabad", "Flevoparkbad", "Brediusbad"))
    ),
    list(
      name = "Het Marnix",
      description = "Zwembad in Amsterdam West",
      url = "https://hetmarnix.nl/",
      pools = I(c("Het Marnix"))
    ),
    list(
      name = "Sportfondsen Amsterdam",
      description = "Sportfondsen zwembaden",
      url = "https://www.sportfondsen.nl/",
      pools = I(c("Sportfondsenbad Oost", "Sportplaza Mercator"))
    ),
    list(
      name = "Optisport",
      description = "Optisport zwembaden",
      url = "https://www.optisport.nl/",
      pools = I(c("Bijlmer Sportcentrum", "Sloterparkbad"))
    ),
    list(
      name = "Duran Sportcentrum",
      description = "Zwembad in Diemen (bij Amsterdam)",
      url = "https://www.diemen.nl/zwembad/",
      pools = I(c("Duranbad (Diemen)"))
    ),
    list(
      name = "AmstelveenSport",
      description = "Zwembad in Amstelveen (bij Amsterdam)",
      url = "https://amstelveensport.nl/zwembad-de-meerkamp/",
      pools = I(c("De Meerkamp (Amstelveen)"))
    ),
    list(
      name = "Sportfondsen De Sporthoeve",
      description = "Zwembad in Badhoevedorp (bij Amsterdam)",
      url = "https://sporthoeve.sportfondsen.nl/tijden-en-tarieven/",
      pools = I(c("De Sporthoeve (Badhoevedorp)"))
    ),
    list(
      name = "Sport in Aalsmeer",
      description = "Zwembad in Aalsmeer (bij Amsterdam)",
      url = "https://sportinaalsmeer.nl/zwembad-de-waterlelie",
      pools = I(c("De Waterlelie (Aalsmeer)"))
    ),
    list(
      name = "Sportbedrijf Zaanstad",
      description = "Zwembad in Zaandam (bij Amsterdam)",
      url = "https://www.sportbedrijfzaanstad.nl/zwembaden/de-slag/",
      pools = I(c("De Slag (Zaandam)"))
    ),
    list(
      name = "Zwembad De Breek",
      description = "Seizoensgebonden openluchtzwembad in Landsmeer",
      url = "https://www.debreek.nl/openingstijden/",
      pools = I(c("De Breek (Landsmeer)"))
    ),
    list(
      name = "Het Amstelbad",
      description = "Seizoensgebonden openluchtzwembad in Ouderkerk aan de Amstel",
      url = "https://www.amstelbad.nl/praktische-info/openingstijden/",
      pools = I(c("Amstelbad (Ouderkerk aan de Amstel)"))
    )
  )
)

write_json(metadata, "frontend/public/metadata.json", pretty = TRUE, auto_unbox = TRUE)

print(paste("Data collection complete. Found", nrow(all_swimming_data), "sessions across", length(unique(all_swimming_data$bad)), "pools and", length(get_pool_notices()), "active pool notices."))
print("Exported to data/fin.rds, frontend/public/data.json, and frontend/public/metadata.json")
