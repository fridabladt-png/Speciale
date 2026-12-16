# ============================================================
# TV2 2005-2025 VIA DECK-ENDPOINTET: NYHEDER, SPORT, UNDERHOLDNING, LIVSSTIL, VEJR
# ============================================================
#
# Samme metode som tv2_direct_2012_2025.R: bladrer baglæns i tiden via
#   decks.services.tv2.dk/deck/cross_promo_subsection
#     ?format=html&site=<site>&section=<site>&offset=<tidspunkt>
#
# Nyheder 2012-2025 er allerede hentet (tv2_direct_2012_2025), så her
# hentes nyheder 2005-2011 og de fire andre sites 2005-2025.
# Hvert site/år gemmes løbende, så scriptet kan stoppes og startes igen.

suppressPackageStartupMessages({
  library(curl)  # skal indlæses før fork, ellers segfault i mclapply
  library(dplyr)
  library(tibble)
  library(xml2)
  library(rvest)
  library(readr)
})

OPGAVER <- bind_rows(
  tibble(site = "nyheder", year = 2011:2005),
  tibble(site = "sport", year = 2025:2005),
  tibble(site = "underholdning", year = 2025:2005),
  tibble(site = "livsstil", year = 2025:2005),
  tibble(site = "vejr", year = 2025:2005)
)

WORKERS <- 2
PAUSE <- 0.3
SAVE_EVERY <- 25

# Kun til test
OUT <- Sys.getenv("TV2_OUT", "tv2_deck_alle")
MAX_CALLS <- as.numeric(Sys.getenv("TV2_MAX_CALLS", "Inf"))

DATO_URL <- "20[0-9]{2}-[0-9]{2}-[0-9]{2}-"

dir.create(file.path(OUT, "aar"), recursive = TRUE, showWarnings = FALSE)

log_tv2 <- function(...) {
  cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "-", ..., "\n")
  flush.console()
}

iso_offset <- function(date) {
  paste0(format(as.Date(date), "%Y-%m-%d"), "T00:00:00.000Z")
}


# Returnerer list(rows, n_uden_dato, next_offset) eller NULL ved fejl
fetch_deck <- function(site, offset) {

  url <- paste0(
    "https://decks.services.tv2.dk/deck/cross_promo_subsection",
    "?format=html&site=", site, "&section=", site, "&offset=", offset
  )

  for (attempt in 1:5) {

    result <- tryCatch({

      h <- curl::new_handle()
      curl::handle_setopt(h, timeout = 60, connecttimeout = 20,
                          followlocation = TRUE, useragent = "Mozilla/5.0")
      res <- curl::curl_fetch_memory(url, handle = h)

      if (res$status_code != 200) stop("HTTP ", res$status_code)

      txt <- rawToChar(res$content)
      Encoding(txt) <- "UTF-8"
      page <- read_html(txt)

      cards <- html_elements(page, "a.tc_teaser__link")
      labels <- vapply(cards, function(card) {
        x <- html_element(card, ".ds_label")
        if (inherits(x, "xml_missing")) NA_character_ else html_text2(x)
      }, character(1))

      rows <- tibble(url = html_attr(cards, "href"),
                     title = html_attr(cards, "aria-label"),
                     label = labels)

      data_urls <- html_attr(html_elements(page, "[data-url]"), "data-url")
      data_urls <- data_urls[grepl("offset=", data_urls)]

      list(
        rows = filter(rows, grepl(DATO_URL, url)),
        n_uden_dato = sum(!grepl(DATO_URL, rows$url)),
        next_offset = if (length(data_urls) > 0) {
          sub("^.*[?&]offset=([^&]+).*$", "\\1", data_urls[1])
        } else NA_character_
      )

    }, error = function(e) NULL)

    if (!is.null(result)) return(result)

    Sys.sleep(attempt * 10)
  }

  NULL
}


fetch_year <- function(i) {

  site <- OPGAVER$site[i]
  year <- OPGAVER$year[i]
  checkpoint <- file.path(OUT, "aar", paste0(site, "_", year, ".rds"))

  year_start <- as.Date(sprintf("%d-01-01", year))
  year_end   <- as.Date(sprintf("%d-01-01", year + 1))

  state <- if (file.exists(checkpoint)) {
    readRDS(checkpoint)
  } else {
    list(rows = tibble(), offset = iso_offset(year_end), n_uden_dato = 0, done = FALSE)
  }

  calls <- 0

  while (!state$done && calls < MAX_CALLS) {

    page <- fetch_deck(site, state$offset)

    if (is.null(page)) {
      saveRDS(state, checkpoint)
      log_tv2("ADVARSEL:", site, year, "- TV2 svarer ikke ved", state$offset,
              "- stopper. Kør scriptet igen senere.")
      return(invisible(FALSE))
    }

    calls <- calls + 1
    state$n_uden_dato <- state$n_uden_dato + page$n_uden_dato

    if (nrow(page$rows) > 0) {
      state$rows <- bind_rows(state$rows, mutate(page$rows, page_offset = state$offset))
    }

    next_offset <- page$next_offset

    # Liveblogs ligger efter seneste opdatering, men bærer deres
    # oprindelige dato, så next_offset kan springe måneder tilbage.
    # Spring i så fald kun et lille stykke tilbage. Grænsen følger sidens
    # tempo, så sites med få artikler ikke fejlagtigt tolkes som liveblog.
    # Giver et lille spring ingen nye artikler, fordobles det (max et døgn).
    if (nrow(page$rows) > 0 && !is.na(next_offset)) {

      card_dates <- as.Date(sub("^.*/(20[0-9]{2}-[0-9]{2}-[0-9]{2})-.*$", "\\1", page$rows$url))
      sorted_dates <- sort(card_dates, decreasing = TRUE)
      typical_oldest <- sorted_dates[max(1, ceiling(length(card_dates) / 2))]
      graense <- max(1, 3 * as.numeric(sorted_dates[1] - typical_oldest))

      if (as.Date(substr(next_offset, 1, 10)) < typical_oldest - graense) {
        nye <- !page$rows$url %in% state$sidst_set
        trin <- if (any(nye)) 20 else min(2 * coalesce(state$trin, 20), 24 * 60)
        state$trin <- trin
        step_back <- as.POSIXct(substr(state$offset, 1, 19),
                                format = "%Y-%m-%dT%H:%M:%S", tz = "UTC") - trin * 60
        next_offset <- format(step_back, "%Y-%m-%dT%H:%M:%S.000Z", tz = "UTC")
      }
      state$sidst_set <- page$rows$url
    }

    # Intet brugbart næste-link: spring en dag tilbage,
    # så et hul i listen ikke stopper hele året.
    if (is.na(next_offset) || next_offset >= state$offset) {
      next_offset <- iso_offset(as.Date(substr(state$offset, 1, 10)) - 1)
    }

    state$offset <- next_offset

    if (as.Date(substr(state$offset, 1, 10)) < year_start) state$done <- TRUE

    if (calls %% SAVE_EVERY == 0 || state$done) {
      saveRDS(state, checkpoint)
      log_tv2(site, year, "- nået til", substr(state$offset, 1, 10),
              "- artikler:", nrow(state$rows))
    }

    Sys.sleep(PAUSE)
  }

  saveRDS(state, checkpoint)
  invisible(TRUE)
}


invisible(parallel::mclapply(seq_len(nrow(OPGAVER)), fetch_year,
                             mc.cores = WORKERS, mc.preschedule = FALSE))


# ------------------------------------------------------------
# Saml
# ------------------------------------------------------------
filer <- list.files(file.path(OUT, "aar"), pattern = "\\.rds$", full.names = TRUE)
states <- lapply(filer, readRDS)
navne <- sub("\\.rds$", "", basename(filer))

status <- tibble(
  opgave = navne,
  done = vapply(states, function(s) isTRUE(s$done), logical(1)),
  n_raekker = vapply(states, function(s) nrow(s$rows), integer(1)),
  n_uden_dato = vapply(states, function(s) s$n_uden_dato, numeric(1))
)
write_csv(status, file.path(OUT, "status.csv"))

normalize_title <- function(x) tolower(gsub("[^[:alnum:]]", "", x))

tv2_deck <- bind_rows(Map(function(s, n) mutate(s$rows, site = sub("_[0-9]{4}$", "", n)), states, navne)) |>
  mutate(
    url = sub("[?#].*$", "", url),
    publication_date = as.Date(sub("^.*/(20[0-9]{2}-[0-9]{2}-[0-9]{2})-.*$", "\\1", url)),
    path = sub("^https?://[^/]+", "", url),
    first_segment = ifelse(grepl("^/20[0-9]{2}-", path), NA_character_, sub("^/([^/]+)/.*$", "\\1", path))
  ) |>
  filter(!is.na(publication_date),
         publication_date >= as.Date("2005-01-01"),
         publication_date <= as.Date("2025-12-31")) |>
  distinct(url, .keep_all = TRUE) |>
  mutate(title_key = normalize_title(title)) |>
  distinct(site, publication_date, title_key, .keep_all = TRUE) |>
  transmute(publication_date,
            year = as.integer(format(publication_date, "%Y")),
            site, first_segment, label, title, url,
            source = "TV2 deck-endpoint") |>
  arrange(publication_date, title)

saveRDS(tv2_deck, file.path(OUT, "tv2_deck_alle_2005_2025.rds"))
write_csv(tv2_deck, file.path(OUT, "tv2_deck_alle_2005_2025.csv"))

log_tv2("FÆRDIG -", nrow(tv2_deck), "artikler;",
        sum(!status$done), "opgaver ikke færdige af", nrow(OPGAVER))
print(as.data.frame(tv2_deck |> count(site, year) |> tidyr::pivot_wider(names_from = site, values_from = n)))
