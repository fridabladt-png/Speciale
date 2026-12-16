# ============================================================
# TV2 NYHEDER 2012-2025 DIREKTE FRA TV2.DK
# Via "indlæs flere"-endpointet på TV2's sektionssider
# ============================================================
#
# SÅDAN VIRKER DET
#
# TV2's sektionssider henter flere artikler fra
#   decks.services.tv2.dk/deck/cross_promo_subsection
#     ?format=html&site=nyheder&section=nyheder&offset=<tidspunkt>
#
# Hvert svar giver de 8 artikler, der er udgivet lige før
# <tidspunkt>, med URL, titel og emnemærkat - plus et link til
# næste side (data-url med nyt offset). Ved at følge linket
# bladrer vi baglæns i tiden.
#
# section=nyheder dækker alle nyhedssektioner (udland, samfund,
# politik, krimi, business, kultur, ...) og også 2012-2014-URL'er
# uden sektion.
#
# Perioden deles op i år, som hentes parallelt. Hvert år gemmes
# løbende, så scriptet kan stoppes og startes igen.


# ------------------------------------------------------------
# 0. PAKKER
# ------------------------------------------------------------

packages <- c(
  "dplyr",
  "tibble",
  "curl",
  "xml2",
  "rvest",
  "readr",
  "tidyr"
)

missing_packages <- packages[
  !packages %in% rownames(installed.packages())
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

invisible(
  lapply(
    packages,
    library,
    character.only = TRUE
  )
)


# ------------------------------------------------------------
# 1. INDSTILLINGER
# ------------------------------------------------------------

YEARS <- 2012:2025

# Antal år der hentes samtidig
WORKERS <- 2

# Pause mellem kald (sekunder) - for at være høflig over for TV2
PAUSE <- 0.3

# Gem checkpoint efter så mange kald
SAVE_EVERY <- 25

DECK_URL <- paste0(
  "https://decks.services.tv2.dk/deck/cross_promo_subsection",
  "?format=html&site=nyheder&section=nyheder&offset="
)

EXISTING_TV2 <- c(
  # Downloads først - kopien i OneDrive-mappen er "kun online"
  file.path(path.expand("~"), "Downloads", "TV2_hele_datasættet.csv"),
  "TV2_hele_datasættet.csv"
)

OUT <- "tv2_direct_2012_2025"

dir.create(
  file.path(OUT, "aar"),
  recursive = TRUE,
  showWarnings = FALSE
)


log_tv2 <- function(...) {

  cat(
    format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    "-",
    ...,
    "\n"
  )

  flush.console()
}


iso_offset <- function(date) {

  paste0(
    format(as.Date(date), "%Y-%m-%d"),
    "T00:00:00.000Z"
  )
}


# ------------------------------------------------------------
# 2. HENT OG PARSE ÉN SIDE
# ------------------------------------------------------------

# Returnerer list(rows, next_offset) eller NULL ved fejl
fetch_deck <- function(offset) {

  for (attempt in 1:5) {

    result <- tryCatch({

      h <- curl::new_handle()

      curl::handle_setopt(
        h,
        timeout = 60,
        connecttimeout = 20,
        followlocation = TRUE,
        useragent = "Mozilla/5.0"
      )

      res <- curl::curl_fetch_memory(
        paste0(DECK_URL, offset),
        handle = h
      )

      if (res$status_code != 200) {
        stop("HTTP ", res$status_code)
      }

      txt <- rawToChar(res$content)

      Encoding(txt) <- "UTF-8"

      page <- xml2::read_html(txt)

      cards <- page |>
        rvest::html_elements("a.tc_teaser__link")

      urls <- rvest::html_attr(cards, "href")

      titles <- rvest::html_attr(cards, "aria-label")

      labels <- vapply(
        cards,
        function(card) {
          x <- rvest::html_element(card, ".ds_label")
          if (inherits(x, "xml_missing")) NA_character_ else rvest::html_text2(x)
        },
        character(1)
      )

      # Link til næste side
      data_urls <- page |>
        rvest::html_elements("[data-url]") |>
        rvest::html_attr("data-url")

      data_urls <- data_urls[grepl("offset=", data_urls)]

      next_offset <- if (length(data_urls) > 0) {
        sub("^.*[?&]offset=([^&]+).*$", "\\1", data_urls[1])
      } else {
        NA_character_
      }

      list(
        rows = tibble(
          url = urls,
          title = titles,
          label = labels
        ) |>
          filter(
            grepl("20[0-9]{2}-[0-9]{2}-[0-9]{2}-", url)
          ),
        next_offset = next_offset
      )

    }, error = function(e) NULL)

    if (!is.null(result)) {
      return(result)
    }

    Sys.sleep(attempt * 10)
  }

  NULL
}


# ------------------------------------------------------------
# 3. BLADR GENNEM ÉT ÅR
# ------------------------------------------------------------

fetch_year <- function(year) {

  checkpoint <- file.path(
    OUT,
    "aar",
    paste0(year, ".rds")
  )

  year_start <- as.Date(sprintf("%d-01-01", year))
  year_end   <- as.Date(sprintf("%d-01-01", year + 1))

  if (file.exists(checkpoint)) {
    state <- readRDS(checkpoint)
  } else {
    state <- list(
      rows = tibble(),
      offset = iso_offset(year_end),
      done = FALSE
    )
  }

  calls <- 0

  while (!state$done) {

    page <- fetch_deck(state$offset)

    if (is.null(page)) {

      saveRDS(state, checkpoint)

      log_tv2(
        "ADVARSEL:", year,
        "- TV2 svarer ikke ved", state$offset,
        "- stopper året. Kør scriptet igen senere."
      )

      return(invisible(FALSE))
    }

    calls <- calls + 1

    if (nrow(page$rows) > 0) {

      state$rows <- bind_rows(
        state$rows,
        page$rows |>
          mutate(
            page_offset = state$offset
          )
      )
    }

    next_offset <- page$next_offset

    # Liveblogs ligger i listen efter seneste opdatering, men
    # bærer deres oprindelige dato. Er sidste kort en liveblog,
    # springer next_offset måneder tilbage (fx 116 dage), og
    # alt ind imellem ville blive sprunget over. Spring derfor
    # kun 20 minutter tilbage, hvis next_offset ligger mere end
    # et døgn før de øvrige artikler på siden.
    if (nrow(page$rows) > 0 && !is.na(next_offset)) {

      card_dates <- as.Date(
        sub("^.*/(20[0-9]{2}-[0-9]{2}-[0-9]{2})-.*$", "\\1", page$rows$url)
      )

      typical_oldest <- sort(card_dates, decreasing = TRUE)[
        max(1, ceiling(length(card_dates) / 2))
      ]

      if (as.Date(substr(next_offset, 1, 10)) < typical_oldest - 1) {

        step_back <- as.POSIXct(
          substr(state$offset, 1, 19),
          format = "%Y-%m-%dT%H:%M:%S",
          tz = "UTC"
        ) - 20 * 60

        next_offset <- format(
          step_back,
          "%Y-%m-%dT%H:%M:%S.000Z",
          tz = "UTC"
        )
      }
    }

    # Ingen artikler eller intet næste-link: spring en dag tilbage,
    # så et hul i listen ikke stopper hele året.
    if (
      nrow(page$rows) == 0 ||
      is.na(next_offset) ||
      next_offset >= state$offset
    ) {

      next_offset <- iso_offset(
        as.Date(substr(state$offset, 1, 10)) - 1
      )
    }

    state$offset <- next_offset

    if (as.Date(substr(state$offset, 1, 10)) < year_start) {
      state$done <- TRUE
    }

    if (calls %% SAVE_EVERY == 0 || state$done) {

      saveRDS(state, checkpoint)

      log_tv2(
        year,
        "- nået til", substr(state$offset, 1, 10),
        "- artikler:", nrow(state$rows)
      )
    }

    Sys.sleep(PAUSE)
  }

  invisible(TRUE)
}


# ------------------------------------------------------------
# 4. KØR ALLE ÅR (PARALLELT)
# ------------------------------------------------------------

# Nyeste år først
year_status <- parallel::mclapply(
  rev(YEARS),
  fetch_year,
  mc.cores = WORKERS,
  mc.preschedule = FALSE
)


# ------------------------------------------------------------
# 5. SAML DATASÆT
# ------------------------------------------------------------

year_files <- list.files(
  file.path(OUT, "aar"),
  pattern = "\\.rds$",
  full.names = TRUE
)

unfinished_years <- sub(
  "\\.rds$",
  "",
  basename(year_files)[
    !vapply(year_files, function(f) isTRUE(readRDS(f)$done), logical(1))
  ]
)

normalize_title <- function(x) {
  tolower(gsub("[^[:alnum:]]", "", x))
}

tv2_direct <- bind_rows(
  lapply(year_files, function(f) readRDS(f)$rows)
) |>
  mutate(
    url = sub("[?#].*$", "", url),
    publication_date = as.Date(
      sub("^.*/(20[0-9]{2}-[0-9]{2}-[0-9]{2})-.*$", "\\1", url)
    ),
    path = sub("^https?://nyheder\\.tv2\\.dk", "", url),
    first_segment = ifelse(
      grepl("^/20[0-9]{2}-", path),
      NA_character_,
      sub("^/([^/]+)/.*$", "\\1", path)
    )
  ) |>
  filter(
    !is.na(publication_date),
    publication_date >= as.Date(sprintf("%d-01-01", min(YEARS))),
    publication_date <= as.Date(sprintf("%d-12-31", max(YEARS)))
  ) |>
  distinct(
    url,
    .keep_all = TRUE
  ) |>
  # Samme artikel med to stavemåder i URL'en (fx "loslader"/"loeslader")
  mutate(
    title_key = normalize_title(title)
  ) |>
  distinct(
    publication_date,
    title_key,
    .keep_all = TRUE
  ) |>
  mutate(
    year = as.integer(format(publication_date, "%Y")),
    source = "TV2 deck-endpoint"
  ) |>
  transmute(
    publication_date,
    year,
    first_segment,
    label,
    title,
    url,
    source
  ) |>
  arrange(
    publication_date,
    title
  )


saveRDS(
  tv2_direct,
  file.path(OUT, "tv2_direkte_2012_2025.rds")
)

readr::write_csv(
  tv2_direct,
  file.path(OUT, "tv2_direkte_2012_2025.csv")
)


# ------------------------------------------------------------
# 6. SAMMENLIGN MED EKSISTERENDE DATASÆT
# ------------------------------------------------------------

existing_file <- EXISTING_TV2[file.exists(EXISTING_TV2)][1]

comparison <- NULL

if (!is.na(existing_file)) {

  tv2_existing <- readr::read_csv(
    existing_file,
    show_col_types = FALSE
  ) |>
    mutate(
      publication_date = as.Date(publication_date),
      title_key = normalize_title(title)
    )

  direct_keys <- paste(
    tv2_direct$publication_date,
    normalize_title(tv2_direct$title)
  )

  existing_keys <- paste(
    tv2_existing$publication_date,
    tv2_existing$title_key
  )

  comparison <- full_join(
    tv2_direct |>
      count(year, name = "direkte"),
    tv2_existing |>
      count(year, name = "eksisterende"),
    by = "year"
  ) |>
    left_join(
      tv2_existing |>
        mutate(i_direkte = existing_keys %in% direct_keys) |>
        group_by(year) |>
        summarise(
          eksisterende_ogsaa_i_direkte = mean(i_direkte),
          .groups = "drop"
        ),
      by = "year"
    ) |>
    arrange(year)

  readr::write_csv(
    comparison,
    file.path(OUT, "sammenligning_med_eksisterende.csv")
  )

  # Samlet datasæt: alle direkte artikler + de eksisterende
  # (Wayback) artikler, som ikke blev fundet direkte. Ingen af
  # kilderne er komplet alene (testuge feb. 2020: direkte 165,
  # eksisterende 143, heraf 117 genfundet på titel).
  slug_of <- function(u) {
    s <- regmatches(u, regexpr("20[0-9]{2}-[0-9]{2}-[0-9]{2}-[^/?#]+", u))
    if (length(s) == 0) NA_character_ else s
  }

  direct_slugs <- vapply(tv2_direct$url, slug_of, character(1))

  existing_only <- tv2_existing |>
    mutate(
      slug = vapply(
        ifelse(is.na(direct_url), path, direct_url),
        function(u) slug_of(utils::URLdecode(u)),
        character(1)
      )
    ) |>
    filter(
      !existing_keys %in% direct_keys,
      !slug %in% direct_slugs
    ) |>
    distinct(
      publication_date,
      title_key,
      .keep_all = TRUE
    ) |>
    transmute(
      publication_date,
      year = as.integer(format(publication_date, "%Y")),
      first_segment = ifelse(first_segment %in% c("", NA) | grepl("^20[0-9]{2}-", first_segment), NA_character_, first_segment),
      label = NA_character_,
      title,
      url = direct_url,
      source = "Eksisterende datasæt (Wayback)"
    )

  tv2_union <- bind_rows(
    tv2_direct,
    existing_only
  ) |>
    arrange(
      publication_date,
      title
    )

  readr::write_csv(
    tv2_union,
    "TV2_2012_2025_samlet.csv"
  )

  log_tv2(
    "Samlet 2012-2025 gemt: TV2_2012_2025_samlet.csv -",
    nrow(tv2_direct), "direkte +",
    nrow(existing_only), "kun i eksisterende =",
    nrow(tv2_union)
  )
}


# ------------------------------------------------------------
# 7. OPSUMMERING
# ------------------------------------------------------------

cat("\n\n============================================\n")
cat("FÆRDIG\n")
cat("============================================\n\n")

cat(
  "TV2-artikler 2012-2025 (direkte):",
  nrow(tv2_direct),
  "\n\n"
)

if (length(unfinished_years) > 0) {

  cat(
    "OBS: Disse år blev ikke færdige:",
    paste(unfinished_years, collapse = ", "),
    "\nKør scriptet igen for at gøre dem færdige.\n\n"
  )
}

if (!is.null(comparison)) {

  cat("Sammenligning med eksisterende datasæt pr. år\n")
  cat("(eksisterende_ogsaa_i_direkte = andel af det gamle datasæt,\n")
  cat(" som også findes i det nye):\n")

  print(comparison, n = Inf)
}
