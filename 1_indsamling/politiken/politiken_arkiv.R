# ============================================================
# POLITIKEN DATASET 2005-2025
# Via Politikens datoarkiv: politiken.dk/arkiv/ÅÅÅÅ/M/D/
# ============================================================
#
# SÅDAN VIRKER DET
#
# Politiken har ingen fulde sitemaps som JP, men et datoarkiv,
# hvor hver dag har én side med alle dagens artikler:
#   URL, tidspunkt ("12. jun. 2008 kl. 00.00") og titel.
#
# Scriptet går dag for dag gennem perioden. Artiklerne skal
# ikke åbnes enkeltvis. Sektionen aflæses af URL'en
# (danmark, internationalt, kultur, debat, ...).
#
# For at kunne sammenligne med JP's indland/international/politik:
#   Politiken "danmark"        ~ JP "indland"
#   Politiken "internationalt" ~ JP "international"
#   politik ligger typisk under danmark/politik
#
# Alt gemmes løbende pr. år, så scriptet kan stoppes og
# startes igen.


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

TARGET_START <- as.Date("2005-01-01")
TARGET_END   <- as.Date("2025-12-31")

# Antal år der hentes samtidig
WORKERS <- 2

# Pause mellem kald (sekunder)
PAUSE <- 0.5

OUT <- "politiken_arkiv"

dir.create(
  file.path(OUT, "aar"),
  recursive = TRUE,
  showWarnings = FALSE
)


log_pol <- function(...) {

  cat(
    format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    "-",
    ...,
    "\n"
  )

  flush.console()
}


# ------------------------------------------------------------
# 2. HENT ÉN DAG
# ------------------------------------------------------------

archive_url <- function(day) {

  paste0(
    "https://politiken.dk/arkiv/",
    as.integer(format(day, "%Y")), "/",
    as.integer(format(day, "%m")), "/",
    as.integer(format(day, "%d")), "/"
  )
}


# Returnerer en tibble (evt. 0 rækker) eller NULL ved fejl
fetch_day <- function(day) {

  for (attempt in 1:6) {

    result <- tryCatch({

      h <- curl::new_handle()

      curl::handle_setopt(
        h,
        timeout = 60,
        connecttimeout = 20,
        followlocation = TRUE,
        useragent = "Mozilla/5.0",
        accept_encoding = "gzip"
      )

      res <- curl::curl_fetch_memory(
        archive_url(day),
        handle = h
      )

      if (res$status_code != 200) {
        stop("HTTP ", res$status_code)
      }

      txt <- rawToChar(res$content)

      Encoding(txt) <- "UTF-8"

      page <- xml2::read_html(txt)

      links <- page |>
        rvest::html_elements("a.archive-article__link")

      tibble(
        day = day,
        url = rvest::html_attr(links, "href"),
        time_text = vapply(
          links,
          function(a) {
            x <- rvest::html_element(a, ".archive-article__time")
            if (inherits(x, "xml_missing")) NA_character_ else trimws(rvest::html_text2(x))
          },
          character(1)
        ),
        title = vapply(
          links,
          function(a) {
            x <- rvest::html_element(a, ".archive-article__title")
            if (inherits(x, "xml_missing")) NA_character_ else trimws(rvest::html_text2(x))
          },
          character(1)
        )
      )

    }, error = function(e) NULL)

    if (!is.null(result)) {
      return(result)
    }

    Sys.sleep(min(attempt * 20, 300))
  }

  NULL
}


# ------------------------------------------------------------
# 3. HENT ÉT ÅR
# ------------------------------------------------------------

fetch_year <- function(year) {

  checkpoint <- file.path(
    OUT,
    "aar",
    paste0(year, ".rds")
  )

  days <- seq(
    max(as.Date(sprintf("%d-01-01", year)), TARGET_START),
    min(as.Date(sprintf("%d-12-31", year)), TARGET_END),
    by = "day"
  )

  if (file.exists(checkpoint)) {
    state <- readRDS(checkpoint)
  } else {
    state <- list(rows = tibble(), done_days = as.Date(character()))
  }

  todo <- days[!days %in% state$done_days]

  for (k in seq_along(todo)) {

    day <- todo[k]

    x <- fetch_day(day)

    if (is.null(x)) {

      log_pol("ADVARSEL: kunne ikke hente", format(day), "- springer over")

      next
    }

    state$rows <- bind_rows(state$rows, x)

    state$done_days <- c(state$done_days, day)

    if (k %% 15 == 0 || k == length(todo)) {

      saveRDS(state, checkpoint)

      log_pol(
        year, "- nået til", format(day),
        "- artikler:", nrow(state$rows),
        "- dage:", length(state$done_days), "af", length(days)
      )
    }

    Sys.sleep(PAUSE)
  }

  saveRDS(state, checkpoint)

  invisible(length(state$done_days) == length(days))
}


# ------------------------------------------------------------
# 4. KØR ALLE ÅR
# ------------------------------------------------------------

years <- as.integer(format(TARGET_START, "%Y")):as.integer(format(TARGET_END, "%Y"))

invisible(
  parallel::mclapply(
    rev(years),
    fetch_year,
    mc.cores = WORKERS,
    mc.preschedule = FALSE
  )
)


# ------------------------------------------------------------
# 5. BYG DATASÆT
# ------------------------------------------------------------

month_map <- c(
  jan = 1, feb = 2, mar = 3, apr = 4, maj = 5, jun = 6,
  jul = 7, aug = 8, sep = 9, okt = 10, nov = 11, dec = 12
)

pol_all <- bind_rows(
  lapply(
    list.files(file.path(OUT, "aar"), pattern = "\\.rds$", full.names = TRUE),
    function(f) readRDS(f)$rows
  )
)

missing_days <- setdiff(
  as.character(seq(TARGET_START, TARGET_END, by = "day")),
  as.character(unique(unlist(lapply(
    list.files(file.path(OUT, "aar"), pattern = "\\.rds$", full.names = TRUE),
    function(f) as.character(readRDS(f)$done_days)
  ))))
)

politiken <- pol_all |>
  filter(
    !is.na(url),
    grepl("/art[0-9]+", url)
  ) |>
  mutate(
    article_id = as.numeric(sub("^.*/art([0-9]+).*$", "\\1", url)),
    path = sub("^https?://politiken\\.dk/", "", url),
    section = sub("/.*$", "", path),
    subsection = ifelse(
      grepl("^[^/]+/[^/]+/art", path),
      sub("^[^/]+/([^/]+)/.*$", "\\1", path),
      NA_character_
    ),
    # "12. jun. 2008 kl. 00.00"
    time = sub("^.*kl\\.\\s*([0-9]{1,2})\\.([0-9]{2}).*$", "\\1:\\2", time_text),
    date = day,
    year = as.integer(format(day, "%Y"))
  ) |>
  # Samme artikel kan stå på flere dage - første dag vinder
  arrange(date) |>
  distinct(article_id, .keep_all = TRUE) |>
  transmute(
    article_id,
    year,
    date,
    time,
    section,
    subsection,
    title,
    url
  ) |>
  arrange(date, time)


saveRDS(
  politiken,
  file.path(OUT, "politiken_2005_2025.rds")
)

readr::write_csv(
  politiken,
  file.path(OUT, "politiken_2005_2025.csv")
)

# Svarende til JP's tre sektioner
politiken_jp_sammenlignelig <- politiken |>
  filter(
    section %in% c("danmark", "internationalt", "politik") |
      subsection %in% c("politik")
  )

readr::write_csv(
  politiken_jp_sammenlignelig,
  file.path(OUT, "politiken_danmark_internationalt_politik_2005_2025.csv")
)


# ------------------------------------------------------------
# 6. OPSUMMERING
# ------------------------------------------------------------

cat("\n\n============================================\n")
cat("FÆRDIG\n")
cat("============================================\n\n")

cat("Politiken-artikler 2005-2025:", nrow(politiken), "\n")
cat("Heraf danmark/internationalt/politik:", nrow(politiken_jp_sammenlignelig), "\n")

if (length(missing_days) > 0) {
  cat(
    "\nOBS:", length(missing_days),
    "dage kunne ikke hentes. Kør scriptet igen for at hente dem.\n"
  )
}

cat("\nTop-sektioner:\n")
print(head(sort(table(politiken$section), decreasing = TRUE), 20))

cat("\nArtikler pr. år og hovedsektion:\n")

politiken |>
  mutate(
    gruppe = case_when(
      section == "politik" | subsection %in% "politik" ~ "politik",
      section == "danmark" ~ "danmark (øvrig)",
      section == "internationalt" ~ "internationalt",
      TRUE ~ "øvrige"
    )
  ) |>
  count(year, gruppe) |>
  tidyr::pivot_wider(names_from = gruppe, values_from = n, values_fill = 0) |>
  print(n = Inf)
