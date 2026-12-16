# ============================================================
# DR - SUPPLERING AF SEKTIONER DER RAMMER 10.000-GRÆNSEN
# Indland + Udland + Regionalt 2005-2025
# ============================================================
#
# PROBLEMET
#
# articleSearch(sites: [sektion]) stopper ved offset 10.000,
# så for store sektioner (Indland, Udland) får man kun de
# nyeste ~10.000 artikler (ca. 2022-2026).
#
# LØSNINGEN
#
# articleSearch kan kombinere sektionsfilteret med et søgeord:
#   articleSearch(sites: [Indland], query: "regeringen", ...)
# Hvert søgeord giver en mindre liste. Er den under 10.000
# (fx "regeringen" i Indland = 4.725), er listen KOMPLET og
# går helt tilbage i tid. Vi kører mange søgeord, samler
# listerne og fjerner dubletter via urn.
#
# Søgeordene tages fra titlerne i de datasæt, du allerede har.
#
# HENSYN TIL DR
#
# Kun lette kald (under offset 10.000), ét ad gangen med pause.
# Svarer DR "Access Denied", holder scriptet 15 minutters pause.
# Alt gemmes løbende pr. sektion og søgeord.


# ------------------------------------------------------------
# 0. PAKKER
# ------------------------------------------------------------

packages <- c(
  "jsonlite",
  "dplyr",
  "tibble",
  "curl",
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

# Sektioner der rammer 10.000-grænsen.
# Regionalt er forældre-site for Nordjylland, Østjylland, Bornholm osv.
# Kort nyt (/nyheder/seneste) overtog fra ca. 2020 en stor del af
# de korte indlands- og udlandsnyheder.
# Nyheder er forældre-site for hele nyhedsområdet (Politik, Indland,
# Kort nyt, regionale, valgsites ...) og fanger også de generelle
# /nyheder/<titel>-artikler fra 2005-2018. Sektionen bestemmes
# derfor ud fra URL'en, når datasættet samles.
DR_SITES <- tibble(
  section = c("Indland", "Udland", "Regionalt", "Kort nyt", "Nyheder"),
  site_urn = c(
    "urn:dr:drupal:site:2f9c3cf8-b55e-4ee1-bf43-001e79223bdb",
    "urn:dr:drupal:site:ad59a36c-0c4e-4a4d-a9ff-d9bd22c16648",
    "urn:dr:drupal:site:b7d4458b-e624-4a84-9a9d-1742ee2a29ff",
    "urn:dr:drupal:site:e519c4f4-9488-4e76-bb8c-f22106c7c720",
    "urn:dr:drupal:site:cb361b66-3a32-4cea-ae23-3c1eba2db3fd"
  )
)

# Valgsites hentes helt af dr_valgsites.R
VALG_FILE <- "dr_valgsites_2005_2025.csv"

# Sektion ud fra URL'en (bruges for alle kilder)
section_from_url <- function(url, fallback) {
  dplyr::case_when(
    # Kun hele sti-segmenter, så fx /politik/valgkamp-... forbliver Politik
    grepl("dr\\.dk/nyheder/politik/(valg|valg20[0-9]{2}|kv[0-9]{2}|kommunalvalg|ep-valg|folketingsvalg)/", url) ~ "Valg",
    grepl("dr\\.dk/nyheder/indland/", url) ~ "Indland",
    grepl("dr\\.dk/nyheder/udland/", url) ~ "Udland",
    grepl("dr\\.dk/nyheder/regionale/", url) ~ "Regionalt",
    grepl("dr\\.dk/nyheder/seneste/", url) ~ "Kort nyt",
    grepl("dr\\.dk/nyheder/politik/", url) ~ "Politik",
    grepl("dr\\.dk/nyheder/penge/", url) ~ "Penge",
    grepl("dr\\.dk/nyheder/kultur/", url) ~ "Kultur",
    grepl("dr\\.dk/nyheder/viden/", url) ~ "Viden",
    grepl("dr\\.dk/nyheder/vejret/", url) ~ "Vejret",
    # /nyheder/<titel> uden undersektion = den generelle Nyheder-sektion
    grepl("dr\\.dk/nyheder/[^/]+/?$", url) ~ "Nyheder",
    TRUE ~ fallback
  )
}

# Filnavn-præfiks pr. sektion (uden mellemrum), fx "kortnyt"
section_slug <- function(section) gsub(" ", "", tolower(section))

TARGET_START <- as.Date("2005-01-01")
TARGET_END   <- as.Date("2025-12-31")

# Hullet der skal fyldes - bruges til stop-reglen
GAP_START <- as.Date("2005-01-01")
GAP_END   <- as.Date("2013-12-31")

# Antal søgeord (de hyppigste ord i titlerne)
N_WORDS <- 800

# Stop, når de seneste 50 søgeord tilsammen gav under
# denne andel nye artikler i 2005-2013
MIN_GAIN_LAST_50 <- 0.005

LIMIT <- 50

# Sekunder mellem kald. Hold den - DR blokerer ellers.
PAUSE <- 2.5

# Dine eksisterende filer
API_FILE      <- file.path(path.expand("~"), "dr_api_all_complete.csv")
WAYBACK_MODERN <- file.path(path.expand("~"), "dr_wayback_full", "DR_MODERN_API_COMPLETE.rds")
WAYBACK_OLD    <- file.path(path.expand("~"), "dr_wayback_full", "DR_7HOUR_DATASET.rds")

OUT <- "dr_sektion_supplering"

dir.create(
  file.path(OUT, "ord"),
  recursive = TRUE,
  showWarnings = FALSE
)


log_dr <- function(...) {

  cat(
    format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    "-",
    ...,
    "\n"
  )

  flush.console()
}


# ------------------------------------------------------------
# 2. API-KALD (ét ad gangen, med pause og blokerings-håndtering)
# ------------------------------------------------------------

article_search <- function(site_urn, word, offset) {

  query <- paste0(
    '{ articleSearch(',
    'sites: ["', site_urn, '"], ',
    'query: "', word, '", ',
    'onlyPrimary: true, ',
    'limit: ', LIMIT, ', ',
    'offset: ', sprintf("%.0f", offset),
    ') { totalCount nodes {',
    ' urn title startDate changedDate summary',
    ' wordCount urlPathId format',
    ' } } }'
  )

  api_url <- paste0(
    "https://www.dr.dk/tjenester/steffi/graphql?query=",
    URLencode(query, reserved = TRUE)
  )

  for (attempt in 1:10) {  # tålmodig: DR kan være utilgængelig i perioder

    Sys.sleep(PAUSE)

    res <- tryCatch(
      curl::curl_fetch_memory(
        api_url,
        handle = curl::new_handle(
          useragent = "Mozilla/5.0",
          timeout = 60
        )
      ),
      error = function(e) NULL
    )

    txt <- if (is.null(res)) "" else rawToChar(res$content)

    obj <- tryCatch(
      jsonlite::fromJSON(txt),
      error = function(e) NULL
    )

    if (!is.null(obj) && !is.null(obj$data$articleSearch)) {

      nodes <- obj$data$articleSearch$nodes

      return(list(
        total = obj$data$articleSearch$totalCount,
        rows = if (length(nodes) == 0) tibble() else as_tibble(nodes)
      ))
    }

    if (grepl("Access Denied", txt, fixed = TRUE)) {

      log_dr(
        "DR svarer 'Access Denied' - holder 15 minutters pause"
      )

      Sys.sleep(15 * 60)

    } else {

      Sys.sleep(min(attempt * 60, 900))
    }
  }

  stop(
    "DR svarer ikke. Vent et par timer og kør scriptet igen - ",
    "det fortsætter fra checkpoint."
  )
}


# ------------------------------------------------------------
# 3. SØGEORD FRA DINE EKSISTERENDE TITLER
# ------------------------------------------------------------

stopwords <- c(
  "efter", "eller", "også", "over", "under", "mellem", "mod",
  "fra", "til", "med", "for", "som", "det", "den", "der", "har",
  "ikke", "skal", "vil", "kan", "bliver", "blev", "være", "været",
  "have", "hvad", "hvor", "hvem", "hvorfor", "hvordan", "når",
  "men", "nu", "nye", "nyt", "får", "fik", "sig", "sine", "sin",
  "deres", "hans", "hendes", "dette", "disse", "efter", "inden",
  "uden", "igen", "mere", "mest", "flere", "første", "anden",
  "andre", "alle", "kun", "selv", "siger", "sagde", "mange",
  "store", "stor", "godt", "gode", "ingen", "noget", "nogle",
  "omkring", "måske", "aldrig", "altid", "stadig", "bare", "helt",
  "lige", "langt", "ikke", "dagens", "live", "video", "billeder"
)

words_file <- file.path(OUT, "soegeord.rds")

if (file.exists(words_file)) {

  words <- readRDS(words_file)

} else {

  titles <- c()

  if (file.exists(WAYBACK_MODERN)) {
    titles <- c(titles, readRDS(WAYBACK_MODERN)$title)
  }

  if (file.exists(WAYBACK_OLD)) {
    titles <- c(titles, readRDS(WAYBACK_OLD)$title)
  }

  if (file.exists(API_FILE)) {
    titles <- c(
      titles,
      readr::read_csv(API_FILE, show_col_types = FALSE, col_select = "title")$title
    )
  }

  tokens <- unlist(
    lapply(
      strsplit(tolower(titles[!is.na(titles)]), "[^[:alpha:]æøå]+"),
      unique
    )
  )

  tokens <- tokens[
    nchar(tokens) >= 4 &
      !tokens %in% stopwords
  ]

  words <- names(
    sort(table(tokens), decreasing = TRUE)
  )[seq_len(N_WORDS)]

  words <- words[!is.na(words)]

  saveRDS(words, words_file)
}

log_dr(
  "Søgeord:",
  length(words),
  "- de første:",
  paste(head(words, 15), collapse = ", ")
)


# ------------------------------------------------------------
# 4. HENT ÉN SEKTION × ÉT SØGEORD
# ------------------------------------------------------------

fetch_section_word <- function(section, site_urn, word) {

  checkpoint <- file.path(
    OUT,
    "ord",
    paste0(section_slug(section), "_", word, ".rds")
  )

  if (file.exists(checkpoint)) {
    state <- readRDS(checkpoint)
  } else {
    state <- list(rows = tibble(), next_offset = 0, total = NA, done = FALSE)
  }

  while (!state$done) {

    page <- article_search(
      site_urn,
      word,
      state$next_offset
    )

    if (is.na(state$total)) {
      state$total <- page$total
    }

    if (nrow(page$rows) > 0) {
      state$rows <- bind_rows(state$rows, page$rows)
    }

    state$next_offset <- state$next_offset + LIMIT

    # Slut: tom side, forbi totalCount, eller ved 10.000-grænsen
    if (
      nrow(page$rows) == 0 ||
      state$next_offset >= min(state$total, 10000)
    ) {
      state$done <- TRUE
    }

    saveRDS(state, checkpoint)
  }

  state$rows |>
    mutate(
      section = section,
      query_word = word
    )
}


# ------------------------------------------------------------
# 5. KØR ALLE SØGEORD
# ------------------------------------------------------------

in_gap <- function(start_date) {

  d <- as.Date(substr(start_date, 1, 10))

  !is.na(d) & d >= GAP_START & d <= GAP_END
}

all_urns <- character()

gap_urns <- character()

gain_history <- c()

for (w in seq_along(words)) {

  word <- words[w]

  new_gap <- 0

  for (s in seq_len(nrow(DR_SITES))) {

    rows <- fetch_section_word(
      DR_SITES$section[s],
      DR_SITES$site_urn[s],
      word
    )

    if (nrow(rows) == 0) next

    new_gap_urns <- setdiff(
      rows$urn[in_gap(rows$startDate)],
      gap_urns
    )

    new_gap <- new_gap + length(new_gap_urns)

    gap_urns <- c(gap_urns, new_gap_urns)

    all_urns <- union(all_urns, rows$urn)
  }

  gain_history <- c(gain_history, new_gap)

  log_dr(
    sprintf("[%d/%d]", w, length(words)),
    word,
    "- nye i 2005-2013:", new_gap,
    "- i alt 2005-2013:", length(gap_urns),
    "- unikke i alt:", length(all_urns)
  )

  if (
    w >= 100 &&
    sum(tail(gain_history, 50)) < MIN_GAIN_LAST_50 * length(gap_urns)
  ) {

    log_dr(
      "De seneste 50 søgeord gav næsten intet nyt - stopper."
    )

    break
  }
}


# ------------------------------------------------------------
# 6. SAML SUPPLERINGEN
# ------------------------------------------------------------

word_files <- list.files(
  file.path(OUT, "ord"),
  pattern = "\\.rds$",
  full.names = TRUE
)

supplement <- bind_rows(
  lapply(
    word_files,
    function(f) {
      prefix <- sub("_.*$", "", basename(f))
      section <- DR_SITES$section[match(prefix, section_slug(DR_SITES$section))]
      readRDS(f)$rows |>
        mutate(section = section)
    }
  )
) |>
  filter(!is.na(urn)) |>
  distinct(urn, .keep_all = TRUE) |>
  mutate(
    date = as.Date(substr(startDate, 1, 10)),
    year = as.integer(substr(startDate, 1, 4)),
    url = paste0("https://www.dr.dk", urlPathId),
    section = section_from_url(url, section)
  ) |>
  transmute(
    urn, year, date = as.character(date), section, title, url,
    summary, wordCount, format, startDate, changedDate,
    source = "API sektion + søgeord"
  )

readr::write_csv(
  supplement,
  file.path(OUT, "dr_indland_udland_supplering.csv")
)


# ------------------------------------------------------------
# 7. SAMLET DR-DATASÆT (INDLAND + UDLAND)
# ------------------------------------------------------------
#
# Kilder, i prioriteret rækkefølge (første urn vinder):
#   1. Din API-fil (dr_api_all_complete.csv)
#   2. Denne supplering
#   3. Wayback moderne (DR_MODERN_API_COMPLETE)
#   4. Wayback gamle .htm-sider (ingen urn - dedup på dato + titel)

sources <- list()

if (file.exists(API_FILE)) {

  sources$api <- readr::read_csv(
    API_FILE,
    show_col_types = FALSE,
    col_types = readr::cols(.default = "c")
  ) |>
    mutate(source = "API-fil (dr_api_all_complete)")
}

sources$supplement <- supplement |>
  mutate(across(everything(), as.character))

if (file.exists(VALG_FILE)) {

  sources$valg <- readr::read_csv(
    VALG_FILE,
    show_col_types = FALSE,
    col_types = readr::cols(.default = "c")
  ) |>
    select(-site) |>
    mutate(source = "Valgsites (dr_valgsites.R)")
}

if (file.exists(WAYBACK_MODERN)) {

  sources$wayback_modern <- readRDS(WAYBACK_MODERN) |>
    filter(!is.na(urn), !is.na(startDate)) |>
    transmute(
      urn,
      year = substr(startDate, 1, 4),
      date = substr(startDate, 1, 10),
      section,
      title,
      url = paste0("https://www.dr.dk", urlPathId),
      startDate,
      source = "Wayback moderne"
    )
}

if (file.exists(WAYBACK_OLD)) {

  sources$wayback_old <- readRDS(WAYBACK_OLD) |>
    filter(!is.na(title), !is.na(article_date)) |>
    transmute(
      urn = NA_character_,
      year = substr(article_date, 1, 4),
      date = article_date,
      section,
      title,
      url = clean_url,
      source = "Wayback gamle .htm"
    )
}

normalize_title <- function(x) tolower(gsub("[^[:alnum:]]", "", x))

dr_combined <- bind_rows(sources) |>
  mutate(
    section = section_from_url(url, section),
    key = ifelse(is.na(urn), paste(date, normalize_title(title)), urn)
  ) |>
  distinct(key, .keep_all = TRUE) |>
  # Samme artikel i gammel (.htm) og ny form: dedup på dato + titel
  mutate(title_key = paste(date, normalize_title(title))) |>
  arrange(is.na(urn)) |>
  distinct(title_key, .keep_all = TRUE) |>
  select(-key, -title_key) |>
  mutate(
    year = as.integer(year),
    date_d = as.Date(date)
  ) |>
  filter(
    !is.na(date_d),
    date_d >= TARGET_START,
    date_d <= TARGET_END
  ) |>
  select(-date_d) |>
  arrange(date, section, title)

dr_indland_udland <- dr_combined |>
  filter(section %in% c("Indland", "Udland"))

readr::write_csv(
  dr_combined,
  "DR_2005_2025_samlet_alle_sektioner.csv"
)

readr::write_csv(
  dr_indland_udland,
  "DR_indland_udland_2005_2025_samlet.csv"
)

readr::write_csv(
  dr_combined |>
    filter(section == "Regionalt"),
  "DR_regionalt_2005_2025_samlet.csv"
)

readr::write_csv(
  dr_combined |>
    filter(section == "Kort nyt"),
  "DR_kort_nyt_2005_2025_samlet.csv"
)

readr::write_csv(
  dr_combined |>
    filter(section %in% c("Nyheder", "Valg")),
  "DR_nyheder_og_valg_2005_2025_samlet.csv"
)


# ------------------------------------------------------------
# 8. DÆKNINGSTJEK
# ------------------------------------------------------------
#
# Wayback-datasættet (2014-2023) er indsamlet uafhængigt af
# søgeordene. Andelen af det, som suppleringen genfinder,
# er et godt mål for, hvor komplet søgeords-metoden er.

coverage <- NULL

if (!is.null(sources$wayback_modern)) {

  coverage <- sources$wayback_modern |>
    filter(section %in% c("Indland", "Udland")) |>
    mutate(fundet = urn %in% supplement$urn) |>
    group_by(year) |>
    summarise(
      wayback_artikler = n(),
      genfundet_af_supplering = round(mean(fundet), 3),
      .groups = "drop"
    )

  readr::write_csv(
    coverage,
    file.path(OUT, "daekningstjek.csv")
  )
}


# ------------------------------------------------------------
# 9. OPSUMMERING
# ------------------------------------------------------------

cat("\n\n============================================\n")
cat("FÆRDIG\n")
cat("============================================\n\n")

cat("Supplering (unikke artikler):", nrow(supplement), "\n")
cat("Samlet DR Indland + Udland 2005-2025:", nrow(dr_indland_udland), "\n\n")

if (!is.null(coverage)) {
  cat("Dækningstjek - andel af Wayback-artiklerne, som\n")
  cat("søgeords-metoden genfinder (1 = 100 %):\n")
  print(coverage, n = Inf)
  cat("\n")
}

cat("Indland + Udland pr. år og kilde:\n")

dr_indland_udland |>
  count(year, source) |>
  tidyr::pivot_wider(names_from = source, values_from = n, values_fill = 0) |>
  print(n = Inf)
