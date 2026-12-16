# ============================================================
# DR - ØVRIGE HOVEDOMRÅDER (sport, Ligetil, DR Lær, P3, ...)
# Så DR kan sammenlignes med Retrievers tal for hele dr.dk
# ============================================================
#
# Nyhederne (Nyheder-sitet og dets undersektioner) er hentet af
# dr_sektion_supplering.R m.fl. Dette script henter DR's ØVRIGE
# hovedområder - de sites, der ikke ligger under Nyheder.
#
# Pr. hovedområde:
#   1. Hent de nyeste op til 10.000 artikler (articleSearch med
#      sites-filter, uden søgeord).
#   2. Er der under 10.000, er listen komplet -> færdig.
#   3. Ellers: lav en ordliste fra områdets egne titler og hent
#      articleSearch(sites, query = ord) for hvert ord, indtil nye
#      ord næsten ikke giver nye artikler.
#
# Kun lette kald (under offset 10.000), ét ad gangen med pause.
# Alt gemmes løbende. Resultat:
#   dr_ovrige/dr_ovrige_sektioner.csv  (section = hovedområde)


packages <- c("jsonlite", "dplyr", "tibble", "curl", "readr")
missing_packages <- packages[!packages %in% rownames(installed.packages())]
if (length(missing_packages) > 0) install.packages(missing_packages)
invisible(lapply(packages, library, character.only = TRUE))


# ------------------------------------------------------------
# 1. INDSTILLINGER
# ------------------------------------------------------------

# DR's hovedområder uden for Nyheder (fundet via parentSites).
# Største først.
ROOT_SITES <- tibble::tribble(
  ~section,              ~urn,
  "Sport",               "fb2dcd05-35f2-4246-babc-0ff81a81fc3d",
  "Ligetil",             "f19a145a-14ab-4eb0-97cf-e1d60ff5c9f1",
  "DR Lær",              "d32620a1-6a0c-49be-8754-9dec66dfec7d",
  "Ultra",               "4a3c075c-d7d5-4ef0-9e69-94f1ed76e936",
  "Presse",              "31e8411d-a3ea-4da8-aba2-f4a240fcbfe8",
  "Om DR",               "3682af71-1e4a-443a-a636-ede757a88d42",
  "Lev nu",              "30fcf6a4-6a7f-41a2-a349-ad775a5d8c5a",
  "event",               "f4dd23bb-38f3-4c95-ae87-62fa8d335d88",
  "Skole",               "561579fe-3d43-47a9-8c8e-de6b634eb605",
  "Mit Liv",             "3b0c9780-d07c-4735-8659-e46cd3ff6f2b",
  "Musik",               "941d89d0-3632-405c-90eb-1cd1a9ff1f42",
  "Det bedste fra DR",   "fa8c4da5-2285-4702-a738-8ab1090f2ae8",
  "Natur & Teknologi",   "5eff6519-15a9-46ab-bc1a-cf958bc34225",
  "Etik og rettelser",   "813c248a-db8d-4748-b06e-b4246558c38a",
  "Tværs",               "c0a9980d-9fac-409f-9ae7-59d5d3176cf4",
  "X Factor",            "821ec8cf-b1f0-4233-b43a-6339e529de52",
  "P3",                  "cf1ae966-240f-4c4e-920f-39aea3a86c94",
  "Dansk",               "4dca3198-6c52-433c-9cb3-cb2043e71d03",
  "Historie",            "114ddef3-99fe-4c5d-8d4d-57304026c163",
  "Børn",                "c272dae5-635f-47bd-996c-c3ee27ab5be7",
  "Samfundsfag",         "dbacd74f-574b-46b7-8460-b40d3ab3f469",
  "Studie",              "6843411d-f2e0-4337-9787-0acd9b534efe",
  "ULTRA:BYTES",         "aa618bd4-5518-4675-b6d0-dbe259ab00e9",
  "Satire",              "bdb0010a-91dd-45c2-b73b-80d763a7303c",
  "Sundhedsundervisning","b22af928-69aa-4f24-a94f-0ac7ad6562ce",
  "Brugernes redaktør",  "75f20dd8-efc6-4907-af97-e01de6d53585",
  "Mad",                 "5f369954-570d-4552-b66f-8eb8af1624cb",
  "Matematik",           "7ef79355-87b5-40a9-aeb0-d5b22c90f919",
  "Ramasjang",           "e6f09e3d-5d3d-42c5-8b38-a3ee88e8f9cb",
  "Understøttende undervisning", "cfdf11f1-988b-442a-bf65-9da5d79977ad",
  "Medieudviklingen",    "1b6a8fe4-b5f5-4395-9282-6125bf5f1125",
  "Temaer",              "4964028c-5a43-4278-91b7-8ac789fc0fda",
  # Ældre sites uden forældre (kan overlappe nyhederne - fjernes ved sammenlægning)
  "Politik (ældre site)", "c689b57c-9ea0-4f8f-a39f-7dc11d28f746",
  "Penge (ældre site)",   "347d3021-a697-46f5-a9e4-e35b33ac830d"
) |>
  mutate(urn = paste0("urn:dr:drupal:site:", urn))

# Antal søgeord pr. stort område (fra områdets egne titler)
N_WORDS <- 400

# Stop når de seneste 40 ord tilsammen giver under denne andel nye artikler
MIN_GAIN_LAST_40 <- 0.005

LIMIT <- 50
PAUSE <- 2.5

OUT <- "dr_ovrige"
dir.create(file.path(OUT, "lister"), recursive = TRUE, showWarnings = FALSE)


log_dr <- function(...) {
  cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "-", ..., "\n")
  flush.console()
}

slugify <- function(x) gsub("[^a-z0-9]+", "", tolower(iconv(x, to = "ASCII//TRANSLIT")))


# ------------------------------------------------------------
# 2. API-KALD
# ------------------------------------------------------------

article_search <- function(site_urn, word, offset) {

  query <- paste0(
    '{ articleSearch(',
    'sites: ["', site_urn, '"], ',
    if (!is.na(word)) paste0('query: "', word, '", ') else "",
    'onlyPrimary: true, ',
    'limit: ', LIMIT, ', ',
    'offset: ', sprintf("%.0f", offset),
    ') { totalCount nodes {',
    ' urn title startDate urlPathId',
    ' } } }'
  )

  api_url <- paste0(
    "https://www.dr.dk/tjenester/steffi/graphql?query=",
    URLencode(query, reserved = TRUE)
  )

  for (attempt in 1:10) {

    Sys.sleep(PAUSE)

    res <- tryCatch(
      curl::curl_fetch_memory(api_url, handle = curl::new_handle(useragent = "Mozilla/5.0", timeout = 60)),
      error = function(e) NULL
    )

    txt <- if (is.null(res)) "" else rawToChar(res$content)

    obj <- tryCatch(jsonlite::fromJSON(txt), error = function(e) NULL)

    if (!is.null(obj) && !is.null(obj$data$articleSearch)) {
      nodes <- obj$data$articleSearch$nodes
      return(list(
        total = obj$data$articleSearch$totalCount,
        rows = if (length(nodes) == 0) tibble() else as_tibble(nodes)
      ))
    }

    if (grepl("Access Denied", txt, fixed = TRUE)) {
      log_dr("DR svarer 'Access Denied' - holder 15 minutters pause")
      Sys.sleep(15 * 60)
    } else {
      Sys.sleep(min(attempt * 60, 900))
    }
  }

  stop("DR svarer ikke. Vent et par timer og kør scriptet igen.")
}


# Henter én liste (område + evt. ord) helt, op til 10.000
fetch_list <- function(section, site_urn, word = NA) {

  f <- file.path(OUT, "lister", paste0(slugify(section), "_", if (is.na(word)) "ALLE" else slugify(word), ".rds"))

  state <- if (file.exists(f)) readRDS(f) else list(rows = tibble(), next_offset = 0, total = NA, done = FALSE)

  while (!state$done) {

    page <- article_search(site_urn, word, state$next_offset)

    if (is.na(state$total)) state$total <- page$total

    if (nrow(page$rows) > 0) state$rows <- bind_rows(state$rows, page$rows)

    state$next_offset <- state$next_offset + LIMIT

    if (nrow(page$rows) == 0 || state$next_offset >= min(state$total, 10000)) state$done <- TRUE

    saveRDS(state, f)
  }

  state
}


# ------------------------------------------------------------
# 3. ORDLISTE FRA ET OMRÅDES EGNE TITLER
# ------------------------------------------------------------

stopwords <- c(
  "efter", "eller", "også", "over", "under", "mellem", "fra", "til", "med",
  "for", "som", "det", "den", "der", "har", "ikke", "skal", "vil", "kan",
  "bliver", "blev", "være", "været", "have", "hvad", "hvor", "hvem", "hvorfor",
  "hvordan", "når", "men", "nye", "nyt", "får", "fik", "sig", "sine", "sin",
  "deres", "hans", "hendes", "dette", "disse", "inden", "uden", "igen", "mere",
  "mest", "flere", "første", "anden", "andre", "alle", "kun", "selv", "siger",
  "sagde", "mange", "store", "stor", "godt", "gode", "ingen", "noget", "nogle",
  "omkring", "måske", "aldrig", "altid", "stadig", "bare", "helt", "lige",
  "langt", "video", "billeder", "live", "dagens"
)

make_words <- function(titles, n) {
  tok <- unlist(lapply(strsplit(tolower(titles[!is.na(titles)]), "[^[:alpha:]æøå]+"), unique))
  tok <- tok[nchar(tok) >= 4 & !tok %in% stopwords]
  head(names(sort(table(tok), decreasing = TRUE)), n)
}


# ------------------------------------------------------------
# 4. KØR ALLE HOVEDOMRÅDER
# ------------------------------------------------------------

for (s in seq_len(nrow(ROOT_SITES))) {

  section <- ROOT_SITES$section[s]
  site_urn <- ROOT_SITES$urn[s]

  base <- fetch_list(section, site_urn)

  log_dr(section, "- nyeste liste:", nrow(base$rows), "artikler (totalCount", base$total, ")")

  if (is.na(base$total) || base$total < 10000) next

  # Stort område: søgeord fra områdets egne titler
  words_file <- file.path(OUT, paste0("ord_", slugify(section), ".rds"))
  words <- if (file.exists(words_file)) readRDS(words_file) else make_words(base$rows$title, N_WORDS)
  saveRDS(words, words_file)

  seen <- unique(base$rows$urn)
  gains <- c()

  for (w in seq_along(words)) {

    st <- fetch_list(section, site_urn, words[w])

    new <- setdiff(unique(st$rows$urn), seen)
    seen <- c(seen, new)
    gains <- c(gains, length(new))

    if (w %% 10 == 0) {
      log_dr(section, sprintf("[%d/%d]", w, length(words)), words[w],
             "- unikke i alt:", length(seen), "- nye de seneste 10 ord:", sum(tail(gains, 10)))
    }

    if (w >= 60 && sum(tail(gains, 40)) < MIN_GAIN_LAST_40 * length(seen)) {
      log_dr(section, "- de seneste 40 ord gav næsten intet nyt - stopper ved ord", w)
      break
    }
  }

  log_dr(section, "- FÆRDIG:", length(seen), "unikke artikler")
}


# ------------------------------------------------------------
# 5. SAML
# ------------------------------------------------------------

files <- list.files(file.path(OUT, "lister"), pattern = "\\.rds$", full.names = TRUE)
slug_map <- setNames(ROOT_SITES$section, slugify(ROOT_SITES$section))

ovrige <- bind_rows(lapply(files, function(f) {
  r <- readRDS(f)$rows
  if (nrow(r) == 0) return(NULL)
  r |> mutate(section = unname(slug_map[sub("_.*$", "", basename(f))]))
})) |>
  filter(!is.na(urn)) |>
  distinct(urn, .keep_all = TRUE) |>
  transmute(
    urn,
    year = as.integer(substr(startDate, 1, 4)),
    date = substr(startDate, 1, 10),
    section,
    title,
    url = paste0("https://www.dr.dk", urlPathId),
    source = "DR øvrige hovedområder"
  ) |>
  filter(year >= 2005, year <= 2025) |>
  arrange(date)

write_csv(ovrige, file.path(OUT, "dr_ovrige_sektioner.csv"))

cat("\n\n============================================\n")
cat("FÆRDIG\n")
cat("============================================\n\n")

cat("DR-artikler i øvrige hovedområder 2005-2025:", nrow(ovrige), "\n\n")
print(count(ovrige, section, sort = TRUE), n = Inf)
cat("\n")
print(count(ovrige, year), n = Inf)
