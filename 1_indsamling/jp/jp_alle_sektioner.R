# ============================================================
# JYLLANDS-POSTEN DATASET 2005-2025 - ALLE SEKTIONER
# Sitemaps + metadata fra hver artikelside
# ============================================================
#
# SÅDAN VIRKER DET
#
# 1. JP's sitemaps (jyllands-posten.dk/sitemapindex.xml) lister
#    ca. 2,2 mio. URL'er. Vi beholder kun de valgte sektioner.
#
# 2. Sitemaps har kun "lastmod" (seneste ændring), ikke
#    udgivelsesdato, og gamle URL'er (articleXXXX.ece) har ingen
#    titel. Derfor åbnes hver artikel, og vi læser:
#       og:title                -> titel
#       article:published_time  -> udgivelsesdato
#       article:section         -> JP's egen sektion
#
#    Kun de første ~30 KB af siden læses (metadata står i
#    toppen), så vi ikke henter hele siden (~460 KB).
#
# 3. Artikel-id'et kan IKKE bruges til at frasortere år før
#    2005 - de ældste id'er blander 1999-2005. Derfor hentes
#    alle artikler i sektionerne, og der filtreres bagefter.
#
# Alt gemmes løbende, så scriptet kan stoppes og startes igen.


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

# Første del af URL'en efter jyllands-posten.dk/
# "international" svarer til DR's Udland.
# Andre muligheder: "erhverv", "kultur", "debat", "sport", ...
# ALLE redaktionelle sektioner. Kun tekniske sider, annoncer,
# testsider og lignende udelades.
EXCLUDE_SECTIONS <- c(
  "advertorial", "annoncering", "jptest", "import", "om", "service",
  "kontakt", "migration_catalog", "adops", "http:", "https:",
  "nyhedsbreve", "hjernesport", "velkommen", "topic", "guide",
  "guidedk", "radio", "video", "lyt", "rettelser"
)

# Antal samtidige forespørgsler
WORKERS <- 4

# Artikler pr. batch (gemmes efter hver batch)
BATCH_SIZE <- 400

# Hvor mange bytes af hver side der læses
MAX_BYTES <- 30000

SITEMAP_INDEX <- "https://jyllands-posten.dk/sitemapindex.xml"

OUT <- "jp_alle"

# Genbrug sitemaps og de ~700.000 artikler, der allerede er hentet
# af jp_full.R, så kun de nye sektioner skal hentes.
dir.create(OUT, showWarnings = FALSE)
for (f in c("sitemap_urls.rds", "articles_checkpoint.rds")) {
  if (!file.exists(file.path(OUT, f)) && file.exists(file.path("jp_full", f))) {
    file.copy(file.path("jp_full", f), file.path(OUT, f))
  }
}

dir.create(
  file.path(OUT, "sitemaps"),
  recursive = TRUE,
  showWarnings = FALSE
)


log_jp <- function(...) {

  cat(
    format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    "-",
    ...,
    "\n"
  )

  flush.console()
}


new_jp_handle <- function() {

  h <- curl::new_handle()

  curl::handle_setopt(
    h,
    timeout = 60,
    connecttimeout = 20,
    followlocation = TRUE,
    useragent = "Mozilla/5.0",
    accept_encoding = "gzip"
  )

  h
}


# ------------------------------------------------------------
# 2. HENT SITEMAPS
# ------------------------------------------------------------

sitemap_urls_file <- file.path(
  OUT,
  "sitemap_urls.rds"
)

if (file.exists(sitemap_urls_file)) {

  sitemap_urls <- readRDS(sitemap_urls_file)

  log_jp(
    "Sitemap-URL'er findes allerede:",
    nrow(sitemap_urls)
  )

} else {

  index_txt <- rawToChar(
    curl::curl_fetch_memory(
      SITEMAP_INDEX,
      handle = new_jp_handle()
    )$content
  )

  sitemap_files <- regmatches(
    index_txt,
    gregexpr("(?<=<loc>)[^<]+", index_txt, perl = TRUE)
  )[[1]]

  # Kun de nummererede sitemaps (ikke annoncering/native)
  sitemap_files <- sitemap_files[
    grepl("/sitemap[0-9]+\\.xml$", sitemap_files)
  ]

  log_jp(
    "Antal sitemaps:",
    length(sitemap_files)
  )

  sitemap_urls <- bind_rows(
    lapply(
      sitemap_files,
      function(sm) {

        local_file <- file.path(
          OUT,
          "sitemaps",
          basename(sm)
        )

        if (!file.exists(local_file)) {

          for (attempt in 1:4) {

            ok <- tryCatch({
              curl::curl_download(
                sm,
                local_file,
                handle = new_jp_handle()
              )
              TRUE
            }, error = function(e) FALSE)

            if (ok) break

            Sys.sleep(attempt * 5)
          }

          Sys.sleep(0.5)
        }

        txt <- paste(
          readLines(local_file, warn = FALSE, encoding = "UTF-8"),
          collapse = ""
        )

        locs <- regmatches(
          txt,
          gregexpr("(?<=<loc>)[^<]+", txt, perl = TRUE)
        )[[1]]

        lastmods <- regmatches(
          txt,
          gregexpr("(?<=<lastmod>)[^<]+", txt, perl = TRUE)
        )[[1]]

        log_jp(
          basename(sm),
          "-",
          length(locs),
          "URL'er"
        )

        tibble(
          url = locs,
          lastmod = if (length(lastmods) == length(locs)) lastmods else NA_character_
        )
      }
    )
  )

  saveRDS(
    sitemap_urls,
    sitemap_urls_file
  )
}


# ------------------------------------------------------------
# 3. UDVÆLG ARTIKLER I DE VALGTE SEKTIONER
# ------------------------------------------------------------

articles <- sitemap_urls |>
  mutate(
    path = sub("^https?://(www\\.)?jyllands-posten\\.dk/", "", url),
    url_section = tolower(sub("/.*$", "", path)),
    article_id = suppressWarnings(
      as.numeric(
        sub(
          "^.*/(?:ECE|article)([0-9]+)(?:/|\\.ece).*$",
          "\\1",
          path,
          perl = TRUE
        )
      )
    ),
    is_slug_url = grepl("/ECE[0-9]+/", path)
  ) |>
  filter(
    !url_section %in% EXCLUDE_SECTIONS,
    url_section != "",
    !is.na(article_id)
  ) |>
  # Samme artikel kan optræde med både gammel og ny URL.
  # Den nye (med titel i URL'en) foretrækkes.
  arrange(
    article_id,
    desc(is_slug_url)
  ) |>
  distinct(
    article_id,
    .keep_all = TRUE
  ) |>
  select(
    article_id,
    url,
    url_section,
    lastmod
  )

log_jp(
  "Artikler i valgte sektioner:",
  nrow(articles)
)

print(
  count(articles, url_section)
)

# Frigør hukommelse - gør de parallelle workers meget hurtigere
rm(sitemap_urls)
invisible(gc())


# ------------------------------------------------------------
# 4. LÆS METADATA FRA ÉN ARTIKEL
# ------------------------------------------------------------

meta_content <- function(page, selector) {

  x <- page |>
    rvest::html_element(selector) |>
    rvest::html_attr("content")

  if (length(x) == 0) NA_character_ else x
}


fetch_jp_meta <- function(url) {

  result <- tryCatch({

    con <- curl::curl(
      url,
      open = "rb",
      handle = new_jp_handle()
    )

    on.exit(close(con), add = TRUE)

    # Læs kun toppen af siden
    buf <- raw()

    while (length(buf) < MAX_BYTES) {

      chunk <- readBin(con, "raw", n = 8192)

      if (length(chunk) == 0) break

      buf <- c(buf, chunk)

      if (
        length(buf) > 6000 &&
        grepl("article:published_time", rawToChar(buf), fixed = TRUE)
      ) {
        break
      }
    }

    html_txt <- rawToChar(buf)

    Encoding(html_txt) <- "UTF-8"

    page <- xml2::read_html(html_txt)

    title <- meta_content(page, 'meta[property="og:title"]')
    published <- meta_content(page, 'meta[property="article:published_time"]')
    meta_section <- meta_content(page, 'meta[property="article:section"]')

    list(
      status = if (is.na(published)) "no_meta" else "ok",
      title = title,
      published = published,
      meta_section = meta_section
    )

  }, error = function(e) {

    msg <- conditionMessage(e)

    # 404/410 o.l. er permanente - prøv ikke igen
    code <- regmatches(msg, regexpr("HTTP error [0-9]+", msg))

    list(
      status = if (length(code)) sub("HTTP error ", "http_", code) else "error",
      title = NA_character_,
      published = NA_character_,
      meta_section = NA_character_
    )
  })

  result
}


# ------------------------------------------------------------
# 5. CHECKPOINT
# ------------------------------------------------------------

checkpoint <- file.path(
  OUT,
  "articles_checkpoint.rds"
)

results <- articles |>
  mutate(
    status = NA_character_,
    title = NA_character_,
    published = NA_character_,
    meta_section = NA_character_
  )

result_columns <- c(
  "status",
  "title",
  "published",
  "meta_section"
)

if (file.exists(checkpoint)) {

  saved <- readRDS(checkpoint)

  m <- match(
    results$article_id,
    saved$article_id
  )

  found <- !is.na(m)

  for (col in result_columns) {
    results[[col]][found] <- saved[[col]][m[found]]
  }

  log_jp(
    "Genoptager. Allerede hentet:",
    sum(results$status %in% "ok", na.rm = TRUE)
  )
}


# ------------------------------------------------------------
# 6. HENT ALLE ARTIKLER
# ------------------------------------------------------------

# Op til 3 runder: anden og tredje runde prøver igen de
# artikler, der fejlede midlertidigt ("error").
for (round in 1:3) {

  todo <- which(
    is.na(results$status) |
      results$status == "error"
  )

  if (length(todo) == 0) {
    break
  }

  log_jp(
    "RUNDE",
    round,
    "- mangler:",
    length(todo)
  )

  batches <- split(
    todo,
    ceiling(seq_along(todo) / BATCH_SIZE)
  )

  start_time <- Sys.time()

  for (b in seq_along(batches)) {

    idx <- batches[[b]]

    result_list <- parallel::mclapply(
      results$url[idx],
      fetch_jp_meta,
      mc.cores = WORKERS,
      # TRUE = hver worker får en stak artikler i stedet for
      # at starte en ny proces pr. artikel
      mc.preschedule = TRUE
    )

    # mclapply kan returnere en try-error, hvis en worker dør
    result_list <- lapply(
      result_list,
      function(r) {
        if (is.list(r)) r else list(
          status = "error",
          title = NA_character_,
          published = NA_character_,
          meta_section = NA_character_
        )
      }
    )

    result_df <- bind_rows(result_list)

    for (col in result_columns) {
      results[[col]][idx] <- result_df[[col]]
    }

    saveRDS(
      results,
      checkpoint
    )

    done_total <- sum(!is.na(results$status) & results$status != "error")

    elapsed <- as.numeric(difftime(Sys.time(), start_time, units = "hours"))

    rate <- (b * BATCH_SIZE) / max(elapsed, 1e-6)

    remaining <- length(todo) - b * BATCH_SIZE

    log_jp(
      "Batch", b, "af", length(batches),
      "- ok i batchen:", sum(result_df$status == "ok"),
      "- fejl:", sum(result_df$status == "error"),
      "- færdige i alt:", done_total, "af", nrow(results),
      "- ca.", round(max(remaining, 0) / rate, 1), "timer tilbage"
    )

    # Hvis næsten alt fejler, er vi sandsynligvis blokeret
    if (mean(result_df$status == "error") > 0.5) {

      log_jp(
        "ADVARSEL: over halvdelen fejlede - holder 5 min. pause"
      )

      Sys.sleep(300)
    }
  }

  Sys.sleep(30)
}


# ------------------------------------------------------------
# 7. BYG DATASÆT
# ------------------------------------------------------------

jp_local_date <- function(x) {

  t <- as.POSIXct(
    substr(x, 1, 19),
    format = "%Y-%m-%dT%H:%M:%S",
    tz = "UTC"
  )

  as.Date(
    format(
      t,
      tz = "Europe/Copenhagen",
      "%Y-%m-%d"
    )
  )
}


jp_final <- results |>
  filter(
    status == "ok"
  ) |>
  mutate(
    date = jp_local_date(published)
  ) |>
  filter(
    !is.na(date),
    date >= TARGET_START,
    date <= TARGET_END
  ) |>
  mutate(
    year = as.integer(format(date, "%Y")),

    section = case_when(
      url_section == "indland" ~ "Indland",
      url_section == "international" ~ "Udland",
      url_section == "politik" ~ "Politik",
      TRUE ~ url_section
    )
  ) |>
  transmute(
    article_id,
    year,
    date,
    section,
    meta_section,
    title,
    url,
    published
  ) |>
  arrange(
    date,
    section,
    title
  )


saveRDS(
  jp_final,
  file.path(OUT, "jp_alle_artikler_2005_2025.rds")
)

readr::write_csv(
  jp_final,
  file.path(OUT, "jp_alle_artikler_2005_2025.csv")
)

# Kontrolfil: artikler der ikke kunne hentes
readr::write_csv(
  results |>
    filter(status != "ok"),
  file.path(OUT, "jp_alle_ikke_hentet.csv")
)


# ------------------------------------------------------------
# 8. OPSUMMERING
# ------------------------------------------------------------

cat("\n\n============================================\n")
cat("FÆRDIG\n")
cat("============================================\n\n")

cat(
  "Artikler i alt 2005-2025:",
  nrow(jp_final),
  "\n\n"
)

cat("Status for alle forsøgte artikler:\n")

print(
  count(results, status)
)

cat("\n")

jp_final |>
  count(
    year,
    section
  ) |>
  tidyr::pivot_wider(
    names_from = section,
    values_from = n
  ) |>
  print(
    n = Inf
  )
