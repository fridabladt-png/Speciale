# ============================================================
# TV2 NYHEDER 2005-2011 VIA WAYBACK MACHINE
# Supplerer TV2_hele_datasættet.csv (2012-2025)
# ============================================================
#
# SÅDAN VIRKER DET
#
# Før 2012 lå TV2's nyheder på nyhederne.tv2.dk i formaterne
#    2005-2006:  /article.php?id=123456
#    2007-2011:  /article.php/id-1234567.html
#                /article.php/id-27029934:titel-i-url.html
# Siderne findes ikke længere på tv2.dk, kun i Wayback.
#
# 1. Wayback CDX: find alle arkiverede artikel-URL'er
#    (crawlet 2005-2014), én måned ad gangen.
# 2. Dedupliker på artikel-id.
# 3. Hent hvert snapshot og læs titel + udgivelsesdato
#    fra siden. Datoformater på siderne:
#       "11-05-05: 14:59"                 (2005-2007)
#       "Fredag d. 11. dec. 2009; kl. 14:36" (2008-2011)
#    Findes datoen ikke, bruges snapshot-datoen som fallback
#    (markeret i date_source - den kan være for sen).
# 4. Gem nyt datasæt + et samlet TV2-datasæt 2005-2025.
#
# Wayback er langsom og afviser jævnligt kald (429 / "Temporarily
# Offline"). Alt gemmes løbende, så scriptet kan stoppes og
# startes igen.


# ------------------------------------------------------------
# 0. PAKKER
# ------------------------------------------------------------

packages <- c(
  "jsonlite",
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
TARGET_END   <- as.Date("2011-12-31")

# Artikler kan være crawlet flere år efter udgivelse
CRAWL_START <- as.Date("2005-01-01")
CRAWL_END   <- as.Date("2014-12-31")

CDX_PREFIX <- "nyhederne.tv2.dk/article.php"

# Samtidige Wayback-forespørgsler. Hold det lavt.
WORKERS <- 3

BATCH_SIZE <- 150

# Eksisterende TV2-datasæt (2012-2025). Første fil der findes bruges.
EXISTING_TV2 <- c(
  # Downloads først - kopien i OneDrive-mappen er "kun online"
  file.path(path.expand("~"), "Downloads", "TV2_hele_datasættet.csv"),
  "TV2_hele_datasættet.csv"
)

OUT <- "tv2_wayback_2005_2011"

dir.create(
  file.path(OUT, "cdx"),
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


new_handle <- function(timeout_seconds = 90) {

  h <- curl::new_handle()

  curl::handle_setopt(
    h,
    timeout = timeout_seconds,
    connecttimeout = 30,
    followlocation = TRUE,
    useragent = "Mozilla/5.0"
  )

  h
}


# ------------------------------------------------------------
# 2. WAYBACK CDX - ÉN MÅNED AD GANGEN
# ------------------------------------------------------------

fetch_cdx_month <- function(month_start) {

  month_end <- seq(month_start, by = "1 month", length.out = 2)[2] - 1

  rows <- list()

  resume_key <- NULL

  repeat {

    api_url <- paste0(
      "https://web.archive.org/cdx/search/cdx?",
      "url=", CDX_PREFIX,
      "&matchType=prefix",
      "&output=json",
      "&fl=timestamp,original,statuscode,mimetype",
      "&filter=statuscode:200",
      "&filter=mimetype:text/html",
      "&collapse=urlkey",
      "&from=", format(month_start, "%Y%m%d"),
      "&to=", format(month_end, "%Y%m%d"),
      "&limit=20000",
      "&showResumeKey=true",
      if (!is.null(resume_key)) paste0("&resumeKey=", URLencode(resume_key, reserved = TRUE)) else ""
    )

    x <- NULL

    # Wayback er ofte nede i perioder - vent op til 10 min.
    # mellem forsøg og prøv i flere timer, før vi giver op.
    for (attempt in 1:40) {

      x <- tryCatch({

        res <- curl::curl_fetch_memory(
          api_url,
          handle = new_handle(180)
        )

        if (res$status_code != 200) stop("HTTP ", res$status_code)

        jsonlite::fromJSON(rawToChar(res$content))

      }, error = function(e) NULL)

      if (!is.null(x)) break

      log_tv2(
        "CDX fejlede for",
        format(month_start, "%Y-%m"),
        "- forsøg", attempt, "- venter"
      )

      Sys.sleep(min(attempt * 30, 600))
    }

    if (is.null(x)) {
      stop(
        "Wayback CDX svarer ikke. Kør scriptet igen senere - ",
        "det fortsætter fra checkpoint."
      )
    }

    if (length(x) == 0) break

    # Med showResumeKey slutter svaret med en tom række
    # efterfulgt af resume-nøglen.
    resume_key <- NULL

    if (is.matrix(x) && nrow(x) >= 3 && all(x[nrow(x) - 1, ] == "")) {
      resume_key <- x[nrow(x), 1]
      x <- x[seq_len(nrow(x) - 2), , drop = FALSE]
    }

    if (is.matrix(x) && nrow(x) > 1) {

      df <- as.data.frame(x[-1, , drop = FALSE], stringsAsFactors = FALSE)
      names(df) <- x[1, ]

      rows[[length(rows) + 1]] <- as_tibble(df)
    }

    if (is.null(resume_key)) break

    Sys.sleep(2)
  }

  bind_rows(rows)
}


months <- seq(
  CRAWL_START,
  CRAWL_END,
  by = "1 month"
)

for (m in seq_along(months)) {

  month_start <- months[m]

  checkpoint <- file.path(
    OUT,
    "cdx",
    paste0(format(month_start, "%Y-%m"), ".rds")
  )

  if (file.exists(checkpoint)) next

  x <- fetch_cdx_month(month_start)

  saveRDS(
    x,
    checkpoint
  )

  log_tv2(
    "CDX",
    format(month_start, "%Y-%m"),
    "-",
    nrow(x),
    "URL'er"
  )

  Sys.sleep(2)
}


# ------------------------------------------------------------
# 3. UDTRÆK ARTIKEL-ID'ER OG DEDUPLIKÉR
# ------------------------------------------------------------

cdx_all <- bind_rows(
  lapply(
    list.files(file.path(OUT, "cdx"), pattern = "\\.rds$", full.names = TRUE),
    readRDS
  )
)

candidates <- cdx_all |>
  mutate(
    article_id = suppressWarnings(
      as.numeric(
        sub(
          "^.*article\\.php(?:/id-|\\?id=)([0-9]+).*$",
          "\\1",
          original,
          perl = TRUE
        )
      )
    ),
    # Rene URL'er uden ?ss, ?forside osv. foretrækkes
    is_clean = !grepl("\\.html\\?|&", original)
  ) |>
  filter(
    !is.na(article_id),
    grepl("article\\.php(/id-|\\?id=)[0-9]+", original)
  ) |>
  arrange(
    article_id,
    desc(is_clean),
    timestamp
  )

# Op til 3 forskellige snapshots pr. artikel som reserve
tv2_index <- candidates |>
  group_by(article_id) |>
  summarise(
    snapshots = list(head(unique(paste(timestamp, original)), 3)),
    first_timestamp = min(timestamp),
    .groups = "drop"
  )

log_tv2(
  "Unikke TV2-artikler fundet i Wayback:",
  nrow(tv2_index)
)


# ------------------------------------------------------------
# 4. PARSE TITEL OG DATO
# ------------------------------------------------------------

month_map <- c(
  jan = 1, feb = 2, mar = 3, apr = 4, maj = 5, jun = 6,
  jul = 7, aug = 8, sep = 9, okt = 10, nov = 11, dec = 12
)

parse_tv2_date <- function(text) {

  if (is.na(text) || !nzchar(text)) {
    return(NA_character_)
  }

  t <- tolower(text)

  # "11. dec. 2009; kl. 14:36"
  m <- regmatches(
    t,
    regexec(
      paste0(
        "\\b([0-3]?[0-9])\\.\\s*",
        "(jan|feb|mar|apr|maj|jun|jul|aug|sep|okt|nov|dec)[a-z]*\\.?\\s+",
        "((?:19|20)[0-9]{2})"
      ),
      t,
      perl = TRUE
    )
  )[[1]]

  if (length(m) == 4) {
    return(sprintf(
      "%04d-%02d-%02d",
      as.integer(m[4]),
      month_map[[m[3]]],
      as.integer(m[2])
    ))
  }

  # "11-05-05: 14:59" (dd-mm-yy) eller "11-05-2005"
  m <- regmatches(
    t,
    regexec(
      "\\b([0-3][0-9])-([01][0-9])-((?:20)?[0-9]{2})\\s*:?\\s*[0-2][0-9][:.][0-5][0-9]",
      t,
      perl = TRUE
    )
  )[[1]]

  if (length(m) == 4) {

    year <- as.integer(m[4])

    if (year < 100) year <- 2000 + year

    return(sprintf(
      "%04d-%02d-%02d",
      year,
      as.integer(m[3]),
      as.integer(m[2])
    ))
  }

  NA_character_
}


clean_tv2_title <- function(x) {

  x <- trimws(x)
  x <- sub("^TV ?2 Nyhederne\\s*[-|:]\\s*", "", x, ignore.case = TRUE)
  x <- sub("\\s*[-|]\\s*TV ?2 Nyhederne.*$", "", x, ignore.case = TRUE)
  x <- gsub("­", "", x)

  x
}


decode_page <- function(raw_content) {

  txt <- rawToChar(raw_content)

  # Gamle sider er typisk ISO-8859-1, nyere UTF-8
  if (!validUTF8(txt)) {
    txt <- iconv(txt, from = "ISO-8859-1", to = "UTF-8")
  } else {
    Encoding(txt) <- "UTF-8"
  }

  txt
}


fetch_snapshot <- function(timestamp, original) {

  snapshot_url <- paste0(
    "https://web.archive.org/web/",
    timestamp,
    "id_/",
    original
  )

  tryCatch({

    res <- curl::curl_fetch_memory(
      snapshot_url,
      handle = new_handle(60)
    )

    if (res$status_code == 429) {
      return(list(status = "rate_limited"))
    }

    if (res$status_code != 200) {
      return(list(status = paste0("http_", res$status_code)))
    }

    page <- xml2::read_html(decode_page(res$content))

    og_title <- page |>
      rvest::html_element('meta[property="og:title"]') |>
      rvest::html_attr("content")

    html_title <- page |>
      rvest::html_element("title") |>
      rvest::html_text2()

    title <- c(og_title, html_title)
    title <- title[!is.na(title) & nzchar(trimws(title))]

    if (length(title) == 0) {
      return(list(status = "no_title"))
    }

    title <- clean_tv2_title(title[1])

    # Fejlsider / forsider er ikke artikler
    if (
      !nzchar(title) ||
      grepl("^(TV ?2 Nyhederne|Fejl|Siden findes ikke)$", title, ignore.case = TRUE)
    ) {
      return(list(status = "no_title"))
    }

    page_text <- page |>
      rvest::html_element("body") |>
      rvest::html_text2()

    article_date <- parse_tv2_date(page_text)

    date_source <- "tv2_page"

    if (is.na(article_date)) {

      article_date <- format(
        as.Date(substr(timestamp, 1, 8), "%Y%m%d")
      )

      date_source <- "snapshot_fallback"
    }

    list(
      status = "ok",
      title = title,
      article_date = article_date,
      date_source = date_source,
      wayback_timestamp = timestamp,
      original = original
    )

  }, error = function(e) {

    list(status = "error")
  })
}


fetch_tv2_article <- function(snapshots) {

  last <- list(status = "error")

  for (s in snapshots) {

    parts <- strsplit(s, " ", fixed = TRUE)[[1]]

    r <- fetch_snapshot(parts[1], parts[2])

    if (identical(r$status, "ok")) {
      return(r)
    }

    last <- r

    if (identical(r$status, "rate_limited")) {
      Sys.sleep(30)
    }
  }

  last
}


# ------------------------------------------------------------
# 5. CHECKPOINT
# ------------------------------------------------------------

checkpoint <- file.path(
  OUT,
  "articles_checkpoint.rds"
)

result_columns <- c(
  "status",
  "title",
  "article_date",
  "date_source",
  "wayback_timestamp",
  "original"
)

results <- tv2_index

for (col in result_columns) {
  results[[col]] <- NA_character_
}

if (file.exists(checkpoint)) {

  saved <- readRDS(checkpoint)

  m <- match(results$article_id, saved$article_id)

  found <- !is.na(m)

  for (col in result_columns) {
    results[[col]][found] <- saved[[col]][m[found]]
  }

  log_tv2(
    "Genoptager. Allerede hentet:",
    sum(results$status %in% "ok")
  )
}


# ------------------------------------------------------------
# 6. HENT ALLE ARTIKLER
# ------------------------------------------------------------

retry_status <- c("error", "rate_limited")

for (round in 1:4) {

  todo <- which(
    is.na(results$status) |
      results$status %in% retry_status
  )

  if (length(todo) == 0) break

  log_tv2(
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
      results$snapshots[idx],
      fetch_tv2_article,
      mc.cores = WORKERS,
      mc.preschedule = TRUE
    )

    result_list <- lapply(
      result_list,
      function(r) if (is.list(r)) r else list(status = "error")
    )

    for (col in result_columns) {

      results[[col]][idx] <- vapply(
        result_list,
        function(r) as.character(r[[col]] %||% NA_character_),
        character(1)
      )
    }

    saveRDS(
      results,
      checkpoint
    )

    batch_status <- vapply(result_list, function(r) r$status, character(1))

    elapsed <- as.numeric(difftime(Sys.time(), start_time, units = "hours"))

    rate <- (b * BATCH_SIZE) / max(elapsed, 1e-6)

    log_tv2(
      "Batch", b, "af", length(batches),
      "- ok:", sum(batch_status == "ok"),
      "- fejl:", sum(batch_status %in% retry_status),
      "- titler i alt:", sum(results$status %in% "ok"), "af", nrow(results),
      "- ca.", round(max(length(todo) - b * BATCH_SIZE, 0) / rate, 1), "timer tilbage"
    )

    # Wayback presset: hold pause
    if (mean(batch_status %in% retry_status) > 0.5) {

      log_tv2("ADVARSEL: Wayback afviser mange kald - holder 5 min. pause")

      Sys.sleep(300)
    }
  }

  Sys.sleep(60)
}


# ------------------------------------------------------------
# 7. BYG DATASÆT 2005-2011
# ------------------------------------------------------------

tv2_old <- results |>
  filter(
    status == "ok"
  ) |>
  mutate(
    publication_date = as.Date(article_date)
  ) |>
  filter(
    !is.na(publication_date)
  ) |>
  # Samme artikel kan have flere id'er (fx ?id= og /id-)
  distinct(
    publication_date,
    title,
    .keep_all = TRUE
  ) |>
  mutate(
    year = as.integer(format(publication_date, "%Y")),
    direct_url = sub("^https?://([^/:]+)(:80)?", "https://\\1", original),
    source = "Wayback 2005-2011"
  ) |>
  transmute(
    article_id,
    publication_date,
    year,
    title,
    date_source,
    direct_url,
    original,
    timestamp = wayback_timestamp,
    source
  ) |>
  arrange(
    publication_date,
    title
  )

tv2_target <- tv2_old |>
  filter(
    publication_date >= TARGET_START,
    publication_date <= TARGET_END
  )

saveRDS(
  tv2_old,
  file.path(OUT, "tv2_wayback_alle_fundne.rds")
)

readr::write_csv(
  tv2_old,
  file.path(OUT, "tv2_wayback_alle_fundne.csv")
)

readr::write_csv(
  tv2_target,
  file.path(OUT, "tv2_2005_2011.csv")
)

readr::write_csv(
  results |>
    filter(status != "ok") |>
    select(-snapshots),
  file.path(OUT, "tv2_ikke_hentet.csv")
)


# ------------------------------------------------------------
# 8. SAMLET TV2-DATASÆT 2005-2025
# ------------------------------------------------------------
#
# Nye artikler fra 2005-2011 lægges sammen med det eksisterende
# datasæt. Fundne artikler fra 2012-2014, som ikke allerede er
# med (samme dato + titel), tilføjes også, da det eksisterende
# datasæt er tyndt i de år.

existing_file <- EXISTING_TV2[file.exists(EXISTING_TV2)][1]

if (!is.na(existing_file)) {

  log_tv2("Læser eksisterende TV2-datasæt:", existing_file)

  tv2_existing <- readr::read_csv(
    existing_file,
    show_col_types = FALSE
  ) |>
    mutate(
      publication_date = as.Date(publication_date),
      source = "Eksisterende datasæt"
    )

  existing_keys <- paste(
    tv2_existing$publication_date,
    tolower(trimws(tv2_existing$title))
  )

  tv2_new <- tv2_old |>
    filter(
      !paste(publication_date, tolower(trimws(title))) %in% existing_keys
    ) |>
    mutate(
      timestamp = as.numeric(timestamp),
      publication_year = year,
      success = TRUE
    ) |>
    select(-article_id)

  tv2_combined <- bind_rows(
    tv2_existing,
    tv2_new
  ) |>
    filter(
      publication_date >= TARGET_START,
      publication_date <= as.Date("2025-12-31")
    ) |>
    arrange(
      publication_date
    )

  readr::write_csv(
    tv2_combined,
    "TV2_2005_2025_samlet.csv"
  )

  log_tv2(
    "Samlet TV2-datasæt gemt: TV2_2005_2025_samlet.csv -",
    nrow(tv2_combined),
    "artikler"
  )

} else {

  log_tv2(
    "Fandt ikke TV2_hele_datasættet.csv - springer sammenlægning over."
  )
}


# ------------------------------------------------------------
# 9. OPSUMMERING
# ------------------------------------------------------------

cat("\n\n============================================\n")
cat("FÆRDIG\n")
cat("============================================\n\n")

cat("TV2-artikler 2005-2011:", nrow(tv2_target), "\n\n")

cat("Status for alle forsøgte artikler:\n")

print(count(results, status))

cat("\nDatokilde (snapshot_fallback = usikker dato):\n")

print(count(tv2_old, date_source))

cat("\nArtikler pr. år (alle fundne):\n")

print(count(tv2_old, year), n = Inf)
