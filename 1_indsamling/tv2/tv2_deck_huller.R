# ============================================================
# TV2: UDFYLD HULLER EFTER tv2_deck_alle.R OG tv2_direct_2012_2025.R
# ============================================================
#
# Slutter en side med en artikel ude af rækkefølge, peger næste-linket
# for langt tilbage, og artiklerne ind imellem springes over. Her findes
# de store spring mellem sider, og hvert spring gennemgås igen. Trinnet
# fordobles, så længe der ikke kommer nye artikler (de fleste spring er
# ægte stille perioder), og nulstilles, når der kommer nye.
# Alt gemmes pr. site/år, så scriptet kan stoppes og startes igen.
#
# TV2_KUN_TAEL=1: tæller kun hullerne, henter intet.

suppressPackageStartupMessages({
  library(curl)  # skal indlæses før fork
  library(dplyr)
  library(tibble)
  library(xml2)
  library(rvest)
})

WORKERS <- 2
PAUSE <- 0.3
OUT <- "tv2_deck_alle/huller"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

DATO_URL <- "20[0-9]{2}-[0-9]{2}-[0-9]{2}-"

filer <- c(list.files("tv2_deck_alle/aar", full.names = TRUE),
           file.path("tv2_direct_2012_2025/aar", paste0(2012:2025, ".rds")))
navn <- function(f) {
  n <- sub("\\.rds$", "", basename(f))
  if (grepl("^[0-9]+$", n)) paste0("nyheder_", n) else n
}

som_tid <- function(x) as.POSIXct(substr(x, 1, 19), format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
som_offset <- function(t) format(t, "%Y-%m-%dT%H:%M:%S.000Z", tz = "UTC")

# Et hul = spring på over 1 time og over 3 gange det lokale median-spring.
# Almindelige nætter (under 14 timer fra aften til morgen) tæller ikke.
find_huller <- function(f) {
  o <- unique(readRDS(f)$rows$page_offset)
  if (length(o) < 3) return(tibble())
  t <- sort(unique(som_tid(o)), decreasing = TRUE)
  spring <- -as.numeric(diff(t), units = "mins")
  lokal <- as.numeric(stats::runmed(spring, k = min(21, 2 * floor((length(spring) - 1) / 2) + 1)))
  fra_t <- as.integer(format(t[-length(t)], "%H", tz = "UTC"))
  til_t <- as.integer(format(t[-1], "%H", tz = "UTC"))
  nat <- spring < 14 * 60 & (fra_t >= 15 | fra_t <= 2) & til_t >= 2 & til_t <= 9
  h <- which(spring > 60 & spring > 3 * lokal & !nat)
  tibble(fra = t[h], til = t[h + 1], trin = pmin(pmax(lokal[h], 60), 24 * 60))
}

huller <- lapply(filer, find_huller)
names(huller) <- vapply(filer, navn, character(1))
tael <- data.frame(opgave = names(huller))
tael$huller <- vapply(huller, nrow, integer(1))
cat("Huller:", sum(tael$huller), "\n")
print(as.data.frame(tael |> mutate(site = sub("_.*", "", opgave)) |>
                      group_by(site) |> summarise(huller = sum(huller))))
if (Sys.getenv("TV2_KUN_TAEL") == "1") quit(save = "no")


fetch_page <- function(site, offset) {
  url <- paste0("https://decks.services.tv2.dk/deck/cross_promo_subsection",
                "?format=html&site=", site, "&section=", site, "&offset=", offset)
  for (attempt in 1:5) {
    res <- tryCatch({
      h <- curl::new_handle()
      curl::handle_setopt(h, timeout = 60, connecttimeout = 20,
                          followlocation = TRUE, useragent = "Mozilla/5.0")
      r <- curl::curl_fetch_memory(url, handle = h)
      if (r$status_code != 200) stop("HTTP ", r$status_code)
      txt <- rawToChar(r$content)
      Encoding(txt) <- "UTF-8"
      cards <- html_elements(read_html(txt), "a.tc_teaser__link")
      labels <- vapply(cards, function(card) {
        x <- html_element(card, ".ds_label")
        if (inherits(x, "xml_missing")) NA_character_ else html_text2(x)
      }, character(1))
      tibble(url = html_attr(cards, "href"), title = html_attr(cards, "aria-label"), label = labels) |>
        filter(grepl(DATO_URL, url))
    }, error = function(e) NULL)
    if (!is.null(res)) return(res)
    Sys.sleep(attempt * 10)
  }
  NULL
}


udfyld <- function(n) {
  h <- huller[[n]]
  if (nrow(h) == 0) return(invisible(TRUE))
  site <- sub("_.*", "", n)
  cp <- file.path(OUT, paste0(n, ".rds"))
  state <- if (file.exists(cp)) readRDS(cp) else list(rows = tibble(), naeste = 1L, kald = 0)
  kendte <- unique(c(readRDS(filer[vapply(filer, navn, character(1)) == n])$rows$url, state$rows$url))

  while (state$naeste <= nrow(h)) {
    i <- state$naeste
    trin <- h$trin[i]
    t <- h$fra[i] - trin * 60
    while (t > h$til[i]) {
      side <- fetch_page(site, som_offset(t))
      if (is.null(side)) {
        saveRDS(state, cp)
        cat(format(Sys.time()), "- ADVARSEL:", n, "- TV2 svarer ikke. Kør igen senere.\n")
        return(invisible(FALSE))
      }
      state$kald <- state$kald + 1
      nye <- filter(side, !url %in% kendte) |> distinct(url, .keep_all = TRUE)
      if (nrow(nye) > 0) {
        state$rows <- bind_rows(state$rows, nye)
        kendte <- c(kendte, nye$url)
        trin <- h$trin[i]
      } else {
        trin <- min(2 * trin, 24 * 60)
      }
      t <- t - trin * 60
      Sys.sleep(PAUSE)
    }
    state$naeste <- i + 1L
    if (i %% 25 == 0 || i == nrow(h)) {
      saveRDS(state, cp)
      cat(format(Sys.time()), "-", n, "- hul", i, "af", nrow(h), "- nye artikler:", nrow(state$rows),
          "- kald:", state$kald, "\n")
    }
  }
  invisible(TRUE)
}

invisible(parallel::mclapply(names(huller), udfyld, mc.cores = WORKERS, mc.preschedule = FALSE))
cat(format(Sys.time()), "- FÆRDIG\n")
