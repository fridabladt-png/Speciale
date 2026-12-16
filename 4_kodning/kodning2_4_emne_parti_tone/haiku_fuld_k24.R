# ============================================================
# CLAUDE HAIKU 5.5: KODNING 2-4 AF ALLE POLITISKE OVERSKRIFTER (BATCH)
# ============================================================
#
# Koder emne, partiaktører, rolle og tone for alle overskrifter, som Haiku har kodet som politiske i
# kodning 1 (haiku/kodning1_haiku_bred.rds), med præcis samme model, prompt og indstillinger, som blev
# valideret på guldstandard 2 i haiku_gs2.R: claude-haiku-5-5, effort "low", struktureret JSON-svar,
# 25 overskrifter pr. anmodning med nummer og dato. Eneste forskel: numrene går fra 1 til 25 inden for
# hver anmodning.
#
# Overskrifter med præcis samme titel og dato kodes kun én gang (Haiku ser det samme input), og koden
# gives derefter til alle overskrifter med den titel og dato.
#
# Kørslen bruger Anthropics Message Batches API (halv pris, svar inden for 24 timer). Da prompten er lang,
# deles anmodningerne i batches på højst 4.000 anmodninger, så hver batch holder sig under API'ets grænse
# på 256 MB.
#
# Kræver ANTHROPIC_API_KEY i ~/.Renviron. Nøglen skrives aldrig i scriptet.
#
# Køres fra R-mappen i trin:
#   Rscript haiku_fuld_k24.R forbered   bygger anmodningerne (gratis)
#   Rscript haiku_fuld_k24.R send       sender de batches, der ikke er sendt endnu (koster penge)
#   Rscript haiku_fuld_k24.R status     viser status for hver batch
#   Rscript haiku_fuld_k24.R hent       henter færdige svar og samler resultatet
#   Rscript haiku_fuld_k24.R gensend    laver en ny anmodningsfil med de anmodninger, der fejlede
#                                       (sendes derefter med 'send'; koster penge)
#
# Resultat:
#   haiku/fuld_k24/noegle.rds             hvilken overskrift der er hvilket nummer i hvilken anmodning
#   haiku/fuld_k24/anmodninger_XX.jsonl   anmodningerne, en fil pr. batch
#   haiku/fuld_k24/batches.csv            batch-ID'er og hvornår de er sendt
#   haiku/fuld_k24/svar_XX.jsonl          de rå svar fra API'et
#   haiku/fuld_k24/fejl.csv               anmodninger, der fejlede eller ikke kunne fortolkes
#   haiku/kodning2_4_haiku.rds            emne (én række pr. overskrift) og aktører (én række pr. aktør)

suppressPackageStartupMessages({ library(dplyr); library(httr2); library(jsonlite) })

MODEL <- "claude-haiku-5-5"
VERSION <- "2026-10-21"
PROMPTFIL <- "haiku/prompt_kodning2_4.txt"     # den prompt, der er valideret i haiku_gs2.R
PR_KALD <- 25
PR_BATCH <- 4000
MAPPE <- "haiku/fuld_k24"
dir.create(MAPPE, showWarnings = FALSE, recursive = TRUE)
trin <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(trin)) stop("Angiv trin: forbered, send, status, hent eller gensend")

prompt <- paste(readLines(PROMPTFIL, encoding = "UTF-8"), collapse = "\n")
PARTIER <- c("S", "RV", "K", "SF", "EL", "DF", "V", "LA", "KD", "ALT", "NB", "M", "DD", "BB", "RB", "Andre")
EMNER <- c(1:10, 12:21, 23, 98, 99)
skema <- list(type = "object", additionalProperties = FALSE, required = list("overskrifter"),
  properties = list(overskrifter = list(type = "array", items = list(type = "object", additionalProperties = FALSE,
    required = list("nr", "emne", "aktoerer"),
    properties = list(nr = list(type = "integer"), emne = list(type = "integer", enum = as.list(EMNER)),
      aktoerer = list(type = "array", items = list(type = "object", additionalProperties = FALSE,
        required = list("parti", "rolle", "tone"),
        properties = list(parti = list(type = "string", enum = as.list(PARTIER)),
                          rolle = list(type = "integer", enum = list(1, 2)),
                          tone = list(type = "integer", enum = list(1, 2, 3, 4))))))))))

api <- function(sti) {
  noegle <- Sys.getenv("ANTHROPIC_API_KEY")
  if (noegle == "") stop("Sæt ANTHROPIC_API_KEY, fx i ~/.Renviron, og genstart R.")
  request(paste0("https://api.anthropic.com/v1/messages/batches", sti)) |>
    req_headers(`x-api-key` = noegle, `anthropic-version` = VERSION) |>
    req_retry(max_tries = 4) |> req_timeout(600)
}

# Samme krop som i haiku_gs2.R
krop <- function(del) {
  liste <- paste0(del$nr, ". [", format(del$date, "%d-%m-%Y"), "] ", del$title, collapse = "\n")
  list(model = MODEL, max_tokens = 8000,
       system = list(list(type = "text", text = prompt, cache_control = list(type = "ephemeral"))),
       messages = list(list(role = "user", content = paste0("Kod disse overskrifter:\n\n", liste))),
       output_config = list(effort = "low", format = list(type = "json_schema", schema = skema)))
}
skriv_anmodninger <- function(db, fil) {
  linjer <- vapply(split(db, db$custom_id), function(del)
    as.character(toJSON(list(custom_id = del$custom_id[1], params = krop(del)), auto_unbox = TRUE)), "")
  writeLines(linjer, fil, useBytes = TRUE)
  cat(sprintf("%s: %d anmodninger, %.0f MB\n", basename(fil), length(linjer), file.size(fil) / 1e6))
  if (file.size(fil) > 250e6) stop("Filen er over 250 MB. Sæt PR_BATCH ned.")
}

if (trin == "forbered") {
  pol <- readRDS("haiku/kodning1_haiku_bred.rds")$kodning %>% filter(politisk_haiku == 1) %>% select(medie, article_id)
  alle <- readRDS("bert/kodning1_bert.rds") %>% select(medie, article_id, year, date, title) %>%
    semi_join(pol, by = c("medie", "article_id"))
  stopifnot(nrow(alle) == nrow(pol), !anyNA(alle$date), !anyNA(alle$title))
  d <- alle %>% distinct(date, title) %>%                        # hver titel og dato kodes én gang
    mutate(anmodning = sprintf("a%06d", ceiling(row_number() / PR_KALD)),
           nr = (row_number() - 1) %% PR_KALD + 1,
           batch = ceiling(as.integer(sub("a", "", anmodning)) / (PR_BATCH / 1)))
  noegle <- alle %>% left_join(select(d, date, title, anmodning, nr, batch), by = c("date", "title"))
  stopifnot(nrow(noegle) == nrow(alle), !anyNA(noegle$anmodning))
  saveRDS(noegle %>% select(medie, article_id, year, anmodning, nr, batch), file.path(MAPPE, "noegle.rds"))
  saveRDS(d, file.path(MAPPE, "unikke.rds"))
  cat(nrow(alle), "politiske overskrifter, heraf", nrow(d), "unikke kombinationer af titel og dato\n")
  for (b in sort(unique(d$batch)))
    skriv_anmodninger(d %>% filter(batch == b) %>% mutate(custom_id = anmodning), file.path(MAPPE, sprintf("anmodninger_%02d.jsonl", b)))
  cat(n_distinct(d$anmodning), "anmodninger i", max(d$batch), "batches\n")
}

batchfil <- file.path(MAPPE, "batches.csv")
laes_batches <- function() if (file.exists(batchfil)) read.csv(batchfil, stringsAsFactors = FALSE) else
  data.frame(batch = integer(), fil = character(), id = character(), sendt = character())

if (trin == "send") {
  bt <- laes_batches()
  filer <- sort(list.files(MAPPE, "^anmodninger_.*\\.jsonl$", full.names = TRUE))
  for (fil in setdiff(filer, bt$fil)) {
    linjer <- readLines(fil, encoding = "UTF-8")
    svar <- api("") |> req_method("POST") |> req_headers(`content-type` = "application/json") |>
      req_body_raw(paste0('{"requests":[', paste(linjer, collapse = ","), "]}")) |>
      req_perform() |> resp_body_json()
    bt <- rbind(bt, data.frame(batch = as.integer(sub(".*_(\\d+)\\.jsonl$", "\\1", fil)), fil = fil,
                               id = svar$id, sendt = format(Sys.time(), "%d-%m-%Y %H:%M")))
    write.csv(bt, batchfil, row.names = FALSE)                  # gem ID'et med det samme
    cat("Sendt", fil, "som", svar$id, "\n")
  }
}

if (trin %in% c("status", "hent")) {
  bt <- laes_batches()
  st <- lapply(bt$id, function(id) api(paste0("/", id)) |> req_perform() |> resp_body_json())
  for (i in seq_along(st)) with(st[[i]]$request_counts,
    cat(sprintf("Batch %02d %s: %s (behandles %d, færdige %d, fejl %d, udløbet %d)\n", bt$batch[i],
                bt$id[i], st[[i]]$processing_status, processing, succeeded, errored, expired)))
}

if (trin == "hent") {
  noegle <- readRDS(file.path(MAPPE, "noegle.rds"))
  for (i in seq_along(st)) {
    fil <- file.path(MAPPE, sprintf("svar_%02d.jsonl", bt$batch[i]))
    if (st[[i]]$processing_status == "ended" && !file.exists(fil))
      api(paste0("/", bt$id[i], "/results")) |> req_perform(path = fil)
  }
  nr_pr <- lapply(split(noegle$nr, noegle$anmodning), unique)    # forventede numre pr. anmodning
  emner <- list(); akt <- list(); fejl <- list(); forbrug <- list()
  for (fil in sort(list.files(MAPPE, "^svar_.*\\.jsonl$", full.names = TRUE))) {   # gensendte (svar_9x) læses sidst
    for (l in readLines(fil, encoding = "UTF-8")) {
      x <- fromJSON(l, simplifyVector = FALSE)
      a <- sub("_g\\d+$", "", x$custom_id); forventet <- nr_pr[[a]]
      ok <- x$result$type == "succeeded" && identical(x$result$message$stop_reason, "end_turn")
      if (ok) {
        u <- x$result$message$usage
        forbrug[[x$custom_id]] <- tibble(input = u$input_tokens, output = u$output_tokens,
          cache_laest = u$cache_read_input_tokens %||% 0, cache_skrevet = u$cache_creation_input_tokens %||% 0)
        o <- tryCatch(fromJSON(Filter(function(b) b$type == "text", x$result$message$content)[[1]]$text,
                               simplifyVector = FALSE)$overskrifter, error = function(e) NULL)
        nr <- if (is.null(o)) integer() else as.integer(sapply(o, `[[`, "nr"))
        ok <- length(nr) > 0 && setequal(nr, forventet) && !anyDuplicated(nr)
      }
      if (ok) {
        emner[[a]] <- tibble(anmodning = a, nr = nr, emne_haiku = as.integer(sapply(o, `[[`, "emne")))
        akt[[a]] <- bind_rows(lapply(o, function(z) if (length(z$aktoerer))
          bind_rows(lapply(z$aktoerer, as_tibble)) %>% mutate(anmodning = a, nr = as.integer(z$nr), aktoer = row_number())))
        fejl[[a]] <- NULL
      } else if (is.null(emner[[a]])) fejl[[a]] <- tibble(anmodning = a, custom_id = x$custom_id, type = x$result$type)
    }
  }
  emner <- bind_rows(emner); akt <- bind_rows(akt); fejl <- bind_rows(fejl); forbrug <- bind_rows(forbrug) %>% summarise(across(everything(), sum))
  write.csv(fejl, file.path(MAPPE, "fejl.csv"), row.names = FALSE)
  res_emne <- noegle %>% left_join(emner, by = c("anmodning", "nr"))
  res_akt <- noegle %>% inner_join(akt %>% transmute(anmodning, nr, aktoer, parti, rolle = as.integer(rolle), tone = as.integer(tone)),
                                   by = c("anmodning", "nr"), relationship = "many-to-many")
  cat(sprintf("Kodet: %d af %d overskrifter. Fejlede anmodninger: %d\n", sum(!is.na(res_emne$emne_haiku)), nrow(res_emne), nrow(fejl)))
  pris <- with(forbrug, (input * 0.05 + output * 0.25 + cache_laest * 0.005 + cache_skrevet * 0.0625) / 1e6)
  cat(sprintf("Tokens: %s input, %s output, %s fra cache. Pris med batchrabat ca. %.2f USD\n",
              format(forbrug$input, big.mark = "."), format(forbrug$output, big.mark = "."),
              format(forbrug$cache_laest, big.mark = "."), pris))
  saveRDS(list(emne = res_emne %>% select(medie, article_id, year, emne_haiku),
               aktoerer = res_akt %>% select(medie, article_id, year, aktoer, parti, rolle, tone),
               model = MODEL, prompt = prompt, hentet = format(Sys.time(), "%d-%m-%Y %H:%M"), batches = bt, forbrug = forbrug),
          "haiku/kodning2_4_haiku.rds")
}

if (trin == "gensend") {
  fejl <- read.csv(file.path(MAPPE, "fejl.csv"), stringsAsFactors = FALSE)
  if (!nrow(fejl)) { cat("Ingen fejlede anmodninger\n"); quit(save = "no") }
  bt <- laes_batches(); g <- sum(grepl("anmodninger_9", bt$fil)) + 1
  d <- readRDS(file.path(MAPPE, "unikke.rds")) %>% filter(anmodning %in% fejl$anmodning) %>% mutate(custom_id = paste0(anmodning, "_g", g))
  skriv_anmodninger(d, file.path(MAPPE, sprintf("anmodninger_%02d.jsonl", 90 + g)))
}
