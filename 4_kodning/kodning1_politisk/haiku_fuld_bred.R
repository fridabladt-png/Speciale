# ============================================================
# CLAUDE HAIKU 5.5: KODNING 1 AF HELE DATASÆTTET, BRED DEFINITION (BATCH)
# ============================================================
#
# Koder alle overskrifter i analysedatasættet (samme population som bert/kodning1_bert.rds)
# med præcis samme model, prompt og indstillinger, som blev valideret på guldstandarden i
# haiku_gs1_bred.R (20-11-2026): claude-haiku-5-5, effort "low", tænkning slået til (standard),
# prompten haiku/prompt_kodning1_bred.txt, kort svarformat (Haiku returnerer kun
# numrene på de politiske overskrifter), 50 overskrifter pr. anmodning med nummer og dato.
# Eneste forskel: numrene går fra 1 til 50 inden for hver anmodning.
#
# Overskrifter med præcis samme titel og dato kodes kun én gang (Haiku ser det samme input),
# og koden gives derefter til alle overskrifter med den titel og dato.
#
# Kørslen bruger Anthropics Message Batches API, der koster halv pris og leverer svarene
# inden for 24 timer. Datasættet deles i flere batches (højst 10.000 anmodninger pr. batch).
#
# Kræver ANTHROPIC_API_KEY i ~/.Renviron. Nøglen skrives aldrig i scriptet.
#
# Køres fra R-mappen i trin:
#   Rscript haiku_fuld_bred.R forbered   bygger anmodningerne (gratis)
#   Rscript haiku_fuld_bred.R send       sender de batches, der ikke er sendt endnu (koster penge)
#   Rscript haiku_fuld_bred.R status     viser status for hver batch
#   Rscript haiku_fuld_bred.R hent       henter færdige svar og samler resultatet
#
# Resultat:
#   ~/speciale_bert/haiku_fuld_bred/noegle.rds             hvilken overskrift der er hvilket nummer i hvilken anmodning
#   ~/speciale_bert/haiku_fuld_bred/anmodninger_XX.jsonl   anmodningerne, en fil pr. batch
#   ~/speciale_bert/haiku_fuld_bred/batches.csv            batch-ID'er og hvornår de er sendt
#   ~/speciale_bert/haiku_fuld_bred/svar_XX.jsonl          de rå svar fra API'et
#   ~/speciale_bert/haiku_fuld_bred/fejl.csv               anmodninger, der fejlede eller manglede koder (sendes igen)
#   haiku/kodning1_haiku_bred.rds         medie, article_id og politisk_haiku for hver overskrift

suppressPackageStartupMessages({
  library(dplyr)
  library(httr2)
  library(jsonlite)
})

MODEL <- "claude-haiku-5-5"
VERSION <- "2026-10-21"
PR_KALD <- 50
PR_BATCH <- 10000
MAPPE <- path.expand("~/speciale_bert/haiku_fuld_bred")   # lokalt: filerne er for store til OneDrive
dir.create(MAPPE, showWarnings = FALSE, recursive = TRUE)
trin <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(trin)) stop("Angiv trin: forbered, send, status eller hent")

prompt <- paste(readLines("haiku/prompt_kodning1_bred.txt", encoding = "UTF-8"), collapse = "\n")
skema <- list(
  type = "object",
  properties = list(politiske = list(type = "array", items = list(type = "integer"))),
  required = list("politiske"), additionalProperties = FALSE)

api <- function(sti) {
  noegle <- Sys.getenv("ANTHROPIC_API_KEY")
  if (noegle == "") stop("Sæt ANTHROPIC_API_KEY, fx i ~/.Renviron, og genstart R.")
  request(paste0("https://api.anthropic.com/v1/messages/batches", sti)) |>
    req_headers(`x-api-key` = noegle, `anthropic-version` = VERSION) |>
    req_retry(max_tries = 4) |> req_timeout(600)
}

# Samme krop som i haiku_gs1_bred.R
krop <- function(del) {
  liste <- paste0(del$nr, ". [", format(del$date, "%d-%m-%Y"), "] ", del$title, collapse = "\n")
  list(model = MODEL, max_tokens = 4000,
       system = list(list(type = "text", text = prompt, cache_control = list(type = "ephemeral"))),
       messages = list(list(role = "user", content = paste0("Kod disse overskrifter:\n\n", liste))),
       output_config = list(effort = "low", format = list(type = "json_schema", schema = skema)))
}

if (trin == "forbered") {
  alle <- readRDS("bert/kodning1_bert.rds") %>% select(medie, article_id, year, date, title)
  stopifnot(!anyNA(alle$date), !anyNA(alle$title))
  d <- alle %>% distinct(date, title) %>%                        # hver titel og dato kodes én gang
    mutate(anmodning = sprintf("a%06d", ceiling(row_number() / PR_KALD)),
           nr = (row_number() - 1) %% PR_KALD + 1,
           batch = ceiling(as.integer(sub("a", "", anmodning)) / (PR_BATCH)))
  noegle <- alle %>% left_join(select(d, date, title, anmodning, nr, batch), by = c("date", "title"))
  stopifnot(nrow(noegle) == nrow(alle), !anyNA(noegle$anmodning))
  saveRDS(noegle %>% select(medie, article_id, year, anmodning, nr, batch), file.path(MAPPE, "noegle.rds"))
  cat(nrow(alle), "overskrifter, heraf", nrow(d), "unikke kombinationer af titel og dato\n")
  for (b in sort(unique(d$batch))) {
    db <- d %>% filter(batch == b)
    linjer <- vapply(split(db, db$anmodning), function(del)
      as.character(toJSON(list(custom_id = del$anmodning[1], params = krop(del)), auto_unbox = TRUE)), "")
    fil <- file.path(MAPPE, sprintf("anmodninger_%02d.jsonl", b))
    writeLines(linjer, fil, useBytes = TRUE)
    cat(sprintf("Batch %d: %d anmodninger, %.0f MB\n", b, length(linjer), file.size(fil) / 1e6))
  }
  cat(nrow(d), "unikke overskrifter i", n_distinct(d$anmodning), "anmodninger og", max(d$batch), "batches\n")
}

batchfil <- file.path(MAPPE, "batches.csv")
laes_batches <- function() if (file.exists(batchfil)) read.csv(batchfil, stringsAsFactors = FALSE) else
  data.frame(batch = integer(), fil = character(), id = character(), sendt = character())

if (trin == "send") {
  bt <- laes_batches()
  filer <- sort(list.files(MAPPE, "^anmodninger_.*\\.jsonl$", full.names = TRUE))
  for (fil in setdiff(filer, bt$fil)) {
    linjer <- readLines(fil, encoding = "UTF-8")
    svar <- api("") |> req_method("POST") |>
      req_headers(`content-type` = "application/json") |>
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
  koder <- list(); fejl <- list()
  for (fil in list.files(MAPPE, "^svar_.*\\.jsonl$", full.names = TRUE)) {
    for (l in readLines(fil, encoding = "UTF-8")) {
      x <- fromJSON(l, simplifyVector = FALSE)
      forventet <- nr_pr[[x$custom_id]]
      ok <- x$result$type == "succeeded" && identical(x$result$message$stop_reason, "end_turn")
      if (ok) {
        tekst <- Filter(function(b) b$type == "text", x$result$message$content)[[1]]$text
        pol <- as.integer(unlist(fromJSON(tekst, simplifyVector = FALSE)$politiske))
        ok <- all(pol %in% forventet)
        k <- list(nr = forventet, politisk = as.integer(forventet %in% pol))
      }
      if (ok) {
        u <- x$result$message$usage
        koder[[x$custom_id]] <- tibble(anmodning = x$custom_id, nr = as.integer(k$nr), politisk_haiku = as.integer(k$politisk),
                                       input_tokens = u$input_tokens, output_tokens = u$output_tokens)
      } else fejl[[x$custom_id]] <- tibble(anmodning = x$custom_id, type = x$result$type)
    }
  }
  koder <- bind_rows(koder); fejl <- bind_rows(fejl)
  write.csv(fejl, file.path(MAPPE, "fejl.csv"), row.names = FALSE)
  res <- noegle %>% left_join(select(koder, anmodning, nr, politisk_haiku), by = c("anmodning", "nr"))
  cat(sprintf("Kodet: %d af %d overskrifter. Fejlede anmodninger: %d\n",
              sum(!is.na(res$politisk_haiku)), nrow(res), nrow(fejl)))
  forbrug <- koder %>% distinct(anmodning, input_tokens, output_tokens) %>%
    summarise(input = sum(input_tokens), output = sum(output_tokens))
  cat(sprintf("Tokens: %s input, %s output. Pris med batchrabat ca. %.2f USD\n",
              format(forbrug$input, big.mark = "."), format(forbrug$output, big.mark = "."),
              (forbrug$input * 0.10 + forbrug$output * 0.50) / 1e6 / 2))
  saveRDS(list(kodning = res %>% select(medie, article_id, year, politisk_haiku), model = MODEL,
               hentet = format(Sys.time(), "%d-%m-%Y %H:%M"), prompt = prompt, batches = bt, forbrug = forbrug),
          file.path(MAPPE, "kodning1_haiku_bred.rds"))
  print(res %>% group_by(medie) %>% summarise(n = n(), kodet = sum(!is.na(politisk_haiku)),
                                              andel_politisk = round(mean(politisk_haiku, na.rm = TRUE), 4)))
}
