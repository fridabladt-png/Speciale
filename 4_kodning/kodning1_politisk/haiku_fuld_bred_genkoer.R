# Sender anmodninger fra fejl.csv (haiku_fuld_bred.R) igen via Messages API med præcis samme krop
# og indsætter koderne i kodning1_haiku_bred.rds. Gemmer de rå svar.
suppressPackageStartupMessages({ library(dplyr); library(httr2); library(jsonlite) })
MAPPE <- path.expand("~/speciale_bert/haiku_fuld_bred")
fejl <- read.csv(file.path(MAPPE, "fejl.csv"), stringsAsFactors = FALSE)
noegle <- readRDS(file.path(MAPPE, "noegle.rds"))
k <- readRDS(file.path(MAPPE, "kodning1_haiku_bred.rds"))
linjer <- unlist(lapply(list.files(MAPPE, "^anmodninger_.*\\.jsonl$", full.names = TRUE), readLines, encoding = "UTF-8"))
raa <- list()
for (id in fejl$anmodning) {
  l <- linjer[grepl(paste0('"custom_id":"', id, '"'), linjer, fixed = TRUE)]
  params <- fromJSON(l, simplifyVector = FALSE)$params
  forventet <- sort(unique(noegle$nr[noegle$anmodning == id]))
  for (forsoeg in 1:3) {
    svar <- request("https://api.anthropic.com/v1/messages") |>
      req_headers(`x-api-key` = Sys.getenv("ANTHROPIC_API_KEY"), `anthropic-version` = "2026-10-21") |>
      req_body_json(params, auto_unbox = TRUE) |> req_retry(max_tries = 4) |> req_timeout(300) |>
      req_perform() |> resp_body_json(simplifyVector = FALSE)
    raa[[paste(id, forsoeg)]] <- svar
    tekst <- Filter(function(b) b$type == "text", svar$content)[[1]]$text
    pol <- as.integer(unlist(fromJSON(tekst, simplifyVector = FALSE)$politiske))
    cat(id, "forsøg", forsoeg, ":", length(pol), "politiske, tænkning", svar$usage$output_tokens_details$thinking_tokens, "\n")
    if (identical(svar$stop_reason, "end_turn") && all(pol %in% forventet)) break
  }
  stopifnot(all(pol %in% forventet))
  rk <- noegle %>% filter(anmodning == id) %>% mutate(politisk_haiku = as.integer(nr %in% pol))
  i <- match(paste(rk$medie, rk$article_id), paste(k$kodning$medie, k$kodning$article_id))
  k$kodning$politisk_haiku[i] <- rk$politisk_haiku
}
k$genkoert <- list(anmodninger = fejl$anmodning, svar = raa, tidspunkt = format(Sys.time(), "%d-%m-%Y %H:%M"))
saveRDS(k, file.path(MAPPE, "kodning1_haiku_bred.rds"))
cat("Ukodede tilbage:", sum(is.na(k$kodning$politisk_haiku)), "\n")
