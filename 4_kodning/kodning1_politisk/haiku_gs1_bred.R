# ============================================================
# CLAUDE HAIKU 5.5 TIL KODNING 1 (BRED DEFINITION, 20-11-2026), VALIDERET MOD GULDSTANDARDEN
# ============================================================
#
# Som haiku_gs1_kort.R, men med prompten for den brede, indholdsbaserede kodning 1
# (manualen 20-11-2026; eksempler fra guldstandarden er skiftet ud med eksempler fra
# træningsdataene). Haiku returnerer kun numrene på de
# politiske overskrifter (resten kodes 0). Formatet er valgt for at gøre kørslen på hele
# datasættet billigere og er fastlagt før denne validering.
#
# Koder guldstandardens 1.500 overskrifter med Claude Haiku 5.5 (zero-shot, med
# kodningsmanualens regler og eksempler fra træningsdataene i prompten) og validerer resultatet med de samme
# funktioner som ordbogen, Naive Bayes og BERT. Haiku trænes ikke, så alle 1.500
# overskrifter testes direkte; ingen af eksemplerne i prompten indgår i guldstandarden.
#
# Prompt: haiku/prompt_kodning1_bred.txt (kodning 1 fra kodningsmanualen; eksempler fra guldstandarden udskiftet)
# Kald:   Claude Messages API via httr2 (R har intet officielt SDK), 50 overskrifter
#         pr. kald med nummer og dato; svaret er struktureret JSON (output_config.format)
# Model:  claude-haiku-5-5, effort "low"; model-ID og dato gemmes, da en lukket model
#         kan ændres eller udfases (Birkenmaier, Lechner og Wagner 2024, 267)
#
# Kræver en API-nøgle i miljøvariablen ANTHROPIC_API_KEY (fx i ~/.Renviron). Nøglen
# skrives aldrig i scriptet. Pris for 1.500 overskrifter: under 1 krone.
#
# Køres fra R-mappen.
#
# Resultat:
#   haiku/gs1_haiku_bred.csv              Haikus kode for hver overskrift
#   haiku/gs1_haiku_bred_raa_svar.rds de rå svar fra API'et (inkl. forbrug af tokens)
#   haiku/validering_gs1_haiku_bred.xlsx validering i samme format som de øvrige modeller

suppressPackageStartupMessages({
  library(dplyr)
  library(httr2)
  library(jsonlite)
})
source("gs1_validering_funktioner.R")

MODEL <- "claude-haiku-5-5"
PR_KALD <- 50
noegle <- Sys.getenv("ANTHROPIC_API_KEY")
if (noegle == "") stop("Sæt ANTHROPIC_API_KEY, fx i ~/.Renviron, og genstart R.")

prompt <- paste(readLines("haiku/prompt_kodning1_bred.txt", encoding = "UTF-8"), collapse = "\n")
skema <- list(
  type = "object",
  properties = list(politiske = list(type = "array", items = list(type = "integer"))),
  required = list("politiske"), additionalProperties = FALSE)

kald <- function(del) {
  liste <- paste0(del$nr, ". [", format(del$date, "%d-%m-%Y"), "] ", del$title, collapse = "\n")
  krop <- list(
    model = MODEL, max_tokens = 4000,
    system = list(list(type = "text", text = prompt, cache_control = list(type = "ephemeral"))),
    messages = list(list(role = "user", content = paste0("Kod disse overskrifter:\n\n", liste))),
    output_config = list(effort = "low", format = list(type = "json_schema", schema = skema)))
  svar <- request("https://api.anthropic.com/v1/messages") |>
    req_headers(`x-api-key` = noegle, `anthropic-version` = "2026-10-21", `content-type` = "application/json") |>
    req_body_json(krop, auto_unbox = TRUE) |>
    req_retry(max_tries = 4) |>
    req_timeout(300) |>
    req_perform() |>
    resp_body_json(simplifyVector = FALSE)
  if (!identical(svar$stop_reason, "end_turn")) stop("Uventet stop_reason: ", svar$stop_reason)
  tekst <- Filter(function(b) b$type == "text", svar$content)[[1]]$text
  pol <- as.integer(unlist(fromJSON(tekst, simplifyVector = FALSE)$politiske))
  if (!all(pol %in% del$nr)) stop("Haiku returnerede et nummer, der ikke er i listen")
  list(koder = tibble(nr = del$nr, politisk = as.integer(del$nr %in% pol)), raa = svar)
}

d <- hent_gs1()
dele <- split(d, ceiling(seq_len(nrow(d)) / PR_KALD))
resultater <- vector("list", length(dele)); raa <- vector("list", length(dele))
for (i in seq_along(dele)) {
  r <- kald(dele[[i]])
  stopifnot(setequal(r$koder$nr, dele[[i]]$nr))           # et svar for hver overskrift
  resultater[[i]] <- r$koder; raa[[i]] <- r$raa
  cat("Kald", i, "af", length(dele), "\n")
}
haiku <- bind_rows(resultater) %>% transmute(nr = as.integer(nr), politisk_haiku = as.integer(politisk))
stopifnot(nrow(haiku) == 1500, !anyDuplicated(haiku$nr))

forbrug <- bind_rows(lapply(raa, function(x) as_tibble(x$usage[c("input_tokens", "output_tokens")]))) %>%
  summarise(across(everything(), sum))
tidspunkt <- format(Sys.time(), "%d-%m-%Y %H:%M")
readr::write_csv(haiku %>% mutate(model = MODEL, kodet = tidspunkt), "haiku/gs1_haiku_bred.csv")
saveRDS(list(svar = raa, model = MODEL, tidspunkt = tidspunkt, prompt = prompt), "haiku/gs1_haiku_bred_raa_svar.rds")

d <- d %>% left_join(haiku, by = "nr")
res <- valider(d, d$politisk_haiku,
               paste0("Claude Haiku 5.5 (", MODEL, "), zero-shot med kodningsmanualens regler og eksempler, effort low, kort svarformat, bred (indholdsbaseret) kodning 1"),
               "haiku/validering_gs1_haiku_bred.xlsx",
               om_ekstra = tibble(Felt = c("Kodet", "Prompt", "Tokens"),
                                  Værdi = c(tidspunkt, "haiku/prompt_kodning1_bred.txt",
                                            paste(forbrug$input_tokens, "input,", forbrug$output_tokens, "output"))),
               ekstra_faner = list(Prompt = tibble(Prompt = prompt)))

options(width = 200)
print(as.data.frame(res$maal)); cat("\n"); print(as.data.frame(res$andel)); cat("\n"); print(res$kryds)
print(forbrug)
think <- sum(sapply(raa, function(x) x$usage$output_tokens_details$thinking_tokens))
cat("Heraf tænkning:", think, "output-tokens\n")
