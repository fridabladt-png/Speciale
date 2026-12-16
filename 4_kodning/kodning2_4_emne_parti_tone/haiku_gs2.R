# ============================================================
# CLAUDE HAIKU 5.5 TIL KODNING 2-4, VALIDERET MOD DEN ENDELIGE GULDSTANDARD 2
# ============================================================
# Haiku koder emne, partiaktører, rolle og tone for de 1.500 overskrifter i den endelige guldstandard 2
# (nr. 201-1700) ud fra kodningsmanualens afsnit om kodning 2-4 samt listerne over partier, statsministre,
# regeringer og ministre (haiku/prompt_kodning2_4.txt). Ingen af manualens eksempler indgår i guldstandard 2.
# Opsætningen følger kodning 1 (haiku_gs1_bred.R): claude-haiku-5-5, effort "low", prompten caches,
# struktureret JSON-svar, 25 overskrifter pr. kald med nummer og dato. Haiku trænes ikke.
#
# Kræver ANTHROPIC_API_KEY i ~/.Renviron. Nøglen skrives aldrig i scriptet.
# Køres fra R-mappen. Koster penge: kør kun efter godkendelse.
#
# Resultat:
#   haiku/gs2_haiku.csv / gs2_haiku_aktoerer.csv   Haikus emne og aktører
#   haiku/gs2_haiku_raa_svar.rds                    rå svar (inkl. forbrug af tokens)
#   haiku/validering_gs2_haiku_emne.xlsx, _parti.xlsx, _tone.xlsx
suppressPackageStartupMessages({ library(dplyr); library(readr); library(httr2); library(jsonlite); library(openxlsx) })
source("emne_validering_funktioner.R")
MODEL <- "claude-haiku-5-5"; PR_KALD <- 25
noegle <- Sys.getenv("ANTHROPIC_API_KEY"); if (noegle == "") stop("Sæt ANTHROPIC_API_KEY i ~/.Renviron og genstart R.")
prompt <- paste(readLines("haiku/prompt_kodning2_4.txt", encoding = "UTF-8"), collapse = "\n")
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

kald <- function(del) {
  liste <- paste0(del$nr, ". [", format(del$date, "%d-%m-%Y"), "] ", del$title, collapse = "\n")
  krop <- list(model = MODEL, max_tokens = 8000,
    system = list(list(type = "text", text = prompt, cache_control = list(type = "ephemeral"))),
    messages = list(list(role = "user", content = paste0("Kod disse overskrifter:\n\n", liste))),
    output_config = list(effort = "low", format = list(type = "json_schema", schema = skema)))
  svar <- request("https://api.anthropic.com/v1/messages") |>
    req_headers(`x-api-key` = noegle, `anthropic-version` = "2026-10-21", `content-type` = "application/json") |>
    req_body_json(krop, auto_unbox = TRUE) |> req_retry(max_tries = 4) |> req_timeout(300) |>
    req_perform() |> resp_body_json(simplifyVector = FALSE)
  if (!identical(svar$stop_reason, "end_turn")) stop("Uventet stop_reason: ", svar$stop_reason)
  o <- fromJSON(Filter(function(b) b$type == "text", svar$content)[[1]]$text, simplifyVector = FALSE)$overskrifter
  emne <- tibble(nr = sapply(o, `[[`, "nr"), emne_haiku = sapply(o, `[[`, "emne"))
  akt <- bind_rows(lapply(o, function(x) if (length(x$aktoerer)) bind_rows(lapply(x$aktoerer, as_tibble)) %>% mutate(nr = x$nr)))
  if (!setequal(emne$nr, del$nr) || anyDuplicated(emne$nr)) stop("Haiku svarede ikke præcis én gang for hver overskrift")
  list(emne = emne, akt = akt, raa = svar)
}

# ---------- Kodning ----------
d <- read_csv("bert/emne_gs2_data.csv", show_col_types = FALSE) %>% select(nr, medie, article_id, title, emne) %>%
  mutate(article_id = as.character(article_id)) %>%
  left_join(readRDS("bert/kodning1_bert.rds") %>% transmute(medie, article_id = as.character(article_id), date = as.Date(date)) %>%
              distinct(medie, article_id, .keep_all = TRUE), by = c("medie", "article_id"))
stopifnot(nrow(d) == 1500, !anyNA(d$date))
dele <- split(d, ceiling(seq_len(nrow(d)) / PR_KALD)); res <- vector("list", length(dele))
for (i in seq_along(dele)) { res[[i]] <- kald(dele[[i]]); cat("Kald", i, "af", length(dele), "\n") }
he <- bind_rows(lapply(res, `[[`, "emne")); ha <- bind_rows(lapply(res, `[[`, "akt")) %>% transmute(nr, parti, rolle = as.integer(rolle), tone = as.integer(tone))
raa <- lapply(res, `[[`, "raa"); tid <- format(Sys.time(), "%d-%m-%Y %H:%M")
forbrug <- bind_rows(lapply(raa, function(x) tibble(input = x$usage$input_tokens, output = x$usage$output_tokens,
  cache_laest = x$usage$cache_read_input_tokens %||% 0, cache_skrevet = x$usage$cache_creation_input_tokens %||% 0))) %>% summarise(across(everything(), sum))
write_csv(he %>% mutate(model = MODEL, kodet = tid), "haiku/gs2_haiku.csv"); write_csv(ha, "haiku/gs2_haiku_aktoerer.csv")
saveRDS(list(svar = raa, model = MODEL, tidspunkt = tid, prompt = prompt), "haiku/gs2_haiku_raa_svar.rds")
print(forbrug)

# ---------- Validering ----------
navn <- paste0("Claude Haiku 5.5 (", MODEL, "), prompt fra kodningsmanualen, effort low, kodet ", tid)
# Kodning 2: emne
de <- d %>% left_join(he, by = "nr")
r_emne <- valider_emne(de$emne, de$emne_haiku, navn, "haiku/validering_gs2_haiku_emne.xlsx", de %>% select(nr, title, emne, emne_haiku))
# Kodning 3: parti pr. overskrift og rolle for partier fundet af begge (som validering_gs2_ordbog.R)
gs <- read.xlsx("stikproeve/gs2_kodning_hovedkoder_endelig.xlsx", "Kodning", fillMergedCells = TRUE, startRow = 2) %>%
  transmute(nr = as.integer(Nr.), parti = trimws(Parti), rolle = as.integer(Rolle), tone = as.integer(Tone)) %>% filter(!is.na(parti), parti != "")
pp <- function(x) x %>% group_by(nr, parti) %>% summarise(rolle = suppressWarnings(max(rolle, na.rm = TRUE)), .groups = "drop")
k <- full_join(pp(gs) %>% mutate(i_gs = 1L), pp(ha) %>% mutate(i_h = 1L), by = c("nr", "parti"), suffix = c("_gs", "_h")) %>%
  mutate(across(c(i_gs, i_h), ~coalesce(.x, 0L)))
pr <- k %>% group_by(Parti = parti) %>% summarise(`Koder A` = sum(i_gs), Haiku = sum(i_h), TP = sum(i_gs & i_h), FP = sum(!i_gs & i_h), FN = sum(i_gs & !i_h), .groups = "drop") %>%
  mutate(Precision = ifelse(TP + FP > 0, TP / (TP + FP), 0), Recall = ifelse(TP + FN > 0, TP / (TP + FN), NA), F1 = ifelse(TP > 0, 2 * Precision * Recall / (Precision + Recall), 0)) %>%
  filter(`Koder A` > 0) %>% arrange(desc(`Koder A`))
rr <- k %>% filter(i_gs == 1, i_h == 1, is.finite(rolle_gs))
rf1 <- sapply(1:2, function(v) { tp <- sum(rr$rolle_gs == v & rr$rolle_h == v); p <- tp / sum(rr$rolle_h == v); r <- tp / sum(rr$rolle_gs == v); if (tp) 2 * p * r / (p + r) else 0 })
parti_samlet <- tibble(Mål = c("Parti: makro-precision", "Parti: makro-recall", "Parti: makro-F1", "Rolle: partier fundet af begge", "Rolle: makro-F1"),
                       Værdi = round(c(mean(pr$Precision), mean(pr$Recall), mean(pr$F1), nrow(rr), mean(rf1)), 3))
wb <- createWorkbook(); addWorksheet(wb, "Samlet"); writeData(wb, "Samlet", parti_samlet); addWorksheet(wb, "Pr. parti"); writeData(wb, "Pr. parti", pr)
saveWorkbook(wb, "haiku/validering_gs2_haiku_parti.xlsx", overwrite = TRUE)
# Kodning 4: tone for aktører fundet af begge (samme overskrift og parti, koblet i rækkefølge)
lb <- function(x) x %>% group_by(nr, parti) %>% mutate(lb = row_number()) %>% ungroup()
ft <- inner_join(lb(gs), lb(ha), by = c("nr", "parti", "lb"), suffix = c("_gs", "_h")) %>% filter(!is.na(tone_gs))
r_tone <- valider_emne(ft$tone_gs, ft$tone_h, navn, "haiku/validering_gs2_haiku_tone.xlsx", ft, kategori = "Tone", enhed = "Aktører fundet af begge")
print(r_emne$samlet); print(parti_samlet); print(r_tone$samlet)
