# ============================================================
# ROBUSTHEDSTEST: H4a-c MED OG UDEN JYLLANDS-POSTENS ERHVERVSSEKTION OG NATLIGE AVISIMPORT
# ============================================================
# Samme beregninger som analyse2_grafer.R (koden hentes direkte derfra, frem til graferne). Eneste forskel er, at udvalgte JP-artikler fjernes
# fra både emne- og aktørkodningen, før vægte, synlighed, tone og emneoverlap beregnes. De andre medier er uændrede.
#   Erhverv: section == "erhverv" (alle år).  Avisimport: udgivet kl. 3 dansk tid i 2005-2014 (samme definition som i bilag 3 / jp_moenstre.R)
# Køres fra R-mappen: Rscript robusthed_JP.R     Resultat: grafer_analyse2/Robusthed_JP.xlsx og grafer_analyse2/Bilag_robusthed_JP_H4*.png (ændrer ingen af de andre grafer)
suppressPackageStartupMessages({ library(dplyr); library(tidyr) })
jp <- readRDS("bert/kodning1_bert.rds") %>% filter(medie == "JP") %>% transmute(article_id = as.character(article_id), year, section,
        kl = as.integer(format(as.POSIXct(published, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), "%H", tz = "Europe/Copenhagen"))) %>% distinct(article_id, .keep_all = TRUE)
erhverv <- jp$article_id[jp$section %in% "erhverv"]; import <- jp$article_id[jp$kl %in% 3 & jp$year <= 2014]
FJERN <- list("Alle artikler" = character(0), "Uden erhverv" = erhverv, "Uden avisimport (kl. 3)" = import, "Uden begge" = union(erhverv, import))

a2 <- readLines("analyse2_grafer.R", encoding = "UTF-8")
a2 <- a2[1:(grep("^# -+ Grafer -+", a2)[1] - 1)]
i <- grep("^eval\\(parse\\(text = kode", a2); stopifnot(length(i) == 1)
# Fjern artiklerne lige efter, at kodningen er indlæst
a2 <- append(a2, 'kl_i <- grep("^k <- readRDS", kode); stopifnot(length(kl_i) == 1); kode <- append(kode, "k$emne <- k$emne[!(k$emne$medie == \\"JP\\" & as.character(k$emne$article_id) %in% UD), ]; k$aktoerer <- k$aktoerer[!(k$aktoerer$medie == \\"JP\\" & as.character(k$aktoerer$article_id) %in% UD), ]", kl_i)', i - 1)
ud <- list(); antal <- list()
for (v in names(FJERN)) {
  env <- new.env(parent = globalenv()); env$UD <- FJERN[[v]]
  ud0 <- utils::capture.output(eval(parse(text = a2, encoding = "UTF-8"), envir = env))
  k <- env$k; ak <- k$aktoerer %>% filter(medie == "JP")
  antal[[v]] <- tibble(Version = v, `Politiske overskrifter i JP` = sum(k$emne$medie == "JP"), `Aktøromtaler i JP` = nrow(ak), `Mindste antal omtaler i en måned` = min(env$maanedsvaegt$n_md[env$maanedsvaegt$medie == "JP"]))
  if (v == "Alle artikler") niv_alle <- lapply(env$res, `[[`, "niv")
  for (h in names(env$res)) ud[[paste(v, h)]] <- env$res[[h]]$test %>% mutate(Version = v, Hypotese = h, .before = 1)
  ud[[paste(v, "aar")]] <- NULL
  if (v %in% c("Alle artikler", "Uden begge")) assign(if (v == "Uden begge") "aar_uden" else "aar_med", bind_rows(lapply(names(env$res), function(h) env$res[[h]]$aar %>% filter(medie == "JP") %>% mutate(Hypotese = h))))
}
ud <- bind_rows(ud); antal <- bind_rows(antal)
aar <- bind_rows(mutate(aar_med, Version = "med"), mutate(aar_uden, Version = "uden")) %>% pivot_wider(names_from = blok, values_from = v) %>% mutate(f = Venstreorienterede - Højreorienterede) %>%
  select(Hypotese, aar, Version, f) %>% pivot_wider(names_from = Version, values_from = f) %>% arrange(Hypotese, aar) %>% transmute(Hypotese, År = aar, `JP rød - blå, alle artikler` = med, `JP rød - blå, uden begge` = uden, Ændring = uden - med)
r3 <- function(d) mutate(d, across(where(is.numeric), ~round(.x, 3)))
library(openxlsx); wb <- createWorkbook(); modifyBaseFont(wb, fontName = "Times New Roman", fontSize = 11); hoved <- createStyle(textDecoration = "bold", border = "bottom")
for (s in c("Antal", "Resultater", "JP pr. år")) { addWorksheet(wb, s); d <- r3(switch(s, Antal = antal, Resultater = ud, aar)); writeData(wb, s, d, headerStyle = hoved); setColWidths(wb, s, seq_len(ncol(d)), 22) }
saveWorkbook(wb, "grafer_analyse2/Robusthed_JP.xlsx", overwrite = TRUE)
options(width = 230); print(as.data.frame(antal)); for (h in c("H4a", "H4b", "H4c")) { cat("\n", h, "\n"); print(as.data.frame(r3(ud %>% filter(Hypotese == h, Medie %in% c("Jyllands-Posten")) %>% arrange(Status) %>% select(-Hypotese, -Medie))), row.names = FALSE) }
cat("\nDR (kontrol: skal være ens i alle versioner)\n"); print(as.data.frame(r3(ud %>% filter(Medie == "DR", Status == "Samlet") %>% select(Version, Hypotese, `Rød - blå`))), row.names = FALSE); cat("\n"); print(as.data.frame(r3(aar)), row.names = FALSE)

# ---------- Grafer: samme afstandsgraf som i analyse2_grafer.R, men med JP både med alle artikler og uden erhverv og avisimport ----------
a3 <- readLines("analyse2_grafer.R", encoding = "UTF-8"); fra <- grep("^afstand <- function", a3); til <- fra + which(a3[fra:length(a3)] == "}")[1] - 1
eval(parse(text = c(a3[grep("^forskel <- function", a3)], a3[fra:til]), encoding = "UTF-8"), envir = env)
env$MEDIENAVN <- c(env$MEDIENAVN, JPuden = "Jyllands-Posten uden\nerhverv og avisimport"); env$MEDIER <- names(env$MEDIENAVN)
tekst <- "Jyllands-Posten er vist med alle artikler og uden sektionen erhverv og artikler udgivet kl. 3 dansk tid i 2005-2014 (natlig avisimport). Stregen viser afstanden mellem blokkene, og tallene til højre er rød blok minus blå blok."
vg <- "Omtalerne er vægtet, så hver måned vejer lige meget."; ki <- "Kilde: Egen kodning med Claude Haiku."
tegn <- function(h, navn, xlab, note, ...) {
  x <- bind_rows(niv_alle[[h]] %>% mutate(medie = as.character(medie)), env$res[[h]]$niv %>% filter(medie == "JP") %>% mutate(medie = "JPuden"))
  env$gem(navn, env$afstand(x, xlab, paste("Note:", note, tekst, ki), ...), h = 11)
}
tegn("H4a", "Bilag_robusthed_JP_H4a_synlighed.png", "Synlighed i forhold til mandattal", paste("Blokkens andel af partiomtalerne divideret med dens andel af mandaterne.", vg), 2, 1)
tegn("H4b", "Bilag_robusthed_JP_H4b_tone.png", "Nettofavorabilitet (-1 til 1)", paste("Nettofavorabilitet = (favorable - ufavorable omtaler) / alle omtaler.", vg))
tegn("H4c", "Bilag_robusthed_JP_H4c_emneoverlap.png", "Emneoverlap (0-1)", "Gennemsnit af partiernes månedlige emneoverlap, januar 2005 - maj 2019.", 3, NULL, 0.02)
