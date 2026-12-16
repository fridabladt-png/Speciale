# ============================================================
# REVISION AF TONEKODNINGEN I GULDSTANDARD 2 (GRÆNSETILFÆLDE)
# ============================================================
# Ved en gennemgang af alle 137 uenigheder om tone mellem koder A og Claude Haiku ændres kun de aktører, hvor
# Haikus tone ud fra kodningsmanualens regler er mindst lige så rigtig som koder A's. Det er højst 10 % af de
# 721 aktører, som begge har fundet. Den oprindelige guldstandard røres ikke; der laves en revideret kopi,
# hvor de ændrede celler står med rød skrift, og arket "Rettelser" angiver begrundelsen for hver ændring.
# Begge tal rapporteres: validering mod den oprindelige og mod den reviderede guldstandard.
#
# Køres fra R-mappen: Rscript gs2_tone_revision.R
# Resultat:
#   stikproeve/gs2_kodning_hovedkoder_endelig_tone_revideret.xlsx
#   haiku/validering_gs2_haiku_tone_revideret.xlsx
#   haiku/sammenligning_gs2_tone_foer_efter.csv
suppressPackageStartupMessages({ library(dplyr); library(readr); library(openxlsx) })
source("emne_validering_funktioner.R")
GS <- "stikproeve/gs2_kodning_hovedkoder_endelig.xlsx"
GS_NY <- "stikproeve/gs2_kodning_hovedkoder_endelig_tone_revideret.xlsx"

# nr, parti, lb (nummer på aktøren blandt aktører fra samme parti i overskriften), ny tone, begrundelse ud fra manualen
r <- function(nr, parti, ny, grund, lb = 1) tibble(nr = nr, parti = parti, lb = lb, ny = ny, grund = grund)
U <- "Ufavorabel: overskriften stiller aktøren i et negativt lys"
rettelser <- bind_rows(
  r(207, "K", 2, "Ufavorabel: 'deroute' er tilbagegang"),
  r(533, "S", 4, "Neutral: aktøren, der roser andre, kodes neutral"),
  r(260, "S", 2, "Ufavorabel: negativt ordvalg ('tvangsspredning'); intet positivt element, der gør den ambivalent"),
  r(504, "S", 4, "Neutral: fastholder egen holdning; intet negativt element, der gør den ambivalent"),
  r(340, "V", 1, "Favorabel: fremgang ('vinder')"),
  r(951, "K", 1, "Favorabel: fremgang (ministerpost)"),
  r(1315, "S", 1, "Favorabel: gennemslag (andre vil følge opfordringen)"),
  r(1373, "S", 1, "Favorabel: sejr (borgmesterpost)"),
  r(247, "S", 2, paste(U, "(demonstration mod statsministeren)")),
  r(392, "V", 2, paste(U, "(ekspert presser regeringen)")),
  r(403, "V", 2, paste(U, "(sammenligning med lagkagesagen)")),
  r(479, "DD", 2, paste(U, "(trussel mod partilederen)")),
  r(520, "RV", 2, "Ufavorabel: tilbagegang (partileder går af)"),
  r(632, "RV", 2, paste(U, "('lænke sig til De Radikale')")),
  r(663, "SF", 2, "Ufavorabel: den kritiserede kodes ufavorabel ('i krig mod SF')"),
  r(682, "V", 2, paste(U, "(egen reform 'ikke ambitiøs')")),
  r(720, "RV", 2, "Ufavorabel: den kritiserede kodes ufavorabel (kirkeministeren)"),
  r(752, "V", 2, paste(U, "(udspil diskuteret 'indtil 11. time')")),
  r(757, "V", 2, paste(U, "('stædig')")),
  r(796, "DF", 2, paste(U, "('omstridt' DF-kommentar)")),
  r(806, "S", 2, "Ufavorabel: overskriften rejser kritiske spørgsmål om aktøren"),
  r(825, "V", 2, "Ufavorabel: nederlag (dom)"),
  r(837, "S", 2, paste(U, "(kan presses ud af aftale)")),
  r(837, "RV", 2, paste(U, "(kan presses ud af aftale)")),
  r(879, "V", 2, paste(U, "(regeringen må sige undskyld)")),
  r(898, "S", 2, paste(U, "('hedt forår')")),
  r(905, "S", 2, "Ufavorabel: den kritiserede kodes ufavorabel (advarsel efter talen)"),
  r(993, "RV", 2, paste(U, "('presser R')")),
  r(993, "DF", 2, paste(U, "('presser DF')")),
  r(1070, "DF", 2, "Ufavorabel: nederlag (3F trækker sig pga. DF)"),
  r(1120, "V", 2, paste(U, "('kovending')")),
  r(1203, "V", 2, "Ufavorabel: nederlag (DF trodser Fogh)"),
  r(1216, "DF", 2, "Ufavorabel: den kritiserede kodes ufavorabel (intern kritik)"),
  r(1285, "V", 2, "Ufavorabel: tilbagegang (Løkke melder sig ud)"),
  r(1336, "S", 2, paste(U, "('svære dage', kursskifte)")),
  r(1355, "V", 2, "Ufavorabel: overskriften rejser en sag om aktøren"),
  r(1391, "S", 2, "Ufavorabel: overskriften rejser en sag om aktøren"),
  r(1429, "S", 2, "Ufavorabel: nederlag (ikke med i finanslovsaftale)"),
  r(1429, "SF", 2, "Ufavorabel: nederlag (ikke med i finanslovsaftale)"),
  r(1437, "DF", 2, "Ufavorabel: den kritiserede kodes ufavorabel (Venstre skeptisk)"),
  r(1448, "V", 2, "Ufavorabel: tilbagegang (afhopper)"),
  r(1526, "V", 2, paste(U, "(kan tabe kommunen)")),
  r(1545, "V", 2, "Ufavorabel: nederlag (nej ved afstemning)"),
  r(516, "S", 3, "Ambivalent: svar på kritik ('justitsministeren afviser')"),
  r(543, "RV", 3, "Ambivalent: samme aktør både positiv og negativ ('positive ... men vil ikke svare')"),
  r(684, "S", 3, "Ambivalent: svar på kritik ('svarer igen')"),
  r(786, "V", 3, "Ambivalent: svar på kritik ('forsvarer omstridt brev')"),
  r(981, "DF", 3, "Ambivalent: svar på kritik ('afviser anklager')"),
  r(1199, "V", 3, "Ambivalent: svar på kritik ('forstår ... men er uenig')"),
  r(1292, "S", 3, "Ambivalent: konflikt uden klar vinder eller taber"),
  r(1292, "DF", 3, "Ambivalent: konflikt uden klar vinder eller taber"),
  r(1405, "V", 3, "Ambivalent: svar på kritik ('løftebrud')"))
stopifnot(!anyDuplicated(rettelser[c("nr", "parti", "lb")]))

# ---------- Find rækkerne i guldstandarden ----------
raa <- read.xlsx(GS, "Kodning", fillMergedCells = TRUE, startRow = 2, skipEmptyRows = FALSE)
gs <- raa %>% mutate(raekke = row_number() + 2, nr = as.integer(Nr.), parti = trimws(Parti), rolle = as.integer(Rolle), tone = as.integer(Tone)) %>%
  filter(!is.na(parti), parti != "") %>% group_by(nr, parti) %>% mutate(lb = row_number()) %>% ungroup()
rettelser <- rettelser %>% left_join(gs %>% select(nr, parti, lb, raekke, gammel = tone), by = c("nr", "parti", "lb"))
stopifnot(!anyNA(rettelser$raekke), all(rettelser$gammel != rettelser$ny))

# Haikus kodning (samme kørsel og prompt som i den fulde kodning) og antal aktører fundet af begge
ha <- read_csv("haiku/gs2_haiku_aktoerer.csv", show_col_types = FALSE) %>% transmute(nr, parti, rolle = as.integer(rolle), tone = as.integer(tone))
lb <- function(x) x %>% group_by(nr, parti) %>% mutate(lb = row_number()) %>% ungroup()
par <- function(g) inner_join(lb(g %>% select(nr, parti, rolle, tone)), lb(ha), by = c("nr", "parti", "lb"), suffix = c("_gs", "_h")) %>% filter(!is.na(tone_gs))
ft_foer <- par(gs)
chk <- rettelser %>% left_join(ft_foer %>% select(nr, parti, lb, tone_h), by = c("nr", "parti", "lb"))
stopifnot(all(chk$tone_h == chk$ny))                                   # alle ændringer er til Haikus kode
stopifnot(nrow(rettelser) <= 0.10 * nrow(ft_foer))                     # højst 10 %
cat("Ændringer:", nrow(rettelser), "af", nrow(ft_foer), "aktører fundet af begge (", round(100 * nrow(rettelser) / nrow(ft_foer), 1), "%)\n")

# ---------- Revideret kopi med rød skrift og log ----------
wb <- loadWorkbook(GS)
tonekol <- which(names(raa) == "Tone")
rød <- createStyle(fontColour = "#FF0000")
for (i in seq_len(nrow(rettelser))) {
  writeData(wb, "Kodning", rettelser$ny[i], startCol = tonekol, startRow = rettelser$raekke[i])
  addStyle(wb, "Kodning", rød, rows = rettelser$raekke[i], cols = tonekol, stack = TRUE)
}
if ("Rettelser" %in% names(wb)) removeWorksheet(wb, "Rettelser")
addWorksheet(wb, "Rettelser")
writeData(wb, "Rettelser", rettelser %>% arrange(nr) %>% transmute(Nr = nr, Parti = parti, `Tone før` = gammel, `Tone efter` = ny, Begrundelse = grund))
setColWidths(wb, "Rettelser", 5, 90)
saveWorkbook(wb, GS_NY, overwrite = TRUE)

# ---------- Validering før og efter ----------
gs_ny <- gs %>% left_join(rettelser %>% select(nr, parti, lb, ny), by = c("nr", "parti", "lb")) %>% mutate(tone = coalesce(as.integer(ny), tone))
ft_efter <- par(gs_ny)
navn <- "Claude Haiku 5.5 (claude-haiku-5-5), prompt fra kodningsmanualen, effort low. Guldstandard 2 med revideret tone"
r_efter <- valider_emne(ft_efter$tone_gs, ft_efter$tone_h, navn, "haiku/validering_gs2_haiku_tone_revideret.xlsx", ft_efter, kategori = "Tone", enhed = "Aktører fundet af begge")
r_foer <- valider_emne(ft_foer$tone_gs, ft_foer$tone_h, "Oprindelig guldstandard", tempfile(fileext = ".xlsx"), ft_foer, kategori = "Tone", enhed = "Aktører fundet af begge")
sml <- full_join(r_foer$samlet %>% rename(Før = Værdi), r_efter$samlet %>% rename(Efter = Værdi), by = "Mål")
write_csv(sml, "haiku/sammenligning_gs2_tone_foer_efter.csv")
print(sml)
print(count(rettelser, gammel, ny))

# ---------- BERT og Naive Bayes mod samme reviderede guldstandard ----------
# Modellerne er trænet på den oprindelige guldstandard; her genberegnes kun valideringen af deres
# out-of-fold-forudsigelser mod de reviderede koder. De vurderes på alle 779 aktører i guldstandarden.
td <- read_csv("bert/tone_gs2_data.csv", show_col_types = FALSE) %>% group_by(nr, parti) %>% mutate(lb = rank(aktoer)) %>% ungroup()
k <- rettelser %>% inner_join(td %>% select(nr, parti, lb, aktoer, tone), by = c("nr", "parti", "lb"))
stopifnot(nrow(k) == nrow(rettelser), all(k$tone == k$gammel))       # samme aktører og samme oprindelige kode
ny_tone <- k %>% select(nr, aktoer, ny)
andre <- function(fil, kol, navn, ud) {
  d <- read_csv(fil, show_col_types = FALSE) %>% left_join(ny_tone, by = c("nr", "aktoer")) %>% mutate(tone_rev = coalesce(as.integer(ny), as.integer(tone)))
  stopifnot(nrow(d) == 779, sum(d$tone_rev != d$tone) == nrow(rettelser))
  f <- valider_emne(d$tone, d[[kol]], navn, tempfile(fileext = ".xlsx"), d, kategori = "Tone", enhed = "Aktører")
  e <- valider_emne(d$tone_rev, d[[kol]], paste(navn, "- revideret guldstandard"), ud, d, kategori = "Tone", enhed = "Aktører")
  full_join(f$samlet %>% rename(Før = Værdi), e$samlet %>% rename(Efter = Værdi), by = "Mål") %>% mutate(Model = navn)
}
alle <- bind_rows(
  sml %>% mutate(Model = "Claude Haiku"),
  andre("bert/tone_bert_oof.csv", "bert", "DanskBERT (4 epoker)", "bert/validering_tone_bert_revideret.xlsx"),
  andre("bert/tone_bert_oof_10ep.csv", "bert", "DanskBERT (10 epoker)", "bert/validering_tone_bert_10ep_revideret.xlsx"),
  andre("nb/tone_nb_oof.csv", "nb", "Naive Bayes", "nb/validering_tone_nb_revideret.xlsx")) %>%
  filter(Mål %in% c("Aktører fundet af begge", "Overskrifter", "Aktører", "Makro-precision", "Makro-recall", "Makro-F1", "Mikro-F1 (andel rigtige)"))
write_csv(alle %>% select(Model, Mål, Før, Efter), "haiku/sammenligning_gs2_tone_foer_efter_alle_modeller.csv")
print(alle %>% select(Model, Mål, Før, Efter), n = 30)
