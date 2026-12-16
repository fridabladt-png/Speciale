# ============================================================
# EFTERKORREKTION AF HAIKUS PARTIKODER (kodning 3)
# ============================================================
# 1) Partiskift: Haiku koder ofte politikere med det parti, de er mest kendt for, og ikke partiet på datoen.
#    For overskrifter, der nævner en partiskifter i en given periode, rettes én forkert partikode (et andet parti
#    i politikerens egen historik eller "Andre") til det korrekte parti på datoen.
#    Kilde: folkevalgte.dk/partiskift (hentet 1-12-2026) + manuelle tilføjelser (Støjberg, Løkke/M, Vermund/NB).
#    Løsgængere kodes AB (andre blå) eller AR (andre røde) efter det parti, de forlod. Løsgængere fra M forbliver "Andre".
#    En løsgængerperiode slutter senest ved førstkommende folketingsvalg.
# 2) "Andre" deles i AB og AR for partier/personer uden for Folketinget med klar blokplacering.
#    Uafklarede (fx Riskær, Veganerpartiet, Junibevægelsen, udenlandske partier) forbliver "Andre".
#    KD og ALT, som Haiku har kodet "Andre", rettes til KD/ALT.
# Resultat: haiku/kodning2_4_haiku_rettet.rds (samme struktur; kolonnerne parti_haiku og rettelse tilføjet)
#           ordbog/partiskift/rettelser_log.csv
suppressMessages({library(dplyr); library(tidyr)})
# Arbejdsmappe: kør fra mappen med data (se README)

k <- readRDS("haiku/kodning2_4_haiku.rds")
akt <- k$aktoerer %>% mutate(rid = row_number(), parti_haiku = parti, rettelse = NA_character_)
titler <- readRDS("bert/kodning1_bert.rds") %>% transmute(medie, article_id = as.character(article_id), date = as.Date(date), title) %>%
  distinct(medie, article_id, .keep_all = TRUE) %>% semi_join(akt, by = c("medie", "article_id"))

# ---------- 1) Partiskift ----------
per <- readRDS("ordbog/partiskift/partiskift_perioder.rds") %>% filter(!is.na(parti), parti != "NA")
valgdage <- as.Date(c("2005-02-08", "2007-11-13", "2011-09-15", "2015-06-18", "2019-06-05", "2022-11-01"))
naeste_valg <- function(d) { v <- valgdage[valgdage > d]; if (length(v)) min(v) else as.Date("2026-01-01") }
per <- per %>% mutate(
  loesgaenger = parti == "Andre" & blok %in% c("AB", "AR", "AM") & !(navn %in% c("Sikander Siddique", "Uffe Elbæk", "Lars Boje Mathiesen") & fra %in% as.Date(c("2021-11-02", "2025-01-16"))),
  til = if_else(loesgaenger, pmin(til, as.Date(sapply(fra, naeste_valg), origin = "1970-01-01")), til),
  kode = case_when(parti != "Andre" ~ parti, blok %in% c("AB", "AR") ~ blok, TRUE ~ "Andre"))
# Frie Grønne (AR) og Borgernes Parti (AB) gælder til periodens slut
per <- per %>% mutate(kode = case_when(navn %in% c("Sikander Siddique", "Uffe Elbæk") & fra == as.Date("2021-11-02") ~ "AR",
                                       navn == "Lars Boje Mathiesen" & fra == as.Date("2025-01-16") ~ "AB", TRUE ~ kode))
# Hele navne (fx ikke "Løkkegaard" for "Løkke"), og 30 dage før/efter et skift springes over, fordi overskrifter om selve
# skiftet ofte nævner både det gamle og det nye parti
per <- per %>% mutate(rx = paste0("(^|[^a-zæøåA-ZÆØÅ])", rx, "(s|')?([^a-zæøåA-ZÆØÅ]|$)"),
                      fra = if_else(fra > as.Date("2005-01-01"), fra + 30, fra),
                      til = if_else(til < as.Date("2026-01-01") & !(til %in% valgdage), til - 30, til)) %>% filter(til > fra)
historik <- per %>% group_by(navn) %>% summarise(h = list(unique(c(parti, "Andre"))), .groups = "drop")
per <- per %>% left_join(historik, by = "navn")

log <- list()
for (i in seq_len(nrow(per))) {
  s <- per[i, ]
  hits <- titler %>% filter(date >= s$fra, date < s$til, grepl(s$rx, title))
  if (!nrow(hits)) next
  a <- akt %>% semi_join(hits, by = c("medie", "article_id"))
  for (g in split(a, paste(a$medie, a$article_id))) {
    if (s$kode %in% g$parti) next
    kand <- g %>% filter(parti %in% setdiff(s$h[[1]], s$kode), parti != s$kode)
    if (!nrow(kand)) next
    r <- kand$rid[1]
    log[[length(log) + 1]] <- tibble(rid = r, medie = g$medie[1], article_id = g$article_id[1], navn = s$navn,
                                     fra_kode = akt$parti[r], til_kode = s$kode, regel = "partiskift")
    akt$parti[r] <- s$kode; akt$rettelse[r] <- paste("partiskift:", s$navn)
  }
}

# ---------- 2) Andre -> AB / AR / KD / ALT ----------
regler <- tribble(~kode, ~rx, ~fra,
  "AB", "Paludan|Stram Kurs|Danskernes Parti|Daniel Carlsen|Borgernes Parti|Fremskridtsparti|Glistrup|Borgerlisten|Brixtofte", "2005-01-01",
  "AR", "Frie Grønne|Siddique|Folkebevægelsen", "2005-01-01",
  "KD", "Kristendemokrat|Kristeligt Folkeparti", "2005-01-01",
  "ALT", "Alternativet", "2013-11-27") %>% mutate(fra = as.Date(fra))
andre <- akt %>% filter(parti == "Andre") %>% distinct(medie, article_id) %>% inner_join(titler, by = c("medie", "article_id"))
match <- sapply(seq_len(nrow(regler)), function(j) grepl(regler$rx[j], andre$title) & andre$date >= regler$fra[j])
andre$kode <- apply(match, 1, function(m) if (sum(m) == 1) regler$kode[m] else NA_character_)
andre <- andre %>% filter(!is.na(kode))
idx <- akt %>% mutate(i = row_number()) %>% filter(parti == "Andre") %>% inner_join(andre %>% select(medie, article_id, kode), by = c("medie", "article_id"))
log[[length(log) + 1]] <- tibble(rid = idx$rid, medie = idx$medie, article_id = idx$article_id, navn = NA_character_,
                                 fra_kode = "Andre", til_kode = idx$kode, regel = "andre")
akt$parti[idx$i] <- idx$kode; akt$rettelse[idx$i] <- paste("andre:", idx$kode)

log <- bind_rows(log)
write.csv(log %>% left_join(titler, by = c("medie", "article_id")), "ordbog/partiskift/rettelser_log.csv", row.names = FALSE)
k$aktoerer <- akt %>% select(-rid)
k$rettelse <- "Efterkorrektion af partiskift og opdeling af Andre (ordbog/partiskift/rettelse_partiskift_andre.R)"
saveRDS(k, "haiku/kodning2_4_haiku_rettet.rds")

cat("Rettede aktører i alt:", nrow(log), "\n"); print(log %>% count(regel, fra_kode, til_kode, sort = TRUE) %>% as.data.frame() %>% head(30))
cat("\nFør/efter pr. parti:\n"); print(full_join(count(k$aktoerer, parti = parti_haiku, name = "foer"), count(k$aktoerer, parti, name = "efter"), by = "parti") %>%
  mutate(across(c(foer, efter), ~coalesce(.x, 0L)), forskel = efter - foer) %>% arrange(desc(abs(forskel))) %>% as.data.frame())
