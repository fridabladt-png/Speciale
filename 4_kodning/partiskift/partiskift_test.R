# Test af Haikus partikodning for politikere, der har skiftet parti.
# Kilde til partiskift: folkevalgte.dk/partiskift (hentet 1-12-2026) + manuelle tilføjelser (markeret kilde = "manuel").
# Løsgængere kodes "Andre" med blok efter det parti, de forlod (AB = andre blå, AR = andre røde, AM = andre midten).
suppressMessages({library(dplyr); library(tidyr); library(openxlsx)})
# Arbejdsmappe: kør fra mappen med data (se README)
mnd <- c(januar=1,februar=2,marts=3,april=4,maj=5,juni=6,juli=7,august=8,september=9,oktober=10,november=11,december=12)
dato <- function(x) { x <- gsub("\\.$", "", trimws(x)); d <- regmatches(x, regexec("^(\\d+)\\. (\\w+) (\\d{4})$", x))[[1]]
  if (length(d) == 4) as.Date(sprintf("%s-%02d-%02d", d[4], mnd[d[3]], as.integer(d[2]))) else NA }
kode <- c(V="V", A="S", O="DF", C="K", F="SF", B="RV", I="LA", Y="LA", "Ø"="EL", "Å"="ALT", M="M", "Æ"="DD", K="KD", Q="Andre", H="Andre", UFG="Andre", D="NB")
blok <- c(V="BB",S="RB",DF="BB",K="BB",SF="RB",RV="RB",LA="BB",EL="RB",ALT="RB",M="M",DD="BB",KD="BB",NB="BB")
ps <- read.csv("ordbog/partiskift/partiskift_folkevalgte_2001_2026.csv") %>%
  mutate(dato = as.Date(sapply(dato, dato), origin = "1970-01-01"), fra_k = kode[sub(",.*", "", fra)], til_k = kode[sub(",.*", "", til)],
         navn = sub("^(.*), (.*)$", "\\2 \\1", navn), kilde = "folkevalgte.dk") %>% filter(!is.na(dato), dato >= as.Date("2004-01-01"))
# Q = Frie Grønne (rød), H = Borgernes Parti (blå)
ps <- ps %>% mutate(til_blok = case_when(til_k == "Andre" & sub(",.*", "", til) == "Q" ~ "AR", til_k == "Andre" & sub(",.*", "", til) == "H" ~ "AB", TRUE ~ NA_character_))
manuel <- tribble(~navn, ~dato, ~fra_k, ~til_k, ~til_blok,
  "Inger Støjberg", "2021-02-04", "V", "Andre", "AB",
  "Inger Støjberg", "2022-06-23", "Andre", "DD", NA,
  "Lars Løkke Rasmussen", "2021-06-05", "Andre", "M", NA,
  "Pernille Vermund", "2015-10-19", "K", "NB", NA) %>% mutate(dato = as.Date(dato), kilde = "manuel")
ps <- bind_rows(ps %>% select(navn, dato, fra_k, til_k, til_blok, kilde), manuel) %>%
  filter(!(navn == "Lars Løkke Rasmussen" & dato == as.Date("2022-05-18"))) %>% arrange(navn, dato)
# Perioder pr. person: parti fra dato til næste skift; løsgænger får blok efter forrige parti
per <- ps %>% group_by(navn) %>% arrange(dato, .by_group = TRUE) %>%
  reframe(fra = c(as.Date("2005-01-01"), dato), parti = c(first(fra_k), til_k), blk = c(NA, til_blok)) %>%
  group_by(navn) %>% mutate(til = lead(fra, default = as.Date("2026-01-01")), forrige = lag(parti),
    blok = case_when(parti != "Andre" ~ blok[parti], !is.na(blk) ~ blk, TRUE ~ paste0("A", substr(blok[forrige], 1, 1))),
    blok = recode(blok, AB = "AB", AR = "AR", AM = "AM", .default = blok)) %>% ungroup() %>% filter(til > fra) %>% select(-blk)
# Søgemønstre: fulde navn + efternavn for sjældne efternavne
sjaeldne <- c("Støjberg","Løkke","Khader","Elbæk","Skaarup","Flydtkjær","Skibby","Messerschmidt","Frevert","Vermund","Siddique","Nordqvist",
  "Ammitzbøll","Brixtofte","Seeberg","Østerby","Scavenius","Liltorp","Fuglede","Stephensen","Fonseca","Adsbøl","Blixt","Bøgsted","Knuth","Aamund","Christmas-Møller","Oppfeldt","Høegh-Dam","Thiesen","Boje")
per <- per %>% mutate(efternavn = sapply(strsplit(navn, " "), function(x) tail(x, 1)),
  rx = ifelse(efternavn %in% sjaeldne | grepl("Løkke|Christmas|Ammitzbøll|Boje", navn), sub(".* ", "", ifelse(grepl("Løkke", navn), "x Løkke", ifelse(grepl("Boje", navn), "x Boje", navn))), navn))
saveRDS(per, "ordbog/partiskift/partiskift_perioder.rds")
# Test mod Haiku
b <- readRDS("bert/kodning1_bert.rds") %>% filter(politisk == 1) %>% transmute(medie, article_id = as.character(article_id), date = as.Date(date), title)
k <- readRDS("haiku/kodning2_4_haiku.rds")$aktoerer %>% group_by(medie, article_id) %>% summarise(koder = list(parti), .groups = "drop")
test <- per %>% rowwise() %>% do({ s <- .; x <- b %>% filter(date >= s$fra, date < s$til, grepl(s$rx, title, fixed = FALSE)) %>% left_join(k, by = c("medie","article_id"))
  ko <- unlist(lapply(x$koder, function(p) if (s$parti %in% p) s$parti else paste(setdiff(p, c("S")[0]), collapse = "+")))
  tibble(navn = s$navn, fra = s$fra, til = s$til, korrekt_parti = s$parti, blok = s$blok, soeg = s$rx, overskrifter = nrow(x),
         korrekt = sum(vapply(x$koder, function(p) s$parti %in% p, logical(1))),
         kodet_som = paste(head(names(sort(table(ko[ko != s$parti]), decreasing = TRUE)), 3), collapse = ", ")) }) %>% ungroup() %>%
  mutate(pct_korrekt = round(100 * korrekt / overskrifter)) %>% filter(overskrifter > 0)
saveRDS(test, "ordbog/partiskift/partiskift_test.rds")
print(as.data.frame(test %>% filter(pct_korrekt < 90 | korrekt_parti == "Andre") %>% arrange(desc(overskrifter - korrekt)) %>% select(navn, fra, til, korrekt_parti, overskrifter, korrekt, kodet_som)), row.names = FALSE)
