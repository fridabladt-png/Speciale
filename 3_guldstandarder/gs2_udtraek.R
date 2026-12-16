# ============================================================
# GULDSTANDARD 2: 1.500 POLITISKE OVERSKRIFTER TIL KODNING 2-4
# ============================================================
#
# Guldstandard 2 bruges til at validere modellerne til kodning 2-4 (emne, partiaktører og
# tone). Den består af 1.500 tilfældige overskrifter blandt dem, Claude Haiku har kodet som
# politiske (samme population som i gs2_reliabilitet_udtraek.R).
#
# Nr. 1-300 er de 300 overskrifter fra udtrækket til reliabilitetstesten (seed 2040), i samme
# rækkefølge: nr. 1-200 koder begge kodere, nr. 201-300 har andenkoderen også fået.
# Nr. 301-1.500 er 1.200 nye tilfældige overskrifter fra samme pulje uden de 300 (seed 2041).
# Hovedkoderen koder alle 1.500; hendes koder for nr. 1-200 er også hendes del af
# reliabilitetstesten.
#
# Udelukket som i reliabilitetsudtrækket: guldstandard 1, pilot, træningsrunde 1-3, testsæt
# og titler fra guldstandard 1. Hver titel indgår kun én gang.
#
# Køres fra R-mappen.
#
# Resultat:
#   stikproeve/gs2_noegle.csv                 nr, medie, år, article_id, i_reliabilitet (nr. 1-200)
#   stikproeve/gs2_kodning_hovedkoder.xlsx    kodningsark (kodning 2-4) til hovedkoder

suppressPackageStartupMessages({ library(dplyr); library(readr) })
source("kodningsark.R")

h <- readRDS("haiku/kodning1_haiku_bred.rds")$kodning %>% mutate(article_id = as.character(article_id))
alle <- readRDS("bert/kodning1_bert.rds") %>% transmute(medie, article_id = as.character(article_id), year, date, title, url) %>%
  distinct(medie, article_id, .keep_all = TRUE)
laes_id <- function(fil) read_csv2(fil, show_col_types = FALSE, col_types = cols(.default = "c")) %>% select(medie, article_id)
kodet <- bind_rows(lapply(paste0("stikproeve/", c("gs1_noegle.csv", "pilot_noegle.csv", "traening1_noegle.csv",
                                                   "traening2_noegle.csv", "traening3_noegle.csv", "test_noegle.csv")), laes_id))
gs_titler <- alle %>% semi_join(laes_id("stikproeve/gs1_noegle.csv"), by = c("medie", "article_id")) %>% pull(title)
pulje <- h %>% filter(politisk_haiku == 1) %>% select(medie, article_id) %>%
  inner_join(alle, by = c("medie", "article_id")) %>%
  anti_join(kodet, by = c("medie", "article_id")) %>%
  filter(!title %in% gs_titler) %>%
  distinct(title, .keep_all = TRUE)

# De 300 fra reliabilitetsudtrækket, genskabt med samme seed og pulje
set.seed(2040)
s300 <- pulje %>% slice_sample(n = 300) %>% mutate(nr = row_number())
tjek <- read_csv2("stikproeve/gs2_rel_noegle_andenkoder_300.csv", show_col_types = FALSE, col_types = cols(.default = "c"))
stopifnot(identical(s300$article_id, tjek$article_id), identical(s300$medie, tjek$medie))

set.seed(2041)
ny <- pulje %>% anti_join(s300, by = c("medie", "article_id")) %>% filter(!title %in% s300$title) %>%
  slice_sample(n = 1200) %>% mutate(nr = 300 + row_number())
gs2 <- bind_rows(s300, ny)
stopifnot(nrow(gs2) == 1500, !anyDuplicated(gs2$title), all(gs2$nr == 1:1500))

write_excel_csv2(gs2 %>% transmute(nr, medie, year, article_id, i_reliabilitet = nr <= 200), "stikproeve/gs2_noegle.csv", na = "")
lav_kodningsark(gs2, "stikproeve/gs2_kodning_hovedkoder.xlsx", politisk = FALSE)
cat(nrow(gs2), "overskrifter fra en pulje på", nrow(pulje), "\n"); print(count(gs2, medie))
