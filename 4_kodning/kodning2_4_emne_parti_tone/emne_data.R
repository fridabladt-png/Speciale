# ============================================================
# DATA OG FOLDS TIL KODNING 2 (EMNE): DEN ENDELIGE GULDSTANDARD 2
# ============================================================
# Henter de 1.500 overskrifter i den endelige guldstandard 2 (nr. 201-1700) med koder A's emne og
# deler dem i 5 folds, lagdelt efter emne, så hvert emne fordeles nogenlunde ligeligt (seed 2027).
# Samme folds bruges af Naive Bayes (nb_emne.R) og BERT (bert_emne.py).
# Resultat: bert/emne_gs2_data.csv (nr, medie, article_id, title, emne, fold)
suppressPackageStartupMessages({ library(dplyr); library(readr); library(openxlsx) })
set.seed(2027)
a <- read.xlsx("stikproeve/gs2_kodning_hovedkoder_endelig.xlsx", "Kodning", fillMergedCells = TRUE, startRow = 2) %>%
  group_by(nr = as.integer(Nr.)) %>% summarise(emne = as.integer(first(na.omit(Emne))), .groups = "drop")
n <- read_csv2("stikproeve/gs2_noegle_endelig.csv", show_col_types = FALSE, col_types = cols(.default = "c")) %>% mutate(nr = as.integer(nr))
t <- readRDS("bert/kodning1_bert.rds") %>% transmute(medie, article_id = as.character(article_id), title) %>% distinct(medie, article_id, .keep_all = TRUE)
d <- n %>% left_join(t, by = c("medie", "article_id")) %>% left_join(a, by = "nr") %>% select(nr, medie, article_id, title, emne)
stopifnot(nrow(d) == 1500, !anyNA(d$title), !anyNA(d$emne))
d <- d %>% group_by(emne) %>% mutate(fold = sample(rep_len(sample(1:5), n()))) %>% ungroup() %>% arrange(nr)
write_csv(d, "bert/emne_gs2_data.csv")
print(table(d$emne)); print(table(d$fold))
