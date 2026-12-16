# ============================================================
# GULDSTANDARD 1 (KODNING 1): UDTRÆK AF 1.500 TILFÆLDIGE OVERSKRIFTER
# ============================================================
#
# Trækker 1.500 overskrifter helt tilfældigt blandt alle overskrifter i datasættet
# til guldstandarden for kodning 1 (politisk ja/nej). Stikprøven er ikke
# stratificeret, så hvert medie og år fylder det samme som i datasættet.
# Modellerne valideres med 5-fold krydsvalidering på hele guldstandarden.
#
# Overskrifter, der allerede er kodet (pilot, træningsrunde 1 og testsættet), er
# udelukket, så de ikke kodes igen.
#
# De 200 overskrifter til andenkoderen trækkes bagefter med gs1_andenkoder.R.
#
# Køres fra R-mappen.
#
# Resultat:
#   stikproeve/gs1_kodning_hovedkoder.xlsx  kodningsark med alle 1.500
#   stikproeve/gs1_noegle.csv               nr, medie, år og article_id (kolonnen
#                                           andenkoder udfyldes af gs1_andenkoder.R)

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})
source("kodningsark.R")

N_GS1 <- 1500
set.seed(2029)

# Allerede kodede overskrifter
traening <- read_csv("bert/traeningsdata.csv", show_col_types = FALSE)
test <- read_csv2("stikproeve/test_noegle.csv", show_col_types = FALSE,
                  col_types = cols(article_id = col_character()))
kodet_id <- unique(c(traening$article_id, test$article_id))

# Samme afgrænsning som ved træningsudtrækket
alle <- readRDS("renset/ALLE_2005_2025_renset.rds") %>%
  filter(!flag_generisk, !flag_pladsholder, !is.na(title)) %>%
  distinct(medie, title, .keep_all = TRUE) %>%
  filter(!article_id %in% kodet_id, !title %in% traening$title)

gs1 <- alle %>%
  slice_sample(n = N_GS1) %>%
  mutate(nr = row_number())

write_excel_csv2(select(gs1, nr, medie, year, article_id) %>% mutate(andenkoder = 0L),
                 "stikproeve/gs1_noegle.csv", na = "")
lav_kodningsark_politisk(gs1, "stikproeve/gs1_kodning_hovedkoder.xlsx")

cat(nrow(gs1), "overskrifter i guldstandard 1\n")
print(count(gs1, medie))
