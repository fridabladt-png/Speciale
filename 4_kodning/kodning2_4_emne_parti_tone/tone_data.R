# ============================================================
# DATA TIL KODNING 4 (TONE): AKTØRER I DEN ENDELIGE GULDSTANDARD 2
# ============================================================
# Én række pr. aktør med koder A's tone (1 favorabel, 2 ufavorabel, 3 ambivalent, 4 neutral).
# Folds følger overskriften (samme folds som til emne, emne_data.R), så alle aktører i en overskrift
# altid er i samme fold, og en model aldrig testes på en overskrift, den er trænet på.
# Resultat: bert/tone_gs2_data.csv (nr, aktoer, parti, title, tone, fold)
suppressPackageStartupMessages({ library(dplyr); library(readr); library(openxlsx) })
e <- read_csv("bert/emne_gs2_data.csv", show_col_types = FALSE) %>% select(nr, title, fold)
a <- read.xlsx("stikproeve/gs2_kodning_hovedkoder_endelig.xlsx", "Kodning", fillMergedCells = TRUE, startRow = 2) %>%
  transmute(nr = as.integer(Nr.), parti = trimws(Parti), tone = as.integer(Tone)) %>%
  filter(!is.na(parti), parti != "") %>% group_by(nr) %>% mutate(aktoer = row_number()) %>% ungroup()
d <- a %>% left_join(e, by = "nr") %>% select(nr, aktoer, parti, title, tone, fold)
cat("Aktører:", nrow(d), "| uden tone:", sum(is.na(d$tone)), "\n")
d <- d %>% filter(!is.na(tone)); stopifnot(!anyNA(d$fold))
write_csv(d, "bert/tone_gs2_data.csv")
print(table(d$tone)); print(table(d$fold))
