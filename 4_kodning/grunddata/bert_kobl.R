# ============================================================
# BERT: KOBL MODELLENS KODNING 1 PÅ HELE DATASÆTTET
# ============================================================
#
# BERT-modellen (bert_politisk.py forudsig) har givet hver unik overskrift en
# sandsynlighed for at være politisk. Her kobles den tilbage på alle artikler
# via overskriften. Køres fra R-mappen.
#
# Ind:  ~/speciale_bert/data/titler.csv      id (t1, t2, ...) og overskrift
#       ~/speciale_bert/data/p_politisk.csv  id og sandsynlighed
# Ud:   bert/kodning1_bert.rds   én række pr. artikel med p_politisk og politisk
#       bert/andel_politisk.csv  andel politiske overskrifter pr. medie og år

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tidyr)
})

GRAENSE <- 0.5

titler <- read_csv("~/speciale_bert/data/titler.csv", show_col_types = FALSE)
p <- read_csv("~/speciale_bert/data/p_politisk.csv", show_col_types = FALSE)
titler <- inner_join(titler, p, by = "article_id") %>% select(title, p_politisk)

data <- readRDS("renset/ALLE_2005_2025_renset.rds") %>%
  filter(!flag_generisk, !flag_pladsholder, !is.na(title)) %>%
  left_join(titler, by = "title") %>%
  mutate(politisk = as.integer(p_politisk >= GRAENSE))

stopifnot(!anyNA(data$p_politisk))

dir.create("bert", showWarnings = FALSE)
saveRDS(data, "bert/kodning1_bert.rds")

andel <- data %>%
  group_by(medie, year) %>%
  summarise(n = n(), politiske = sum(politisk), .groups = "drop") %>%
  mutate(andel = round(100 * politiske / n, 1))
write_excel_csv2(andel, "bert/andel_politisk.csv")

cat(format(nrow(data), big.mark = "."), "artikler,",
    format(sum(data$politisk), big.mark = "."), "politiske",
    sprintf("(%.1f %%)\n\n", 100 * mean(data$politisk)))
cat("Procent politiske pr. medie:\n")
print(data %>% group_by(medie) %>%
        summarise(n = n(), procent = round(100 * mean(politisk), 1)))
cat("\nProcent politiske pr. medie og år:\n")
print(andel %>% select(medie, year, andel) %>%
        pivot_wider(names_from = medie, values_from = andel), n = Inf)
