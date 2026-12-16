# ============================================================
# FÆLLES FUNKTIONER TIL VALIDERING MOD GULDSTANDARD 1
# ============================================================
#
# Bruges af valideringen af Naive Bayes (og senere BERT), så alle modeller indlæses og
# måles på samme måde som ordbogen (ordbog_validering_gs1.R).
#
#   hent_gs1()                    guldstandarden med medie, år, periode, folds,
#                                 avisimport (JP, kl. 3, 2005-2014) og erhverv
#   valider(d, pred, model, fil)  precision, recall, F1, andele og fejl, gemt som Excel

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(openxlsx)
})
source("kodningsark.R")

hent_gs1 <- function() {
  gs <- laes_kodningsark("../Koder endelige/gs1_kodning_hovedkoder.xlsx") %>% select(nr, politisk)
  titler <- read.xlsx("../Koder endelige/gs1_kodning_hovedkoder.xlsx", sheet = "Kodning", startRow = 2, cols = c(1, 4)) %>%
    transmute(nr = as.integer(Nr.), title = Overskrift)
  noegle <- read_csv2("stikproeve/gs1_noegle.csv", show_col_types = FALSE, col_types = cols(article_id = col_character()))
  folds <- read_csv("stikproeve/gs1_folds.csv", show_col_types = FALSE) %>% select(nr, fold)
  info <- readRDS("renset/ALLE_2005_2025_renset.rds") %>%
    select(medie, article_id, date, section, published) %>%
    distinct(medie, article_id, .keep_all = TRUE)
  d <- gs %>%
    left_join(titler, by = "nr") %>%
    left_join(select(noegle, nr, medie, year, article_id), by = "nr") %>%
    left_join(folds, by = "nr") %>%
    left_join(info, by = c("medie", "article_id")) %>%
    mutate(t = as.POSIXct(published, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
           time_dk = as.integer(format(t, "%H", tz = "Europe/Copenhagen")),
           avisimport = medie == "JP" & time_dk == 3 & year <= 2014,
           erhverv = medie == "JP" & section == "erhverv",
           periode = cut(year, c(2004, 2008, 2014, 2025), labels = c("2005-2008", "2009-2014", "2015-2025")))
  stopifnot(nrow(d) == 1500, !anyNA(d$politisk), !anyNA(d$title), !anyNA(d$fold))
  d
}

.maal <- function(x) {
  tp <- sum(x$politisk == 1 & x$pred == 1); fp <- sum(x$politisk == 0 & x$pred == 1)
  fn <- sum(x$politisk == 1 & x$pred == 0); tn <- sum(x$politisk == 0 & x$pred == 0)
  p <- if (tp + fp > 0) tp / (tp + fp) else NA; r <- if (tp + fn > 0) tp / (tp + fn) else NA
  tibble(n = nrow(x), politiske_gs = tp + fn, tp, fp, fn, tn,
         precision = round(p, 3), recall = round(r, 3), F1 = round(2 * p * r / (p + r), 3),
         accuracy = round((tp + tn) / nrow(x), 3))
}
.wilson <- function(k, n, z = 1.96) {
  p <- k / n; m <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n); c0 <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  c(c0 - m, c0 + m)
}
.andel <- function(x) {
  ci <- .wilson(sum(x$politisk), nrow(x))
  tibble(n = nrow(x), andel_gs = round(mean(x$politisk), 4), ki_nedre = round(ci[1], 4), ki_oevre = round(ci[2], 4),
         andel_model = round(mean(x$pred), 4), forskel = round(mean(x$pred) - mean(x$politisk), 4),
         model_inden_for_ki = mean(x$pred) >= ci[1] & mean(x$pred) <= ci[2])
}
.grupper <- function(d, f) bind_rows(
  f(d) %>% mutate(gruppe = "Alle", .before = 1),
  d %>% group_by(gruppe = paste("Fold", fold)) %>% group_modify(~ f(.x)) %>% ungroup(),
  d %>% group_by(gruppe = medie) %>% group_modify(~ f(.x)) %>% ungroup(),
  d %>% group_by(gruppe = as.character(periode)) %>% group_modify(~ f(.x)) %>% ungroup(),
  f(filter(d, avisimport)) %>% mutate(gruppe = "JP: avisimport (kl. 3)", .before = 1),
  f(filter(d, erhverv)) %>% mutate(gruppe = "JP: erhverv", .before = 1),
  f(filter(d, medie == "JP", !avisimport, !erhverv)) %>% mutate(gruppe = "JP: øvrige", .before = 1)
)

valider <- function(d, pred, model, fil, om_ekstra = NULL, ekstra_faner = list()) {
  d$pred <- as.integer(pred)
  res_maal <- .grupper(d, .maal)
  res_andel <- .grupper(d, .andel)
  kryds <- as.data.frame.matrix(table(Guldstandard = factor(d$politisk, 0:1, c("Ikke politisk", "Politisk")),
                                      Model = factor(d$pred, 0:1, c("Ikke politisk", "Politisk")))) %>%
    tibble::rownames_to_column("Guldstandard \\ Model")
  fejl <- d %>% filter(politisk != pred) %>%
    mutate(fejltype = ifelse(politisk == 1, "Overset (FN)", "Falsk fund (FP)")) %>%
    select(fejltype, nr, fold, medie, date, title, any_of(c("p_politisk"))) %>%
    arrange(fejltype, date)
  om <- bind_rows(tibble(Felt = c("Model", "Guldstandard", "Kørt"),
                         Værdi = c(model, "1.500 tilfældige overskrifter, hovedkoderens endelige kodning; 5-fold krydsvalidering med faste folds (stikproeve/gs1_folds.csv)",
                                   format(Sys.time(), "%d-%m-%Y %H:%M"))), om_ekstra)
  faner <- c(list(`Om valideringen` = om, Mål = res_maal, `Andel politiske` = res_andel,
                  `Confusion matrix` = kryds, Fejl = fejl,
                  `Alle overskrifter` = select(d, nr, fold, medie, year, title, politisk, pred, any_of("p_politisk"),
                                               avisimport, erhverv)), ekstra_faner)
  wb <- createWorkbook()
  modifyBaseFont(wb, fontSize = 11, fontName = "Arial")
  hoved <- createStyle(textDecoration = "bold", fgFill = "#D9D9D9", border = "Bottom")
  for (n in names(faner)) {
    addWorksheet(wb, n); writeData(wb, n, faner[[n]], headerStyle = hoved)
    setColWidths(wb, n, cols = 1:ncol(faner[[n]]), widths = "auto"); freezePane(wb, n, firstRow = TRUE)
  }
  saveWorkbook(wb, fil, overwrite = TRUE)
  list(maal = res_maal, andel = res_andel, kryds = kryds, fejl = fejl)
}
