# ============================================================
# ENDELIG GULDSTANDARD 2: NR. 201-1500 + 200 NYE (NR. 1501-1700)
# ============================================================
# Nr. 1-200 blev brugt i første runde af reliabilitetstesten og er erstattet af 200 nye overskrifter
# (gs2_erstat_200_udtraek.R). Den endelige guldstandard 2 består derfor af nr. 201-1500 fra
# hovedkoderens ark og nr. 1501-1700 fra arket med de nye. Numrene bevares, så de kan spores.
# Resultat:
#   stikproeve/gs2_kodning_hovedkoder_endelig.xlsx  kodningsark med alle 1.500 (nr. 201-1700)
#   stikproeve/gs2_noegle_endelig.csv                nr, medie, år, article_id
# Kilder (røres ikke): gs2_kodning_hovedkoder.xlsx, gs2_kodning_hovedkoder_nye_200.xlsx
suppressPackageStartupMessages({ library(dplyr); library(readr); library(openxlsx) })
source("kodningsark.R")
laes <- function(f) read.xlsx(f, "Kodning", startRow = 2, skipEmptyRows = FALSE, fillMergedCells = TRUE) %>%
  mutate(Nr. = as.integer(Nr.))
gam <- laes("stikproeve/gs2_kodning_hovedkoder.xlsx") %>% filter(Nr. >= 201)
ny <- laes("stikproeve/gs2_kodning_hovedkoder_nye_200.xlsx")
ark <- bind_rows(gam, ny)
k_nr <- as.integer(table(factor(ark$Nr., levels = 201:1700)))   # aktørrækker pr. overskrift (2, enkelte 3)
stopifnot(all(k_nr >= 2), all(ark$Nr. == rep(201:1700, times = k_nr)))

laes_n <- function(f) read_csv2(f, show_col_types = FALSE, col_types = cols(.default = "c")) %>% transmute(nr = as.integer(nr), medie, year, article_id)
noegle <- bind_rows(laes_n("stikproeve/gs2_noegle.csv") %>% filter(nr >= 201), laes_n("stikproeve/gs2_noegle_nye_200.csv"))
alle <- readRDS("bert/kodning1_bert.rds") %>% transmute(medie, article_id = as.character(article_id), date = as.Date(date), title, url) %>%
  distinct(medie, article_id, .keep_all = TRUE)
df <- noegle %>% left_join(alle, by = c("medie", "article_id")) %>% arrange(nr)
stopifnot(nrow(df) == 1500, !anyNA(df$title), all(df$title == ark$Overskrift[!duplicated(ark$Nr.)]))

fil <- "stikproeve/gs2_kodning_hovedkoder_endelig.xlsx"
lav_kodningsark(df, fil, k = k_nr, politisk = FALSE)
wb <- loadWorkbook(fil); kol <- c(Emne = 6, Parti = 7, Rolle = 8, Tone = 9, Note = 10)
foerste <- which(!duplicated(ark$Nr.))                # første række for hver overskrift (flettede celler)
for (i in foerste) {
  r <- 3 + i - 1
  if (!is.na(ark$Emne[i])) writeData(wb, "Kodning", as.integer(ark$Emne[i]), startCol = kol["Emne"], startRow = r, colNames = FALSE)
  if (!is.na(ark$Note[i])) writeData(wb, "Kodning", ark$Note[i], startCol = kol["Note"], startRow = r, colNames = FALSE)
}
for (v in c("Parti", "Rolle", "Tone")) {
  x <- ark[[v]]; if (v != "Parti") x <- suppressWarnings(as.integer(x))
  for (i in which(!is.na(x) & x != "")) writeData(wb, "Kodning", x[i], startCol = kol[v], startRow = 3 + i - 1, colNames = FALSE)
}
saveWorkbook(wb, fil, overwrite = TRUE)
write_excel_csv2(noegle %>% arrange(nr), "stikproeve/gs2_noegle_endelig.csv", na = "")

# Kontrol: den nye fil skal indeholde præcis de samme koder
tj <- laes(fil); sml <- function(a, b) identical(as.character(a), as.character(b))
stopifnot(sml(tj$Emne, ark$Emne), sml(tj$Parti, ark$Parti), sml(tj$Rolle, ark$Rolle), sml(tj$Tone, ark$Tone), sml(tj$Note, ark$Note))
cat("Endelig GS2:", nrow(df), "overskrifter (nr. 201-1700),", sum(!is.na(ark$Parti) & ark$Parti != ""), "aktører\n")
print(count(df, medie))
