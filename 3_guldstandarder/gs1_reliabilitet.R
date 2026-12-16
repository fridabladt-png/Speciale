# ============================================================
# GULDSTANDARD 1: INTERKODERRELIABILITET (KODNING 1)
# ============================================================
#
# Beregner Krippendorffs α (nominel) og procentvis enighed for kodning 1 på de
# 200 overskrifter, som både hovedkoder og andenkoder har kodet. Beregnes på den
# oprindelige, uafhængige kodning, dvs. før uenighederne afgøres.
#
# Andenkoder: angiv filen nedenfor. Prøvekørslen bruger Claudes prøvekodning
# (gs1_proevekodning_claude.xlsx); den rigtige test bruger den menneskelige
# andenkoders ark (gs1_kodning_andenkoder.xlsx).
#
# Tastefejl: rene registreringsfejl (ikke uenighed om fortolkning) rettes i
# RETTELSER_HOVED, så rettelsen er dokumenteret. Svære tilfælde må ikke rettes
# eller udelades her.
#
# Køres fra R-mappen.
#
# Resultat:
#   stikproeve/gs1_reliabilitet.xlsx  to faner: nøgletal og krydstabel
#   stikproeve/gs1_uenigheder.csv     overskrifter, hvor koderne er uenige

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(irr)
})
source("kodningsark.R")

HOVEDKODER_FIL <- "../Koder endelige/gs1_kodning_hovedkoder.xlsx"
ANDENKODER_FIL <- "../Koder endelige/gs1_kodning_andenkoder_bred_200.xlsx"   # bred definition, 200 overskrifter (25.11.2026)

# Tastefejl i hovedkoderens ark: nr = rigtig kode
RETTELSER_HOVED <- c("1188" = 1L)   # Bødskov (justitsminister, S); allerede rettet i den endelige fil

hoved <- laes_kodningsark(HOVEDKODER_FIL)
ret <- as.character(hoved$nr) %in% names(RETTELSER_HOVED)
hoved$politisk[ret] <- RETTELSER_HOVED[as.character(hoved$nr[ret])]

anden <- laes_kodningsark(ANDENKODER_FIL)

begge <- inner_join(hoved, anden, by = "nr", suffix = c("_hoved", "_anden"))
stopifnot(nrow(begge) == nrow(anden), !anyNA(begge$politisk_hoved), !anyNA(begge$politisk_anden))

# Krippendorffs α: kodere i rækker, overskrifter i kolonner
alpha <- kripp.alpha(t(as.matrix(begge[, c("politisk_hoved", "politisk_anden")])),
                     method = "nominal")$value
enighed <- mean(begge$politisk_hoved == begge$politisk_anden)

noegletal <- data.frame(
  Mål = c("Antal overskrifter", "Politiske, hovedkoder", "Politiske, andenkoder",
          "Procentvis enighed", "Krippendorffs α (nominel)"),
  Værdi = c(nrow(begge), sum(begge$politisk_hoved), sum(begge$politisk_anden),
            sprintf("%.1f %%", 100 * enighed), sprintf("%.3f", alpha)))

etiket <- function(x) factor(x, levels = c(0, 1), labels = c("Ikke politisk", "Politisk"))
kryds <- table(Hovedkoder = etiket(begge$politisk_hoved),
               Andenkoder = etiket(begge$politisk_anden)) %>%
  addmargins(FUN = list(`I alt` = sum), quiet = TRUE)
kryds_df <- as.data.frame.matrix(kryds) %>%
  tibble::rownames_to_column("Hovedkoder \\ Andenkoder")

cat("Andenkoder:", ANDENKODER_FIL, "\n")
cat("Rettede tastefejl hos hovedkoder:", paste(names(RETTELSER_HOVED), collapse = ", "), "\n\n")
print(noegletal, row.names = FALSE)
cat("\n")
print(kryds)

wb <- createWorkbook()
modifyBaseFont(wb, fontSize = 11, fontName = "Arial")
for (fane in c("Nøgletal", "Krydstabel")) {
  addWorksheet(wb, fane)
  writeData(wb, fane, if (fane == "Nøgletal") noegletal else kryds_df,
            headerStyle = createStyle(textDecoration = "bold"))
  setColWidths(wb, fane, cols = 1:4, widths = c(28, 16, 14, 10))
}
saveWorkbook(wb, "stikproeve/gs1_reliabilitet.xlsx", overwrite = TRUE)

titler <- read.xlsx(HOVEDKODER_FIL, sheet = "Kodning",
                    startRow = 2, cols = c(1, 4)) %>%
  transmute(nr = as.integer(Nr.), overskrift = Overskrift)

uenige <- begge %>%
  filter(politisk_hoved != politisk_anden) %>%
  left_join(titler, by = "nr") %>%
  select(nr, overskrift, politisk_hoved, politisk_anden, note_hoved, note_anden)
write_excel_csv2(uenige, "stikproeve/gs1_uenigheder.csv", na = "")
cat("\nUenigheder:\n")
print(as.data.frame(uenige[, 1:4]), row.names = FALSE)
