# ============================================================
# FUNKTIONER TIL KODNINGSARK I EXCEL
# ============================================================
#
# Samme format som pilotarket (pilot_udtraek.R), så kodningen ser ens ud.
# Bruges af traening_udtraek.R og bert_data.R.
#
#   lav_kodningsark(df, fil)  skriver et kodningsark. df skal have kolonnerne
#                             nr, medie, date, title og url
#   laes_kodningsark(fil)     læser et kodet ark igen med én række pr. overskrift
#                             (kun Politisk og Emne, dvs. kodning 1 og 2 efter ombytningen 20-11-2026)
#   lav_kodningsark_politisk(df, fil)  ark kun til kodning 1 (guldstandard 1)

suppressPackageStartupMessages({
  library(dplyr)
  library(openxlsx)
})

ANTAL_AKTOERER <- 2       # rækker til aktører pr. overskrift

lav_kodningsark <- function(df, fil, k = ANTAL_AKTOERER, politisk = TRUE) {
  # politisk = FALSE: uden kolonnen for kodning 1 (når overskrifterne allerede er kodet politiske)
  if (politisk) {
    kolonner <- c("Nr.", "Medie", "Dato", "Overskrift", "URL",
                  "Politisk", "Emne", "Parti", "Rolle", "Tone", "Note")
    grupper <- list(c(1, 5, ""), c(6, 6, "Kodning 1"), c(7, 7, "Kodning 2"),
                    c(8, 9, "Kodning 3"), c(10, 10, "Kodning 4"), c(11, 11, ""))
    flettes <- c(1:7, 11)
  } else {
    kolonner <- c("Nr.", "Medie", "Dato", "Overskrift", "URL", "Emne", "Parti", "Rolle", "Tone", "Note")
    grupper <- list(c(1, 5, ""), c(6, 6, "Kodning 2"), c(7, 8, "Kodning 3"), c(9, 9, "Kodning 4"), c(10, 10, ""))
    flettes <- c(1:6, 10)
  }
  kodekol <- if (politisk) 6:10 else 6:9
  START <- 3
  n <- nrow(df)
  k <- rep_len(k, n)                       # antal aktørrækker pr. overskrift (tal eller vektor)
  foerste <- START + c(0, cumsum(k))[1:n]  # første række for hver overskrift
  slut <- START + sum(k) - 1

  wb <- createWorkbook()
  addWorksheet(wb, "Kodning")
  modifyBaseFont(wb, fontSize = 11, fontName = "Arial")

  for (g in grupper) {
    writeData(wb, 1, g[3], startCol = as.integer(g[1]), startRow = 1)
    if (g[1] != g[2]) mergeCells(wb, 1, cols = as.integer(g[1]):as.integer(g[2]), rows = 1)
  }
  writeData(wb, 1, t(kolonner), startRow = 2, colNames = FALSE)
  addStyle(wb, 1, createStyle(textDecoration = "bold", halign = "center", fgFill = "#D9D9D9",
                              border = "TopBottomLeftRight"),
           rows = 1:2, cols = seq_along(kolonner), gridExpand = TRUE)

  data <- data.frame(df$nr, df$medie, format(df$date, "%d-%m-%Y"), df$title, df$url)
  for (i in seq_len(n)) {
    r <- foerste[i]
    writeData(wb, 1, data[i, ], startRow = r, colNames = FALSE)
    if (k[i] > 1) for (j in flettes) mergeCells(wb, 1, cols = j, rows = r:(r + k[i] - 1))
  }

  addStyle(wb, 1, createStyle(valign = "center", wrapText = TRUE, border = "TopBottomLeftRight",
                              borderColour = "#BFBFBF"),
           rows = START:slut, cols = seq_along(kolonner), gridExpand = TRUE)
  addStyle(wb, 1, createStyle(valign = "center", halign = "center", border = "TopBottomLeftRight",
                              borderColour = "#BFBFBF", fgFill = "#FFF2CC"),
           rows = START:slut, cols = kodekol, gridExpand = TRUE)
  addStyle(wb, 1, createStyle(valign = "center", wrapText = FALSE, fontColour = "#808080",
                              border = "TopBottomLeftRight", borderColour = "#BFBFBF"),
           rows = START:slut, cols = 5, gridExpand = TRUE)
  setColWidths(wb, 1, cols = seq_along(kolonner),
               widths = if (politisk) c(6, 10, 11, 60, 18, 11, 11, 9, 8, 11, 30) else c(6, 10, 11, 60, 18, 11, 9, 8, 11, 30))
  setRowHeights(wb, 1, rows = START:slut, heights = 18)
  freezePane(wb, 1, firstActiveRow = START, firstActiveCol = 6)
  pageSetup(wb, 1, orientation = "landscape", fitToWidth = TRUE, fitToHeight = FALSE,
            printTitleRows = 1:2)

  # Rullemenuer
  lister <- list(Politisk = c(1, 0), Emne = c(1:10, 12:21, 23, 98, 99),
                 Parti = c("S", "RV", "K", "SF", "EL", "DF", "V", "LA", "KD", "ALT",
                           "NB", "M", "DD", "BB", "RB", "Andre"),
                 Rolle = 1:2, Tone = 1:4)
  if (!politisk) lister$Politisk <- NULL
  addWorksheet(wb, "Koder")
  for (j in seq_along(lister)) {
    writeData(wb, "Koder", names(lister)[j], startCol = 6 + j, startRow = 1)
    writeData(wb, "Koder", lister[[j]], startCol = 6 + j, startRow = 2)
    kol <- int2col(6 + j)
    dataValidation(wb, 1, cols = 5 + j, rows = START:slut, type = "list",
                   value = sprintf("'Koder'!$%s$2:$%s$%d", kol, kol, length(lister[[j]]) + 1))
  }

  forklaring <- data.frame(
    Kolonne = c("Politisk", "Emne", "Parti", "Rolle", "Tone", "Note", "", "Udfyld"),
    Koder = c("1 = ja, 0 = nej. Ved 0 stopper du",
              "CAP-hovedemne 1-23, 98 = politisk proces og konflikt, 99 = intet emne",
              "Én aktør pr. række. Står der flere end to, så skriv dem i noten",
              "1 = nævnt, 2 = citeret (kun ved kolon eller citationstegn)",
              "1 = favorabel, 2 = ufavorabel, 3 = ambivalent, 4 = neutral",
              "Tvivl og uklare regler",
              "",
              "Kun de gule felter. Se kodningsmanualen for regler og eksempler"))
  if (!politisk) forklaring <- rbind(
    data.frame(Kolonne = "Politisk", Koder = paste("Overskrifterne er allerede kodet politiske af Claude Haiku. Er en overskrift ikke politisk",
                                                   "efter manualen, så skriv 'ikke politisk' i noten og kod ikke videre")),
    forklaring[-1, ])
  writeData(wb, "Koder", forklaring, startCol = 1, startRow = 1)
  addStyle(wb, "Koder", createStyle(textDecoration = "bold"), rows = 1, cols = 1:12, gridExpand = TRUE)
  setColWidths(wb, "Koder", cols = 1:2, widths = c(10, 65))

  saveWorkbook(wb, fil, overwrite = TRUE)
}

laes_kodningsark <- function(fil) {
  # Find rækken med kolonneoverskrifter (normalt række 2, men række 1, hvis
  # gruppeoverskriften "Kodning 1" er slettet)
  top <- read.xlsx(fil, sheet = "Kodning", colNames = FALSE, rows = 1:3, skipEmptyRows = FALSE)
  start <- which(top[[1]] == "Nr.")[1]
  ark <- read.xlsx(fil, sheet = "Kodning", startRow = start,
                   skipEmptyRows = FALSE, fillMergedCells = TRUE)
  if (!"Politisk" %in% names(ark)) names(ark)[6] <- "Politisk"   # overskrift slettet
  if (!"Emne" %in% names(ark)) ark$Emne <- NA   # ark kun med kodning 1
  if (!"Note" %in% names(ark)) ark$Note <- NA
  ark %>%
    filter(!is.na(Nr.)) %>%
    distinct(Nr., .keep_all = TRUE) %>%
    transmute(nr = as.integer(Nr.), politisk = as.integer(Politisk),
              emne = as.integer(Emne), note = as.character(Note))
}

# Kodningsark kun til kodning 1 (politisk ja/nej), fx til guldstandard 1.
# Samme udseende som lav_kodningsark, men kun kolonnerne Politisk og Note og
# én række pr. overskrift. Læses med laes_kodningsark.
lav_kodningsark_politisk <- function(df, fil) {
  kolonner <- c("Nr.", "Medie", "Dato", "Overskrift", "URL", "Politisk", "Note")
  START <- 3
  n <- nrow(df)
  slut <- START + n - 1

  wb <- createWorkbook()
  addWorksheet(wb, "Kodning")
  modifyBaseFont(wb, fontSize = 11, fontName = "Arial")

  writeData(wb, 1, "Kodning 1", startCol = 6, startRow = 1)
  writeData(wb, 1, t(kolonner), startRow = 2, colNames = FALSE)
  addStyle(wb, 1, createStyle(textDecoration = "bold", halign = "center", fgFill = "#D9D9D9",
                              border = "TopBottomLeftRight"),
           rows = 1:2, cols = seq_along(kolonner), gridExpand = TRUE)

  data <- data.frame(df$nr, df$medie, format(df$date, "%d-%m-%Y"), df$title, df$url)
  writeData(wb, 1, data, startRow = START, colNames = FALSE)

  addStyle(wb, 1, createStyle(valign = "center", wrapText = TRUE, border = "TopBottomLeftRight",
                              borderColour = "#BFBFBF"),
           rows = START:slut, cols = seq_along(kolonner), gridExpand = TRUE)
  addStyle(wb, 1, createStyle(valign = "center", halign = "center", border = "TopBottomLeftRight",
                              borderColour = "#BFBFBF", fgFill = "#FFF2CC"),
           rows = START:slut, cols = 6, gridExpand = TRUE)
  addStyle(wb, 1, createStyle(valign = "center", wrapText = FALSE, fontColour = "#808080",
                              border = "TopBottomLeftRight", borderColour = "#BFBFBF"),
           rows = START:slut, cols = 5, gridExpand = TRUE)
  setColWidths(wb, 1, cols = seq_along(kolonner), widths = c(6, 10, 11, 60, 18, 11, 30))
  setRowHeights(wb, 1, rows = START:slut, heights = 18)
  freezePane(wb, 1, firstActiveRow = START, firstActiveCol = 6)
  pageSetup(wb, 1, orientation = "landscape", fitToWidth = TRUE, fitToHeight = FALSE,
            printTitleRows = 1:2)

  # Rullemenu
  addWorksheet(wb, "Koder")
  writeData(wb, "Koder", "Politisk", startCol = 4, startRow = 1)
  writeData(wb, "Koder", c(1, 0), startCol = 4, startRow = 2)
  dataValidation(wb, 1, cols = 6, rows = START:slut, type = "list",
                 value = "'Koder'!$D$2:$D$3")

  forklaring <- data.frame(
    Kolonne = c("Politisk", "Note", "", "Udfyld"),
    Koder = c("1 = ja, 0 = nej",
              "Tvivl og uklare regler",
              "",
              "Kun de gule felter. Se kodningsmanualen for regler og eksempler"))
  if (!politisk) forklaring <- rbind(
    data.frame(Kolonne = "Politisk", Koder = paste("Overskrifterne er allerede kodet politiske af Claude Haiku. Er en overskrift ikke politisk",
                                                   "efter manualen, så skriv 'ikke politisk' i noten og kod ikke videre")),
    forklaring[-1, ])
  writeData(wb, "Koder", forklaring, startCol = 1, startRow = 1)
  addStyle(wb, "Koder", createStyle(textDecoration = "bold"), rows = 1, cols = 1:4, gridExpand = TRUE)
  setColWidths(wb, "Koder", cols = 1:2, widths = c(10, 65))

  saveWorkbook(wb, fil, overwrite = TRUE)
}
