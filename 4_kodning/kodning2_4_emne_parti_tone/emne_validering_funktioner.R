# Fælles funktioner til validering af kodning 2 (emne) og 4 (tone) mod guldstandard 2.
# valider_emne(gs, pred, model, fil): precision, recall og F1 for hvert emne, makro-gennemsnit (alle
# emner i guldstandarden vægter lige meget) og mikro-F1 (= andel rigtige). Gemmer et Excel-ark.
suppressPackageStartupMessages({ library(dplyr); library(openxlsx) })
valider_emne <- function(gs, pred, model, fil, d = NULL, kategori = "Emne", enhed = "Overskrifter") {
  gs <- as.character(gs); pred <- as.character(pred)
  kat <- sort(as.integer(unique(gs)))
  pr <- bind_rows(lapply(kat, function(k) {
    k <- as.character(k); tp <- sum(gs == k & pred == k); fp <- sum(gs != k & pred == k); fn <- sum(gs == k & pred != k)
    p <- if (tp + fp > 0) tp / (tp + fp) else 0; r <- tp / (tp + fn)
    tibble(!!kategori := as.integer(k), Guldstandard = tp + fn, Model = tp + fp, TP = tp, Precision = p, Recall = r,
           F1 = if (p + r > 0) 2 * p * r / (p + r) else 0) }))
  samlet <- tibble(Mål = c("Model", enhed, "Makro-precision", "Makro-recall", "Makro-F1", "Mikro-F1 (andel rigtige)"),
                   Værdi = c(model, length(gs), round(c(mean(pr$Precision), mean(pr$Recall), mean(pr$F1), mean(gs == pred)), 3)))
  wb <- createWorkbook(); modifyBaseFont(wb, fontName = "Arial", fontSize = 10)
  addWorksheet(wb, "Samlet"); writeData(wb, "Samlet", samlet)
  writeData(wb, "Samlet", data.frame(Note = c(paste0("Makro = gennemsnit over de kategorier (", tolower(kategori), "), der findes i guldstandarden; alle vægter lige meget."),
    "Precision sættes til 0 for en kategori, som modellen aldrig vælger.")), startRow = 9, colNames = FALSE)
  addWorksheet(wb, paste("Pr.", tolower(kategori))); writeData(wb, paste("Pr.", tolower(kategori)), pr %>% mutate(across(Precision:F1, ~round(.x, 3))))
  addWorksheet(wb, "Krydstabel"); writeData(wb, "Krydstabel", as.data.frame.matrix(table(Guldstandard = gs, Model = pred)), rowNames = TRUE)
  if (!is.null(d)) { addWorksheet(wb, "Overskrifter"); writeData(wb, "Overskrifter", d) }
  saveWorkbook(wb, fil, overwrite = TRUE)
  list(samlet = samlet, pr = pr)
}
