# ============================================================
# INTERKODERRELIABILITET FOR GULDSTANDARD 2, RUNDE 2 (NR. 201-300, EFTER REVIDERET MANUAL)
# ============================================================
# Koder B: stikproeve/gs2_rel_kodning_andenkoder.xlsx (nøgle: gs2_rel_noegle_andenkoder_300.csv)
# Koder A: stikproeve/gs2_kodning_hovedkoder.xlsx (nøgle: gs2_noegle.csv)
# Overskrifterne kobles på medie + article_id. Krippendorffs α (nominel) med 95%-bootstrap-interval.
#   Emne:  én værdi pr. overskrift.
#   Parti: for hver overskrift og hvert parti: nævnt (1) eller ej (0).
#   Rolle og tone: for de aktører, som begge kodere har fundet (samme overskrift og parti; har et
#          parti flere aktører, kobles de i rækkefølge).
# Overskrifter, som koder B har markeret 'ikke politisk', tælles op og indgår ikke.
# Resultat: stikproeve/gs2_reliabilitet_runde2.xlsx

suppressPackageStartupMessages({ library(dplyr); library(readr); library(openxlsx); library(irr); library(tidyr) })
set.seed(2027)
fil_b <- "stikproeve/gs2_rel_kodning_201-300_alle_emnekodet.xlsx"

laes <- function(fil) read.xlsx(fil, "Kodning", fillMergedCells = TRUE, startRow = 2) %>%
  transmute(nr = as.integer(Nr.), Emne = trimws(as.character(Emne)), Parti = trimws(Parti),
            Rolle = trimws(as.character(Rolle)), Tone = trimws(as.character(Tone)), Note = if ("Note" %in% names(.)) Note else NA_character_)
nb <- read_csv2("stikproeve/gs2_rel_noegle_andenkoder_300.csv", show_col_types = FALSE, col_types = cols(.default = "c")) %>% mutate(nr = as.integer(nr))
na <- read_csv2("stikproeve/gs2_noegle.csv", show_col_types = FALSE, col_types = cols(.default = "c")) %>% mutate(nr = as.integer(nr))
B <- laes(fil_b) %>% left_join(nb %>% select(nr, medie, article_id, ekstra), by = "nr")
A <- laes("stikproeve/gs2_kodning_hovedkoder.xlsx") %>% left_join(na %>% select(nr, medie, article_id), by = "nr")
stopifnot(!anyNA(B$article_id), !anyNA(A$article_id))

# Hvilke overskrifter har koder B kodet? (emne udfyldt eller 'ikke politisk' i noten)
bo <- B %>% group_by(medie, article_id, nr_b = nr, ekstra) %>%
  summarise(emne_b = first(na.omit(Emne)), ikke_pol = any(grepl("ikke politisk", Note, ignore.case = TRUE)), .groups = "drop")
ao <- A %>% group_by(medie, article_id, nr_a = nr) %>% summarise(emne_a = first(na.omit(Emne)), .groups = "drop")
o <- bo %>% inner_join(ao, by = c("medie", "article_id"))
cat("Overskrifter i B's ark:", nrow(bo), "| fundet i A:", nrow(o), "| kodet af B:", sum(!is.na(o$emne_b) | o$ikke_pol),
    "| ikke politisk (B):", sum(o$ikke_pol), "\n")
o <- o %>% filter(nr_b > 200, !is.na(emne_b), !ikke_pol)   # runde 2: kun nr. 201-300

alfa <- function(a, b, n_boot = 2000) {
  m <- rbind(as.character(a), as.character(b))
  est <- kripp.alpha(m, "nominal")$value
  bt <- replicate(n_boot, { i <- sample(ncol(m), replace = TRUE); suppressWarnings(kripp.alpha(m[, i, drop = FALSE], "nominal")$value) })
  c(alfa = est, lav = unname(quantile(bt, .025, na.rm = TRUE)), hoej = unname(quantile(bt, .975, na.rm = TRUE)), n = ncol(m))
}

# Emne
r_emne <- alfa(o$emne_a, o$emne_b)

# Parti: tilstedeværelse pr. overskrift og parti
akt <- function(X, key) X %>% filter(!is.na(Parti), Parti != "") %>% semi_join(o, by = c("medie", "article_id")) %>%
  group_by(medie, article_id, Parti) %>% mutate(lb = row_number()) %>% ungroup()
aa <- akt(A); ab <- akt(B)
partier <- sort(unique(c(aa$Parti, ab$Parti)))
grid <- o %>% select(medie, article_id) %>% crossing(Parti = partier) %>%
  left_join(aa %>% distinct(medie, article_id, Parti) %>% mutate(a = 1L), by = c("medie", "article_id", "Parti")) %>%
  left_join(ab %>% distinct(medie, article_id, Parti) %>% mutate(b = 1L), by = c("medie", "article_id", "Parti")) %>%
  mutate(a = coalesce(a, 0L), b = coalesce(b, 0L))
r_parti <- alfa(grid$a, grid$b)
pr_parti <- grid %>% group_by(Parti) %>% summarise(`Koder A` = sum(a), `Koder B` = sum(b), Enige = sum(a & b), .groups = "drop") %>% arrange(desc(`Koder A`))

# Rolle og tone for fælles aktører
f <- inner_join(aa, ab, by = c("medie", "article_id", "Parti", "lb"), suffix = c("_a", "_b"))
r_rolle <- with(f %>% filter(!is.na(Rolle_a), !is.na(Rolle_b)), alfa(Rolle_a, Rolle_b))
r_tone <- with(f %>% filter(!is.na(Tone_a), !is.na(Tone_b)), alfa(Tone_a, Tone_b))

res <- tibble(Mål = c("Emne", "Parti", "Rolle", "Tone"), Kodning = c(2, 3, 3, 4),
              `Enheder` = c(r_emne["n"], r_parti["n"], r_rolle["n"], r_tone["n"]),
              `Krippendorffs α` = c(r_emne["alfa"], r_parti["alfa"], r_rolle["alfa"], r_tone["alfa"]),
              `95%-KI nedre` = c(r_emne["lav"], r_parti["lav"], r_rolle["lav"], r_tone["lav"]),
              `95%-KI øvre` = c(r_emne["hoej"], r_parti["hoej"], r_rolle["hoej"], r_tone["hoej"]))
cat("\nOverskrifter:", nrow(o), "| aktører A:", nrow(aa), "| aktører B:", nrow(ab), "| fælles aktører:", nrow(f), "\n")
print(res); print(pr_parti, n = 30)
print(table(Emne_A = o$emne_a == o$emne_b))
print(table(A = f$Tone_a, B = f$Tone_b)); print(table(A = f$Rolle_a, B = f$Rolle_b))

uenig <- bind_rows(
  o %>% filter(emne_a != emne_b) %>% transmute(nr_a, nr_b, Type = "Emne", A = emne_a, B = emne_b),
  grid %>% filter(a != b) %>% left_join(o %>% select(medie, article_id, nr_a, nr_b), by = c("medie", "article_id")) %>%
    transmute(nr_a, nr_b, Type = "Parti", A = ifelse(a == 1, Parti, ""), B = ifelse(b == 1, Parti, "")),
  f %>% filter(Rolle_a != Rolle_b) %>% transmute(nr_a = nr_a, nr_b = nr_b, Type = paste("Rolle", Parti), A = Rolle_a, B = Rolle_b),
  f %>% filter(Tone_a != Tone_b) %>% transmute(nr_a = nr_a, nr_b = nr_b, Type = paste("Tone", Parti), A = Tone_a, B = Tone_b)) %>% arrange(nr_b)
wb <- createWorkbook(); modifyBaseFont(wb, fontName = "Arial", fontSize = 10)
addWorksheet(wb, "Resultat"); writeData(wb, "Resultat", res)
writeData(wb, "Resultat", data.frame(Note = c(
  paste0("Overskrifter kodet af begge: ", nrow(o), ". Aktører koder A: ", nrow(aa), "; koder B: ", nrow(ab), "; fælles: ", nrow(f), "."),
  "Parti: tilstedeværelse (0/1) for hvert parti i hver overskrift. Rolle og tone: aktører, som begge kodere har fundet.",
  "95%-konfidensinterval ved bootstrap (2.000 gentagelser) over enhederne.")), startRow = 8)
addWorksheet(wb, "Partier"); writeData(wb, "Partier", pr_parti)
addWorksheet(wb, "Uenigheder"); writeData(wb, "Uenigheder", uenig)
saveWorkbook(wb, "stikproeve/gs2_reliabilitet_runde2.xlsx", overwrite = TRUE)

# ---------- Tabel til specialet ----------
enig <- function(a, b) mean(as.character(a) == as.character(b), na.rm = TRUE)
fr <- f %>% filter(!is.na(Rolle_a), !is.na(Rolle_b)); ft <- f %>% filter(!is.na(Tone_a), !is.na(Tone_b))
fmt <- function(x, d = 3) formatC(x, format = "f", digits = d, decimal.mark = ",")
ki <- function(r) paste0(fmt(r["lav"], 2), "–", fmt(r["hoej"], 2))
tabel <- tibble(
  Mål = c("Kodning", "Enhed", "Antal overskrifter", "Antal enheder", "Aktører, koder A", "Aktører, koder B",
          "Procentvis enighed", "Krippendorffs α (nominel)"),
  Emne = c("2", "Overskrift", nrow(o), sum(!is.na(o$emne_a) & !is.na(o$emne_b)), "–", "–", paste0(fmt(100 * enig(o$emne_a, o$emne_b), 1), " %"), fmt(r_emne["alfa"])),
  Parti = c("3", "Overskrift × parti", nrow(o), nrow(grid), nrow(aa), nrow(ab), paste0(fmt(100 * enig(grid$a, grid$b), 1), " %"), fmt(r_parti["alfa"])),
  Rolle = c("3", "Fælles aktør", nrow(o), nrow(fr), "–", "–", paste0(fmt(100 * enig(fr$Rolle_a, fr$Rolle_b), 1), " %"), fmt(r_rolle["alfa"])),
  Tone = c("4", "Fælles aktør", nrow(o), nrow(ft), "–", "–", paste0(fmt(100 * enig(ft$Tone_a, ft$Tone_b), 1), " %"), fmt(r_tone["alfa"])))
print(tabel)
wb <- loadWorkbook("stikproeve/gs2_reliabilitet_runde2.xlsx")
if ("Tabel" %in% names(wb)) removeWorksheet(wb, "Tabel")
addWorksheet(wb, "Tabel"); writeData(wb, "Tabel", tabel, headerStyle = createStyle(textDecoration = "bold"))
writeData(wb, "Tabel", data.frame(Note = paste0(
  "Note: α er beregnet på kodernes uafhængige kodning. Emne sammenlignes pr. overskrift. Parti sammenlignes som ",
  "tilstedeværelse (0/1) af hvert parti i hver overskrift. Rolle og tone sammenlignes for de ", nrow(f),
  " aktører, som begge kodere har fundet.")),
  startRow = nrow(tabel) + 3, colNames = FALSE)
setColWidths(wb, "Tabel", 1:5, c(28, 14, 18, 14, 14))
saveWorkbook(wb, "stikproeve/gs2_reliabilitet_runde2.xlsx", overwrite = TRUE)
