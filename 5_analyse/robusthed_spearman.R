# ============================================================
# SAMME FREMGANGSMÅDE SOM HOPMANN OG ELMELUND-PRÆSTEKÆR (2010): synlighedsindeks og Spearmans rho for emner
# ============================================================
# Tabel 1: partiets andel af omtalerne / andel af mandaterne pr. medie og valgperiode (1 = proportionelt). Artiklen bruger meningsmålinger og valgkampe.
# Tabel 2: Spearmans rho mellem rangordenen af 21 CAP-emner i partiets seneste valgprogram og i mediet:
#   A) overskrifter, hvor partiet selv omtales (som i artiklen)   B) alle mediets politiske overskrifter (samme grundlag som emneoverlap i H3 og H4c)
#   ** p < 0,05; * p < 0,10 (tosidet; NB: artiklens egen tabelnote har stjernerne anderledes)
# Data, vægte og definitioner hentes direkte fra analyse2_grafer.R. Hver måned vejer lige meget.
# Køres fra R-mappen: Rscript robusthed_spearman.R     Resultat: grafer_analyse2/Robusthed_spearman.xlsx
a2 <- readLines("analyse2_grafer.R", encoding = "UTF-8")
invisible(capture.output(eval(parse(text = a2[1:(grep("^# -+ Grafer -+", a2)[1] - 1)], encoding = "UTF-8"))))
vaar <- c("2001-11-20" = "Feb. 2005 (før valget)", "2005-02-08" = "2005-2007", "2007-11-13" = "2007-2011", "2011-09-15" = "2011-2015", "2015-06-18" = "2015-2019", "2019-06-05" = "2019-2022", "2022-11-01" = "2022-2025")
per <- function(d) unname(vaar[as.character(d)])
PARTI <- blokorden; medn <- unname(MEDIENAVN)

# ---------- Tabel 1: synlighedsindeks ----------
tab1 <- panel %>% filter(valgdato > as.Date("2002-01-01")) %>% left_join(tot, by = c("medie", "maaned")) %>% filter(mandater > 0) %>% group_by(medie, valgdato, parti) %>%
  summarise(v = 100 * sum(n) / sum(n_total) / mean(mandatandel), .groups = "drop") %>% mutate(periode = per(valgdato), medie = unname(MEDIENAVN[as.character(medie)]))

# ---------- Tabel 2: Spearmans rho ----------
progv <- prog %>% select(valgaar, parti, emne, p_prog)
vaegt <- maanedsvaegt %>% select(medie, maaned, vgt)
pe <- akt %>% distinct(medie, article_id, parti, maaned) %>% inner_join(k$emne %>% filter(emne_haiku %in% CAP_EMNER) %>% distinct(medie, article_id, .keep_all = TRUE) %>% select(medie, article_id, emne = emne_haiku), by = c("medie", "article_id")) %>%
  inner_join(baggrund %>% filter(mandater > 0) %>% select(maaned, parti, valgdato), by = c("maaned", "parti")) %>% left_join(vaegt, by = c("medie", "maaned"))
A <- pe %>% group_by(medie, valgdato, parti, emne) %>% summarise(a = sum(vgt), raa = n(), .groups = "drop") %>%
  complete(nesting(medie, valgdato, parti), emne = CAP_EMNER, fill = list(a = 0, raa = 0L))
B <- medieemner %>% mutate(medie = as.character(medie), valgdato = as.Date(sapply(maaned, function(m) max(valg$valgdato[valg$valgdato <= m])))) %>%
  group_by(medie, valgdato, emne) %>% summarise(a = mean(p_medie), raa = sum(n), .groups = "drop")
Bp <- B %>% inner_join(baggrund %>% filter(mandater > 0) %>% distinct(valgdato, parti), by = "valgdato", relationship = "many-to-many")
rho <- function(d) d %>% mutate(medie = as.character(medie), valgaar = as.integer(format(valgdato, "%Y"))) %>% inner_join(progv, by = c("valgaar", "parti", "emne")) %>%
  group_by(medie, valgdato, parti) %>% summarise(emner = n(), overskrifter = sum(raa), rho = cor(a, p_prog, method = "spearman"), p = suppressWarnings(cor.test(a, p_prog, method = "spearman", exact = FALSE)$p.value), .groups = "drop") %>%
  filter(valgdato > as.Date("2002-01-01")) %>% mutate(periode = per(valgdato), medie = unname(MEDIENAVN[medie]), blok = case_when(parti %in% VENSTRE ~ "Rød", parti %in% HOEJRE ~ "Blå"))
rA <- rho(A); rB <- rho(Bp); stopifnot(all(rA$emner == 21), all(rB$emner == 21), !anyNA(rA$rho), !anyNA(rB$rho))
stj <- function(r, p) paste0(trimws(format(round(r, 2), nsmall = 2, decimal.mark = ",")), ifelse(p < .05, "**", ifelse(p < .10, "*", "")))
bred <- function(d, vis) d %>% mutate(medie = factor(medie, medn), parti = factor(parti, PARTI), Værdi = vis) %>% arrange(periode, medie) %>% select(parti, periode, medie, Værdi) %>%
  pivot_wider(names_from = c(periode, medie), values_from = Værdi, names_sep = " ") %>% arrange(parti) %>% mutate(Parti = as.character(parti), .before = 1) %>% select(-parti)
blokt <- function(d) d %>% group_by(medie, blok) %>% summarise(v = mean(rho), .groups = "drop") %>% pivot_wider(names_from = blok, values_from = v) %>% transmute(Medie = factor(medie, medn), `Rød blok` = Rød, `Blå blok` = Blå, `Rød - blå` = Rød - Blå) %>% arrange(Medie)
blokp <- function(d) d %>% group_by(medie, periode, blok) %>% summarise(v = mean(rho), .groups = "drop") %>% pivot_wider(names_from = blok, values_from = v) %>% transmute(Periode = periode, Medie = factor(medie, medn), `Rød blok` = Rød, `Blå blok` = Blå, `Rød - blå` = Rød - Blå) %>% arrange(Periode, Medie)
opg <- function(d) d %>% group_by(Medie = factor(medie, medn)) %>% summarise(Korrelationer = n(), Positive = sum(rho > 0), `p < 0,05` = sum(p < .05), `Gns. rho` = mean(rho), `Færrest overskrifter` = min(overskrifter))
# Samme test med emneoverlap (Sigelman og Buell) på præcis samme parti-perioder: fortæller de to mål det samme?
eoP <- function(d) d %>% mutate(medie = as.character(medie), valgaar = as.integer(format(valgdato, "%Y"))) %>% inner_join(progv, by = c("valgaar", "parti", "emne")) %>% group_by(medie, valgdato, parti) %>% summarise(eo = 1 - sum(abs(a / sum(a) - p_prog)) / 2, .groups = "drop") %>% mutate(medie = unname(MEDIENAVN[medie]))
saml <- rB %>% left_join(eoP(Bp), by = c("medie", "valgdato", "parti"))
eoblok <- saml %>% mutate(rho = eo) %>% blokt()
medkor <- rA %>% select(medie, periode, parti, rho) %>% pivot_wider(names_from = medie, values_from = rho)
r_medier <- cor(medkor[medn], use = "complete.obs")

library(openxlsx); wb <- createWorkbook(); modifyBaseFont(wb, fontName = "Times New Roman", fontSize = 11); h <- createStyle(textDecoration = "bold", border = "bottom", wrapText = TRUE)
r3 <- function(d) mutate(d, across(where(is.numeric), ~round(.x, 3)))
ark <- function(s, note, ...) { addWorksheet(wb, s); writeData(wb, s, note); r <- 3; for (d in list(...)) { writeData(wb, s, r3(as.data.frame(d)), startRow = r, headerStyle = h); r <- r + nrow(d) + 3 }; setColWidths(wb, s, 1:30, 14) }
ark("Tabel 1 synlighed", "Partiets andel af omtalerne divideret med dets andel af mandaterne. 1 = proportionelt. Hver måned vejer lige meget.", bred(tab1, round(tab1$v, 2)))
ark("Tabel 2A partiets overskrifter", "Spearmans rho: emner i overskrifter, hvor partiet omtales, og i partiets seneste valgprogram (21 CAP-emner). ** p < 0,05; * p < 0,10.", bred(rA, stj(rA$rho, rA$p)), opg(rA), blokt(rA), blokp(rA))
ark("Tabel 2B alle overskrifter", "Spearmans rho: emner i alle mediets politiske overskrifter og i partiets seneste valgprogram (21 CAP-emner). ** p < 0,05; * p < 0,10.", bred(rB, stj(rB$rho, rB$p)), opg(rB), blokt(rB), blokp(rB))
ark("Sammenligning", "Emneoverlap (Sigelman og Buell) på samme parti-perioder som tabel 2B, og mediernes indbyrdes korrelation i tabel 2A.", eoblok, data.frame(Medie = medn, r_medier, check.names = FALSE))
ark("Grundtal", "Alle korrelationer.", bind_rows(mutate(rA, tabel = "2A"), mutate(rB, tabel = "2B")) %>% select(tabel, medie, periode, parti, blok, overskrifter, rho, p))
saveWorkbook(wb, "grafer_analyse2/Robusthed_spearman.xlsx", overwrite = TRUE)
options(width = 260); for (x in list(bred(tab1, round(tab1$v, 2)), bred(rA, stj(rA$rho, rA$p)), opg(rA), blokt(rA), blokp(rA), bred(rB, stj(rB$rho, rB$p)), opg(rB), blokt(rB), blokp(rB), eoblok, r_medier)) { print(as.data.frame(x) %>% r3()); cat("\n") }
cat("korrelation rho (2B) og emneoverlap:", cor(saml$rho, saml$eo), "\n")
