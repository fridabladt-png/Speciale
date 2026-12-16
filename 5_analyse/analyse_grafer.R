# ============================================================
# GRAFER TIL ANALYSE I (DR) OG ANALYSE II (DR, TV 2, JP): H1-H4
# ============================================================
# Data: Claude Haikus kodning 2-4 (haiku/kodning2_4_haiku.rds) koblet med datoer (bert/kodning1_bert.rds).
# Baggrundsvariable (jf. tabel "Forklarings-/baggrundsvariable" i specialet):
#   Partistørrelse: andel af de 175 mandater ved seneste folketingsvalg før datoen (Danmarks Statistik)
#   Regeringsstatus: regeringsparti på datoen (ordbog/kilder_ministre/Regeringer.csv), støttepartier = 0
#   Ideologi: CHES lrgen-gennemsnit (Rovny m.fl. 2025), fast i perioden
# Analyseenhed i modellerne: parti x måned x medie. Kun aktører kodet med et konkret parti
# (RB, BB og Andre indgår ikke). Synlighedsandel = partiets andel af alle partiomtaler i mediet.
# Nettofavorabilitet (NF) = (favorable - ufavorable) / alle omtaler.
# Emneoverlap (H3a-c, H4c): Sigelman og Buells (2004) overlapmål mellem mediets emnefordeling pr. måned og partiets
#   emnefordeling i valgprogrammet ved seneste valg (CAP, Green-Pedersen 2019; cap_data/). Programmerne går kun til
#   valget i 2015, så emneoverlap kan kun beregnes til juni 2019.
#
# Køres fra R-mappen: Rscript analyse_grafer.R
# Resultat: grafer_analyse/*.png og grafer_analyse/modeller.csv
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(ggplot2) })
dir.create("grafer_analyse", showWarnings = FALSE)
MEDIER <- c("DR", "TV2", "JP")
MEDIENAVN <- c(DR = "DR", TV2 = "TV 2", JP = "Jyllands-Posten")
VENSTRE <- c("EL", "ALT", "SF", "S", "RV")             # rød blok
HOEJRE  <- c("V", "K", "DF", "LA", "NB", "DD", "KD")    # blå blok (M placeres i midten og indgår ikke i bloksammenligninger)

# ---------- Baggrundsdata ----------
ches <- tibble(parti = c("EL", "ALT", "SF", "S", "RV", "KD", "M", "V", "K", "DD", "DF", "LA", "NB"),
               ideologi = c(1.09, 2.25, 2.62, 4.12, 5.12, 5.4, 5.55, 6.98, 7.12, 7.55, 7.69, 7.98, 8.91))
valg <- tribble(~valgdato, ~parti, ~mandater,
  "2001-11-20", c("V","S","DF","K","SF","RV","EL","KD"), c(56,52,22,16,12,9,4,4),
  "2005-02-08", c("V","S","DF","K","RV","SF","EL"),       c(52,47,24,18,17,11,6),
  "2007-11-13", c("V","S","DF","SF","K","RV","LA","EL"),  c(46,45,25,23,18,9,5,4),
  "2011-09-15", c("V","S","DF","RV","SF","EL","LA","K"),  c(47,44,22,17,16,12,9,8),
  "2015-06-18", c("S","DF","V","EL","LA","ALT","RV","SF","K"), c(47,37,34,14,13,9,8,7,6),
  "2019-06-05", c("S","V","DF","RV","SF","EL","K","ALT","NB","LA"), c(48,43,16,16,14,13,12,5,4,4),
  "2022-11-01", c("S","V","M","SF","DD","LA","K","EL","RV","NB","ALT","DF"), c(50,23,16,15,14,14,10,9,7,6,6,5)) %>%
  unnest(c(parti, mandater)) %>% mutate(valgdato = as.Date(valgdato))
stopifnot(all(count(valg, valgdato, wt = mandater)$n == 175))
reg <- read.csv("ordbog/kilder_ministre/Regeringer.csv", check.names = FALSE) %>%
  transmute(fra = as.Date(Fra), til = as.Date(Til), partier = strsplit(Regeringspartier, ", "))

maaneder <- seq(as.Date("2005-01-15"), as.Date("2025-12-15"), by = "month")
baggrund <- expand_grid(maaned = maaneder, parti = ches$parti) %>%
  mutate(valgdato = sapply(maaned, function(m) max(valg$valgdato[valg$valgdato <= m])) %>% as.Date(),
         regering = mapply(function(m, p) as.integer(p %in% unlist(reg$partier[reg$fra <= m & reg$til > m])), maaned, parti)) %>%
  left_join(valg, by = c("valgdato", "parti")) %>%
  mutate(mandater = coalesce(mandater, 0), mandatandel = 100 * mandater / 175) %>% left_join(ches, by = "parti")

# ---------- Kodede overskrifter ----------
# Efterkorrigeret kodning: partiskift rettet og "Andre" delt i AB (andre blå) og AR (andre røde)
# (ordbog/partiskift/rettelse_partiskift_andre.R). AB og AR indgår kun i bloksammenligningerne over tid.
k <- readRDS("haiku/kodning2_4_haiku_rettet.rds")
datoer <- readRDS("bert/kodning1_bert.rds") %>% transmute(medie, article_id = as.character(article_id), date = as.Date(date)) %>%
  distinct(medie, article_id, .keep_all = TRUE)
akt <- k$aktoerer %>% filter(medie %in% MEDIER, parti %in% ches$parti) %>%
  left_join(datoer, by = c("medie", "article_id")) %>%
  mutate(maaned = as.Date(format(date, "%Y-%m-15")))
stopifnot(!anyNA(akt$date))

# VÆGTNING: hver måned vejer lige meget. Antallet af overskrifter svinger meget over tid og mellem medier, så uden vægtning ville år med mange
# overskrifter (i DR især 2012-2014, rød regering) bestemme resultaterne. Hver omtale får vægten (gennemsnitligt antal omtaler pr. måned i mediet) /
# (antal omtaler i måneden). n, fav og ufav er vægtede tal og bruges til alle andele; n_raa er det faktiske antal omtaler og bruges til
# minimumsgrænser og til "Omtaler" i tabellerne. Omtaler = partier samt RB/BB og andre røde/blå (ikke "Andre").
maanedsvaegt <- k$aktoerer %>% filter(medie %in% MEDIER, parti %in% c(ches$parti, "AB", "AR", "RB", "BB")) %>% left_join(datoer, by = c("medie", "article_id")) %>%
  mutate(maaned = as.Date(format(date, "%Y-%m-15"))) %>% count(medie, maaned, name = "n_md") %>% group_by(medie) %>% mutate(vgt = mean(n_md) / n_md) %>% ungroup()
stopifnot(all(count(maanedsvaegt, medie)$n == length(maaneder)))   # ingen måneder uden omtaler

panel <- akt %>% group_by(medie, maaned, parti) %>%
  summarise(n_raa = n(), fav = sum(tone == 1), ufav = sum(tone == 2), .groups = "drop") %>%
  complete(medie, maaned = maaneder, parti = ches$parti, fill = list(n_raa = 0L, fav = 0L, ufav = 0L)) %>%
  left_join(maanedsvaegt %>% select(medie, maaned, vgt), by = c("medie", "maaned")) %>% mutate(n = n_raa * vgt, fav = fav * vgt, ufav = ufav * vgt) %>%
  group_by(medie, maaned) %>% mutate(synlighed = 100 * n / sum(n)) %>% ungroup() %>%
  left_join(baggrund, by = c("maaned", "parti")) %>%
  mutate(aar = as.integer(format(maaned, "%Y")), nf = ifelse(n > 0, (fav - ufav) / n, NA),
         blok = case_when(parti %in% VENSTRE ~ "Venstreorienterede", parti %in% HOEJRE ~ "Højreorienterede", TRUE ~ "Midten"),
         medie = factor(medie, MEDIER))
saveRDS(panel, "grafer_analyse/panel_parti_maaned.rds")

# ---------- Fælles stil ----------
tema <- theme_minimal(base_family = "Times", base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_line(colour = "#e4e4e0", linewidth = 0.3),
        panel.grid.major.x = element_blank(), axis.text = element_text(colour = "#333333"),
        legend.position = "top", legend.title = element_blank(), plot.caption.position = "plot", plot.caption = element_text(hjust = 0, size = 8.5, colour = "#555555"),
        strip.text = element_text(face = "bold"))
# gem() gemmer to versioner: med noten i billedet (grafer_analyse/) og uden note (grafer_analyse/uden_note/).
# Noteteksten gemmes i GRAF_INFO, så den kan sættes ind som redigerbar tekst under billedet i Excel/Word.
GRAF_INFO <- list()
note_vgt <- "Omtalerne er vægtet, så hver måned vejer lige meget."
VAEGTET <- "^(H1|H2|H4a|H4b|Bilag_tone|Bilag_bootstrap_H1c|Bilag_bootstrap_H2b)"   # grafer, hvor omtaler tælles (emneoverlap er allerede gennemsnit af måneder)
dir.create("grafer_analyse/uden_note", showWarnings = FALSE)
gem <- function(navn, p, b = 16, h = 10) {
  note <- if (is.null(p$labels$caption)) "" else gsub(" +", " ", gsub("\n", " ", p$labels$caption))
  if (grepl(VAEGTET, navn) && !grepl(note_vgt, note, fixed = TRUE)) note <- sub("Kilde:", paste(note_vgt, "Kilde:"), note, fixed = TRUE)
  linjer <- if (nzchar(note)) strwrap(note, 118) else character(0)
  if (length(linjer)) p$labels$caption <- paste(linjer, collapse = "\n")
  ggsave(file.path("grafer_analyse", navn), p, width = b, height = h, units = "cm", dpi = 300, bg = "white")
  h2 <- h - 0.42 * length(linjer)
  ggsave(file.path("grafer_analyse/uden_note", navn), p + labs(caption = NULL), width = b, height = h2, units = "cm", dpi = 300, bg = "white")
  GRAF_INFO[[navn]] <<- list(note = trimws(note), b = b, h = h2)
}
FARVE_BLOK <- c("Venstreorienterede" = "#3f3f3d", "Midten" = "#b5b5ae", "Højreorienterede" = "#9a9a94")
FARVE_MEDIE <- c(DR = "#1f1f1e", TV2 = "#7a7a75", JP = "#b5b5ae"); FORM_MEDIE <- c(DR = 16, TV2 = 17, JP = 15)
partiorden <- ches$parti[order(ches$ideologi)]
# Rækkefølge efter blok (rød, M, blå) og CHES inden for blok; bruges i figurer med skillelinjer mellem blokkene
blokorden <- c(intersect(partiorden, VENSTRE), "M", intersect(partiorden, HOEJRE))
skillelinjer <- function(lv) { m <- which(lv == "M"); if (length(m)) c(m - 0.5, m + 0.5) else numeric(0) }
kilde <- "Kilde: Egen kodning af overskrifter med Claude Haiku. Mandater: Danmarks Statistik. Ideologi: CHES (Rovny m.fl. 2025)."
dr <- panel %>% filter(medie == "DR")

# Synlighedsratio: synlighedsandel / mandatandel (1 = synlighed proportionel med størrelse)
ratio <- function(x) x %>% summarise(synlighed = 100 * sum(n) / sum(n_total), mandatandel = mean(mandatandel), n = sum(n_raa), .groups = "drop") %>%
  mutate(ratio = synlighed / mandatandel)

# Bootstrap over måneder: trækker måneder med tilbagelægning (alle partier i en måned følger med) og beregner målet igen.
# Viser, hvor robust et resultat er over for variation mellem måneder (superpopulationstankegang) - ikke en signifikanstest.
# f() får data med kolonnen mid (måned-kopi) og skal returnere en tibble med nøglekolonner og kolonnen v.
BOOT_B <- 1000
boot_maaned <- function(d, f, noegler, B = BOOT_B, seed = 2026) {
  set.seed(seed); lst <- split(d, d$maaned); nv <- names(lst)
  res <- lapply(seq_len(B), function(b) {
    s <- sample(nv, length(nv), replace = TRUE)
    f(bind_rows(lapply(seq_along(s), function(i) { x <- lst[[s[i]]]; x$mid <- i; x })))
  })
  bind_rows(res) %>% group_by(across(all_of(noegler))) %>% summarise(lo = quantile(v, 0.025, na.rm = TRUE), hi = quantile(v, 0.975, na.rm = TRUE), .groups = "drop")
}
note_boot <- "Lodrette streger = 95%-interval fra bootstrap over måneder (1.000 gentagelser), der viser, hvor robust resultatet er over for variation mellem måneder."
# Fjerner intervallerne fra en graf (til hovedanalysen); versionen med intervaller gemmes til bilag 9
uden_ci <- function(p, yvar) {
  p$layers <- Filter(function(l) !inherits(l$geom, "GeomErrorbar"), p$layers)
  for (i in seq_along(p$layers)) if (inherits(p$layers[[i]]$geom, c("GeomText", "GeomLabel"))) p$layers[[i]]$mapping$y <- rlang::quo(!!rlang::sym(yvar))
  p$labels$caption <- gsub("  +", " ", gsub(note_boot, "", p$labels$caption, fixed = TRUE)); p
}
dr_tot <- dr %>% group_by(maaned) %>% mutate(n_total = sum(n)) %>% ungroup() %>% filter(mandater > 0)
# Blokomtaler, der ikke er et enkelt parti med mandater: RB/BB (omtale af blokken som helhed, fx "oppositionen" eller
# "rød blok") og AR/AB (andre røde/blå). De indgår i bloksammenligningerne, men ikke i analyserne af de enkelte partier.
# Regeringsstatus: RB = regering, når statsministeren er fra S; BB = regering, når statsministeren er fra V; AR/AB = uden for regering.
pm_s <- setNames(sapply(maaneder, function(m) "S" %in% unlist(reg$partier[reg$fra <= m & reg$til > m])), as.character(maaneder))
ekstra_blok <- k$aktoerer %>% filter(medie %in% MEDIER, parti %in% c("AB", "AR", "RB", "BB")) %>% left_join(datoer, by = c("medie", "article_id")) %>%
  mutate(maaned = as.Date(format(date, "%Y-%m-15")), aar = as.integer(format(date, "%Y")),
         blok = ifelse(parti %in% c("AR", "RB"), "Venstreorienterede", "Højreorienterede"),
         regering = case_when(parti == "RB" ~ as.integer(pm_s[as.character(maaned)]), parti == "BB" ~ as.integer(!pm_s[as.character(maaned)]), TRUE ~ 0L)) %>%
  filter(maaned %in% maaneder) %>% group_by(medie, maaned, aar, blok, regering) %>%
  summarise(n_raa = n(), fav = sum(tone == 1), ufav = sum(tone == 2), .groups = "drop") %>%
  left_join(maanedsvaegt %>% select(medie, maaned, vgt), by = c("medie", "maaned")) %>% mutate(n = n_raa * vgt, fav = fav * vgt, ufav = ufav * vgt, medie = factor(medie, MEDIER))
ekstra_dr <- ekstra_blok %>% filter(medie == "DR")

# Stribet baggrund i grafer over tid: SVM-regeringen (15. december 2022 og frem), som hverken er en rent rød eller blå regering
svm_striber <- function(retning = Sys.getenv("STRIBER", "skraa"), bredde = 1, farve = "#e2e2de") {   # bredde i mm, så striberne er ens i alle grafer
  y <- seq(-100, 250, by = 2 * bredde)
  h <- if (retning == "skraa") 100 else 0                                         # skrå: 45 grader over 100 mm
  b <- if (retning == "skraa") bredde * sqrt(2) else bredde
  if (retning == "skraa") y <- seq(-150, 250, by = 2 * b)
  g <- grid::polygonGrob(x = grid::unit(rep(c(0, 100, 100, 0), length(y)), "mm"), y = grid::unit(as.vector(rbind(y, y + h, y + h + b, y + b)), "mm"),
                         id.lengths = rep(4, length(y)), gp = grid::gpar(fill = farve, col = NA), vp = grid::viewport(clip = "on"))
  g <- grid::gTree(children = grid::gList(g))                                      # annotation_custom overskriver grobens eget viewport, så den pakkes ind
  fra <- 2022 + 348 / 365
  list(annotate("rect", xmin = fra, xmax = 2026, ymin = -Inf, ymax = Inf, fill = NA), annotation_custom(g, xmin = fra, xmax = 2026, ymin = -Inf, ymax = Inf))
}

# ============ H1a: synlighed og mandater (DR) ============
h1a <- dr_tot %>% group_by(parti, valgdato, regering) %>% ratio() %>% filter(n >= 20)
p <- ggplot(h1a, aes(mandatandel, synlighed)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "#8a8a84", linewidth = 0.4) +
  geom_smooth(method = "lm", se = FALSE, colour = "#1f1f1e", linewidth = 0.6, formula = y ~ x) +
  geom_point(aes(shape = factor(regering)), size = 2, colour = "#1f1f1e", fill = "white", stroke = 0.6) +
  geom_text(aes(label = parti), size = 2.6, family = "Times", nudge_x = 0.9, colour = "#444444", check_overlap = TRUE) +
  scale_shape_manual(values = c("0" = 21, "1" = 16), labels = c("0" = "Uden for regering", "1" = "Regering")) +
  labs(x = "Andel af mandater i Folketinget (%)", y = "Andel af partiomtaler i DR (%)",
       caption = paste("Note: Hvert punkt er et parti i en valgperiode (opdelt efter regeringsstatus). Stiplet linje = synlighed\nproportionel med mandater. Fuldt optrukket linje = lineær sammenhæng.", kilde)) + tema
gem("H1a_synlighed_mandater_valgperioder_DR.png", p)   # detaljeret version til bilag

# H1a, enkel version: andel af mandater og andel af omtaler pr. parti over hele perioden (søjler)
h1a_s <- dr %>% group_by(maaned) %>% mutate(n_total = sum(n)) %>% group_by(parti) %>%
  summarise(`Andel af omtaler i DR` = 100 * sum(n) / sum(n_total), `Andel af mandater` = mean(mandatandel), Omtaler = sum(n_raa), .groups = "drop") %>%
  arrange(desc(`Andel af mandater`)) %>% mutate(parti = factor(parti, parti))
p <- ggplot(h1a_s %>% pivot_longer(c(`Andel af mandater`, `Andel af omtaler i DR`), names_to = "mål", values_to = "andel") %>%
              mutate(mål = factor(mål, c("Andel af mandater", "Andel af omtaler i DR"))), aes(parti, andel, fill = mål)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  scale_fill_manual(values = c("Andel af mandater" = "#b5b5ae", "Andel af omtaler i DR" = "#1f1f1e")) +
  labs(x = "Partier ordnet efter gennemsnitlig mandatandel", y = "Procent",
       caption = paste("Note: Gennemsnit over hele perioden (januar 2005 til december 2025). Andel af mandater er gennemsnittet af partiets andel af de 175 mandater i alle måneder (0 i måneder uden for Folketinget). Andel af omtaler er partiets andel af alle partiomtaler i DR's politiske overskrifter.", kilde)) + tema
gem("H1a_synlighed_mandater_soejler_DR.png", p)

# H1a, hovedgraf: ét punkt pr. parti (samme tal som søjlerne)
p <- ggplot(h1a_s, aes(`Andel af mandater`, `Andel af omtaler i DR`)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "#8a8a84", linewidth = 0.4) +
  geom_point(size = 2.2, colour = "#1f1f1e") +
  ggrepel::geom_text_repel(aes(label = parti), family = "Times", size = 3.2, colour = "#333333", min.segment.length = 0.2,
                           segment.colour = "#b5b5ae", seed = 1, box.padding = 0.5, point.padding = 0.3, force = 2) +
  scale_x_continuous(limits = c(0, 31), expand = expansion(mult = c(0.01, 0.02))) +
  scale_y_continuous(limits = c(0, 31), expand = expansion(mult = c(0.01, 0.02))) + coord_equal() +
  labs(x = "Gennemsnitlig andel af mandater (%)", y = "Andel af partiomtaler i DR (%)",
       caption = paste("Note: Ét punkt pr. parti, gennemsnit over hele perioden (januar 2005 til december 2025). Stiplet linje = synlighed proportionel med mandater; partier over linjen er mere synlige end deres størrelse. Andel af mandater er gennemsnittet af partiets andel af de 175 mandater i alle måneder (0 i måneder uden for Folketinget).", kilde)) + tema
gem("H1a_synlighed_mandater_DR.png", p, b = 16, h = 16)

# Dækningsgrad: andel af omtaler / andel af mandater mod partistørrelse (ét punkt pr. parti; KD udeladt, da KD næsten ikke har haft mandater)
h1a_d <- h1a_s %>% filter(`Andel af mandater` >= 0.5) %>% mutate(Daekningsgrad = `Andel af omtaler i DR` / `Andel af mandater`)
p <- ggplot(h1a_d, aes(`Andel af mandater`, Daekningsgrad)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "#8a8a84", linewidth = 0.4) +
  geom_smooth(method = "lm", se = FALSE, colour = "#b5b5ae", linewidth = 0.6, formula = y ~ x) +
  geom_point(size = 2.2, colour = "#1f1f1e") +
  ggrepel::geom_text_repel(aes(label = parti), family = "Times", size = 3.2, colour = "#333333", min.segment.length = 0.2,
                           segment.colour = "#b5b5ae", seed = 1, box.padding = 0.5, point.padding = 0.3, force = 2) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.05))) +
  labs(x = "Gennemsnitlig andel af mandater (%)", y = "Dækningsgrad\n(andel af omtaler / andel af mandater)",
       caption = paste("Note: Ét punkt pr. parti, gennemsnit over hele perioden (januar 2005 til december 2025). Dækningsgrad 1 (stiplet linje) = partiet får omtale svarende til sin størrelse; over 1 = mere omtale, under 1 = mindre. Grå linje = lineær sammenhæng. KD indgår ikke, da partiet kun havde mandater i januar 2005.", kilde)) + tema
gem("H1a_daekningsgrad_stoerrelse_DR.png", p)

# H1a pr. valgperiode: ét panel pr. valgperiode, ét punkt pr. parti (fyldt = regeringsparti i flest måneder af perioden)
periodenavn <- c("2005-02-08" = "2005-2007", "2007-11-13" = "2007-2011", "2011-09-15" = "2011-2015",
                 "2015-06-18" = "2015-2019", "2019-06-05" = "2019-2022", "2022-11-01" = "2022-2025")
h1a_p <- dr_tot %>% filter(as.character(valgdato) %in% names(periodenavn)) %>%
  group_by(valgdato, parti) %>%
  summarise(synlighed = 100 * sum(n) / sum(n_total), mandatandel = mean(mandatandel), regering = as.integer(mean(regering) > 0.5), .groups = "drop") %>%
  mutate(periode = factor(periodenavn[as.character(valgdato)], periodenavn), status = ifelse(regering == 1, "Regering", "Uden for regering"))
r_h1a <- h1a_p %>% group_by(periode) %>% summarise(r = cor(mandatandel, synlighed), partier = n(), .groups = "drop") %>% arrange(periode)
h1a_p <- h1a_p %>% left_join(r_h1a %>% transmute(periode, panel = factor(paste0(periode, " (r = ", format(round(r, 2), nsmall = 2, decimal.mark = ",", trim = TRUE), ")"), paste0(periode, " (r = ", format(round(r, 2), nsmall = 2, decimal.mark = ",", trim = TRUE), ")"))), by = "periode")
cat("H1a: korrelation pr. valgperiode\n"); print(as.data.frame(r_h1a))
# Smaa partier taet paa nulpunktet: etiketterne stilles op i to raekker i det tomme felt, ordnet efter partistoerrelse, saa stregerne ikke krydser
h1a_p <- h1a_p %>% mutate(lille = mandatandel < 15 & synlighed < 12)
lab <- h1a_p %>% filter(lille) %>% group_by(panel) %>% arrange(mandatandel, synlighed, .by_group = TRUE) %>%
  mutate(i = row_number(), lx = 1 + (i - 1) * 3.1, ly = ifelse(i %% 2 == 1, 37, 31)) %>% ungroup()
p <- ggplot(h1a_p, aes(mandatandel, synlighed)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "#8a8a84", linewidth = 0.35) +
  geom_segment(data = lab, aes(xend = lx, yend = ly - 1.6), colour = "#b0b0aa", linewidth = 0.25) +
  geom_text(data = lab, aes(lx, ly, label = parti), family = "Times", size = 2.7, colour = "#1f1f1e") +
  ggrepel::geom_text_repel(data = ~ filter(.x, !lille), aes(label = parti), family = "Times", size = 2.7, colour = "#1f1f1e",
                           min.segment.length = 0.3, segment.colour = "#b0b0aa", segment.size = 0.25, seed = 1, box.padding = 0.3, point.padding = 0.2, max.overlaps = Inf) +
  geom_point(aes(shape = status), size = 1.8, colour = "#1f1f1e", fill = "white", stroke = 0.6) +
  scale_shape_manual(values = c(`Uden for regering` = 21, Regering = 16)) + facet_wrap(~panel, ncol = 3) +
  scale_x_continuous(limits = c(-1, 60), breaks = seq(0, 60, 20)) + scale_y_continuous(limits = c(-1, 60), breaks = seq(0, 60, 20)) +
  coord_equal() +
  labs(x = "Andel af mandater ved valget (%)", y = "Andel af partiomtaler i DR (%)", shape = NULL,
       caption = paste("Note: Ét panel pr. valgperiode og ét punkt pr. parti. Små partier har deres navn i rækken øverst med en streg til punktet. Fyldt punkt = partiet sad i regering i hovedparten af valgperioden. Stiplet linje = synlighed proportionel med mandater; partier over linjen er mere synlige end deres størrelse. r = Pearsons korrelation mellem andel af mandater og andel af partiomtaler i valgperioden. Partier uden mandater ved valget indgår ikke.", kilde)) +
  tema + theme(panel.spacing = unit(1, "lines"), panel.grid.major.x = element_line(colour = "#efefea", linewidth = 0.3))
gem("H1a_synlighed_mandater_paneler_DR.png", p, b = 18, h = 16)

# H1a år for år: korrelation mellem mandatandel og synlighed blandt partier med mandater
h1a_aar <- dr_tot %>% group_by(aar, parti) %>% summarise(synlighed = 100 * sum(n) / sum(n_total), mandatandel = mean(mandatandel), .groups = "drop") %>%
  group_by(aar) %>% summarise(korrelation = cor(mandatandel, synlighed), partier = n(), .groups = "drop")
p <- ggplot(h1a_aar, aes(aar, korrelation)) +
  geom_line(linewidth = 0.6, colour = "#1f1f1e") + geom_point(size = 1.8, colour = "#1f1f1e") +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25)) + scale_x_continuous(breaks = seq(2005, 2025, 5)) +
  labs(x = NULL, y = "Korrelation mellem mandatandel\nog andel af omtaler i DR",
       caption = paste("Note: Pearsons korrelation for hvert år mellem partiernes gennemsnitlige mandatandel og deres andel af partiomtaler i DR. Kun partier med mandater. 1 = synligheden følger partistørrelsen fuldstændigt.", kilde)) + tema
gem("H1a_korrelation_over_tid_DR.png", p, h = 8)

# ============ H1b: synlighed i og uden for regering (DR) ============
h1b <- dr_tot %>% group_by(parti, regering) %>% ratio()
begge <- h1b %>% count(parti) %>% filter(n == 2) %>% pull(parti)
alle <- dr_tot %>% group_by(regering) %>% ratio() %>% mutate(parti = "Alle partier")
# Partier, der aldrig sad i regering, vises med ét punkt (uden for regering)
h1b_med <- h1b %>% filter(parti %in% begge | (n >= 20 & is.finite(ratio)))
h1b_plot <- bind_rows(h1b_med, alle) %>%
  mutate(parti = factor(parti, rev(c("Alle partier", intersect(partiorden, unique(as.character(h1b_med$parti)))))), status = ifelse(regering == 1, "Regering", "Uden for regering"))
cat("H1b\n"); print(as.data.frame(h1b)); print(as.data.frame(h1b_plot))
p <- ggplot(h1b_plot, aes(ratio, parti)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "#8a8a84", linewidth = 0.4) +
  geom_line(aes(group = parti), colour = "#b5b5ae", linewidth = 0.8) +
  geom_point(aes(shape = status), size = 2.4, colour = "#1f1f1e", fill = "white", stroke = 0.7) +
  scale_shape_manual(values = c(`Uden for regering` = 21, Regering = 16)) +
  labs(x = "Synlighed i forhold til mandattal (andel af omtaler / andel af mandater)", y = NULL,
       caption = paste("Note: Partier med to punkter har været både i og uden for regering i perioden. Partier med ét punkt har ikke siddet i regering. Alle partier = alle partier samlet. Uden for regering omfatter både oppositions- og støttepartier. M var kun uden for regering fra stiftelsen i 2021 til december 2022 og fik først mandater i november 2022, så tallene for M uden for regering bygger på få omtaler. 1 = synlighed proportionel med mandater.\n", kilde)) + tema +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#e4e4e0", linewidth = 0.3))
gem("H1b_synlighed_regering_DR.png", p, h = 11)

# ============ H1c: synlighed og ideologi (DR, kun uden for regering) ============
h1c <- dr_tot %>% filter(regering == 0) %>% group_by(parti, ideologi, blok) %>% ratio() %>% filter(n >= 20) %>%
  mutate(parti = factor(parti, blokorden))
p <- ggplot(h1c, aes(parti, ratio, fill = blok)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "#8a8a84", linewidth = 0.4) +
  geom_col(width = 0.65) + scale_fill_manual(values = FARVE_BLOK, breaks = names(FARVE_BLOK)) +
  labs(x = "Partier ordnet efter blok og fra venstre mod højre (CHES)", y = "Synlighed i forhold til mandattal",
       caption = paste("Note: Kun måneder, hvor partiet er uden for regering (opposition eller støtteparti), så regeringsbonussen ikke påvirker sammenligningen. M var kun uden for regering fra stiftelsen i 2021 til december 2022 og fik først mandater i november 2022, så tallene for M uden for regering bygger på få omtaler.\n1 = synlighed proportionel med mandater.", kilde)) + tema
gem("H1c_synlighed_ideologi_DR.png", p)

# H1c med alle data: rød og blå sammenlignes inden for samme status (regering for sig, uden for regering for sig)
h1c_p <- dr_tot %>% group_by(parti, ideologi, blok, regering) %>% ratio() %>% filter(n >= 20) %>%
  mutate(parti = factor(parti, blokorden), status = factor(ifelse(regering == 1, "Regering", "Uden for regering"), c("Regering", "Uden for regering")))
p <- ggplot(h1c_p, aes(parti, ratio, fill = blok)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "#8a8a84", linewidth = 0.4) +
  geom_col(width = 0.65) + facet_wrap(~status, ncol = 1) + scale_fill_manual(values = FARVE_BLOK, breaks = names(FARVE_BLOK)) +
  labs(x = "Partier ordnet efter blok og fra venstre mod højre (CHES)", y = "Synlighed i forhold til mandattal",
       caption = "Note: Partierne er opdelt efter, om de sad i regering eller uden for regering (opposition eller støtteparti) i måneden. M var kun uden for regering fra stiftelsen i 2021 til december 2022 og fik først mandater i november 2022, så tallene for M uden for regering bygger på få omtaler. Kun partier med mindst 20 omtaler i den pågældende status.\n1 = synlighed proportionel med mandater. Kilde: Egen kodning af overskrifter med Claude Haiku. Mandater: Danmarks Statistik. Ideologi: CHES (Rovny m.fl. 2025).") +
  tema + theme(strip.text = element_text(face = "bold", size = 11))
gem("H1c_synlighed_ideologi_status_partier_DR.png", p, h = 14)

# Alle partier med to punkter (regering og uden for regering), ordnet fra venstre (øverst) mod højre; rød/blå markeret med tekst
h1c_d <- h1c_p %>% mutate(parti = factor(parti, rev(blokorden)))
p <- ggplot(h1c_d, aes(ratio, parti)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "#8a8a84", linewidth = 0.4) +
  geom_line(aes(group = parti), colour = "#b5b5ae", linewidth = 0.8) +
  geom_point(aes(shape = status), size = 2.4, colour = "#1f1f1e", fill = "white", stroke = 0.7) +
  scale_shape_manual(values = c(`Uden for regering` = 21, Regering = 16)) +
  geom_hline(yintercept = skillelinjer(levels(droplevels(h1c_d$parti))), colour = "#d0d0ca", linewidth = 0.4) +
  labs(x = "Synlighed i forhold til mandattal (andel af omtaler / andel af mandater)", y = "Partier fra venstre (øverst) mod højre",
       caption = "Note: Ét punkt for de måneder, partiet sad i regering, og ét for de måneder, det var uden for regering (opposition eller støtteparti). M var kun uden for regering fra stiftelsen i 2021 til december 2022 og fik først mandater i november 2022, så tallene for M uden for regering bygger på få omtaler. Kun med mindst 20 omtaler i den pågældende status. Partierne er ordnet efter blok og fra venstre mod højre inden for blokken (CHES). Vandrette linjer adskiller venstreorienterede, M og højreorienterede.\n1 = synlighed proportionel med mandater. Kilde: Egen kodning af overskrifter med Claude Haiku. Mandater: Danmarks Statistik. Ideologi: CHES (Rovny m.fl. 2025).") + tema +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#e4e4e0", linewidth = 0.3))
gem("H1c_synlighed_ideologi_status_punkter_DR.png", p, h = 11)

# Blokniveau: blokkens samlede andel af omtaler / samlede andel af mandater, pr. status (M indgår ikke)
tot_alle <- bind_rows(dr %>% select(maaned, n), ekstra_dr %>% select(maaned, n)) %>% group_by(maaned) %>% summarise(n_total = sum(n))
h1c_b <- bind_rows(dr_tot %>% filter(blok != "Midten") %>% select(maaned, blok, regering, n, n_raa, mandatandel),
                   ekstra_dr %>% transmute(maaned, blok, regering, n, n_raa, mandatandel = 0)) %>%
  group_by(maaned, blok, regering) %>% summarise(n = sum(n), n_raa = sum(n_raa), mandatandel = sum(mandatandel), .groups = "drop") %>%
  left_join(tot_alle, by = "maaned") %>% group_by(blok, regering) %>% ratio() %>%
  mutate(status = ifelse(regering == 1, "Regering", "Uden for regering"))
# Samlet (uanset regeringsstatus): først pr. blok og måned, så andelen af omtaler ikke tælles dobbelt
h1c_samlet <- bind_rows(dr_tot %>% filter(blok != "Midten") %>% select(maaned, blok, n, n_raa, mandatandel), ekstra_dr %>% transmute(maaned, blok, n, n_raa, mandatandel = 0)) %>%
  group_by(maaned, blok) %>% summarise(n = sum(n), n_raa = sum(n_raa), mandatandel = sum(mandatandel), .groups = "drop") %>%
  left_join(tot_alle, by = "maaned") %>% group_by(blok) %>% ratio() %>% mutate(status = "Samlet")
h1c_b <- bind_rows(h1c_samlet, h1c_b) %>%
  mutate(status = factor(status, c("Samlet", "Regering", "Uden for regering")), blok = factor(blok, c("Venstreorienterede", "Højreorienterede")))
d_boot <- bind_rows(dr_tot %>% filter(blok != "Midten") %>% select(maaned, blok, regering, n, mandatandel),
                    ekstra_dr %>% transmute(maaned, blok, regering, n, mandatandel = 0)) %>% left_join(tot_alle, by = "maaned")
f_h1c <- function(d) {
  st <- d %>% group_by(mid, blok, regering) %>% summarise(n = sum(n), m = sum(mandatandel), nt = first(n_total), .groups = "drop") %>%
    group_by(blok, regering) %>% summarise(v = (100 * sum(n) / sum(nt)) / mean(m), .groups = "drop") %>% mutate(status = ifelse(regering == 1, "Regering", "Uden for regering"))
  sa <- d %>% group_by(mid, blok) %>% summarise(n = sum(n), m = sum(mandatandel), nt = first(n_total), .groups = "drop") %>%
    group_by(blok) %>% summarise(v = (100 * sum(n) / sum(nt)) / mean(m), .groups = "drop") %>% mutate(status = "Samlet")
  bind_rows(st, sa) %>% select(blok, status, v)
}
h1c_b <- h1c_b %>% left_join(boot_maaned(d_boot, f_h1c, c("blok", "status")) %>% mutate(blok = factor(blok, levels(h1c_b$blok)), status = factor(status, levels(h1c_b$status))), by = c("blok", "status"))
p <- ggplot(h1c_b, aes(status, ratio, fill = blok)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "#8a8a84", linewidth = 0.4) +
  geom_col(width = 0.6, position = position_dodge(width = 0.7)) +
  geom_errorbar(aes(ymin = lo, ymax = hi), position = position_dodge(width = 0.7), width = 0.12, colour = "#555555", linewidth = 0.4) +
  geom_label(aes(y = hi, group = blok, label = format(round(ratio, 2), nsmall = 2, decimal.mark = ",")), position = position_dodge(width = 0.7), vjust = -0.15, family = "Times", size = 3.5, fill = "white", linewidth = 0, label.padding = unit(0.08, "lines"), show.legend = FALSE) +
  scale_fill_manual(values = FARVE_BLOK[c("Venstreorienterede", "Højreorienterede")]) + scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(x = NULL, y = "Synlighed i forhold til mandattal",
       caption = paste0("Note: Blokkens samlede andel af partiomtaler divideret med dens samlede andel af mandater, for hele perioden (samlet) og i de måneder, hvor partierne sad i hhv. og uden for regering. Uden for regering omfatter både oppositions- og støttepartier.\nVenstreorienterede = EL, ALT, SF, S og RV. Højreorienterede = V, K, DF, LA, NB, DD og KD. M indgår ikke.\nOmtaler af blokken som helhed (fx ’oppositionen’) og andre røde/blå partier og løsgængere tælles med i omtalerne, men har ingen mandater. 1 = synlighed proportionel med mandater.\n", note_boot, " Kilde: Egen kodning af overskrifter med Claude Haiku. Mandater: Danmarks Statistik.")) + tema
gem("Bilag_bootstrap_H1c_blokke_DR.png", p, h = 10.5)
gem("H1c_synlighed_blokke_status_DR.png", uden_ci(p, "ratio"), h = 10.5)

# ============ H2: fordeling af tone pr. parti (DR) ============
TONER <- c("1" = "Favorabel", "4" = "Neutral", "3" = "Ambivalent", "2" = "Ufavorabel")
FARVE_TONE <- c(Favorabel = "#1f1f1e", Neutral = "#e4e4e0", Ambivalent = "#b5b5ae", Ufavorabel = "#6f6f6a")
tone_ford <- bind_rows(akt %>% filter(medie == "DR"), akt %>% filter(medie == "DR") %>% mutate(parti = "Alle partier")) %>%
  left_join(maanedsvaegt %>% select(medie, maaned, vgt), by = c("medie", "maaned")) %>% group_by(parti, tone) %>% summarise(n = n(), nv = sum(vgt), .groups = "drop") %>%
  group_by(parti) %>% mutate(andel = 100 * nv / sum(nv), omtaler = sum(n)) %>% ungroup() %>%
  filter(omtaler >= 100) %>%
  mutate(tone = factor(TONER[as.character(tone)], TONER), parti = factor(parti, rev(c("Alle partier", blokorden))))
p <- ggplot(tone_ford, aes(andel, parti, fill = tone)) +
  geom_col(width = 0.7, position = position_stack(reverse = TRUE), colour = "white", linewidth = 0.2) +
  geom_text(aes(label = ifelse(andel >= 5, format(round(andel), decimal.mark = ","), "")), position = position_stack(vjust = 0.5, reverse = TRUE),
            family = "Times", size = 3, colour = ifelse(tone_ford$tone %in% c("Favorabel", "Ufavorabel"), "white", "#1f1f1e")) +
  geom_hline(yintercept = c(length(levels(droplevels(tone_ford$parti))) - 0.5, skillelinjer(levels(droplevels(tone_ford$parti)))), colour = "#8a8a84", linewidth = 0.4) +
  scale_fill_manual(values = FARVE_TONE, breaks = names(FARVE_TONE)) + scale_x_continuous(expand = expansion(mult = c(0, 0.025)), labels = function(x) paste0(x, "%")) +
  labs(x = "Andel af partiets omtaler i DR (%)", y = NULL,
       caption = "Note: Fordelingen af tone i alle omtaler af partiet i DR 2005-2025. Partierne er ordnet efter blok og fra venstre mod højre inden for blokken (CHES).\nVandrette linjer adskiller alle partier, venstreorienterede, M og højreorienterede. Kun partier med mindst 100 omtaler.\nKilde: Egen kodning af overskrifter med Claude Haiku. Ideologi: CHES (Rovny m.fl. 2025).") + tema +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#e4e4e0", linewidth = 0.3))
gem("H2_tonefordeling_partier_DR.png", p, h = 11)

# Bilag: tone (NF) år for år pr. parti med regeringsperioder markeret (grå baggrund)
tone_aar <- dr %>% group_by(parti, aar) %>% summarise(nf = (sum(fav) - sum(ufav)) / sum(n), n = sum(n_raa), .groups = "drop") %>% filter(n >= 20)
alle_aar <- dr %>% group_by(aar) %>% summarise(nf = (sum(fav) - sum(ufav)) / sum(n), .groups = "drop")
tone_partier <- tone_aar %>% count(parti) %>% filter(n >= 3) %>% pull(parti)
reg_perioder <- reg %>% tidyr::unnest(partier) %>% transmute(parti = partier, fra = pmax(fra, as.Date("2005-01-01")), til = pmin(til, as.Date("2025-12-31"))) %>%
  filter(til > fra, parti %in% tone_partier) %>% mutate(fra = as.numeric(format(fra, "%Y")) + as.numeric(format(fra, "%j")) / 365, til = as.numeric(format(til, "%Y")) + as.numeric(format(til, "%j")) / 365)
fac <- function(x) factor(x, intersect(blokorden, tone_partier))
p <- ggplot(tone_aar %>% filter(parti %in% tone_partier) %>% mutate(parti = fac(parti)), aes(aar + 0.5, nf)) +
  geom_rect(data = reg_perioder %>% mutate(parti = fac(parti)), aes(xmin = fra, xmax = til, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = "#e4e4e0") +
  geom_hline(yintercept = 0, colour = "#8a8a84", linewidth = 0.3) +
  geom_line(data = alle_aar %>% tidyr::crossing(parti = fac(tone_partier)), aes(aar + 0.5, nf), linetype = "dashed", colour = "#8a8a84", linewidth = 0.4) +
  geom_line(colour = "#1f1f1e", linewidth = 0.6) + geom_point(colour = "#1f1f1e", size = 1.1) +
  facet_wrap(~parti, ncol = 3) + scale_x_continuous(breaks = c(2005, 2010, 2015, 2020, 2025)) +
  labs(x = NULL, y = "Nettofavorabilitet (-1 til 1)",
       caption = "Note: Partiets nettofavorabilitet i DR år for år. Grå baggrund = partiet sad i regering. Stiplet linje = alle partier samlet. Kun år med mindst 20 omtaler af partiet.\nPartierne er ordnet efter blok og fra venstre mod højre inden for blokken (CHES). NF = (favorable - ufavorable) / alle omtaler. Kilde: Egen kodning af overskrifter med Claude Haiku.") +
  tema + theme(strip.text = element_text(face = "bold", size = 10), panel.spacing = unit(0.8, "lines"))
gem("Bilag_tone_over_tid_partier_DR.png", p, b = 16, h = 20)

# ============ H2a: tone i og uden for regering (DR) ============
nf <- function(x) x %>% summarise(nf = (sum(fav) - sum(ufav)) / sum(n), n = sum(n_raa), .groups = "drop")
h2a <- dr %>% group_by(parti, regering) %>% nf()
alle2 <- dr %>% group_by(regering) %>% nf() %>% mutate(parti = "Alle partier")
# Alle partier vises; partier uden regeringserfaring har kun ét punkt (uden for regering)
h2a_plot <- bind_rows(h2a %>% filter(n >= 20), alle2) %>%
  mutate(parti = factor(parti, rev(c("Alle partier", blokorden))), status = ifelse(regering == 1, "Regering", "Uden for regering"))
p <- ggplot(h2a_plot, aes(nf, parti)) +
  geom_vline(xintercept = 0, colour = "#8a8a84", linewidth = 0.4) +
  geom_line(aes(group = parti), colour = "#b5b5ae", linewidth = 0.8) +
  geom_point(aes(shape = status), size = 2.4, colour = "#1f1f1e", fill = "white", stroke = 0.7) +
  scale_shape_manual(values = c(`Uden for regering` = 21, Regering = 16)) +
  geom_hline(yintercept = length(levels(droplevels(h2a_plot$parti))) - 0.5, colour = "#d0d0ca", linewidth = 0.4) +
  labs(x = "Nettofavorabilitet (-1 til 1)", y = NULL,
       caption = paste("Note: Alle partier med mindst 20 omtaler i den pågældende status. Partier, der ikke har siddet i regering i perioden, har kun ét punkt. Uden for regering omfatter både oppositions- og støttepartier. M var kun uden for regering fra stiftelsen i 2021 til december 2022 og fik først mandater i november 2022, så tallene for M uden for regering bygger på få omtaler. NF = (favorable - ufavorable) / alle omtaler.\n", kilde)) + tema +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#e4e4e0", linewidth = 0.3))
gem("H2a_tone_regering_DR.png", p, h = 11)

# ============ H2b: tone og ideologi (DR, kun uden for regering) ============
h2b <- dr %>% filter(regering == 0) %>% group_by(parti, blok) %>% nf() %>% filter(n >= 20) %>% mutate(parti = factor(parti, blokorden))
p <- ggplot(h2b, aes(parti, nf, fill = blok)) +
  geom_hline(yintercept = 0, colour = "#8a8a84", linewidth = 0.4) +
  geom_col(width = 0.65) + scale_fill_manual(values = FARVE_BLOK, breaks = names(FARVE_BLOK)) +
  labs(x = "Partier ordnet efter blok og fra venstre mod højre (CHES)", y = "Nettofavorabilitet (-1 til 1)",
       caption = paste("Note: Kun måneder, hvor partiet er uden for regering (opposition eller støtteparti). M var kun uden for regering fra stiftelsen i 2021 til december 2022 og fik først mandater i november 2022, så tallene for M uden for regering bygger på få omtaler. NF = (favorable - ufavorable) / alle omtaler.\n", kilde)) + tema
gem("H2b_tone_ideologi_DR.png", p)

# H2b med alle data: tone i og uden for regering, partier fra venstre (øverst) mod højre, og blokke
h2b_p <- dr %>% group_by(parti, blok, regering) %>% nf() %>% filter(n >= 20) %>%
  mutate(parti = factor(parti, rev(blokorden)), status = factor(ifelse(regering == 1, "Regering", "Uden for regering"), c("Regering", "Uden for regering")))
p <- ggplot(h2b_p, aes(nf, parti)) +
  geom_vline(xintercept = 0, colour = "#8a8a84", linewidth = 0.4) +
  geom_line(aes(group = parti), colour = "#b5b5ae", linewidth = 0.8) +
  geom_point(aes(shape = status), size = 2.4, colour = "#1f1f1e", fill = "white", stroke = 0.7) +
  scale_shape_manual(values = c(`Uden for regering` = 21, Regering = 16)) +
  geom_hline(yintercept = skillelinjer(levels(droplevels(h2b_p$parti))), colour = "#d0d0ca", linewidth = 0.4) +
  labs(x = "Nettofavorabilitet (-1 til 1)", y = "Partier fra venstre (øverst) mod højre",
       caption = "Note: Ét punkt for de måneder, partiet sad i regering, og ét for de måneder, det var uden for regering (opposition eller støtteparti). M var kun uden for regering fra stiftelsen i 2021 til december 2022 og fik først mandater i november 2022, så tallene for M uden for regering bygger på få omtaler. Kun med mindst 20 omtaler i den pågældende status.\nPartierne er ordnet efter blok og fra venstre mod højre inden for blokken (CHES). Vandrette linjer adskiller venstreorienterede, M og højreorienterede. NF = (favorable - ufavorable) / alle omtaler. Kilde: Egen kodning af overskrifter med Claude Haiku. Ideologi: CHES (Rovny m.fl. 2025).") + tema +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#e4e4e0", linewidth = 0.3))
gem("H2b_tone_ideologi_status_punkter_DR.png", p, h = 11)

# H2b som søjler opdelt på regering og uden for regering (samme opbygning som H1c)
h2b_s <- h2b_p %>% mutate(parti = factor(as.character(parti), blokorden))
p <- ggplot(h2b_s, aes(parti, nf, fill = blok)) +
  geom_hline(yintercept = 0, colour = "#8a8a84", linewidth = 0.4) +
  geom_col(width = 0.65) + facet_wrap(~status, ncol = 1) + scale_fill_manual(values = FARVE_BLOK, breaks = names(FARVE_BLOK)) +
  scale_x_discrete(drop = FALSE) +
  labs(x = "Partier ordnet efter blok og fra venstre mod højre (CHES)", y = "Nettofavorabilitet (-1 til 1)",
       caption = "Note: Partierne er opdelt efter, om de sad i regering eller uden for regering (opposition eller støtteparti) i måneden. M var kun uden for regering fra stiftelsen i 2021 til december 2022 og fik først mandater i november 2022, så tallene for M uden for regering bygger på få omtaler. Kun partier med mindst 20 omtaler i den pågældende status.\nNF = (favorable - ufavorable) / alle omtaler. Kilde: Egen kodning af overskrifter med Claude Haiku. Ideologi: CHES (Rovny m.fl. 2025).") +
  tema + theme(strip.text = element_text(face = "bold", size = 11))
gem("H2b_tone_ideologi_status_partier_DR.png", p, h = 14)

# H2: alle partier sorteret fra mindst til mest kritisk omtalt (hele perioden, uanset regeringsstatus)
h2_sort <- dr %>% group_by(parti, blok) %>% nf() %>% filter(n >= 100) %>% arrange(desc(nf)) %>% mutate(parti = factor(parti, parti))
p <- ggplot(h2_sort, aes(parti, nf, fill = blok)) +
  geom_hline(yintercept = 0, colour = "#8a8a84", linewidth = 0.4) +
  geom_col(width = 0.65) +
  geom_text(aes(label = format(round(nf, 2), nsmall = 2, decimal.mark = ","), vjust = ifelse(nf < 0, 1.4, -0.5)), family = "Times", size = 3.2) +
  scale_fill_manual(values = FARVE_BLOK, breaks = names(FARVE_BLOK)) + scale_y_continuous(expand = expansion(mult = c(0.1, 0.1))) +
  labs(x = "Partier sorteret fra mindst til mest kritisk omtalt", y = "Nettofavorabilitet (-1 til 1)",
       caption = "Note: Alle omtaler af partiet i DR 2005-2025, uanset regeringsstatus. Kun partier med mindst 100 omtaler. NF = (favorable - ufavorable) / alle omtaler.\nKilde: Egen kodning af overskrifter med Claude Haiku. Ideologi: CHES (Rovny m.fl. 2025).") + tema
gem("H2_tone_sorteret_partier_DR.png", p)

# H2: blokkenes tone over tid - andel favorable, neutrale, ambivalente og ufavorable omtaler samt nettofavorabilitet (DR)
# Blokkene omfatter partierne samt omtaler af blokken som helhed (RB/BB) og andre røde/blå. Grå baggrund = blå statsminister.
blok_tone <- k$aktoerer %>% filter(medie == "DR", parti %in% c(VENSTRE, HOEJRE, "RB", "BB", "AR", "AB")) %>%
  left_join(datoer, by = c("medie", "article_id")) %>% mutate(aar = as.integer(format(date, "%Y"))) %>% filter(aar >= 2005, aar <= 2025) %>%
  mutate(blok = ifelse(parti %in% c(VENSTRE, "RB", "AR"), "Venstreorienterede", "Højreorienterede")) %>%
  mutate(maaned = as.Date(format(date, "%Y-%m-15"))) %>% left_join(maanedsvaegt %>% select(medie, maaned, vgt), by = c("medie", "maaned")) %>%
  group_by(blok, aar) %>% summarise(Favorabel = 100 * weighted.mean(tone == 1, vgt), Neutral = 100 * weighted.mean(tone == 4, vgt), Ambivalent = 100 * weighted.mean(tone == 3, vgt),
                                    Ufavorabel = 100 * weighted.mean(tone == 2, vgt), Nettofavorabilitet = (Favorabel - Ufavorabel) / 100, n = n(), .groups = "drop")
blok_tone_l <- blok_tone %>% pivot_longer(c(Favorabel, Neutral, Ambivalent, Ufavorabel, Nettofavorabilitet), names_to = "maal", values_to = "vaerdi") %>%
  mutate(maal = factor(maal, c("Favorabel", "Neutral", "Ambivalent", "Ufavorabel", "Nettofavorabilitet"),
                       c("Favorable omtaler (%)", "Neutrale omtaler (%)", "Ambivalente omtaler (%)", "Ufavorable omtaler (%)", "Nettofavorabilitet (-1 til 1)")),
         blok = factor(blok, c("Venstreorienterede", "Højreorienterede")))
blaa_pm <- reg %>% filter(!sapply(partier, function(x) "S" %in% x)) %>% transmute(fra = pmax(as.numeric(format(fra, "%Y")) + as.numeric(format(fra, "%j")) / 365, 2005),
                                                                                    til = pmin(as.numeric(format(til, "%Y")) + as.numeric(format(til, "%j")) / 365, 2026)) %>% filter(til > fra)
p <- ggplot(blok_tone_l, aes(aar + 0.5, vaerdi, colour = blok, linetype = blok, shape = blok)) +
  geom_rect(data = blaa_pm, aes(xmin = fra, xmax = til, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = "#eeeeea") + svm_striber() +
  geom_line(linewidth = 0.6) + geom_point(size = 1.4) +
  facet_wrap(~maal, ncol = 2, scales = "free_y") +
  scale_colour_manual(values = c(Venstreorienterede = "#1f1f1e", Højreorienterede = "#8a8a84")) +
  scale_linetype_manual(values = c(Venstreorienterede = 1, Højreorienterede = 2)) + scale_shape_manual(values = c(Venstreorienterede = 16, Højreorienterede = 17)) +
  scale_x_continuous(breaks = c(2005, 2010, 2015, 2020, 2025)) +
  labs(x = NULL, y = NULL,
       caption = "Note: Tonen i blokkenes omtaler i DR år for år. Grå baggrund = blå statsminister. Stribet baggrund = SVM-regeringen. Venstreorienterede = EL, ALT, SF, S og RV; højreorienterede = V, K, DF, LA, NB, DD og KD. M indgår ikke.\nOmtaler af blokken som helhed (fx ’oppositionen’) og andre røde/blå partier og løsgængere tælles med. NF = (favorable - ufavorable) / alle omtaler. Kilde: Egen kodning af overskrifter med Claude Haiku.") +
  tema + theme(strip.text = element_text(face = "bold", size = 10), panel.spacing = unit(1, "lines"))
gem("H2_tone_blokke_over_tid_DR.png", p, b = 16, h = 18)

# Samlet version: alle mål i én graf pr. blok, farvet efter mål. Netto vises i procentpoint (favorable % - ufavorable %), så den kan stå på samme akse
FARVE_MAAL <- c("Favorable" = "#009E73", "Neutrale" = "#999999", "Ambivalente" = "#E69F00", "Ufavorable" = "#D55E00", "Netto (favorable - ufavorable)" = "#0072B2")
blok_tone_s <- blok_tone %>% mutate(Netto = Favorabel - Ufavorabel) %>%
  pivot_longer(c(Favorabel, Neutral, Ambivalent, Ufavorabel, Netto), names_to = "maal", values_to = "vaerdi") %>%
  mutate(maal = factor(maal, c("Favorabel", "Neutral", "Ambivalent", "Ufavorabel", "Netto"), names(FARVE_MAAL)),
         blok = factor(blok, c("Venstreorienterede", "Højreorienterede")))
p <- ggplot(blok_tone_s, aes(aar + 0.5, vaerdi, colour = maal)) +
  geom_rect(data = blaa_pm, aes(xmin = fra, xmax = til, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = "#eeeeea") + svm_striber() +
  geom_hline(yintercept = 0, colour = "#8a8a84", linewidth = 0.4) +
  geom_line(aes(linetype = maal == "Netto (favorable - ufavorable)"), linewidth = 0.7, show.legend = FALSE) + geom_point(size = 1.3) +
  facet_wrap(~blok, ncol = 2) + scale_colour_manual(values = FARVE_MAAL) + scale_linetype_manual(values = c(`FALSE` = 1, `TRUE` = 2)) +
  scale_x_continuous(breaks = c(2005, 2010, 2015, 2020, 2025)) + guides(colour = guide_legend(nrow = 1)) +
  labs(x = NULL, y = "Procent af omtaler / procentpoint",
       caption = "Note: Tonen i blokkenes omtaler i DR år for år. Netto = andel favorable minus andel ufavorable (procentpoint, svarer til nettofavorabilitet x 100). Grå baggrund = blå statsminister. Stribet baggrund = SVM-regeringen.\nVenstreorienterede = EL, ALT, SF, S og RV; højreorienterede = V, K, DF, LA, NB, DD og KD. M indgår ikke. Omtaler af blokken som helhed og andre røde/blå partier og løsgængere tælles med.\nKilde: Egen kodning af overskrifter med Claude Haiku.") +
  tema + theme(strip.text = element_text(face = "bold", size = 11), panel.spacing = unit(1.2, "lines"))
gem("H2_tone_blokke_over_tid_samlet_DR.png", p, b = 20, h = 11)

# Kun nettofavorabilitet for de to blokke i samme panel
p <- ggplot(blok_tone %>% mutate(blok = factor(blok, c("Venstreorienterede", "Højreorienterede"))), aes(aar + 0.5, Nettofavorabilitet, colour = blok, linetype = blok, shape = blok)) +
  geom_rect(data = blaa_pm, aes(xmin = fra, xmax = til, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = "#eeeeea") + svm_striber() +
  geom_hline(yintercept = 0, colour = "#8a8a84", linewidth = 0.4) +
  geom_line(linewidth = 0.7) + geom_point(size = 1.8) +
  scale_colour_manual(values = c(Venstreorienterede = "#1f1f1e", Højreorienterede = "#8a8a84")) +
  scale_linetype_manual(values = c(Venstreorienterede = 1, Højreorienterede = 2)) + scale_shape_manual(values = c(Venstreorienterede = 16, Højreorienterede = 17)) +
  scale_x_continuous(breaks = seq(2005, 2025, 5)) +
  labs(x = NULL, y = "Nettofavorabilitet (-1 til 1)",
       caption = "Note: Blokkenes nettofavorabilitet i DR år for år, uanset regeringsstatus. Grå baggrund = blå statsminister. Stribet baggrund = SVM-regeringen. Venstreorienterede = EL, ALT, SF, S og RV; højreorienterede = V, K, DF, LA, NB, DD og KD.\nM indgår ikke. Omtaler af blokken som helhed og andre røde/blå partier og løsgængere tælles med. NF = (favorable - ufavorable) / alle omtaler. Kilde: Egen kodning af overskrifter med Claude Haiku.") + tema
gem("H2_nettofavorabilitet_blokke_over_tid_DR.png", p, h = 9)

# Samme graf opdelt efter regeringsstatus (ét panel for regering og ét for uden for regering). Punkter med under 20 omtaler udelades, og linjen brydes ved huller
blok_tid_status <- bind_rows(dr %>% filter(blok != "Midten") %>% select(aar, blok, regering, n, n_raa, fav, ufav), ekstra_dr %>% select(aar, blok, regering, n, n_raa, fav, ufav)) %>%
  group_by(blok, regering, aar) %>% summarise(nf = (sum(fav) - sum(ufav)) / sum(n), n_raa = sum(n_raa), .groups = "drop")
cat("H2: nettofavorabilitet pr. blok, status og år\n"); print(as.data.frame(blok_tid_status), digits = 3)
blok_tid_status <- blok_tid_status %>% filter(n_raa >= 20) %>% arrange(blok, regering, aar) %>%
  group_by(blok, regering) %>% mutate(stykke = cumsum(aar - lag(aar, default = first(aar)) > 1)) %>% ungroup() %>%
  mutate(blok = factor(blok, c("Venstreorienterede", "Højreorienterede")), status = factor(ifelse(regering == 1, "Regering", "Uden for regering"), c("Regering", "Uden for regering")))
p <- ggplot(blok_tid_status, aes(aar + 0.5, nf, colour = blok, linetype = blok, shape = blok)) +
  geom_rect(data = blaa_pm, aes(xmin = fra, xmax = til, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = "#eeeeea") + svm_striber() +
  geom_hline(yintercept = 0, colour = "#8a8a84", linewidth = 0.4) +
  geom_line(aes(group = interaction(blok, stykke)), linewidth = 0.7) + geom_point(size = 1.8) + facet_wrap(~status, ncol = 1) +
  scale_colour_manual(values = c(Venstreorienterede = "#1f1f1e", Højreorienterede = "#8a8a84")) +
  scale_linetype_manual(values = c(Venstreorienterede = 1, Højreorienterede = 2)) + scale_shape_manual(values = c(Venstreorienterede = 16, Højreorienterede = 17)) +
  scale_x_continuous(breaks = seq(2005, 2025, 5)) + scale_y_continuous(labels = scales::label_number(accuracy = 0.1, decimal.mark = ",")) +
  labs(x = NULL, y = "Nettofavorabilitet (-1 til 1)",
       caption = "Note: Blokkenes nettofavorabilitet i DR år for år, opdelt efter om partierne sad i regering eller uden for regering (opposition eller støtteparti) i måneden. Grå baggrund = blå statsminister. Stribet baggrund = SVM-regeringen. I år med regeringsskifte bygger punkterne kun på en del af året. Kun punkter med mindst 20 omtaler. Venstreorienterede = EL, ALT, SF, S og RV; højreorienterede = V, K, DF, LA, NB, DD og KD.\nM indgår ikke. Omtaler af blokken som helhed og andre røde/blå partier og løsgængere tælles med. NF = (favorable - ufavorable) / alle omtaler. Kilde: Egen kodning af overskrifter med Claude Haiku.") +
  tema + theme(strip.text = element_text(face = "bold", size = 11), panel.spacing = unit(1, "lines"))
gem("H2_nettofavorabilitet_blokke_over_tid_status_DR.png", p, h = 15)

h2b_b <- bind_rows(dr %>% filter(blok != "Midten") %>% select(blok, regering, n, n_raa, fav, ufav), ekstra_dr %>% select(blok, regering, n, n_raa, fav, ufav)) %>%
  group_by(blok, regering) %>% nf() %>% mutate(status = ifelse(regering == 1, "Regering", "Uden for regering"))
h2b_samlet <- bind_rows(dr %>% filter(blok != "Midten") %>% select(blok, n, n_raa, fav, ufav), ekstra_dr %>% select(blok, n, n_raa, fav, ufav)) %>% group_by(blok) %>% nf() %>% mutate(status = "Samlet")
h2b_b <- bind_rows(h2b_samlet, h2b_b) %>%
  mutate(status = factor(status, c("Samlet", "Regering", "Uden for regering")), blok = factor(blok, c("Venstreorienterede", "Højreorienterede")))
d_boot <- bind_rows(dr %>% filter(blok != "Midten") %>% select(maaned, blok, regering, n, fav, ufav), ekstra_dr %>% select(maaned, blok, regering, n, fav, ufav))
f_h2b <- function(d) bind_rows(
  d %>% group_by(blok, regering) %>% summarise(v = (sum(fav) - sum(ufav)) / sum(n), .groups = "drop") %>% mutate(status = ifelse(regering == 1, "Regering", "Uden for regering")),
  d %>% group_by(blok) %>% summarise(v = (sum(fav) - sum(ufav)) / sum(n), .groups = "drop") %>% mutate(status = "Samlet")) %>% select(blok, status, v)
h2b_b <- h2b_b %>% left_join(boot_maaned(d_boot, f_h2b, c("blok", "status")) %>% mutate(blok = factor(blok, levels(h2b_b$blok)), status = factor(status, levels(h2b_b$status))), by = c("blok", "status"))
p <- ggplot(h2b_b, aes(status, nf, fill = blok)) +
  geom_hline(yintercept = 0, colour = "#8a8a84", linewidth = 0.4) +
  geom_col(width = 0.6, position = position_dodge(width = 0.7)) +
  geom_errorbar(aes(ymin = lo, ymax = hi), position = position_dodge(width = 0.7), width = 0.12, colour = "#555555", linewidth = 0.4) +
  geom_text(aes(y = lo, label = format(round(nf, 2), decimal.mark = ",")), vjust = 1.6, position = position_dodge(width = 0.7), family = "Times", size = 3.5) +
  scale_fill_manual(values = FARVE_BLOK[c("Venstreorienterede", "Højreorienterede")]) + scale_y_continuous(expand = expansion(mult = c(0.12, 0.05))) +
  labs(x = NULL, y = "Nettofavorabilitet (-1 til 1)",
       caption = paste0("Note: Blokkens samlede nettofavorabilitet for hele perioden (samlet) og i de måneder, hvor partierne sad i hhv. og uden for regering. Uden for regering omfatter både oppositions- og støttepartier.\nVenstreorienterede = EL, ALT, SF, S og RV. Højreorienterede = V, K, DF, LA, NB, DD og KD. M indgår ikke.\nOmtaler af blokken som helhed (fx ’oppositionen’) og andre røde/blå partier og løsgængere tælles med. NF = (favorable - ufavorable) / alle omtaler.\n", note_boot, " Kilde: Egen kodning af overskrifter med Claude Haiku.")) + tema
gem("Bilag_bootstrap_H2b_blokke_DR.png", p, h = 10.5)
gem("H2b_tone_blokke_status_DR.png", uden_ci(p, "nf"), h = 9)

# ============ Modeller: beskrivende OLS-koefficienter ============
# Data er populationsdata (alle overskrifter i perioden), så der beregnes ikke standardfejl, konfidensintervaller eller
# p-værdier. Koefficienterne beskriver sammenhænge i populationen, når de andre forklaringer holdes konstante.
# De tester ikke en kausal mekanisme.
model <- function(d, y, vaegt = NULL) {
  f <- as.formula(paste(y, "~ mandatandel + regering + ideologi"))
  m <- if (is.null(vaegt)) lm(f, d) else lm(f, d, weights = d[[vaegt]])
  tibble(term = names(coef(m)), est = coef(m), n = nrow(model.matrix(m)), partier = length(unique(d$parti)))
}
mod_data <- panel %>% filter(mandater > 0)
res <- bind_rows(
  lapply(MEDIER, function(m) model(mod_data %>% filter(medie == m), "synlighed") %>% mutate(medie = m, afh = "Synlighed (%)")),
  lapply(MEDIER, function(m) model(mod_data %>% filter(medie == m, n > 0), "nf", "n") %>% mutate(medie = m, afh = "Nettofavorabilitet"))) %>%
  filter(term != "(Intercept)") %>%
  mutate(afh = factor(afh, c("Synlighed (%)", "Nettofavorabilitet")))
write.csv(res %>% mutate(across(where(is.numeric), ~round(.x, 4))), "grafer_analyse/modeller.csv", row.names = FALSE)
# ============ H3 og H4c: emneoverlap mellem medie og valgprogrammer ============
# Overlap = 1 - ½ Σ |andel af mediets omtale på emne i - andel af partiets program på emne i| (Sigelman og Buell 2004).
# Mediets emnefordeling: politiske overskrifter med et politikområde (CAP-emne 1-23, dvs. uden 98 og 99) pr. medie og måned.
# Partiets emnefordeling: sætninger i valgprogrammet ved seneste valg fordelt på CAP-hovedemner (uden 0 og 29, som ikke er CAP-emner).
CAP_EMNER <- c(1:10, 12:21, 23)
cap_parti <- c(`1` = "S", `2` = "RV", `3` = "K", `6` = "SF", `8` = "DF", `10` = "KD", `11` = "V", `12` = "EL", `16` = "LA", `21` = "ALT")
prog <- read.csv("cap_data/manifesto_dk_1953_2015.csv") %>% filter(year >= 2001, majortopic %in% CAP_EMNER, as.character(party) %in% names(cap_parti)) %>%
  transmute(valgaar = year, parti = cap_parti[as.character(party)], emne = majortopic) %>%
  count(valgaar, parti, emne) %>% group_by(valgaar, parti) %>% mutate(n_prog = sum(n), p_prog = n / n_prog) %>% ungroup() %>%
  complete(nesting(valgaar, parti, n_prog), emne = CAP_EMNER, fill = list(n = 0, p_prog = 0))
medieemner <- k$emne %>% filter(medie %in% MEDIER, emne_haiku %in% CAP_EMNER) %>%
  left_join(datoer, by = c("medie", "article_id")) %>% mutate(maaned = as.Date(format(date, "%Y-%m-15"))) %>%
  count(medie, maaned, emne = emne_haiku) %>% complete(nesting(medie, maaned), emne = CAP_EMNER, fill = list(n = 0)) %>%
  group_by(medie, maaned) %>% mutate(n_medie = sum(n), p_medie = n / n_medie) %>% ungroup() %>% mutate(medie = factor(medie, MEDIER))
overlap <- panel %>% distinct(medie, maaned, parti, valgdato) %>% mutate(valgaar = as.integer(format(valgdato, "%Y"))) %>%
  inner_join(prog %>% select(valgaar, parti, emne, p_prog), by = c("valgaar", "parti"), relationship = "many-to-many") %>%
  inner_join(medieemner %>% select(medie, maaned, emne, p_medie, n_medie), by = c("medie", "maaned", "emne")) %>%
  group_by(medie, maaned, parti, n_medie) %>% summarise(overlap = 1 - sum(abs(p_medie - p_prog)) / 2, .groups = "drop")
panel_eo <- panel %>% inner_join(overlap, by = c("medie", "maaned", "parti")) %>% filter(mandater > 0)
stopifnot(all(panel_eo$overlap >= 0 & panel_eo$overlap <= 1), max(panel_eo$maaned) < as.Date("2019-06-05"))
write.csv(prog %>% group_by(valgaar, parti) %>% summarise(saetninger = first(n_prog), .groups = "drop") %>% pivot_wider(names_from = valgaar, values_from = saetninger),
          "grafer_analyse/valgprogrammer_saetninger.csv", row.names = FALSE)
kilde_eo <- "Kilde: Egen kodning af overskrifter med Claude Haiku. Valgprogrammer: CAP (Green-Pedersen 2019). Mandater: Danmarks Statistik. Ideologi: CHES."
note_eo <- "Emneoverlap = 1 - ½ Σ|forskel i emneandele| mellem mediets politiske overskrifter i måneden og partiets seneste valgprogram (Sigelman og Buell 2004). 0 = ingen fælles emner, 1 = identisk emnefordeling. Valgprogrammer fra valgene 2001-2015, så perioden er januar 2005 til maj 2019."
eo <- function(x) x %>% summarise(overlap = mean(overlap), mandatandel = mean(mandatandel), maaneder = n(), .groups = "drop")
dr_eo <- panel_eo %>% filter(medie == "DR")

# H3a: emneoverlap og mandater (DR)
h3a <- dr_eo %>% group_by(parti, valgdato, regering) %>% eo() %>% filter(maaneder >= 3)
p <- ggplot(h3a, aes(mandatandel, overlap)) +
  geom_smooth(method = "lm", se = FALSE, colour = "#1f1f1e", linewidth = 0.6, formula = y ~ x) +
  geom_point(aes(shape = factor(regering)), size = 2, colour = "#1f1f1e", fill = "white", stroke = 0.6) +
  geom_text(aes(label = parti), size = 2.6, family = "Times", nudge_x = 0.9, colour = "#444444", check_overlap = TRUE) +
  scale_shape_manual(values = c("0" = 21, "1" = 16), labels = c("0" = "Uden for regering", "1" = "Regering")) +
  labs(x = "Andel af mandater i Folketinget (%)", y = "Emneoverlap mellem DR og valgprogram (0-1)",
       caption = paste("Note: Hvert punkt er et parti i en valgperiode (opdelt efter regeringsstatus), gennemsnit over måneder. Linje = lineær sammenhæng.", note_eo, kilde_eo)) + tema
gem("H3a_emneoverlap_mandater_DR.png", p, h = 11)

# H3a, enkel version: ét punkt pr. parti (gennemsnit over alle måneder med mandater og valgprogram, jan. 2005 - maj 2019)
h3a_p <- dr_eo %>% group_by(parti, blok) %>% eo() %>% filter(maaneder >= 6)
r_h3a <- cor(h3a_p$mandatandel, h3a_p$overlap)
p <- ggplot(h3a_p, aes(mandatandel, overlap)) +
  geom_smooth(method = "lm", se = FALSE, colour = "#8a8a84", linewidth = 0.5, formula = y ~ x) +
  geom_point(size = 2.4, colour = "#1f1f1e") +
  ggrepel::geom_text_repel(aes(label = parti), family = "Times", size = 3.4, colour = "#333333", min.segment.length = 0.2, seed = 1) +
  labs(x = "Gennemsnitlig andel af mandater (%)", y = "Emneoverlap mellem DR og valgprogram (0-1)",
       caption = paste0("Note: Ét punkt pr. parti, gennemsnit over alle måneder i perioden. Grå linje = lineær sammenhæng (r = ", format(round(r_h3a, 2), decimal.mark = ","), "). ", note_eo, " ", kilde_eo)) + tema
gem("H3a_emneoverlap_mandater_partier_DR.png", p, h = 11)

# H3a pr. valgperiode: mandatandel ved valget og gennemsnitligt emneoverlap i perioden, ét punkt pr. parti (fyldt = regering i hovedparten af perioden)
h3a_v <- dr_eo %>% filter(as.character(valgdato) %in% names(periodenavn)) %>% group_by(valgdato, parti) %>%
  summarise(overlap = mean(overlap), mandatandel = first(mandatandel), regering = as.integer(mean(regering) > 0.5), maaneder = n(), .groups = "drop") %>%
  filter(maaneder >= 6) %>%
  mutate(periode = periodenavn[as.character(valgdato)], status = ifelse(regering == 1, "Regering", "Uden for regering"))
r_per <- h3a_v %>% group_by(periode) %>% summarise(r = cor(mandatandel, overlap), .groups = "drop")
h3a_v <- h3a_v %>% left_join(r_per, by = "periode") %>%
  mutate(panel = factor(paste0(periode, " (r = ", format(round(r, 2), nsmall = 2, decimal.mark = ","), ")")),
         panel = factor(panel, unique(panel[order(valgdato)])))
p <- ggplot(h3a_v, aes(mandatandel, overlap)) +
  geom_smooth(method = "lm", se = FALSE, colour = "#8a8a84", linewidth = 0.45, formula = y ~ x) +
  geom_point(size = 2, colour = "#1f1f1e") +
  ggrepel::geom_text_repel(aes(label = parti), family = "Times", size = 2.8, colour = "#333333", min.segment.length = 0.3,
                           segment.colour = "#c8c8c2", segment.size = 0.3, seed = 1, box.padding = 0.25, point.padding = 0.15, max.overlaps = Inf) +
  facet_wrap(~panel, ncol = 2) +
  scale_x_continuous(limits = c(0, 30), breaks = c(0, 10, 20, 30)) +
  labs(x = "Andel af mandater ved valget (%)", y = "Emneoverlap mellem DR og valgprogram (0-1)",
       caption = paste("Note: Ét panel pr. valgperiode og ét punkt pr. parti. Emneoverlap er gennemsnittet af partiets månedlige overlap i valgperioden. Grå linje = lineær sammenhæng i perioden; r = korrelation. Valgperioden 2015-2019 slutter i maj 2019.", note_eo, kilde_eo)) +
  tema + theme(panel.spacing = unit(1, "lines"), strip.text = element_text(face = "bold", size = 10))
gem("H3a_emneoverlap_mandater_valgperioder_DR.png", p, b = 18, h = 15)

# S's emneoverlap med DR måned for måned (2005 - maj 2019). Grå baggrund = S i regering; lodrette linjer = valg (nyt valgprogram)
s_eo <- dr_eo %>% filter(parti == "S") %>% arrange(maaned) %>%
  mutate(glat = stats::filter(overlap, rep(1 / 6, 6), sides = 1))
s_reg <- s_eo %>% mutate(skift = regering != lag(regering, default = first(regering)), gruppe = cumsum(skift)) %>%
  filter(regering == 1) %>% group_by(gruppe) %>% summarise(fra = min(maaned) - 15, til = max(maaned) + 15, .groups = "drop")
valg_linjer <- valg %>% distinct(valgdato) %>% filter(valgdato > as.Date("2005-01-01"), valgdato < as.Date("2019-06-01"))
p <- ggplot(s_eo, aes(maaned, overlap)) +
  geom_rect(data = s_reg, aes(xmin = fra, xmax = til, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = "#eeeeea") +
  geom_vline(data = valg_linjer, aes(xintercept = valgdato), linetype = "dotted", colour = "#8a8a84", linewidth = 0.4) +
  geom_line(colour = "#b5b5ae", linewidth = 0.4) + geom_point(colour = "#b5b5ae", size = 0.8) +
  geom_line(aes(y = glat), colour = "#1f1f1e", linewidth = 0.8, na.rm = TRUE) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  labs(x = NULL, y = "Emneoverlap (0-1)",
       caption = paste("Note: S' emneoverlap med DR måned for måned (grå) og glidende gennemsnit over seks måneder (sort). Grå baggrund = S i regering. Prikkede linjer = folketingsvalg, hvor S' valgprogram skifter.", note_eo, kilde_eo)) + tema
gem("H3_emneoverlap_S_over_tid_DR.png", p, h = 9)

# Samme graf for alle partier med regeringserfaring i perioden (paneler). Grå baggrund = partiet i regering; prikkede linjer = valg
reg_partier <- dr_eo %>% group_by(parti) %>% filter(any(regering == 1)) %>% pull(parti) %>% unique()
reg_partier <- intersect(blokorden, reg_partier)
p_eo <- dr_eo %>% filter(parti %in% reg_partier) %>% arrange(parti, maaned) %>% group_by(parti) %>%
  mutate(glat = as.numeric(stats::filter(overlap, rep(1 / 6, 6), sides = 1))) %>% ungroup() %>% mutate(parti = factor(parti, reg_partier))
p_reg <- p_eo %>% group_by(parti) %>% mutate(skift = regering != lag(regering, default = first(regering)), gruppe = cumsum(skift)) %>%
  filter(regering == 1) %>% group_by(parti, gruppe) %>% summarise(fra = min(maaned) - 15, til = max(maaned) + 15, .groups = "drop")
p <- ggplot(p_eo, aes(maaned, overlap)) +
  geom_rect(data = p_reg, aes(xmin = fra, xmax = til, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = "#eeeeea") +
  geom_vline(data = valg_linjer, aes(xintercept = valgdato), linetype = "dotted", colour = "#8a8a84", linewidth = 0.35) +
  geom_line(colour = "#c8c8c2", linewidth = 0.35) +
  geom_line(aes(y = glat), colour = "#1f1f1e", linewidth = 0.7, na.rm = TRUE) +
  facet_wrap(~parti, ncol = 2) + scale_x_date(date_breaks = "4 years", date_labels = "%Y") +
  labs(x = NULL, y = "Emneoverlap (0-1)",
       caption = paste("Note: Partiets emneoverlap med DR måned for måned (grå) og glidende gennemsnit over seks måneder (sort). Grå baggrund = partiet i regering. Prikkede linjer = folketingsvalg, hvor partiernes valgprogrammer skifter. Kun partier, der har siddet i regering i perioden.", note_eo, kilde_eo)) +
  tema + theme(strip.text = element_text(face = "bold", size = 11), panel.spacing = unit(1, "lines"))
gem("H3_emneoverlap_regeringspartier_over_tid_DR.png", p, b = 18, h = 16)

# Samlet version: alle regeringspartier i ét panel (glidende gennemsnit over seks måneder), navn ved linjens ende
FARVE_PARTI6 <- c(SF = "#CC79A7", S = "#D55E00", RV = "#009E73", V = "#0072B2", K = "#1f1f1e", LA = "#E69F00")
p_end <- p_eo %>% filter(!is.na(glat)) %>% group_by(parti) %>% slice_max(maaned, n = 1) %>% ungroup()
p <- ggplot(p_eo %>% filter(!is.na(glat)), aes(maaned, glat, colour = parti)) +
  geom_vline(data = valg_linjer, aes(xintercept = valgdato), linetype = "dotted", colour = "#8a8a84", linewidth = 0.35) +
  geom_line(linewidth = 0.8) +
  ggrepel::geom_text_repel(data = p_end, aes(label = parti), family = "Times", size = 3.6, direction = "y", hjust = 0, nudge_x = 120,
                           segment.colour = "#c8c8c2", segment.size = 0.3, min.segment.length = 0, seed = 1, show.legend = FALSE) +
  scale_colour_manual(values = FARVE_PARTI6[reg_partier]) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y", expand = expansion(mult = c(0.01, 0.06))) +
  labs(x = NULL, y = "Emneoverlap (0-1)",
       caption = paste("Note: Glidende gennemsnit over seks måneder af partiernes emneoverlap med DR. Kun partier, der har siddet i regering i perioden. Prikkede linjer = folketingsvalg, hvor valgprogrammerne skifter. RV's program fra 2015 findes ikke i data.", kilde_eo)) +
  tema + theme(legend.position = "none")
gem("H3_emneoverlap_regeringspartier_samlet_DR.png", p, h = 10)

# H3b: emneoverlap i og uden for regering (DR)
h3b <- dr_eo %>% group_by(parti, regering) %>% eo()
begge3 <- h3b %>% count(parti) %>% filter(n == 2) %>% pull(parti)
# Alle partier vises (som H2a); partier uden regeringserfaring har kun ét punkt. Kun parti-statusser med mindst 6 måneder
h3b_plot <- bind_rows(h3b %>% filter(maaneder >= 6), dr_eo %>% group_by(regering) %>% eo() %>% mutate(parti = "Alle partier")) %>%
  mutate(parti = factor(parti, rev(intersect(c("Alle partier", blokorden), parti))), status = ifelse(regering == 1, "Regering", "Uden for regering"))
p <- ggplot(h3b_plot, aes(overlap, parti)) +
  geom_line(aes(group = parti), colour = "#b5b5ae", linewidth = 0.8) +
  geom_point(aes(shape = status), size = 2.4, colour = "#1f1f1e", fill = "white", stroke = 0.7) +
  scale_shape_manual(values = c(`Uden for regering` = 21, Regering = 16)) +
  geom_hline(yintercept = length(levels(h3b_plot$parti)) - 0.5, colour = "#d0d0ca", linewidth = 0.4) +
  labs(x = "Emneoverlap mellem DR og partiets valgprogram (0-1)", y = NULL,
       caption = paste("Note: Alle partier med mindst 6 måneder i den pågældende status. Partier, der ikke har siddet i regering i perioden, har kun ét punkt. Alle partier = gennemsnit af alle partiers månedlige overlap i hhv. og uden for regering. Uden for regering omfatter både oppositions- og støttepartier.", note_eo, kilde_eo)) + tema +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#e4e4e0", linewidth = 0.3))
gem("H3b_emneoverlap_regering_DR.png", p, h = 10)

# H3c: emneoverlap og ideologi (DR, kun uden for regering)
h3c <- dr_eo %>% filter(regering == 0) %>% group_by(parti, blok) %>% eo() %>% mutate(parti = factor(parti, blokorden))
p <- ggplot(h3c, aes(parti, overlap, fill = blok)) +
  geom_col(width = 0.65) + scale_fill_manual(values = FARVE_BLOK, breaks = names(FARVE_BLOK)) +
  labs(x = "Partier ordnet efter blok og fra venstre mod højre (CHES)", y = "Emneoverlap mellem DR og valgprogram (0-1)",
       caption = paste("Note: Kun måneder, hvor partiet er uden for regering (opposition eller støtteparti).", note_eo, kilde_eo)) + tema
gem("H3c_emneoverlap_ideologi_DR.png", p, h = 11)

# H3c samlet (uden opdeling på regeringsstatus, da den ikke har betydning jf. H3b): ét gennemsnit pr. parti + blokkene
h3c_s <- bind_rows(dr_eo %>% filter(blok != "Midten") %>% group_by(blok) %>% eo() %>% mutate(parti = ifelse(blok == "Venstreorienterede", "Rød blok", "Blå blok")),
                   dr_eo %>% group_by(parti, blok) %>% eo() %>% filter(maaneder >= 6)) %>%
  mutate(parti = factor(parti, intersect(c("Rød blok", "Blå blok", blokorden), parti)))
p <- ggplot(h3c_s, aes(parti, overlap, fill = blok)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = format(round(overlap, 2), nsmall = 2, decimal.mark = ",")), vjust = -0.5, family = "Times", size = 3.3) +
  geom_vline(xintercept = 2.5, colour = "#d0d0ca", linewidth = 0.4) +
  scale_fill_manual(values = FARVE_BLOK, breaks = names(FARVE_BLOK)) + scale_y_continuous(limits = c(0, 0.7), expand = expansion(mult = c(0, 0.02))) +
  labs(x = NULL, y = "Emneoverlap (0-1)",
       caption = paste("Note: Gennemsnit af månedligt emneoverlap over hele perioden, uanset regeringsstatus. Blokkene = gennemsnit af blokkens partiers månedlige overlap. Kun partier med mindst 6 måneder.", note_eo, kilde_eo)) + tema
gem("H3c_emneoverlap_partier_samlet_DR.png", p, h = 10)

# H3c over tid: blokkenes gennemsnitlige emneoverlap måned for måned (glidende gennemsnit over seks måneder). Grå baggrund = blå statsminister
blok_eo_tid <- dr_eo %>% filter(blok != "Midten") %>% group_by(blok, maaned) %>% summarise(overlap = mean(overlap), .groups = "drop") %>%
  arrange(blok, maaned) %>% group_by(blok) %>% mutate(glat = as.numeric(stats::filter(overlap, rep(1 / 6, 6), sides = 1))) %>% ungroup() %>%
  mutate(blok = factor(blok, c("Venstreorienterede", "Højreorienterede")))
blaa_pm_dato <- reg %>% filter(!sapply(partier, function(x) "S" %in% x)) %>% transmute(fra = pmax(fra, as.Date("2005-01-01")), til = pmin(til, as.Date("2019-06-01"))) %>% filter(til > fra)
p <- ggplot(blok_eo_tid %>% filter(!is.na(glat)), aes(maaned, glat, colour = blok, linetype = blok)) +
  geom_rect(data = blaa_pm_dato, aes(xmin = fra, xmax = til, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = "#eeeeea") +
  geom_vline(data = valg_linjer, aes(xintercept = valgdato), linetype = "dotted", colour = "#8a8a84", linewidth = 0.35) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = c(Venstreorienterede = "#1f1f1e", Højreorienterede = "#8a8a84")) +
  scale_linetype_manual(values = c(Venstreorienterede = 1, Højreorienterede = 2)) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  labs(x = NULL, y = "Emneoverlap (0-1)",
       caption = paste("Note: Gennemsnit af blokkens partiers månedlige emneoverlap med DR, glidende gennemsnit over seks måneder. Grå baggrund = blå statsminister. Prikkede linjer = folketingsvalg, hvor valgprogrammerne skifter. Venstreorienterede = EL, ALT, SF, S og RV. Højreorienterede = V, K, DF, LA og KD.", kilde_eo)) + tema
gem("H3c_emneoverlap_blokke_over_tid_DR.png", p, h = 9)

# H3c med alle data (som H1c og H2b): partier i og uden for regering, og blokke samlet / i regering / uden for regering
# Blokkenes emneoverlap = gennemsnit af partiernes månedlige emneoverlap. Kun parti-statusser med mindst 6 måneder.
h3c_p <- dr_eo %>% group_by(parti, blok, regering) %>% eo() %>% filter(maaneder >= 6) %>%
  mutate(parti = factor(parti, blokorden), status = factor(ifelse(regering == 1, "Regering", "Uden for regering"), c("Regering", "Uden for regering")))
# "Alle partier" = gennemsnit af alle partiers månedlige overlap i hhv. regering og uden for regering
h3c_p <- bind_rows(dr_eo %>% group_by(regering) %>% eo() %>% mutate(parti = "Alle partier", blok = "Alle partier"), h3c_p %>% mutate(parti = as.character(parti))) %>%
  mutate(parti = factor(parti, intersect(c("Alle partier", blokorden), parti)), status = factor(ifelse(regering == 1, "Regering", "Uden for regering"), c("Regering", "Uden for regering")))
f_h3c_p <- function(d) bind_rows(d %>% group_by(parti, regering) %>% summarise(v = mean(overlap), .groups = "drop"),
                                 d %>% group_by(regering) %>% summarise(v = mean(overlap), .groups = "drop") %>% mutate(parti = "Alle partier"))
h3c_p <- h3c_p %>% left_join(boot_maaned(dr_eo %>% select(maaned, parti, regering, overlap), f_h3c_p, c("parti", "regering")) %>% mutate(parti = factor(parti, levels(h3c_p$parti))), by = c("parti", "regering"))
p <- ggplot(h3c_p, aes(parti, overlap, fill = blok)) +
  geom_col(width = 0.65) + geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.2, colour = "#555555", linewidth = 0.4) +
  facet_wrap(~status, ncol = 1) + scale_fill_manual(values = c(FARVE_BLOK, "Alle partier" = "#6f6f6a"), breaks = c("Alle partier", names(FARVE_BLOK))) +
  scale_x_discrete(drop = FALSE) +
  labs(x = "Partier ordnet efter blok og fra venstre mod højre (CHES)", y = "Emneoverlap mellem DR og valgprogram (0-1)",
       caption = paste("Note: Partierne er opdelt efter, om de sad i regering eller uden for regering (opposition eller støtteparti) i måneden. Kun med mindst 6 måneder i den pågældende status. Alle partier = gennemsnit af alle partiers månedlige emneoverlap i hhv. og uden for regering.", note_boot, note_eo, kilde_eo)) +
  tema + theme(strip.text = element_text(face = "bold", size = 11))
gem("Bilag_bootstrap_H3c_partier_DR.png", p, h = 14)
gem("H3c_emneoverlap_ideologi_status_partier_DR.png", uden_ci(p, "overlap"), h = 14)

# Søjler ved siden af hinanden: regering og uden for regering for hvert parti (inkl. Alle partier)
# Korrelation (r) mellem regeringsstatus (1 = regering) og månedligt emneoverlap, for partier med begge statusser og for alle partier
r_h3b <- bind_rows(dr_eo %>% group_by(parti) %>% filter(n_distinct(regering) == 2) %>% summarise(r = cor(regering, overlap), .groups = "drop"),
                   tibble(parti = "Alle partier", r = cor(dr_eo$regering, dr_eo$overlap))) %>%
  filter(parti %in% levels(h3c_p$parti)) %>% mutate(parti = factor(parti, levels(h3c_p$parti)),
                                                   y = sapply(as.character(parti), function(x) max(h3c_p$overlap[h3c_p$parti == x])) + 0.04,
                                                   label = paste0("r = ", trimws(format(round(r, 2), nsmall = 2, decimal.mark = ","))))
p <- ggplot(h3c_p, aes(parti, overlap, fill = status)) +
  geom_col(width = 0.75, position = position_dodge2(width = 0.8, preserve = "single")) +
  geom_text(data = r_h3b, aes(parti, y, label = label), inherit.aes = FALSE, family = "Times", size = 3.2, colour = "#333333") +
  geom_vline(xintercept = 1.5, colour = "#d0d0ca", linewidth = 0.4) +
  scale_fill_manual(values = c(Regering = "#1f1f1e", `Uden for regering` = "#b5b5ae")) +
  scale_y_continuous(limits = c(0, 0.8), breaks = seq(0, 0.8, 0.1), expand = expansion(mult = c(0, 0.02))) +
  labs(x = "Partier ordnet efter blok og fra venstre mod højre (CHES)", y = "Emneoverlap (0-1)",
       caption = paste("Note: Gennemsnitligt emneoverlap i de måneder, partiet sad i regering, og de måneder, det var uden for regering (opposition eller støtteparti). Alle partier = gennemsnit af alle partiers månedlige overlap. Kun med mindst 6 måneder i den pågældende status. r = korrelation mellem regeringsstatus (1 = regering, 0 = uden for regering) og partiets månedlige emneoverlap; positiv r = højere overlap i regering.", note_eo, kilde_eo)) + tema
gem("H3b_emneoverlap_status_soejler_DR.png", p, h = 10)

# Samme tal som punktdiagram: ét punkt i og ét uden for regering pr. parti, forbundet med en linje (som figurerne for H2)
h3b_pkt <- h3c_p %>% mutate(parti = factor(parti, rev(levels(h3c_p$parti))))
r_pkt <- r_h3b %>% mutate(parti = factor(as.character(parti), levels(h3b_pkt$parti)))
p <- ggplot(h3b_pkt, aes(overlap, parti)) +
  geom_line(aes(group = parti), colour = "#b5b5ae", linewidth = 0.8) +
  geom_point(aes(shape = status), size = 2.4, colour = "#1f1f1e", fill = "white", stroke = 0.7) +
  geom_text(data = r_pkt, aes(x = 0.82, y = parti, label = label), inherit.aes = FALSE, family = "Times", size = 3, colour = "#333333", hjust = 0) +
  scale_shape_manual(values = c(`Uden for regering` = 21, Regering = 16)) +
  geom_hline(yintercept = length(levels(h3b_pkt$parti)) - 0.5, colour = "#d0d0ca", linewidth = 0.4) +
  scale_x_continuous(limits = c(0.2, 0.9), breaks = seq(0.2, 0.8, 0.1)) +
  labs(x = "Emneoverlap (0-1)", y = "Partier fra venstre (øverst) mod højre",
       caption = paste("Note: Ét punkt for de måneder, partiet sad i regering, og ét for de måneder, det var uden for regering (opposition eller støtteparti). Partier, der ikke har siddet i regering, har kun ét punkt. Alle partier = gennemsnit af alle partiers månedlige overlap. Kun med mindst 6 måneder i den pågældende status. r = korrelation mellem regeringsstatus (1 = regering, 0 = uden for regering) og partiets månedlige emneoverlap; positiv r = højere overlap i regering.", note_eo, kilde_eo)) + tema +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#e4e4e0", linewidth = 0.3))
gem("H3b_emneoverlap_status_punkter_DR.png", p, h = 10)
h3c_b <- bind_rows(dr_eo %>% filter(blok != "Midten") %>% group_by(blok) %>% eo() %>% mutate(status = "Samlet"),
                   dr_eo %>% filter(blok != "Midten") %>% group_by(blok, regering) %>% eo() %>% mutate(status = ifelse(regering == 1, "Regering", "Uden for regering"))) %>%
  mutate(status = factor(status, c("Samlet", "Regering", "Uden for regering")), blok = factor(blok, c("Venstreorienterede", "Højreorienterede")))
f_h3c_b <- function(d) bind_rows(
  d %>% group_by(blok, regering) %>% summarise(v = mean(overlap), .groups = "drop") %>% mutate(status = ifelse(regering == 1, "Regering", "Uden for regering")),
  d %>% group_by(blok) %>% summarise(v = mean(overlap), .groups = "drop") %>% mutate(status = "Samlet")) %>% select(blok, status, v)
h3c_b <- h3c_b %>% left_join(boot_maaned(dr_eo %>% filter(blok != "Midten") %>% select(maaned, blok, regering, overlap), f_h3c_b, c("blok", "status")) %>%
  mutate(blok = factor(blok, levels(h3c_b$blok)), status = factor(status, levels(h3c_b$status))), by = c("blok", "status"))
p <- ggplot(h3c_b, aes(status, overlap, fill = blok)) +
  geom_col(width = 0.6, position = position_dodge(width = 0.7)) +
  geom_errorbar(aes(ymin = lo, ymax = hi), position = position_dodge(width = 0.7), width = 0.12, colour = "#555555", linewidth = 0.4) +
  geom_text(aes(y = hi, label = format(round(overlap, 2), nsmall = 2, decimal.mark = ",")), position = position_dodge(width = 0.7), vjust = -0.6, family = "Times", size = 3.5) +
  scale_fill_manual(values = FARVE_BLOK[c("Venstreorienterede", "Højreorienterede")]) + scale_y_continuous(limits = c(0, 0.75), expand = expansion(mult = c(0, 0.02))) +
  labs(x = NULL, y = "Emneoverlap (0-1)",
       caption = paste("Note: Gennemsnit af partiernes månedlige emneoverlap for hele perioden (samlet) og i de måneder, hvor partierne sad i hhv. og uden for regering.\nVenstreorienterede = EL, ALT, SF, S og RV. Højreorienterede = V, K, DF, LA og KD (NB og DD har ingen programmer i data).", note_boot, note_eo, kilde_eo)) + tema
gem("Bilag_bootstrap_H3c_blokke_DR.png", p, h = 10)
gem("H3c_emneoverlap_blokke_status_DR.png", uden_ci(p, "overlap"), h = 10)

# H4c: emneoverlap pr. parti i de tre medier
h4c <- panel_eo %>% group_by(medie, parti) %>% eo() %>% mutate(parti = factor(parti, rev(partiorden)))
p <- ggplot(h4c, aes(overlap, parti, colour = medie, shape = medie)) +
  geom_point(size = 2.3) + scale_colour_manual(values = FARVE_MEDIE, labels = MEDIENAVN) + scale_shape_manual(values = FORM_MEDIE, labels = MEDIENAVN) +
  labs(x = "Emneoverlap mellem medie og partiets valgprogram (0-1)", y = "Partier fra venstre (øverst) mod højre",
       caption = paste("Note:", note_eo, kilde_eo)) + tema +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#e4e4e0", linewidth = 0.3))
gem("H4c_emneoverlap_partier_medier.png", p, h = 11)

# H4c over tid: gennemsnitligt overlap med venstreorienterede minus højreorienterede partiers programmer
blok_eo <- panel_eo %>% filter(blok != "Midten") %>% group_by(medie, aar, blok) %>% summarise(overlap = mean(overlap), .groups = "drop") %>%
  pivot_wider(names_from = blok, values_from = overlap) %>% mutate(eo_forskel = Venstreorienterede - Højreorienterede)
p <- ggplot(blok_eo, aes(aar, eo_forskel, colour = medie, shape = medie, linetype = medie)) +
  geom_hline(yintercept = 0, colour = "#8a8a84", linewidth = 0.4) + geom_line(linewidth = 0.6) + geom_point(size = 1.6) +
  scale_colour_manual(values = FARVE_MEDIE, labels = MEDIENAVN) + scale_shape_manual(values = FORM_MEDIE, labels = MEDIENAVN) +
  scale_linetype_manual(values = c(DR = 1, TV2 = 2, JP = 3), labels = MEDIENAVN) + scale_x_continuous(breaks = seq(2005, 2019, 2)) +
  labs(x = NULL, y = "Emneoverlap: venstreorienterede\nminus højreorienterede partier",
       caption = paste("Note: Gennemsnit af partiernes månedlige emneoverlap. Over 0 = mediets emner ligger tættere på de venstreorienterede partiers programmer. Venstreorienterede = EL, ALT, SF, S og RV. Højreorienterede = V, K, DF, LA og KD (NB og DD har ingen programmer i data).", note_eo, kilde_eo)) + tema
gem("H4c_emneoverlap_blokke_over_tid.png", p, h = 11)

# Modeller for emneoverlap (samme model som for synlighed og tone)
res_eo <- bind_rows(lapply(MEDIER, function(m) model(panel_eo %>% filter(medie == m), "overlap") %>% mutate(medie = m, afh = "Emneoverlap"))) %>%
  filter(term != "(Intercept)")
res <- bind_rows(res %>% mutate(afh = as.character(afh)), res_eo) %>%
  mutate(afh = factor(afh, c("Synlighed (%)", "Nettofavorabilitet", "Emneoverlap")))
write.csv(res %>% mutate(across(where(is.numeric), ~round(.x, 4))), "grafer_analyse/modeller.csv", row.names = FALSE)

termnavn <- c(mandatandel = "Mandatandel (+1 procentpoint)", regering = "Regeringsparti", ideologi = "Ideologi (+1 mod højre, CHES)")

# Analyse I: alle tre forklaringer for DR
p <- ggplot(res %>% filter(medie == "DR") %>% mutate(term = factor(termnavn[term], rev(termnavn))), aes(est, term)) +
  geom_vline(xintercept = 0, colour = "#8a8a84", linewidth = 0.4) +
  geom_segment(aes(x = 0, xend = est, yend = term), colour = "#b5b5ae", linewidth = 0.6) +
  geom_point(size = 2.2, colour = "#1f1f1e") + facet_wrap(~afh, scales = "free_x") + scale_x_continuous(n.breaks = 3) +
  labs(x = "Koefficient (sammenhæng, når de to andre forklaringer holdes konstante)", y = NULL,
       caption = "Note: OLS-koefficienter på parti-måneder i DR, partier med mandater. Da der er tale om populationsdata, vises ingen konfidensintervaller. Tonemodellen er vægtet med antal omtaler. Emneoverlap kun januar 2005 til maj 2019 og kun partier med valgprogram i CAP-data. Negativ koefficient for ideologi = venstreorienterede partier er mere synlige, omtales mere favorabelt eller har emner tættere på mediets.") + tema +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#e4e4e0", linewidth = 0.3), panel.spacing = unit(2, "lines"))
gem("Model_analyse1_DR.png", p, b = 18, h = 9)

# ============ H4a: synlighed pr. parti i de tre medier ============
alle_tot <- panel %>% group_by(medie, maaned) %>% mutate(n_total = sum(n)) %>% ungroup() %>% filter(mandater > 0)
h4a <- alle_tot %>% group_by(medie, parti) %>% ratio() %>% filter(n >= 20) %>% mutate(parti = factor(parti, rev(partiorden)))
p <- ggplot(h4a, aes(ratio, parti, colour = medie, shape = medie)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "#8a8a84", linewidth = 0.4) +
  geom_point(size = 2.3) + scale_colour_manual(values = FARVE_MEDIE, labels = MEDIENAVN) + scale_shape_manual(values = FORM_MEDIE, labels = MEDIENAVN) +
  labs(x = "Synlighed i forhold til mandattal", y = "Partier fra venstre (øverst) mod højre",
       caption = paste("Note: 1 = synlighed proportionel med mandater. Hele perioden.\n", kilde)) + tema +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#e4e4e0", linewidth = 0.3))
gem("H4a_synlighed_partier_medier.png", p, h = 11)

# Blokkenes synlighed over tid: venstreorienterede partiers andel af omtaler minus deres andel af mandater
# RB, BB, andre røde (AR) og andre blå (AB) tælles med i blokkenes omtaler og tone, men har ingen mandater
andre_blok <- ekstra_blok %>% group_by(medie, aar, blok) %>% summarise(n = sum(n), fav = sum(fav), ufav = sum(ufav), mandater = 0, .groups = "drop")
blok_aar <- bind_rows(panel %>% select(medie, aar, blok, n, fav, ufav, mandater), andre_blok) %>% filter(blok != "Midten") %>% group_by(medie, aar) %>%
  summarise(syn_v = 100 * sum(n[blok == "Venstreorienterede"]) / sum(n),
            mand_v = 100 * sum(mandater[blok == "Venstreorienterede"]) / sum(mandater),
            nf_v = (sum(fav[blok == "Venstreorienterede"]) - sum(ufav[blok == "Venstreorienterede"])) / sum(n[blok == "Venstreorienterede"]),
            nf_h = (sum(fav[blok == "Højreorienterede"]) - sum(ufav[blok == "Højreorienterede"])) / sum(n[blok == "Højreorienterede"]), .groups = "drop") %>%
  mutate(syn_forskel = syn_v - mand_v, nf_forskel = nf_v - nf_h)
linje <- function(y, ylab, note) ggplot(blok_aar, aes(aar, .data[[y]], colour = medie, shape = medie, linetype = medie)) +
  geom_hline(yintercept = 0, colour = "#8a8a84", linewidth = 0.4) + geom_line(linewidth = 0.6) + geom_point(size = 1.6) +
  scale_colour_manual(values = FARVE_MEDIE, labels = MEDIENAVN) + scale_shape_manual(values = FORM_MEDIE, labels = MEDIENAVN) +
  scale_linetype_manual(values = c(DR = 1, TV2 = 2, JP = 3), labels = MEDIENAVN) + scale_x_continuous(breaks = seq(2005, 2025, 5)) +
  labs(x = NULL, y = ylab, caption = paste(note, kilde)) + tema
gem("H4a_synlighed_blokke_over_tid.png", linje("syn_forskel", "Venstreorienteredes andel af omtaler\nminus andel af mandater (procentpoint)",
  "Note: Venstreorienterede = EL, ALT, SF, S og RV. Højreorienterede = V, K, DF, LA, NB, DD og KD. Omtaler af blokken som helhed (fx ’rød blok’ eller ’oppositionen’), andre røde (fx Frie Grønne og løsgængere fra røde partier) og andre blå (fx Stram Kurs og løsgængere fra blå partier) tælles med i omtaler og tone, men har ingen mandater. M indgår ikke.\nMandattallet er gennemsnittet over årets måneder. Over 0 = venstreorienterede partier er mere synlige end deres størrelse.\n"))

# ============ H4b: tone pr. parti i de tre medier ============
h4b <- panel %>% group_by(medie, parti) %>% nf() %>% filter(n >= 20) %>% mutate(parti = factor(parti, rev(partiorden)))
p <- ggplot(h4b, aes(nf, parti, colour = medie, shape = medie)) +
  geom_vline(xintercept = 0, colour = "#8a8a84", linewidth = 0.4) +
  geom_point(size = 2.3) + scale_colour_manual(values = FARVE_MEDIE, labels = MEDIENAVN) + scale_shape_manual(values = FORM_MEDIE, labels = MEDIENAVN) +
  labs(x = "Nettofavorabilitet (-1 til 1)", y = "Partier fra venstre (øverst) mod højre",
       caption = paste("Note: NF = (favorable - ufavorable) / alle omtaler. Hele perioden.\n", kilde)) + tema +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#e4e4e0", linewidth = 0.3))
gem("H4b_tone_partier_medier.png", p, h = 11)
gem("H4b_tone_blokke_over_tid.png", linje("nf_forskel", "Nettofavorabilitet: venstreorienterede\nminus højreorienterede",
  "Note: Venstreorienterede = EL, ALT, SF, S og RV. Højreorienterede = V, K, DF, LA, NB, DD og KD. Omtaler af blokken som helhed (fx ’rød blok’ eller ’oppositionen’), andre røde (fx Frie Grønne og løsgængere fra røde partier) og andre blå (fx Stram Kurs og løsgængere fra blå partier) tælles med i omtaler og tone, men har ingen mandater. M indgår ikke.\nOver 0 = venstreorienterede partier omtales mere favorabelt end højreorienterede.\n"))

# Analyse II: sammenhængen med ideologi i de tre medier (kontrolleret for mandater og regeringsstatus)
p <- ggplot(res %>% filter(term == "ideologi") %>% mutate(medie = factor(medie, rev(MEDIER))), aes(est, medie)) +
  geom_vline(xintercept = 0, colour = "#8a8a84", linewidth = 0.4) +
  geom_segment(aes(x = 0, xend = est, yend = medie), colour = "#b5b5ae", linewidth = 0.6) +
  geom_point(size = 2.2, colour = "#1f1f1e") + facet_wrap(~afh, scales = "free_x") + scale_x_continuous(n.breaks = 3) + scale_y_discrete(labels = MEDIENAVN) +
  labs(x = "Koefficient for ideologi (+1 mod højre på CHES-skalaen)", y = NULL,
       caption = "Note: Koefficient for ideologi fra samme model som i analyse I, estimeret for hvert medie, når mandatandel og regeringsstatus holdes konstant. Negativ koefficient = venstreorienterede partier er mere synlige, omtales mere favorabelt eller har emner tættere på mediets. Populationsdata, så ingen konfidensintervaller. Emneoverlap kun januar 2005 til maj 2019.") + tema +
  theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#e4e4e0", linewidth = 0.3), panel.spacing = unit(2, "lines"))
gem("Model_analyse2_ideologi_medier.png", p, b = 18, h = 8)

print(res %>% mutate(est = round(est, 3)), n = 30)
cat("Grafer gemt i grafer_analyse/\n")

# ============ Alle grafer og tabeller samlet i ét Excel-ark ============
# Ét faneblad pr. graf: titel, note, tallene bag grafen og selve grafen. Dertil en oversigt og modeltabellerne.
suppressPackageStartupMessages(library(openxlsx))
mnavn <- function(x) unname(MEDIENAVN[as.character(x)])
status <- function(x) ifelse(x == 1, "Regering", "Uden for regering")
r3 <- function(d) d %>% mutate(across(where(is.numeric), ~round(.x, 3)))
noter <- list(syn = "Synlighed = partiets andel af alle partiomtaler i mediet (%). Ratio = synlighed / mandatandel (1 = synlighed proportionel med mandater).",
              nf = "Nettofavorabilitet (NF) = (favorable - ufavorable omtaler) / alle omtaler, fra -1 til 1.",
              eo = note_eo, mod = "OLS-koefficienter på parti-måneder (partier med mandater). Populationsdata, så ingen standardfejl, konfidensintervaller eller p-værdier. Koefficienterne beskriver sammenhænge, når de to andre forklaringer holdes konstante. Tonemodellen er vægtet med antal omtaler, hvor hver måned vejer lige meget.")
ark <- list(
  list("H1a", "Synlighed og mandater, ét punkt pr. parti (DR)", "H1a_synlighed_mandater_DR.png",
       "Gennemsnit over hele perioden. Andel af mandater = gennemsnitlig andel af de 175 mandater (0 i måneder uden for Folketinget). Andel af omtaler = andel af alle partiomtaler i DR. Stiplet linje = synlighed proportionel med mandater.",
       h1a_s %>% transmute(Parti = as.character(parti), `Andel af mandater (%)` = `Andel af mandater`, `Andel af omtaler i DR (%)` = `Andel af omtaler i DR`, Omtaler)),
  list("H1a dækningsgrad", "Partistørrelse og dækningsgrad (DR)", "H1a_daekningsgrad_stoerrelse_DR.png",
       "Gennemsnit over hele perioden. Dækningsgrad = andel af omtaler i DR / gennemsnitlig andel af mandater (1 = omtale svarende til størrelse). KD indgår ikke.",
       h1a_d %>% transmute(Parti = as.character(parti), `Andel af mandater (%)` = `Andel af mandater`, `Andel af omtaler i DR (%)` = `Andel af omtaler i DR`, Dækningsgrad = Daekningsgrad)),
  list("H1a valgperioder", "Synlighed og mandater pr. valgperiode (DR)", "H1a_synlighed_mandater_paneler_DR.png", noter$syn,
       h1a_p %>% arrange(periode, desc(mandatandel)) %>% transmute(Valgperiode = as.character(periode), Parti = parti, Status = status, `Mandatandel (%)` = mandatandel, `Synlighed (%)` = synlighed)),
  list("H1a over tid", "Sammenhæng mellem mandater og synlighed år for år (DR)", "H1a_korrelation_over_tid_DR.png", noter$syn,
       h1a_aar %>% transmute(År = aar, Korrelation = korrelation, `Partier med mandater` = partier)),
  list("H1a bilag", "Synlighed og mandater pr. valgperiode og regeringsstatus (DR)", "H1a_synlighed_mandater_valgperioder_DR.png", noter$syn,
       h1a %>% transmute(Parti = parti, `Valgperiode fra` = valgdato, Status = status(regering), `Mandatandel (%)` = mandatandel, `Synlighed (%)` = synlighed, Ratio = ratio, Omtaler = n)),
  list("H1a søjler", "Andel af mandater og andel af omtaler pr. parti (DR)", "H1a_synlighed_mandater_soejler_DR.png",
       "Gennemsnit over hele perioden. Andel af mandater = gennemsnitlig andel af de 175 mandater (0 i måneder uden for Folketinget). Andel af omtaler = andel af alle partiomtaler i DR.",
       h1a_s %>% transmute(Parti = as.character(parti), `Andel af mandater (%)` = `Andel af mandater`, `Andel af omtaler i DR (%)` = `Andel af omtaler i DR`, Omtaler)),
  list("H1b", "Synlighed i og uden for regering (DR)", "H1b_synlighed_regering_DR.png", noter$syn,
       h1b_plot %>% transmute(Parti = as.character(parti), Status = status(regering), `Synlighed (%)` = synlighed, `Mandatandel (%)` = mandatandel, Ratio = ratio, Omtaler = n)),
  list("H1c", "Synlighed og ideologi, kun uden for regering (DR)", "H1c_synlighed_ideologi_DR.png", noter$syn,
       h1c %>% arrange(parti) %>% transmute(Parti = as.character(parti), Blok = blok, `Ideologi (CHES)` = ideologi, `Synlighed (%)` = synlighed, `Mandatandel (%)` = mandatandel, Ratio = ratio, Omtaler = n)),
  list("H1c status partier", "Synlighed og ideologi i og uden for regering, partier (DR)", "H1c_synlighed_ideologi_status_partier_DR.png", noter$syn,
       h1c_p %>% arrange(status, parti) %>% transmute(Status = as.character(status), Parti = as.character(parti), Blok = blok, `Synlighed (%)` = synlighed, `Mandatandel (%)` = mandatandel, Ratio = ratio, Omtaler = n)),
  list("H1c status punkter", "Synlighed i og uden for regering, ét punkt pr. status (DR)", "H1c_synlighed_ideologi_status_punkter_DR.png", noter$syn,
       h1c_p %>% arrange(parti, status) %>% transmute(Parti = as.character(parti), Blok = blok, Status = as.character(status), Ratio = ratio, Omtaler = n)),
  list("H1c status blokke", "Synlighed i og uden for regering, blokke (DR)", "H1c_synlighed_blokke_status_DR.png", noter$syn,
       h1c_b %>% arrange(status, blok) %>% transmute(Status = as.character(status), Blok = as.character(blok), `Synlighed (%)` = synlighed, `Mandatandel (%)` = mandatandel, Ratio = ratio, `95%-interval, nedre` = lo, `95%-interval, øvre` = hi, Omtaler = n)),
  list("Bilag tone over tid", "Tone år for år pr. parti (DR), bilag", "Bilag_tone_over_tid_partier_DR.png", noter$nf,
       tone_aar %>% filter(parti %in% tone_partier) %>% arrange(factor(parti, blokorden), aar) %>% transmute(Parti = parti, År = aar, NF = nf, Omtaler = n)),
  list("H2 tonefordeling", "Fordeling af tone pr. parti (DR)", "H2_tonefordeling_partier_DR.png", noter$nf,
       tone_ford %>% arrange(desc(parti), tone) %>% transmute(Parti = as.character(parti), Tone = as.character(tone), `Andel (%)` = andel, Omtaler = n)),
  list("H2a", "Tone i og uden for regering (DR)", "H2a_tone_regering_DR.png", noter$nf,
       h2a_plot %>% transmute(Parti = as.character(parti), Status = status(regering), NF = nf, Omtaler = n)),
  list("H2b", "Tone og ideologi, kun uden for regering (DR)", "H2b_tone_ideologi_DR.png", noter$nf,
       h2b %>% arrange(parti) %>% transmute(Parti = as.character(parti), Blok = blok, NF = nf, Omtaler = n)),
  list("H2b status punkter", "Tone i og uden for regering, partier fra venstre mod højre (DR)", "H2b_tone_ideologi_status_punkter_DR.png", noter$nf,
       h2b_p %>% arrange(desc(parti), status) %>% transmute(Parti = as.character(parti), Blok = blok, Status = as.character(status), NF = nf, Omtaler = n)),
  list("H2b status partier", "Tone og ideologi i og uden for regering, partier (DR)", "H2b_tone_ideologi_status_partier_DR.png", noter$nf,
       h2b_s %>% arrange(status, parti) %>% transmute(Status = as.character(status), Parti = as.character(parti), Blok = blok, NF = nf, Omtaler = n)),
  list("H2 tone sorteret", "Tone pr. parti sorteret fra mindst til mest kritisk (DR)", "H2_tone_sorteret_partier_DR.png", noter$nf,
       h2_sort %>% transmute(Parti = as.character(parti), Blok = blok, NF = nf, Omtaler = n)),
  list("H2 blokke over tid", "Blokkenes tone over tid, fire kategorier og netto (DR)", "H2_tone_blokke_over_tid_DR.png", noter$nf,
       blok_tone %>% arrange(blok, aar) %>% transmute(Blok = blok, År = aar, `Favorable (%)` = Favorabel, `Neutrale (%)` = Neutral, `Ambivalente (%)` = Ambivalent, `Ufavorable (%)` = Ufavorabel, NF = Nettofavorabilitet, Omtaler = n)),
  list("H2 blokke tid samlet", "Blokkenes tone over tid, alle mål i én graf (DR)", "H2_tone_blokke_over_tid_samlet_DR.png", noter$nf,
       blok_tone %>% arrange(blok, aar) %>% transmute(Blok = blok, År = aar, `Favorable (%)` = Favorabel, `Neutrale (%)` = Neutral, `Ambivalente (%)` = Ambivalent, `Ufavorable (%)` = Ufavorabel, `Netto (procentpoint)` = Favorabel - Ufavorabel, Omtaler = n)),
  list("H2 NF blokke over tid", "Blokkenes nettofavorabilitet over tid (DR)", "H2_nettofavorabilitet_blokke_over_tid_DR.png", noter$nf,
       blok_tone %>% arrange(aar, blok) %>% transmute(År = aar, Blok = blok, NF = Nettofavorabilitet, Omtaler = n)),
  list("H2b status blokke", "Tone i og uden for regering, blokke (DR)", "H2b_tone_blokke_status_DR.png", noter$nf,
       h2b_b %>% arrange(status, blok) %>% transmute(Status = as.character(status), Blok = as.character(blok), NF = nf, `95%-interval, nedre` = lo, `95%-interval, øvre` = hi, Omtaler = n)),
  list("H3a valgperioder", "Emneoverlap og mandater pr. valgperiode (DR)", "H3a_emneoverlap_mandater_valgperioder_DR.png", noter$eo,
       h3a_v %>% arrange(valgdato, desc(mandatandel)) %>% transmute(Valgperiode = periode, Parti = parti, `Mandatandel ved valget (%)` = mandatandel, Emneoverlap = overlap, Måneder = maaneder, Korrelation = r)),
  list("H3 S over tid", "S' emneoverlap med DR måned for måned (DR)", "H3_emneoverlap_S_over_tid_DR.png", noter$eo,
       s_eo %>% transmute(Måned = format(maaned, "%Y-%m"), Status = ifelse(regering == 1, "Regering", "Uden for regering"), Emneoverlap = overlap, `Glidende gennemsnit (6 mdr.)` = as.numeric(glat))),
  list("H3a partier", "Emneoverlap og mandater, ét punkt pr. parti (DR)", "H3a_emneoverlap_mandater_partier_DR.png", noter$eo,
       h3a_p %>% arrange(desc(mandatandel)) %>% transmute(Parti = parti, Blok = blok, `Mandatandel (%)` = mandatandel, Emneoverlap = overlap, Måneder = maaneder)),
  list("H3a", "Emneoverlap og mandater (DR)", "H3a_emneoverlap_mandater_DR.png", noter$eo,
       h3a %>% transmute(Parti = parti, `Valgperiode fra` = valgdato, Status = status(regering), `Mandatandel (%)` = mandatandel, Emneoverlap = overlap, Måneder = maaneder)),
  list("H3b", "Emneoverlap i og uden for regering (DR)", "H3b_emneoverlap_regering_DR.png", noter$eo,
       h3b_plot %>% transmute(Parti = as.character(parti), Status = status(regering), Emneoverlap = overlap, Måneder = maaneder)),
  list("H3c", "Emneoverlap og ideologi, kun uden for regering (DR)", "H3c_emneoverlap_ideologi_DR.png", noter$eo,
       h3c %>% arrange(parti) %>% transmute(Parti = as.character(parti), Blok = blok, Emneoverlap = overlap, Måneder = maaneder)),
  list("Model I", "Samlet model for DR", "Model_analyse1_DR.png", noter$mod,
       res %>% filter(medie == "DR") %>% transmute(Mål = as.character(afh), Forklaring = termnavn[term], Koefficient = est, `Parti-måneder` = n, Partier = partier)),
  list("H3c samlet", "Emneoverlap pr. parti og blok, hele perioden (DR)", "H3c_emneoverlap_partier_samlet_DR.png", noter$eo,
       h3c_s %>% arrange(parti) %>% transmute(Parti = as.character(parti), Blok = blok, Emneoverlap = overlap, Måneder = maaneder)),
  list("H3c blokke over tid", "Blokkenes emneoverlap over tid (DR)", "H3c_emneoverlap_blokke_over_tid_DR.png", noter$eo,
       blok_eo_tid %>% transmute(Måned = format(maaned, "%Y-%m"), Blok = as.character(blok), Emneoverlap = overlap, `Glidende gennemsnit (6 mdr.)` = glat)),
  list("H3c status partier", "Emneoverlap i og uden for regering, partier (DR)", "H3c_emneoverlap_ideologi_status_partier_DR.png", noter$eo,
       h3c_p %>% arrange(status, parti) %>% transmute(Status = as.character(status), Parti = as.character(parti), Blok = blok, Emneoverlap = overlap, `95%-interval, nedre` = lo, `95%-interval, øvre` = hi, Måneder = maaneder)),
  list("H3c status blokke", "Emneoverlap samlet, i og uden for regering, blokke (DR)", "H3c_emneoverlap_blokke_status_DR.png", noter$eo,
       h3c_b %>% arrange(status, blok) %>% transmute(Status = as.character(status), Blok = as.character(blok), Emneoverlap = overlap, `95%-interval, nedre` = lo, `95%-interval, øvre` = hi, Måneder = maaneder)),
  list("H4a partier", "Synlighed pr. parti i de tre medier", "H4a_synlighed_partier_medier.png", noter$syn,
       h4a %>% arrange(desc(parti), medie) %>% transmute(Parti = as.character(parti), Medie = mnavn(medie), `Synlighed (%)` = synlighed, `Mandatandel (%)` = mandatandel, Ratio = ratio, Omtaler = n)),
  list("H4a over tid", "Venstreorienterede partiers synlighed minus mandatandel", "H4a_synlighed_blokke_over_tid.png",
       paste(noter$syn, "Venstreorienterede = EL, ALT, SF, S og RV. Højreorienterede = V, K, DF, LA, NB, DD og KD. Omtaler af blokken som helhed (fx ’rød blok’ eller ’oppositionen’), andre røde (fx Frie Grønne og løsgængere fra røde partier) og andre blå (fx Stram Kurs og løsgængere fra blå partier) tælles med i omtaler og tone, men har ingen mandater. M indgår ikke."),
       blok_aar %>% arrange(medie, aar) %>% transmute(År = aar, Medie = mnavn(medie), `Venstre: andel af omtaler (%)` = syn_v, `Venstre: andel af mandater (%)` = mand_v, `Forskel (procentpoint)` = syn_forskel)),
  list("H4b partier", "Tone pr. parti i de tre medier", "H4b_tone_partier_medier.png", noter$nf,
       h4b %>% arrange(desc(parti), medie) %>% transmute(Parti = as.character(parti), Medie = mnavn(medie), NF = nf, Omtaler = n)),
  list("H4b over tid", "Tone: venstreorienterede minus højreorienterede", "H4b_tone_blokke_over_tid.png",
       paste(noter$nf, "Venstreorienterede = EL, ALT, SF, S og RV. Højreorienterede = V, K, DF, LA, NB, DD og KD. Omtaler af blokken som helhed (fx ’rød blok’ eller ’oppositionen’), andre røde (fx Frie Grønne og løsgængere fra røde partier) og andre blå (fx Stram Kurs og løsgængere fra blå partier) tælles med i omtaler og tone, men har ingen mandater. M indgår ikke."),
       blok_aar %>% arrange(medie, aar) %>% transmute(År = aar, Medie = mnavn(medie), `NF venstre` = nf_v, `NF højre` = nf_h, Forskel = nf_forskel)),
  list("H4c partier", "Emneoverlap pr. parti i de tre medier", "H4c_emneoverlap_partier_medier.png", noter$eo,
       h4c %>% arrange(desc(parti), medie) %>% transmute(Parti = as.character(parti), Medie = mnavn(medie), Emneoverlap = overlap, Måneder = maaneder)),
  list("H4c over tid", "Emneoverlap: venstreorienterede minus højreorienterede", "H4c_emneoverlap_blokke_over_tid.png",
       paste(noter$eo, "Venstreorienterede = EL, ALT, SF, S og RV. Højreorienterede = V, K, DF, LA og KD."),
       blok_eo %>% arrange(medie, aar) %>% transmute(År = aar, Medie = mnavn(medie), `Overlap venstre` = Venstreorienterede, `Overlap højre` = Højreorienterede, Forskel = eo_forskel)),
  list("Model II", "Ideologi i de tre medier", "Model_analyse2_ideologi_medier.png", noter$mod,
       res %>% transmute(Mål = as.character(afh), Medie = mnavn(medie), Forklaring = termnavn[term], Koefficient = est, `Parti-måneder` = n, Partier = partier) %>% arrange(Mål, Forklaring, Medie)))

wb <- createWorkbook(); modifyBaseFont(wb, fontName = "Times New Roman", fontSize = 11)
fed <- createStyle(textDecoration = "bold", fontSize = 13); hoved <- createStyle(textDecoration = "bold", border = "bottom")
kursiv <- createStyle(textDecoration = "italic", wrapText = TRUE, valign = "top")
addWorksheet(wb, "Oversigt")
writeData(wb, "Oversigt", "Grafer og tabeller til analysen", startRow = 1); addStyle(wb, "Oversigt", fed, 1, 1)
writeData(wb, "Oversigt", kilde, startRow = 2)
oversigt <- tibble(Faneblad = sapply(ark, `[[`, 1), Indhold = sapply(ark, `[[`, 2), Graf = sapply(ark, `[[`, 3))
writeData(wb, "Oversigt", oversigt, startRow = 4, headerStyle = hoved); setColWidths(wb, "Oversigt", 1:3, c(16, 58, 42))
note_stil <- createStyle(wrapText = TRUE, valign = "top", fontSize = 10)
for (a in ark) {
  navn <- a[[1]]; d <- r3(a[[5]]); info <- GRAF_INFO[[a[[3]]]]; addWorksheet(wb, navn)
  writeData(wb, navn, a[[2]], startRow = 1); addStyle(wb, navn, fed, 1, 1)
  # Graf (billede uden note) fra række 3; standardkolonne ca. 1,69 cm bred og standardrække ca. 0,53 cm høj
  bkol <- ceiling(info$b / 1.69); hraek <- ceiling(info$h / 0.53)
  insertImage(wb, navn, file.path("grafer_analyse/uden_note", a[[3]]), startRow = 3, startCol = 1, width = info$b, height = info$h, units = "cm")
  # Redigerbar note lige under grafen
  nr <- 3 + hraek + 1
  writeData(wb, navn, paste0("Note: ", sub("^Note: *", "", info$note)), startRow = nr)
  mergeCells(wb, navn, cols = 1:bkol, rows = nr); addStyle(wb, navn, note_stil, rows = nr, cols = 1)
  setRowHeights(wb, navn, nr, 14 * ceiling(nchar(info$note) / (bkol * 11)) + 6)
  # Tallene bag grafen til højre for grafen
  writeData(wb, navn, "Tal bag grafen", startRow = 3, startCol = bkol + 2); addStyle(wb, navn, fed, 3, bkol + 2)
  writeData(wb, navn, d, startRow = 4, startCol = bkol + 2, headerStyle = hoved)
  setColWidths(wb, navn, bkol + 1 + seq_len(ncol(d)), "auto")
}
saveWorkbook(wb, "grafer_analyse/Analyse_grafer_og_tabeller.xlsx", overwrite = TRUE)
cat("Excel-ark gemt: grafer_analyse/Analyse_grafer_og_tabeller.xlsx\n")
ark <- lapply(ark, function(a) { if (is.character(a[[3]]) && grepl(VAEGTET, a[[3]])) a[[4]] <- paste(a[[4]], note_vgt); a })
saveRDS(ark, "grafer_analyse/graf_data.rds")   # bruges af excel_grafer.R til redigerbare Excel-diagrammer
