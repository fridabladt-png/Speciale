# ============================================================
# GRAFER TIL ANALYSE 2: RØD OG BLÅ BLOK I DR, TV 2, POLITIKEN OG JYLLANDS-POSTEN (H4a-c)
# ============================================================
# Samme mål og definitioner som analyse 1: databehandlingen hentes direkte fra analyse_grafer.R (afsnittene før H1a og
# afsnittet om emneoverlap), kun med flere medier. Politiken slås fra ved at fjerne det fra MEDIER2.
# Køres fra R-mappen: Rscript analyse2_grafer.R
# Resultat: grafer_analyse2/*.png, grafer_analyse2/uden_note/*.png og grafer_analyse2/Analyse2_grafer_og_tabeller.xlsx
MEDIER2 <- c("DR", "TV2", "Politiken", "JP")
NAVN2 <- c(DR = "DR", TV2 = "TV 2", Politiken = "Politiken", JP = "Jyllands-Posten")[MEDIER2]
dir.create("grafer_analyse2/uden_note", recursive = TRUE, showWarnings = FALSE)

src <- readLines("analyse_grafer.R", encoding = "UTF-8")
hent <- function(fra, til) { a <- grep(fra, src)[1]; b <- grep(til, src)[1]; stopifnot(!is.na(a), !is.na(b), b > a); src[a:(b - 1)] }
kode <- c(hent("^suppressPackageStartupMessages", "^# =+ H1a: synlighed"), hent("^CAP_EMNER <-", "^# H3a: emneoverlap og mandater"))
kode <- sub("^MEDIER <- .*", "MEDIER <- MEDIER2", sub("^MEDIENAVN <- .*", "MEDIENAVN <- NAVN2", kode))
kode <- kode[!grepl("^saveRDS\\(panel", kode)]
kode <- gsub('"grafer_analyse', '"grafer_analyse2', kode, fixed = TRUE)
eval(parse(text = kode, encoding = "UTF-8"))

BLOK <- c("Venstreorienterede", "Højreorienterede"); STATUS <- c("Samlet", "Regering", "Uden for regering")
som_medie <- function(x) factor(unname(MEDIENAVN[as.character(x)]), unname(MEDIENAVN))
kom <- function(x, d = 2) trimws(format(round(x, d), nsmall = d, decimal.mark = ","))
st <- function(x) ifelse(x == 1, "Regering", "Uden for regering")

# ---------- Månedsdata pr. medie, blok og regeringsstatus (inkl. RB/BB og andre røde/blå som i analyse 1) ----------
tot <- bind_rows(panel %>% select(medie, maaned, n), ekstra_blok %>% select(medie, maaned, n)) %>% group_by(medie, maaned) %>% summarise(n_total = sum(n), .groups = "drop")
syn0 <- bind_rows(panel %>% filter(mandater > 0, blok != "Midten") %>% select(medie, maaned, blok, regering, n, mandatandel),
                  ekstra_blok %>% transmute(medie, maaned, blok, regering, n, mandatandel = 0))
syn_m <- bind_rows(syn0 %>% mutate(status = "Samlet"), syn0 %>% mutate(status = st(regering))) %>%
  group_by(medie, maaned, blok, status) %>% summarise(n = sum(n), mandat = sum(mandatandel), .groups = "drop") %>% left_join(tot, by = c("medie", "maaned"))
ton0 <- bind_rows(panel %>% filter(blok != "Midten") %>% select(medie, maaned, blok, regering, n, fav, ufav), ekstra_blok %>% select(medie, maaned, blok, regering, n, fav, ufav))
ton_m <- bind_rows(ton0 %>% mutate(status = "Samlet"), ton0 %>% mutate(status = st(regering))) %>%
  group_by(medie, maaned, blok, status) %>% summarise(across(c(n, fav, ufav), sum), .groups = "drop")
eo_m <- panel_eo %>% filter(blok != "Midten") %>% group_by(medie, maaned, blok) %>% summarise(s = sum(overlap), k = n(), .groups = "drop") %>% mutate(status = "Samlet")

# Målene, med vægt w pr. måned (w = 1 giver tallene; w = antal gange måneden er trukket i bootstrap)
# n, fav og ufav er allerede vægtet i analyse_grafer.R, så hver måned vejer lige meget (se "VÆGTNING" dér). Ellers bestemmer det enkelte
# medies antal omtaler, hvilke år der tæller mest: DR har flest omtaler i 2012-2014 (rød regering), TV 2 og JP flest i 2005-2016.
f_syn <- function(d, w) 100 * sum(w * d$n) / sum(w * d$n_total) / (sum(w * d$mandat) / sum(w))
f_ton <- function(d, w) (sum(w * d$fav) - sum(w * d$ufav)) / sum(w * d$n)
uvaegtet <- function(d) if (!"n" %in% names(d)) d else d %>% left_join(maanedsvaegt %>% select(medie, maaned, vgt), by = c("medie", "maaned")) %>% mutate(across(any_of(c("n", "n_total", "fav", "ufav")), ~.x / vgt))   # til sammenligningen i arket Vægtning
f_eo  <- function(d, w) sum(w * d$s) / sum(w * d$k)
gruppe <- c("medie", "blok", "status")
niveau <- function(d, f) d %>% group_by(across(all_of(gruppe))) %>% group_modify(~tibble(v = f(.x, rep(1, nrow(.x))))) %>% ungroup() %>%
  mutate(blok = factor(blok, BLOK), status = factor(status, STATUS))
aarlig <- function(d, f) d %>% filter(status == "Samlet") %>% mutate(aar = as.integer(format(maaned, "%Y"))) %>% group_by(medie, blok, aar) %>%
  group_modify(~tibble(v = f(.x, rep(1, nrow(.x))))) %>% ungroup() %>% mutate(blok = factor(blok, BLOK))

# Hypotesetesten: (rød - blå i DR) minus (rød - blå i det andet medie). Bootstrap over måneder; de samme måneder trækkes i alle medier
test <- function(d, f, B = 2000) {
  set.seed(2026); mm <- sort(unique(d$maaned)); W <- rmultinom(B, length(mm), rep(1, length(mm))); rownames(W) <- as.character(mm)
  g <- d %>% group_by(across(all_of(gruppe))) %>% group_split()
  bt <- lapply(g, function(x) { ww <- W[as.character(x$maaned), , drop = FALSE]; apply(ww, 2, function(w) f(x, w)) })
  pk <- lapply(g, function(x) f(x, rep(1, nrow(x)))); nm <- sapply(g, function(x) paste(x$medie[1], x$blok[1], x$status[1], sep = "|"))
  names(bt) <- names(pk) <- nm
  ud <- list()
  for (s in intersect(STATUS, d$status)) { dif <- function(l, m) l[[paste(m, BLOK[1], s, sep = "|")]] - l[[paste(m, BLOK[2], s, sep = "|")]]
    for (m in MEDIER) { a <- dif(bt, m); q <- if (m == "DR") c(NA, NA) else quantile(dif(bt, "DR") - a, c(.025, .975))
      ud[[length(ud) + 1]] <- tibble(Status = s, Medie = unname(MEDIENAVN[m]), `Rød blok` = pk[[paste(m, BLOK[1], s, sep = "|")]], `Blå blok` = pk[[paste(m, BLOK[2], s, sep = "|")]],
        `Rød - blå` = dif(pk, m), `Nedre` = quantile(a, .025), `Øvre` = quantile(a, .975), `DR minus mediet` = if (m == "DR") NA else dif(pk, "DR") - dif(pk, m), `DR-forskel nedre` = q[1], `DR-forskel øvre` = q[2]) } }
  bind_rows(ud)
}
res <- list(H4a = list(d = syn_m, f = f_syn), H4b = list(d = ton_m, f = f_ton), H4c = list(d = eo_m, f = f_eo))
for (h in names(res)) { res[[h]]$niv <- niveau(res[[h]]$d, res[[h]]$f); res[[h]]$aar <- aarlig(res[[h]]$d, res[[h]]$f); res[[h]]$niv_sum <- niveau(uvaegtet(res[[h]]$d), res[[h]]$f); res[[h]]$test <- test(res[[h]]$d, res[[h]]$f) }

# ---------- Grafer ----------
note_blok <- "Venstreorienterede = EL, ALT, SF, S og RV. Højreorienterede = V, K, DF, LA, NB, DD og KD. M indgår ikke."
note_blok_eo <- "Venstreorienterede = EL, ALT, SF, S og RV. Højreorienterede = V, K, DF, LA og KD."
note_ekstra <- "Omtaler af blokken som helhed og andre røde/blå partier og løsgængere tælles med."
k_syn <- "Kilde: Egen kodning med Claude Haiku. Mandater: Danmarks Statistik."; k_ton <- "Kilde: Egen kodning med Claude Haiku."
k_eo <- "Emneoverlap: 0 = ingen fælles emner, 1 = identisk emnefordeling. Januar 2005 - maj 2019. Kilde: Egen kodning med Claude Haiku. Valgprogrammer: CAP (Green-Pedersen 2019)."
FB <- FARVE_BLOK[BLOK]
blaa <- function(til) reg %>% filter(!sapply(partier, function(x) "S" %in% x)) %>% transmute(fra = pmax(fra, as.Date("2005-01-01")), til = pmin(til, as.Date(til))) %>% filter(til > fra) %>%
  mutate(across(c(fra, til), ~as.numeric(format(.x, "%Y")) + (as.numeric(format(.x, "%j")) - 1) / 365))
soejler <- function(x, ylab, note, nul = NULL) {
  p <- ggplot(x %>% mutate(medie = som_medie(medie)), aes(medie, v, fill = blok))
  if (!is.null(nul)) p <- p + geom_hline(yintercept = nul, linetype = if (nul == 0) 1 else 2, colour = "#8a8a84", linewidth = 0.4)
  neg <- all(x$v < 0)
  p <- p + geom_col(width = 0.65, position = position_dodge(width = 0.72)) +
    (if (neg) geom_text(aes(label = kom(v)), position = position_dodge(width = 0.72), vjust = 1.4, family = "Times", size = 3)
     else geom_text(aes(label = kom(v), colour = blok), position = position_dodge(width = 0.72), vjust = 1.6, family = "Times", size = 3, show.legend = FALSE)) +
    scale_colour_manual(values = setNames(c("white", "#1f1f1e"), BLOK)) +
    scale_fill_manual(values = FB) + scale_y_continuous(labels = function(y) kom(y, if (neg) 2 else 1), expand = expansion(mult = if (neg) c(0.1, 0) else c(0, 0.1))) +
    labs(x = NULL, y = ylab, caption = note) + tema + theme(strip.text = element_text(size = 11))
  if (n_distinct(x$status) > 1) p <- p + facet_wrap(~status, ncol = 1)
  p
}
linjer_blok <- function(x, ylab, note, til, d = 1, nul = NULL, trin = 0.1) {
  p <- ggplot(x %>% mutate(medie = som_medie(medie)), aes(aar + 0.5, v, colour = blok, linetype = blok, shape = blok)) +
    geom_rect(data = blaa(til), aes(xmin = fra, xmax = til, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = "#eeeeea") + (if (as.Date(til) > as.Date("2022-12-15")) svm_striber())
  if (!is.null(nul)) p <- p + geom_hline(yintercept = nul, linetype = if (nul == 0) 1 else 2, colour = "#8a8a84", linewidth = 0.4)
  p + geom_line(linewidth = 0.6) + geom_point(size = 1.3) + facet_wrap(~medie, ncol = 2) +
    scale_colour_manual(values = setNames(c("#1f1f1e", "#8a8a84"), BLOK)) + scale_linetype_manual(values = setNames(c(1, 2), BLOK)) + scale_shape_manual(values = setNames(c(16, 17), BLOK)) +
    scale_x_continuous(breaks = seq(2005, 2025, 5)) + scale_y_continuous(breaks = function(l) seq(ceiling(l[1] / trin) * trin, l[2], trin), labels = function(y) kom(y, d)) + labs(x = NULL, y = ylab, caption = note) + tema + theme(panel.spacing = unit(1, "lines"))
}
forskel <- function(x) x %>% pivot_wider(names_from = blok, values_from = v) %>% mutate(forskel = .data[[BLOK[1]]] - .data[[BLOK[2]]])
F4 <- c(DR = "#000000", TV2 = "#4a4a47", Politiken = "#7a7a75", JP = "#4a4a47")[MEDIER]   # sort/hvid: medierne skelnes på punktform og linjetype
linjer_forskel <- function(x, ylab, note, til, d = 1, trin = 0.5) {
  z <- forskel(x) %>% mutate(medie = factor(medie, MEDIER))
  ggplot(z, aes(aar + 0.5, forskel, colour = medie, fill = medie, shape = medie, linetype = medie, linewidth = medie)) +
    geom_rect(data = blaa(til), aes(xmin = fra, xmax = til, ymin = -Inf, ymax = Inf), inherit.aes = FALSE, fill = "#eeeeea") + (if (as.Date(til) > as.Date("2022-12-15")) svm_striber()) +
    geom_hline(yintercept = 0, colour = "#8a8a84", linewidth = 0.4) + geom_line() + geom_point(size = 2, stroke = 0.5) +
    scale_colour_manual(values = F4, labels = MEDIENAVN) + scale_fill_manual(values = c(DR = "#000000", TV2 = "white", Politiken = "#a5a59f", JP = "white")[MEDIER], labels = MEDIENAVN) + scale_shape_manual(values = c(DR = 21, TV2 = 24, Politiken = 22, JP = 23)[MEDIER], labels = MEDIENAVN) +
    scale_linetype_manual(values = c(DR = "solid", TV2 = "22", Politiken = "solid", JP = "12")[MEDIER], labels = MEDIENAVN) + scale_linewidth_manual(values = c(DR = 0.9, TV2 = 0.6, Politiken = 0.6, JP = 0.6)[MEDIER], labels = MEDIENAVN) +
    scale_x_continuous(breaks = seq(2005, 2025, 5)) + scale_y_continuous(breaks = function(l) seq(ceiling(l[1] / trin) * trin, l[2], trin), labels = function(y) kom(y, d)) + labs(x = NULL, y = ylab, caption = note) + tema
}
gr <- "Grå baggrund = blå statsminister."
gr_svm <- paste(gr, "Stribet baggrund = SVM-regeringen.")
# H4a
n1 <- paste("Note: Blokkens andel af partiomtalerne i mediet divideret med dens andel af mandaterne. 1 = synlighed proportionel med mandater (stiplet linje).", note_blok, note_ekstra)
gem("H4a_1_synlighed_blokke_medier.png", soejler(res$H4a$niv, "Synlighed i forhold til mandattal", paste(n1, "Uden for regering omfatter både oppositions- og støttepartier.", k_syn), 1), h = 18)
# Uden regeringsstatus (til teksten; versionen med status kan ligge i bilag)
gem("H4a_1_synlighed_blokke_medier_samlet.png", soejler(filter(res$H4a$niv, status == "Samlet"), "Synlighed i forhold til mandattal", paste(n1, k_syn), 1) + scale_y_continuous(breaks = seq(0, 1, 0.25), labels = function(y) kom(y, 2), expand = expansion(mult = c(0, 0.1))), h = 10)
gem("H4a_2_synlighed_blokke_over_tid.png", linjer_blok(res$H4a$aar, "Synlighed i forhold til mandattal", paste(n1, gr_svm, k_syn), "2025-12-31", 2, 1, 0.25), h = 14)
gem("H4a_3_synlighed_forskel_over_tid.png", linjer_forskel(res$H4a$aar, "Synlighed: rød blok minus blå blok", paste("Note: Rød bloks synlighed i forhold til mandattal minus blå bloks. Over 0 = rød blok er mest synlig i forhold til sin størrelse.", note_blok, note_ekstra, gr_svm, k_syn), "2025-12-31"), h = 10)
# H4b
TONER <- c("1" = "Favorabel", "4" = "Neutral", "3" = "Ambivalent", "2" = "Ufavorabel")
tf <- k$aktoerer %>% filter(medie %in% MEDIER, parti %in% c(VENSTRE, HOEJRE, "RB", "BB", "AR", "AB")) %>%
  mutate(blok = factor(ifelse(parti %in% c(VENSTRE, "RB", "AR"), BLOK[1], BLOK[2]), BLOK)) %>% left_join(datoer, by = c("medie", "article_id")) %>% mutate(maaned = as.Date(format(date, "%Y-%m-15"))) %>% left_join(maanedsvaegt %>% select(medie, maaned, vgt), by = c("medie", "maaned")) %>%
  group_by(medie, blok, tone) %>% summarise(n = n(), nv = sum(vgt), .groups = "drop") %>% group_by(medie, blok) %>% mutate(andel = 100 * nv / sum(nv)) %>% ungroup() %>%
  mutate(tone = factor(TONER[as.character(tone)], TONER), medie = factor(som_medie(medie), rev(levels(som_medie("DR")))))
p <- ggplot(tf, aes(andel, medie, fill = tone)) + geom_col(width = 0.7, position = position_stack(reverse = TRUE), colour = "white", linewidth = 0.2) +
  geom_text(aes(label = ifelse(andel >= 5, round(andel), ""), colour = tone), position = position_stack(vjust = 0.5, reverse = TRUE), family = "Times", size = 3, show.legend = FALSE) +
  facet_wrap(~blok, ncol = 1) + scale_fill_manual(values = c(Favorabel = "#1f1f1e", Neutral = "#e4e4e0", Ambivalent = "#b5b5ae", Ufavorabel = "#6f6f6a")) +
  scale_colour_manual(values = c(Favorabel = "white", Neutral = "#1f1f1e", Ambivalent = "#1f1f1e", Ufavorabel = "white")) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.03)), labels = function(x) paste0(x, "%")) +
  labs(x = "Andel af blokkens omtaler", y = NULL, caption = paste("Note: Fordelingen af tone i blokkenes omtaler 2005-2025.", note_blok, note_ekstra, k_ton)) + tema
gem("H4b_0_tonefordeling_blokke_medier.png", p, h = 12)
n2 <- paste("Note: Nettofavorabilitet = (favorable - ufavorable omtaler) / alle omtaler, fra -1 til 1.", note_blok, note_ekstra)
gem("H4b_1_tone_blokke_medier.png", soejler(res$H4b$niv, "Nettofavorabilitet (-1 til 1)", paste(n2, "Uden for regering omfatter både oppositions- og støttepartier.", k_ton), 0), h = 18)
gem("H4b_1_tone_blokke_medier_samlet.png", soejler(filter(res$H4b$niv, status == "Samlet"), "Nettofavorabilitet (-1 til 1)", paste(n2, k_ton), 0), h = 10)
gem("H4b_2_tone_blokke_over_tid.png", linjer_blok(res$H4b$aar, "Nettofavorabilitet (-1 til 1)", paste(n2, gr_svm, k_ton), "2025-12-31", 1, 0, 0.1), h = 14)
gem("H4b_3_tone_forskel_over_tid.png", linjer_forskel(res$H4b$aar, "Nettofavorabilitet: rød blok minus blå blok", paste("Note: Rød bloks nettofavorabilitet minus blå bloks. Over 0 = rød blok omtales mindst kritisk.", note_blok, note_ekstra, gr_svm, k_ton), "2025-12-31", 2, 0.05), h = 10)
# H4c
n3 <- paste("Note: Gennemsnit af partiernes månedlige emneoverlap mellem mediets politiske overskrifter og partiets seneste valgprogram.", note_blok_eo)
gem("H4c_1_emneoverlap_blokke_medier.png", soejler(res$H4c$niv, "Emneoverlap (0-1)", paste(n3, k_eo)), h = 10)
gem("H4c_2_emneoverlap_blokke_over_tid.png", linjer_blok(res$H4c$aar, "Emneoverlap (0-1)", paste(n3, gr, k_eo), "2019-05-31", 2, NULL, 0.05), h = 14)
gem("H4c_3_emneoverlap_forskel_over_tid.png", linjer_forskel(res$H4c$aar, "Emneoverlap: rød blok minus blå blok", paste("Note: Rød bloks gennemsnitlige emneoverlap minus blå bloks. Over 0 = mediets emner ligger tættest på rød bloks programmer.", note_blok_eo, gr, k_eo), "2019-05-31", 2, 0.02), h = 10)

# ---------- Sammenligning mellem medierne: afstanden mellem rød og blå blok i hvert medie (samlet, uden regeringsstatus) ----------
afstand <- function(x, xlab, note, d = 2, lodret = NULL, trin = 0.05, fra0 = TRUE) {
  z <- x %>% filter(status == "Samlet") %>% mutate(medie = factor(som_medie(medie), rev(unname(MEDIENAVN))))
  w <- forskel(z) %>% mutate(tekst = paste0(ifelse(forskel > 0, "+", "\u2212"), kom(abs(forskel), d)))
  r <- if (fra0) range(0, z$v) else range(z$v, lodret) + c(-0.02, 0.02); b <- diff(r); xt <- r[2] + 0.18 * b   # aksen går til 0, medmindre fra0 = FALSE
  p <- ggplot(z, aes(v, medie))
  if (!is.null(lodret)) p <- p + geom_vline(xintercept = lodret, linetype = "dashed", colour = "#8a8a84", linewidth = 0.4)
  p + geom_segment(data = w, aes(x = .data[[BLOK[1]]], xend = .data[[BLOK[2]]], y = medie, yend = medie), colour = "#b5b5ae", linewidth = 1.1) +
    geom_point(aes(fill = blok, shape = blok), size = 3.2, colour = "#1f1f1e", stroke = 0.5) +
    geom_text(data = w, aes(x = xt, label = tekst), family = "Times", size = 3.8) +
    annotate("text", x = xt, y = length(MEDIER) + 0.6, label = "Rød minus blå", family = "Times", size = 3.5, fontface = "bold") +
    scale_fill_manual(values = setNames(c("#1f1f1e", "white"), BLOK)) + scale_shape_manual(values = setNames(c(21, 21), BLOK)) +
    scale_x_continuous(limits = c(r[1] - if (r[1] < 0) 0.05 * b else 0, xt + 0.14 * b), expand = expansion(mult = c(0.01, 0)), breaks = seq(ceiling(r[1] / trin) * trin, r[2] + 1e-9, trin), labels = function(y) kom(y, 2)) +
    scale_y_discrete(expand = expansion(add = c(0.5, 0.9))) + labs(x = xlab, y = NULL, caption = note) + tema +
    theme(panel.grid.major.x = element_line(colour = "#e4e4e0", linewidth = 0.3), panel.grid.major.y = element_blank(), axis.text.y = element_text(size = 11))
}
afs <- "Stregen viser afstanden mellem blokkene, og tallene til højre er rød blok minus blå blok."
gem("H4a_4_synlighed_afstand_medier.png", afstand(res$H4a$niv, "Synlighed i forhold til mandattal", paste(n1, afs, "Jo højere tal, desto mere synlig er rød blok relativt til blå.", k_syn), 2, 1, 0.25), h = 10)
# Samme figur for synlighed, men med kontrol for hvilken blok der har statsministerposten: blokkens synlighed beregnes for
# måneder med rød og med blå statsminister hver for sig, og de to tal vægtes lige. SVM-regeringen (fra december 2022) indgår ikke.
pm_blok <- function(m) case_when(m >= as.Date("2022-12-15") ~ "SVM", m >= as.Date("2019-06-27") ~ "Rød", m >= as.Date("2015-06-28") ~ "Blå", m >= as.Date("2011-10-03") ~ "Rød", TRUE ~ "Blå")
syn_kontrol <- res$H4a$d %>% filter(status == "Samlet") %>% mutate(pm = pm_blok(maaned)) %>% filter(pm != "SVM") %>%
  group_by(medie, blok, pm) %>% group_modify(~tibble(v = f_syn(.x, rep(1, nrow(.x))))) %>%
  group_by(medie, blok) %>% summarise(v = mean(v), .groups = "drop") %>% mutate(status = factor("Samlet", STATUS), blok = factor(blok, BLOK))
print(forskel(syn_kontrol))
gem("H4a_4_synlighed_afstand_medier_kontrol.png", afstand(syn_kontrol, "Synlighed i forhold til mandattal, kontrolleret for regeringsblok",
  paste(n1, "Kontrolleret for regeringsblok: Synligheden er beregnet for måneder med rød og med blå statsminister hver for sig, og de to perioder vægter lige meget. SVM-regeringen (fra december 2022) indgår ikke.", afs, "Jo højere tal, desto mere synlig er rød blok relativt til blå.", k_syn), 2, 1, 0.05, fra0 = FALSE), h = 10)
gem("H4b_4_tone_afstand_medier.png", afstand(res$H4b$niv, "Nettofavorabilitet (-1 til 1)", paste(n2, afs, "Positivt tal = rød blok omtales mindst kritisk.", k_ton)), h = 10)
gem("H4c_4_emneoverlap_afstand_medier.png", afstand(res$H4c$niv, "Emneoverlap (0-1)", paste(n3, afs, "Negativt tal = mediets emner ligger tættest på blå bloks programmer.", k_eo), 3, NULL, 0.1), h = 10)

# Tone efter regeringsperiode: blokken som helhed (alle partier), opdelt efter hvem der havde statsministerposten i måneden
PER <- c("Blå statsminister (2005-2011 og 2015-2019)", "Rød statsminister (2011-2015 og 2019-2022)", "SVM-regeringen (2022-2025)")
tone_per <- res$H4b$d %>% filter(status == "Samlet") %>% mutate(status = PER[case_when(maaned >= as.Date("2022-12-15") ~ 3, maaned >= as.Date("2019-06-27") ~ 2, maaned >= as.Date("2015-06-28") ~ 1, maaned >= as.Date("2011-10-03") ~ 2, TRUE ~ 1)]) %>%
  group_by(medie, blok, status) %>% summarise(v = (sum(fav) - sum(ufav)) / sum(n), .groups = "drop") %>% mutate(blok = factor(blok, BLOK), status = factor(status, PER))
gem("H4b_5_tone_statsminister_medier.png", soejler(tone_per, "Nettofavorabilitet (-1 til 1)", paste(n2, "Blokken omfatter alle dens partier, både i og uden for regering, opdelt efter hvem der havde statsministerposten i måneden.", k_ton), 0), h = 18)

# ---------- Robusthed: hvert år vejer lige meget (medierne har forskelligt antal omtaler over tid) ----------
lige <- bind_rows(lapply(names(res), function(h) forskel(res[[h]]$aar) %>% group_by(medie) %>% summarise(v = mean(forskel), over0 = sum(forskel > 0), aar = n(), .groups = "drop") %>% mutate(h = h))) %>%
  transmute(Hypotese = h, Medie = unname(MEDIENAVN[as.character(medie)]), `Rød - blå, hvert år vejer lige meget` = v, `År hvor rød ligger højest` = over0, `År i alt` = aar)
saml <- bind_rows(lapply(c("H4a", "H4b"), function(h) forskel(res[[h]]$niv) %>% left_join(forskel(res[[h]]$niv_sum), by = c("medie", "status"), suffix = c("_m", "_s")) %>% mutate(h = h))) %>% arrange(h, status, medie) %>%
  transmute(Hypotese = h, Status = as.character(status), Medie = unname(MEDIENAVN[as.character(medie)]), `Rød, hver måned lige` = Venstreorienterede_m, `Blå, hver måned lige` = Højreorienterede_m, `Forskel, hver måned lige` = forskel_m,
            `Rød, alle omtaler lagt sammen` = Venstreorienterede_s, `Blå, alle omtaler lagt sammen` = Højreorienterede_s, `Forskel, alle omtaler lagt sammen` = forskel_s)
tomme <- ton_m %>% group_by(medie, blok, status) %>% summarise(tomme = sum(n == 0), under5 = sum(n < 5), mdr = n(), .groups = "drop") %>% filter(under5 > 0)
# Emneoverlap afhænger af antal overskrifter pr. måned (få overskrifter giver lavere overlap), så det vises også med årlige emnefordelinger
em_aar <- medieemner %>% mutate(aar = as.integer(format(maaned, "%Y"))) %>% group_by(medie, aar, emne) %>% summarise(n = sum(n), .groups = "drop") %>% group_by(medie, aar) %>% mutate(p_medie = n / sum(n)) %>% ungroup()
eo_aar <- panel_eo %>% distinct(medie, aar, parti, blok, valgdato) %>% mutate(valgaar = as.integer(format(valgdato, "%Y"))) %>% inner_join(prog %>% select(valgaar, parti, emne, p_prog), by = c("valgaar", "parti"), relationship = "many-to-many") %>%
  inner_join(em_aar %>% select(medie, aar, emne, p_medie), by = c("medie", "aar", "emne")) %>% group_by(medie, aar, parti, blok, valgaar) %>% summarise(v = 1 - sum(abs(p_medie - p_prog)) / 2, .groups = "drop") %>%
  filter(blok != "Midten") %>% group_by(medie, blok) %>% summarise(v = mean(v), .groups = "drop") %>% pivot_wider(names_from = blok, values_from = v) %>% left_join(medieemner %>% distinct(medie, maaned, n_medie) %>% group_by(medie) %>% summarise(median_n = median(n_medie), min_n = min(n_medie)), by = "medie") %>%
  transmute(Medie = unname(MEDIENAVN[as.character(medie)]), `Rød blok (årlige emnefordelinger)` = .data[[BLOK[1]]], `Blå blok (årlige emnefordelinger)` = .data[[BLOK[2]]], `Rød - blå` = .data[[BLOK[1]]] - .data[[BLOK[2]]], `Emneoverskrifter pr. måned (median)` = median_n, `Emneoverskrifter pr. måned (min.)` = min_n)
saveRDS(list(res = res, lige = lige, eo_aar = eo_aar, tone = tf), "grafer_analyse2/analyse2_data.rds")

# ---------- Excel ----------
library(openxlsx)
wb <- createWorkbook(); modifyBaseFont(wb, fontName = "Times New Roman", fontSize = 11); hoved <- createStyle(textDecoration = "bold", border = "bottom"); fed <- createStyle(textDecoration = "bold", fontSize = 13)
r3 <- function(d) d %>% mutate(across(where(is.numeric), ~round(.x, 3)))
niv_t <- function(h) res[[h]]$niv %>% arrange(status, medie, blok) %>% transmute(Status = as.character(status), Medie = as.character(som_medie(medie)), Blok = as.character(blok), Værdi = v)
aar_t <- function(h) forskel(res[[h]]$aar) %>% arrange(medie, aar) %>% transmute(Medie = as.character(som_medie(medie)), År = aar, `Rød blok` = .data[[BLOK[1]]], `Blå blok` = .data[[BLOK[2]]], `Rød - blå` = forskel)
ark <- list(c("H4a blokke", "H4a_1_synlighed_blokke_medier.png"), c("H4a blokke samlet", "H4a_1_synlighed_blokke_medier_samlet.png"), c("H4a blokke afstand", "H4a_4_synlighed_afstand_medier.png"), c("H4a over tid", "H4a_2_synlighed_blokke_over_tid.png"), c("H4a forskel", "H4a_3_synlighed_forskel_over_tid.png"), c("H4b tonefordeling", "H4b_0_tonefordeling_blokke_medier.png"),
  c("H4b blokke", "H4b_1_tone_blokke_medier.png"), c("H4b blokke samlet", "H4b_1_tone_blokke_medier_samlet.png"), c("H4b blokke afstand", "H4b_4_tone_afstand_medier.png"), c("H4b blokke statsminister", "H4b_5_tone_statsminister_medier.png"), c("H4b over tid", "H4b_2_tone_blokke_over_tid.png"), c("H4b forskel", "H4b_3_tone_forskel_over_tid.png"), c("H4c blokke", "H4c_1_emneoverlap_blokke_medier.png"), c("H4c blokke afstand", "H4c_4_emneoverlap_afstand_medier.png"), c("H4c over tid", "H4c_2_emneoverlap_blokke_over_tid.png"), c("H4c forskel", "H4c_3_emneoverlap_forskel_over_tid.png"))
for (a in ark) { h <- substr(a[1], 1, 3); i <- GRAF_INFO[[a[2]]]; addWorksheet(wb, a[1]); writeData(wb, a[1], a[1]); addStyle(wb, a[1], fed, 1, 1)
  insertImage(wb, a[1], file.path("grafer_analyse2/uden_note", a[2]), startRow = 3, width = i$b, height = i$h, units = "cm"); writeData(wb, a[1], i$note, startRow = 3 + ceiling(i$h / 0.53) + 1)
  d <- if (grepl("tonefordeling", a[1])) tf %>% transmute(Medie = as.character(medie), Blok = as.character(blok), Tone = as.character(tone), `Andel (%)` = andel, Omtaler = n) else if (grepl("statsminister", a[1])) tone_per %>% arrange(status, medie, blok) %>% transmute(Periode = as.character(status), Medie = as.character(som_medie(medie)), Blok = as.character(blok), NF = v) else if (grepl("samlet|afstand", a[1])) filter(niv_t(h), Status == "Samlet") else if (grepl("blokke", a[1])) niv_t(h) else aar_t(h)
  writeData(wb, a[1], r3(d), startRow = 3, startCol = 12, headerStyle = hoved); setColWidths(wb, a[1], 11 + seq_len(ncol(d)), 18) }
for (h in names(res)) { s <- paste(h, "test"); addWorksheet(wb, s); writeData(wb, s, "Rød minus blå i hvert medie og DR's forskel minus mediets (positiv = DR relativt mere til rød bloks fordel). 95%-intervaller fra bootstrap over måneder (2.000 gentagelser)."); writeData(wb, s, r3(res[[h]]$test), startRow = 3, headerStyle = hoved); setColWidths(wb, s, 1:10, 18) }
addWorksheet(wb, "Robusthed"); writeData(wb, "Robusthed", r3(lige), headerStyle = hoved); writeData(wb, "Robusthed", r3(eo_aar), startRow = nrow(lige) + 4, headerStyle = hoved); setColWidths(wb, "Robusthed", 1:6, 30)
addWorksheet(wb, "Vægtning"); writeData(wb, "Vægtning", r3(saml), headerStyle = hoved); setColWidths(wb, "Vægtning", 1:9, 26)
saveWorkbook(wb, "grafer_analyse2/Analyse2_grafer_og_tabeller.xlsx", overwrite = TRUE)

options(width = 220); for (h in names(res)) { cat("\n==", h, "\n"); print(as.data.frame(r3(res[[h]]$test)), row.names = FALSE) }
cat("\n"); print(as.data.frame(r3(lige)), row.names = FALSE); cat("\n"); print(as.data.frame(r3(eo_aar)), row.names = FALSE)

cat("\n"); print(as.data.frame(r3(saml)), row.names = FALSE); print(as.data.frame(tomme), row.names = FALSE)
