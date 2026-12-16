# ============================================================
# FORMELLE TESTS AF H1-H4 (supplement til gentag_analyser.R)
# ============================================================
# Henter data og mål fra gentag_analyser.R. Enheden er måneder (eller parti-måneder), ikke enkelte omtaler.
# Testene er tosidede. Resultaterne gemmes i Formelle_tests.xlsx. Ingen andre filer ændres.
# Arbejdsmappe: kør fra mappen med data (se README)
invisible(capture.output(suppressMessages(source("gentag_analyser.R", encoding = "UTF-8"))))
options(width = 220)

# ---------- Testfunktioner ----------
# Newey-West: standardfejl, der tager højde for, at nabomåneder ligner hinanden. 12 måneder er valgt på forhånd.
nw_test <- function(m, k = 1, lag = 12) {
  X <- model.matrix(m); u <- X * residuals(m); n <- nrow(X); S <- crossprod(u)
  for (l in seq_len(lag)) { G <- crossprod(u[(l + 1):n, , drop = FALSE], u[1:(n - l), , drop = FALSE]); S <- S + (1 - l / (lag + 1)) * (G + t(G)) }
  B <- solve(crossprod(X)); V <- B %*% S %*% B * n / (n - ncol(X))
  b <- coef(m)[[k]]; se <- sqrt(V[k, k]); df <- n - ncol(X); q <- qt(.975, df)
  tibble(forskel = b, ki_lav = b - q * se, ki_hoej = b + q * se, t = b / se, p = 2 * pt(-abs(b / se), df), maaneder = n)
}
# Parret t-test: almindelig, Newey-West og kontrolleret for regeringsblok (0,5 = rød, -0,5 = blå, 0 = SVM)
parret <- function(d) {
  d <- d %>% arrange(maaned); tt <- t.test(d$forskel)
  nw_test(lm(forskel ~ 1, d)) %>% mutate(p_alm_ttest = tt$p.value, p_nw4 = nw_test(lm(forskel ~ 1, d), lag = 4)$p, p_nw24 = nw_test(lm(forskel ~ 1, d), lag = 24)$p) %>%
    bind_cols(nw_test(lm(forskel ~ reg, d)) %>% select(forskel_kontrol = forskel, kontrol_lav = ki_lav, kontrol_hoej = ki_hoej, p_kontrol = p))
}
# Regression af regering med standardfejl klynget på parti og wild cluster bootstrap (få partier)
klynge <- function(d, fe) {
  X <- if (fe) model.matrix(~ regering + parti, d) else model.matrix(~ regering, d)
  w <- d$w / mean(d$w); g <- match(d$parti, unique(d$parti)); G <- max(g); n <- nrow(X); B <- solve(crossprod(X * sqrt(w)))
  fit <- function(y) { b <- B %*% crossprod(X, w * y); s <- rowsum(as.vector(y - X %*% b) * w * X, g)
    c(b[2], sqrt((B %*% crossprod(s) %*% B)[2, 2] * G / (G - 1) * (n - 1) / (n - ncol(X)))) }
  r <- fit(d$y); q <- qt(.975, G - 1); t0 <- r[1] / r[2]
  X0 <- X[, -2, drop = FALSE]; h0 <- as.vector(X0 %*% solve(crossprod(X0 * sqrt(w)), crossprod(X0, w * d$y))); u0 <- d$y - h0
  tb <- apply(as.matrix(expand.grid(rep(list(c(-1, 1)), G - 1))), 1, function(v) { z <- fit(h0 + u0 * c(1, v)[g]); z[1] / z[2] })
  tibble(forskel = r[1], ki_lav = r[1] - q * r[2], ki_hoej = r[1] + q * r[2], t = t0, p_klynge = 2 * pt(-abs(t0), G - 1),
         p_wild = mean(abs(tb) >= abs(t0) - 1e-9), partier = G, skifter_status = sum(tapply(d$regering, d$parti, function(x) length(unique(x)) > 1)), parti_maaneder = n)
}

# ---------- Månedstal pr. medie og blok ----------
reg_blok <- tibble(maaned = maaneder) %>% mutate(S = i_regering(maaned, "S"), V = i_regering(maaned, "V"), reg = (S - V) / 2)
bl <- bind_rows(panel, ekstra) %>% group_by(medie, maaned) %>% mutate(tot = sum(n)) %>% ungroup() %>% filter(blok != "Midten")
syn_m <- bl %>% filter(mandater > 0 | parti %in% c("RB", "BB", "AR", "AB")) %>% group_by(medie, maaned, blok) %>%
  summarise(v = 100 * sum(n) / first(tot) / sum(mandatandel), .groups = "drop")
nf_m  <- bl %>% group_by(medie, maaned, blok) %>% summarise(v = (sum(fav) - sum(ufav)) / sum(n), .groups = "drop")
eo_m  <- overlap %>% group_by(medie, maaned, blok) %>% summarise(v = mean(EO), .groups = "drop") %>% filter(blok != "Midten")
rb <- bind_rows(Synlighed = syn_m, Tone = nf_m, Emneoverlap = eo_m, .id = "maal") %>% pivot_wider(names_from = blok, values_from = v) %>%
  mutate(forskel = Rød - Blå) %>% left_join(reg_blok, by = "maaned")
cat("Manglende månedstal:", sum(!is.finite(rb$forskel)), "\n"); print(count(rb, maal, medie))
rb <- rb %>% filter(is.finite(forskel))

# ---------- H1a og H3a: korrelation med partiets størrelse ----------
kor <- function(d, x) d %>% group_by(valgdato) %>% group_modify(~ { k <- cor.test(.x$mandatandel, .x[[x]]); s <- suppressWarnings(cor.test(.x$mandatandel, .x[[x]], method = "spearman"))
  tibble(partier = nrow(.x), r = k$estimate, ki_lav = k$conf.int[1], ki_hoej = k$conf.int[2], p = k$p.value, rho = s$estimate, p_spearman = s$p.value) }) %>% ungroup()
t1a <- dr_mandat %>% filter(valgdato >= as.Date("2005-02-08")) %>% group_by(valgdato, parti) %>% synlighed() %>% rename(mandatandel = andel_mandater) %>% kor("andel_omtaler")
t3a <- dr_eo %>% filter(valgdato >= as.Date("2005-02-08")) %>% group_by(valgdato, parti) %>% summarise(EO = mean(EO), mandatandel = first(mandatandel), m = n(), .groups = "drop") %>%
  filter(m >= 6) %>% kor("EO")
korr <- bind_rows(H1a = t1a, H3a = t3a, .id = "hypotese") %>% mutate(valgdato = as.character(valgdato))

# ---------- H1b, H2a og H3b: i regering mod uden for regering ----------
# Vægtene giver samme forskel som i specialet, når der ikke er parti-fixed effects
pm <- list(H1b = dr_mandat %>% transmute(parti, regering, y = 100 * n / n_total / mandatandel, w = mandatandel),
           H2a = dr %>% filter(n > 0) %>% transmute(parti, regering, y = (fav - ufav) / n, w = n),
           H3b = dr_eo %>% transmute(parti, regering, y = EO, w = 1))
reg <- bind_rows(lapply(names(pm), function(h) bind_rows(klynge(pm[[h]], FALSE) %>% mutate(model = "Simpel forskel"), klynge(pm[[h]], TRUE) %>% mutate(model = "Parti-fixed effects")) %>%
  mutate(hypotese = h))) %>% relocate(hypotese, model)

# ---------- H1c, H2b og H3c: rød minus blå i DR ----------
hyp <- c(Synlighed = "a", Tone = "b", Emneoverlap = "c")
blok_t <- rb %>% filter(medie == "DR") %>% group_by(maal) %>% group_modify(~ parret(.x)) %>% ungroup() %>%
  mutate(hypotese = c(Synlighed = "H1c", Tone = "H2b", Emneoverlap = "H3c")[maal]) %>% relocate(hypotese) %>% arrange(hypotese)

# ---------- H4: (rød - blå i DR) minus (rød - blå i mediet) ----------
h4 <- rb %>% filter(medie != "DR") %>% inner_join(rb %>% filter(medie == "DR") %>% select(maal, maaned, dr = forskel), by = c("maal", "maaned")) %>%
  mutate(forskel = dr - forskel) %>% group_by(maal, medie) %>% group_modify(~ parret(.x)) %>% ungroup() %>%
  mutate(hypotese = paste0("H4", hyp[maal]), p_holm = p.adjust(p, "holm"), p_kontrol_holm = p.adjust(p_kontrol, "holm")) %>% relocate(hypotese) %>% arrange(hypotese, medie)

# ---------- Vis og gem ----------
res <- list(`H1a H3a korrelation` = korr, `H1b H2a H3b regering` = reg, `H1c H2b H3c blokke` = blok_t, `H4 medier` = h4)
for (i in names(res)) { cat("\n==", i, "==\n"); print(as.data.frame(res[[i]] %>% mutate(across(where(is.numeric), ~ round(.x, 4))))) }
if (requireNamespace("openxlsx", quietly = TRUE)) openxlsx::write.xlsx(res, "Formelle_tests.xlsx", overwrite = TRUE) else writexl::write_xlsx(res, "Formelle_tests.xlsx")
