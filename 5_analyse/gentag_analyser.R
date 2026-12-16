# ============================================================
# GENTAG ANALYSERNE (H1-H4) TRIN FOR TRIN
# ============================================================
# Enkel version af analyse_grafer.R og analyse2_grafer.R: samme data og samme mål, men uden grafer og bootstrap.
# Kør én blok ad gangen i RStudio (Cmd + Enter) og se på objekterne undervejs, fx View(panel).
# Scriptet ændrer ingen filer.
library(dplyr)
library(tidyr)
# Arbejdsmappe: kør fra mappen med data (se README)

# ============ TRIN 1: HENT DATA ============
kodning  <- readRDS("haiku/kodning2_4_haiku_rettet.rds")
aktoerer <- kodning$aktoerer   # én række pr. partiaktør i en overskrift: parti og tone (1 = favorabel, 2 = ufavorabel, andre = hverken/eller)
emner    <- kodning$emne       # én række pr. politisk overskrift: CAP-emne

# Datoerne ligger i BERT-filen. Det er kun datoen, der bruges herfra (kodning 1 er lavet af Haiku)
datoer <- readRDS("bert/kodning1_bert.rds") %>%
  transmute(medie, article_id = as.character(article_id), date = as.Date(date)) %>%
  distinct(medie, article_id, .keep_all = TRUE)

# Alle datoer i en måned får samme værdi (den 15.), så der kan tælles pr. måned
aktoerer <- aktoerer %>% left_join(datoer, by = c("medie", "article_id")) %>% mutate(maaned = as.Date(format(date, "%Y-%m-15")))
emner    <- emner    %>% left_join(datoer, by = c("medie", "article_id")) %>% mutate(maaned = as.Date(format(date, "%Y-%m-15")))

# ============ TRIN 2: BAGGRUNDSVARIABLE (mandater og regering) ============
roed    <- c("EL", "ALT", "SF", "S", "RV")
blaa    <- c("V", "K", "DF", "LA", "NB", "DD", "KD")
partier <- c(roed, blaa, "M")            # M er med som parti, men ikke i nogen blok
find_blok <- function(p) case_when(p %in% c(roed, "RB", "AR") ~ "Rød", p %in% c(blaa, "BB", "AB") ~ "Blå", TRUE ~ "Midten")

# Mandater ved hvert valg (Danmarks Statistik), 175 i alt
valg <- tribble(~valgdato, ~parti, ~mandater,
  "2001-11-20", c("V","S","DF","K","SF","RV","EL","KD"),            c(56,52,22,16,12,9,4,4),
  "2005-02-08", c("V","S","DF","K","RV","SF","EL"),                 c(52,47,24,18,17,11,6),
  "2007-11-13", c("V","S","DF","SF","K","RV","LA","EL"),            c(46,45,25,23,18,9,5,4),
  "2011-09-15", c("V","S","DF","RV","SF","EL","LA","K"),            c(47,44,22,17,16,12,9,8),
  "2015-06-18", c("S","DF","V","EL","LA","ALT","RV","SF","K"),      c(47,37,34,14,13,9,8,7,6),
  "2019-06-05", c("S","V","DF","RV","SF","EL","K","ALT","NB","LA"), c(48,43,16,16,14,13,12,5,4,4),
  "2022-11-01", c("S","V","M","SF","DD","LA","K","EL","RV","NB","ALT","DF"), c(50,23,16,15,14,14,10,9,7,6,6,5)) %>%
  unnest(c(parti, mandater)) %>% mutate(valgdato = as.Date(valgdato))

# Hvilke partier sad i regering hvornår?
regeringer <- read.csv("ordbog/kilder_ministre/Regeringer.csv", check.names = FALSE) %>%
  transmute(parti = strsplit(Regeringspartier, ", "), fra = as.Date(Fra), til = as.Date(Til)) %>% unnest(parti)
i_regering <- function(maaned, p) mapply(function(m, x) as.integer(any(regeringer$parti == x & regeringer$fra <= m & regeringer$til > m)), maaned, p)

# Én række pr. måned og parti, januar 2005 - december 2025
maaneder <- seq(as.Date("2005-01-15"), as.Date("2025-12-15"), by = "month")
baggrund <- expand_grid(maaned = maaneder, parti = partier) %>%
  mutate(valgdato = unique(valg$valgdato)[findInterval(maaned, unique(valg$valgdato))],   # seneste valg før måneden
         regering = i_regering(maaned, parti)) %>%
  left_join(valg, by = c("valgdato", "parti")) %>%
  mutate(mandater = coalesce(mandater, 0), mandatandel = 100 * mandater / 175, blok = find_blok(parti))

# ============ TRIN 3: VÆGT, SÅ HVER MÅNED TÆLLER LIGE MEGET ============
# vægt = gennemsnitligt antal omtaler pr. måned i mediet / antal omtaler i måneden
# Eksempel: gennemsnit 400 omtaler. En måned med 800 får vægten 0,5, og en måned med 200 får vægten 2.
vaegte <- aktoerer %>% filter(parti %in% c(partier, "RB", "BB", "AR", "AB")) %>%
  count(medie, maaned, name = "n_maaned") %>%
  group_by(medie) %>% mutate(vaegt = mean(n_maaned) / n_maaned) %>% ungroup()

# ============ TRIN 4: PANEL (én række pr. medie, måned og parti) ============
panel <- aktoerer %>% filter(parti %in% partier) %>%
  group_by(medie, maaned, parti) %>%
  summarise(n_raa = n(), fav = sum(tone == 1), ufav = sum(tone == 2), .groups = "drop") %>%
  complete(medie, maaned = maaneder, parti = partier, fill = list(n_raa = 0, fav = 0, ufav = 0)) %>%   # 0, hvis partiet ikke er omtalt
  left_join(vaegte, by = c("medie", "maaned")) %>%
  mutate(n = n_raa * vaegt, fav = fav * vaegt, ufav = ufav * vaegt) %>%
  group_by(medie, maaned) %>% mutate(n_total = sum(n)) %>% ungroup() %>%          # alle partiomtaler i mediet den måned
  left_join(baggrund, by = c("maaned", "parti"))

# Omtaler af hele blokke (RB/BB) og andre røde/blå (AR/AB). Bruges KUN, når blokke sammenlignes.
# RB = regering, når S har statsministeren. BB = regering ellers. AR/AB = altid uden for regering.
ekstra <- aktoerer %>% filter(parti %in% c("RB", "BB", "AR", "AB")) %>%
  group_by(medie, maaned, parti) %>% summarise(n_raa = n(), fav = sum(tone == 1), ufav = sum(tone == 2), .groups = "drop") %>%
  left_join(vaegte, by = c("medie", "maaned")) %>%
  mutate(n = n_raa * vaegt, fav = fav * vaegt, ufav = ufav * vaegt, blok = find_blok(parti), s_reg = i_regering(maaned, "S"),
         regering = case_when(parti == "RB" ~ s_reg, parti == "BB" ~ 1L - s_reg, TRUE ~ 0L), mandatandel = 0)

dr <- panel %>% filter(medie == "DR")

# ============ TRIN 5: DE TRE MÅL ============
# 1) Synlighed = andel af omtaler / andel af mandater.   1 = omtale svarende til størrelsen, over 1 = mere, under 1 = mindre
synlighed <- function(d) d %>% summarise(andel_omtaler = 100 * sum(n) / sum(n_total), andel_mandater = mean(mandatandel), omtaler = sum(n_raa), .groups = "drop") %>%
  mutate(synlighed = andel_omtaler / andel_mandater)
# 2) Nettofavorabilitet = andel favorable - andel ufavorable.   Fra -1 til 1
nettofav <- function(d) d %>% summarise(NF = (sum(fav) - sum(ufav)) / sum(n), omtaler = sum(n_raa), .groups = "drop")
# 3) Emneoverlap = 1 - halvdelen af de samlede forskelle i emneandele (trin 8).   Fra 0 til 1

# ============ TRIN 6: H1 SYNLIGHED (DR, kun partier med mandater) ============
dr_mandat <- dr %>% filter(mandater > 0)

# H1a: følger andelen af omtaler andelen af mandater? Korrelation mellem partierne i hver valgperiode
h1a <- dr_mandat %>% filter(valgdato >= as.Date("2005-02-08")) %>% group_by(valgdato, parti) %>% synlighed() %>%
  group_by(valgdato) %>% summarise(r = cor(andel_mandater, andel_omtaler), partier = n())
print(h1a)

# H1b: synlighed i og uden for regering, samlet og pr. parti
h1b <- dr_mandat %>% group_by(regering) %>% synlighed();              print(h1b)
h1b_parti <- dr_mandat %>% group_by(parti, regering) %>% synlighed(); print(h1b_parti, n = 30)

# H1c: rød og blå blok. Først lægges partierne sammen pr. måned og blok, derefter beregnes målet
blok_synlighed <- function(d_panel, d_ekstra, ...) {
  total <- bind_rows(d_panel, d_ekstra) %>% group_by(medie, maaned) %>% summarise(n_total = sum(n), .groups = "drop")
  bind_rows(d_panel %>% filter(mandater > 0), d_ekstra) %>% filter(blok != "Midten") %>%
    group_by(medie, maaned, blok, ...) %>% summarise(n = sum(n), n_raa = sum(n_raa), mandatandel = sum(mandatandel), .groups = "drop") %>%
    left_join(total, by = c("medie", "maaned")) %>% group_by(medie, blok, ...) %>% synlighed()
}
h1c <- blok_synlighed(dr, ekstra %>% filter(medie == "DR"));                  print(h1c)          # samlet
h1c_status <- blok_synlighed(dr, ekstra %>% filter(medie == "DR"), regering); print(h1c_status)   # i og uden for regering

# ============ TRIN 7: H2 TONE (DR) ============
h2a <- dr %>% group_by(regering) %>% nettofav();              print(h2a)
h2a_parti <- dr %>% group_by(parti, regering) %>% nettofav(); print(h2a_parti, n = 30)

blokke <- bind_rows(panel, ekstra) %>% filter(blok != "Midten")
h2b <- blokke %>% filter(medie == "DR") %>% group_by(blok) %>% nettofav();                  print(h2b)
h2b_status <- blokke %>% filter(medie == "DR") %>% group_by(blok, regering) %>% nettofav(); print(h2b_status)

# ============ TRIN 8: H3 EMNEOVERLAP (DR, januar 2005 - maj 2019) ============
cap_emner <- c(1:10, 12:21, 23)     # politikområderne (98 og 99 er ikke med)
cap_parti <- c(`1` = "S", `2` = "RV", `3` = "K", `6` = "SF", `8` = "DF", `10` = "KD", `11` = "V", `12` = "EL", `16` = "LA", `21` = "ALT")

# a) Hvor stor en andel af partiets valgprogram handler om hvert emne?
program <- read.csv("cap_data/manifesto_dk_1953_2015.csv") %>%
  filter(year >= 2001, majortopic %in% cap_emner, as.character(party) %in% names(cap_parti)) %>%
  mutate(parti = cap_parti[as.character(party)]) %>%
  count(valgaar = year, parti, emne = majortopic) %>%
  complete(nesting(valgaar, parti), emne = cap_emner, fill = list(n = 0)) %>%
  group_by(valgaar, parti) %>% mutate(andel_program = n / sum(n)) %>% ungroup() %>% select(-n)

# b) Hvor stor en andel af mediets overskrifter handler om hvert emne i måneden?
medieemner <- emner %>% filter(emne_haiku %in% cap_emner) %>%
  count(medie, maaned, emne = emne_haiku) %>%
  complete(nesting(medie, maaned), emne = cap_emner, fill = list(n = 0)) %>%
  group_by(medie, maaned) %>% mutate(andel_medie = n / sum(n)) %>% ungroup() %>% select(-n)

# c) Sammenlign de to fordelinger for hver måned og hvert parti med mandater
overlap <- panel %>% filter(mandater > 0) %>% mutate(valgaar = as.integer(format(valgdato, "%Y"))) %>%
  select(medie, maaned, parti, blok, regering, valgdato, valgaar, mandatandel) %>%
  inner_join(program, by = c("valgaar", "parti"), relationship = "many-to-many") %>%
  inner_join(medieemner, by = c("medie", "maaned", "emne")) %>%
  group_by(medie, maaned, parti, blok, regering, valgdato, mandatandel) %>%
  summarise(EO = 1 - sum(abs(andel_medie - andel_program)) / 2, .groups = "drop")
dr_eo <- overlap %>% filter(medie == "DR")

h3a <- dr_eo %>% filter(valgdato >= as.Date("2005-02-08")) %>% group_by(valgdato, parti) %>%
  summarise(EO = mean(EO), mandatandel = first(mandatandel), maaneder = n(), .groups = "drop") %>% filter(maaneder >= 6) %>%
  group_by(valgdato) %>% summarise(r = cor(mandatandel, EO));                               print(h3a)
h3b <- dr_eo %>% group_by(regering) %>% summarise(EO = mean(EO));                           print(h3b)
h3c <- dr_eo %>% group_by(blok) %>% summarise(EO = mean(EO));                               print(h3c)

# ============ TRIN 9: H4 ALLE FIRE MEDIER (rød minus blå) ============
# Samme mål som H1c, H2b og H3c, nu for hvert medie. Derefter: forskellen i DR minus forskellen i det andet medie.
roed_minus_blaa <- function(d, maal) d %>% select(medie, blok, vaerdi = all_of(maal)) %>%
  pivot_wider(names_from = blok, values_from = vaerdi) %>% mutate(forskel = Rød - Blå, DR_minus_medie = forskel[medie == "DR"] - forskel)
h4a <- blok_synlighed(panel, ekstra) %>% roed_minus_blaa("synlighed");                                     print(h4a)
h4b <- blokke %>% group_by(medie, blok) %>% nettofav() %>% roed_minus_blaa("NF");                          print(h4b)
h4c <- overlap %>% group_by(medie, blok) %>% summarise(EO = mean(EO), .groups = "drop") %>% roed_minus_blaa("EO"); print(h4c)
