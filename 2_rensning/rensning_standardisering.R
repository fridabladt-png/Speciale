# ============================================================
# RENSNING OG STANDARDISERING: DR, TV 2, JP OG POLITIKEN, 2005-2025
# ============================================================
#
# Læser det ikke-rensede datasæt fra saml_ikke_renset.R. Køres fra R-mappen.
#
# 0. Afgrænsning: DR's sektioner uden for nyhedsområdet, Sport og Ligetil
#    tages fra og gemmes i DR_uden_for_afgraensning.rds.
# 1. Standardisering: renset titel og en normaliseret titel (tn), der
#    bruges til at finde dubletter.
# 2. Fjernes og gemmes i *_fjernet.csv med en grund: fejlsider, dubletter,
#    ikke-artikler og premium-kopier.
# 3. Markeres, men beholdes: generiske titler, pladsholdere, TV 2's livesider
#    og JP's importdage.
#
# Resultat: renset/ (filerne i endelige_datasaet/ ændres ikke).

suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
  library(readr)
  library(tidyr)
})

IND <- Sys.getenv("IKKE_RENSET_FIL", "ikke_renset/ALLE_2005_2025_ikke_renset.rds")
OUT <- Sys.getenv("RENS_OUT", "renset")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

ikke_renset <- readRDS(IND)
medie <- function(m) filter(ikke_renset, .data$medie == m)


# ------------------------------------------------------------
# FÆLLES FUNKTIONER
# ------------------------------------------------------------
norm <- function(x) str_squish(str_to_lower(coalesce(x, "")))

fjern <- function(d, hvilke, grund) {
  list(behold = d[!hvilke, ], fjernet = d[hvilke, ] %>% mutate(grund = grund))
}

# Titler, der går igen mindst 20 gange, regnes som faste rubrikker;
# tomme titler som pladsholdere.
tilfoej_flag <- function(d) {
  hyppige <- d %>% count(tn) %>% filter(n >= 20, tn != "") %>% pull(tn)
  d %>% mutate(flag_generisk = tn %in% hyppige, flag_pladsholder = tn == "")
}

faelles_kolonner <- c("medie", "article_id", "year", "date", "published", "section",
                      "subsection", "title", "url", "source",
                      "flag_generisk", "flag_pladsholder")

gem <- function(d, fjernet, navn) {
  d <- d %>% filter(year %in% 2005:2025) %>% arrange(date, published)
  ekstra <- setdiff(grep("^flag_|^site$", names(d), value = TRUE), faelles_kolonner)
  d <- d %>% select(all_of(c(faelles_kolonner, ekstra)))
  saveRDS(d, file.path(OUT, paste0(navn, "_2005_2025_renset.rds")))
  write_csv(fjernet %>% select(any_of(c("article_id", "year", "date", "section", "title", "url", "grund"))),
            file.path(OUT, paste0(navn, "_fjernet.csv")), na = "")
  cat(sprintf("%-10s %9d artikler, %7d fjernet\n", navn, nrow(d), nrow(fjernet)))
  print(table(fjernet$grund))
  d
}


# ------------------------------------------------------------
# DR
# ------------------------------------------------------------
fejlside <- "^(the page cannot be found|dr\\.dk: siden blev ikke fundet \\(404\\)|siden er ikke fundet|500 intern serverfejl|bad request \\(invalid url\\)|error|404.*|page not found)$"

# Undervisning, børn og unge, livsstil og underholdning samt stof om DR selv
uden_for <- c("DR Lær", "Ultra", "Skole", "Studie", "Dansk", "Historie", "Samfundsfag",
              "Ramasjang", "Børn", "Matematik",
              "event", "Lev nu", "Mad", "Musik", "P3", "Mit Liv", "Det bedste fra DR",
              "Tværs", "Natur & Teknologi", "Satire",
              "Om DR", "Presse", "Brugernes redaktør", "Etik og rettelser", "Medieudviklingen")
saveRDS(filter(medie("DR"), section %in% uden_for), file.path(OUT, "DR_uden_for_afgraensning.rds"))

dr <- medie("DR") %>%
  filter(!section %in% uden_for) %>%
  mutate(title = str_squish(str_remove(title, "^dr\\.dk( › [^›]+)* › ")),
         tn = norm(title))

r1 <- fjern(dr, grepl(fejlside, dr$tn), "fejlside")
r2 <- fjern(r1$behold, duplicated(r1$behold[, c("url", "tn")]), "samme URL og titel")
r3 <- fjern(r2$behold, duplicated(r2$behold[, c("date", "tn")]) & r2$behold$tn != "", "samme dato og titel")
dr_f <- bind_rows(r1$fjernet, r2$fjernet, r3$fjernet)
dr <- r3$behold %>%
  tilfoej_flag()
dr <- gem(dr, dr_f, "DR")


# ------------------------------------------------------------
# TV 2
# ------------------------------------------------------------
tv <- medie("TV2") %>%
  mutate(title = str_squish(str_remove(title, "\\s*\\|\\s*[Nn]yhederne\\.tv2\\.dk\\s*$")),
         tn = norm(title),
         site = str_match(url, "^https?://(?:www\\.)?([a-z0-9-]+)\\.tv2\\.dk")[, 2],
         sti = str_to_lower(str_remove(str_remove(url, "^https?://[^/]+"), "[/?#]+$")),
         # TV 2 har ikke et gennemgående id, så det dannes ud fra URL'en
         article_id = case_when(
           str_detect(url, "[0-9]{4}-[0-9]{2}-[0-9]{2}-[^/?#]+") ~
             str_extract(url, "[0-9]{4}-[0-9]{2}-[0-9]{2}-[^/?#]+"),
           str_detect(url, "id[-=][0-9]+") ~ paste0("id", str_match(url, "id[-=]([0-9]+)")[, 2]),
           TRUE ~ sti)) %>%
  arrange(desc(nchar(url)))  # ved dubletter beholdes URL'en med sektion

r1 <- fjern(tv, duplicated(tv$article_id), "samme artikel (slug/id)")
r2 <- fjern(r1$behold, duplicated(r1$behold[, c("date", "tn")]) & r1$behold$tn != "", "samme dato og titel")

# Gamle nyhederne.tv2.dk-URL'er kan være samme artikel som en ny URL:
# samme titel eller URL-tekst (uden æøå og tegn) inden for ±1 dag.
fold <- function(x) {
  x <- str_replace_all(str_to_lower(coalesce(x, "")), c("æ|ä" = "ae", "ø|ö" = "oe", "å" = "aa", "é" = "e"))
  str_remove_all(x, "[^a-z0-9]")
}
gl <- which(coalesce(r2$behold$site, "") == "nyhederne")
ny <- r2$behold[-gl, ]
ny_slug <- fold(str_remove(str_extract(ny$url, "[0-9]{4}-[0-9]{2}-[0-9]{2}-[^/?#]+"), "^[0-9-]+"))
noegler <- c(paste(ny$date, fold(ny$title)), paste(ny$date, ny_slug))
gl_t <- fold(r2$behold$title[gl])
gl_d <- as.Date(r2$behold$date[gl])
dub <- rep(FALSE, nrow(r2$behold))
dub[gl] <- nchar(gl_t) > 0 & (paste(gl_d, gl_t) %in% noegler | paste(gl_d - 1, gl_t) %in% noegler |
                              paste(gl_d + 1, gl_t) %in% noegler)
r3 <- fjern(r2$behold, dub, "samme artikel under gammel URL")

tv_f <- bind_rows(r1$fjernet, r2$fjernet, r3$fjernet)
tv <- r3$behold %>%
  tilfoej_flag() %>%
  mutate(flag_liveside =
           str_detect(tn, "livecenter|^seneste nyt|^lige nu$|^live:|følg med live|få sidste nyt"))
tv <- gem(tv, tv_f, "TV2")


# ------------------------------------------------------------
# JYLLANDS-POSTEN
# ------------------------------------------------------------
jp <- medie("JP") %>%
  mutate(tn = norm(title), id_num = as.numeric(article_id))

# Eksakte dubletter: samme tidspunkt og titel. Det nyeste id beholdes.
dub <- jp %>%
  filter(tn != "", !is.na(published)) %>%
  group_by(published, tn) %>%
  filter(n() > 1) %>%
  arrange(desc(id_num), .by_group = TRUE) %>%
  mutate(behold = row_number() == 1) %>%
  ungroup()
fjern_ids <- dub$article_id[!dub$behold]
jp_f <- jp %>% filter(article_id %in% fjern_ids) %>% mutate(grund = "eksakt dublet")
jp <- jp %>% filter(!article_id %in% fjern_ids)

# Premium-kopier: samme titel som en artikel i en anden sektion, ±3 dage.
prem <- jp %>%
  filter(section == "premium", tn != "") %>%
  select(article_id, tn, date) %>%
  inner_join(jp %>% filter(section != "premium") %>% select(tn, d2 = date),
             by = "tn", relationship = "many-to-many") %>%
  filter(abs(as.numeric(date - d2)) <= 3) %>%
  distinct(article_id) %>% pull(article_id)
jp_f <- bind_rows(jp_f, jp %>% filter(article_id %in% prem) %>% mutate(grund = "premium-kopi"))
jp <- jp %>% filter(!article_id %in% prem)

# Markeringer. Dage med over 1.000 artikler er importdage, ikke udgivelsesdage.
importdage <- jp %>% count(date) %>% filter(n > 1000) %>% pull(date)
pladsholder_jp <- jp$tn %in% c("", "rubrik mangler", "jyllands-posten") | nchar(jp$tn) < 4
jp <- jp %>%
  tilfoej_flag() %>%
  mutate(flag_pladsholder = flag_pladsholder | pladsholder_jp,
         flag_importdag = date %in% importdage)

jp <- gem(jp, jp_f, "JP")


# ------------------------------------------------------------
# POLITIKEN
# ------------------------------------------------------------
po <- medie("Politiken") %>%
  mutate(tn = norm(title)) %>%
  arrange(desc(as.numeric(article_id)))  # ved dubletter beholdes det nyeste id

r1 <- fjern(po, po$tn %in% c("annonce", "e-avis", "e-avisen"), "ikke en artikel")
r2 <- fjern(r1$behold, duplicated(r1$behold[, c("published", "tn")]) & r1$behold$tn != "", "eksakt dublet")
po_f <- bind_rows(r1$fjernet, r2$fjernet)
po <- r2$behold %>% tilfoej_flag()
po <- gem(po, po_f, "Politiken")


# ------------------------------------------------------------
# SAMLET DATASÆT OG OVERSIGT
# ------------------------------------------------------------
samlet <- bind_rows(lapply(list(dr, tv, jp, po), function(d) select(d, all_of(faelles_kolonner))))
saveRDS(samlet, file.path(OUT, "ALLE_2005_2025_renset.rds"))
write_csv(samlet, file.path(OUT, "ALLE_2005_2025_renset.csv"), na = "")

oversigt <- samlet %>%
  count(year, medie) %>%
  pivot_wider(names_from = medie, values_from = n) %>%
  arrange(year)
write_csv(oversigt, file.path(OUT, "oversigt_pr_aar.csv"))

print(as.data.frame(oversigt))
cat("I alt:", nrow(samlet), "overskrifter\n")
