# ============================================================
# SAMLET IKKE-RENSET DATASÆT: DR, TV 2, JP OG POLITIKEN, 2005-2025
# ============================================================
#
# Lægger de indsamlede filer sammen i ét datasæt med samme kolonner.
# Der fjernes hverken dubletter, fejlsider eller sektioner, og titlerne
# er urørte. Rensningen sker i rensning_standardisering.R. Køres fra R-mappen.
#
# TV 2's tidligere datasæt (TV2_hele_datasættet.csv) indgår ikke, fordi det
# ikke kan dokumenteres fuldt ud, hvordan filen er lavet.
#
# To former for overlap er allerede væk i de indsamlede filer:
#   - DR: dr_samlet_endelig.R beholder første fund af en artikel på tværs
#     af DR's kilder.
#   - TV 2: samme URL er kun med én gang fra artikellisten, fordi kørslerne
#     overlapper (1.466 rækker).
#
# Resultat: ikke_renset/ALLE_2005_2025_ikke_renset.rds og .csv

suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
  library(readr)
})

OUT <- Sys.getenv("IKKE_RENSET_OUT", "ikke_renset")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

kolonner <- c("medie", "article_id", "year", "date", "published", "section",
              "subsection", "title", "url", "source")

# ------------------------------------------------------------
# DR
# ------------------------------------------------------------
dr <- readRDS("dr_endelig/DR_2005_2025_endelig_alle_sektioner.rds") %>%
  mutate(medie = "DR", article_id = coalesce(urn, url),
         date = as.Date(date), published = NA_character_, subsection = NA_character_)

# ------------------------------------------------------------
# TV 2: Wayback + artikellisten
# ------------------------------------------------------------
tv_wayback <- read_csv("TV2_2005_2025_samlet.csv", show_col_types = FALSE) %>%
  filter(source == "Wayback 2005-2011") %>%
  mutate(url = coalesce(direct_url, final_url, original),
         date = publication_date,
         section = coalesce(section_url, first_segment),
         subsection = NA_character_)

tv_huller <- bind_rows(lapply(list.files("tv2_deck_alle/huller", full.names = TRUE), function(f) readRDS(f)$rows))
tv_deck <- bind_rows(
  readRDS("tv2_direct_2012_2025/tv2_direkte_2012_2025.rds") %>% select(url, title, label),
  readRDS("tv2_deck_alle/tv2_deck_alle_2005_2025.rds") %>% select(url, title, label),
  tv_huller %>% select(url, title, label)
) %>%
  mutate(url = sub("[?#].*$", "", url),
         date = as.Date(str_extract(url, "20[0-9]{2}-[0-9]{2}-[0-9]{2}")),
         year = as.integer(format(date, "%Y")),
         sti = str_remove(url, "^https?://[^/]+"),
         section = ifelse(grepl("^/20[0-9]{2}-", sti), NA_character_, sub("^/([^/]+)/.*$", "\\1", sti)),
         subsection = label, source = "TV2 deck-endpoint") %>%
  distinct(url, .keep_all = TRUE)

tv <- bind_rows(tv_wayback, tv_deck) %>%
  mutate(medie = "TV2", article_id = NA_character_, published = NA_character_,  # id dannes ved rensningen
         year = as.integer(year))

# ------------------------------------------------------------
# JYLLANDS-POSTEN: alle sektioner, også Erhverv og JP Aarhus
# ------------------------------------------------------------
jp <- readRDS("jp_alle/jp_alle_artikler_2005_2025.rds") %>%
  mutate(medie = "JP", article_id = sprintf("%.0f", article_id),
         subsection = meta_section, source = "JP sitemaps")

# ------------------------------------------------------------
# POLITIKEN
# ------------------------------------------------------------
po <- readRDS("politiken_arkiv/politiken_2005_2025.rds") %>%
  mutate(medie = "Politiken", article_id = sprintf("%.0f", article_id),
         published = paste0(date, "T", time),
         source = "Politikens datoarkiv")

# ------------------------------------------------------------
# SAMLET
# ------------------------------------------------------------
alle <- bind_rows(lapply(list(dr, tv, jp, po), function(d) select(d, all_of(kolonner))))

saveRDS(alle, file.path(OUT, "ALLE_2005_2025_ikke_renset.rds"))
write_csv(alle, file.path(OUT, "ALLE_2005_2025_ikke_renset.csv"), na = "")

print(as.data.frame(count(alle, medie)))
cat("I alt:", nrow(alle), "rækker\n")
