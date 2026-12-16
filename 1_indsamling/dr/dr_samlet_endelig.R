# ============================================================
# DR - ENDELIGT SAMLET DATASÆT 2005-2025
# Alle DR-kilder slået sammen, uden dubletter
# ============================================================
#
# KILDER (i prioriteret rækkefølge - første fund af en artikel vinder)
#   1. API-fil           ~/dr_api_all_complete.csv
#   2. API sektion + søgeord  dr_sektion_supplering/ord/*.rds
#   3. Valgsites         dr_valgsites_2005_2025.csv
#   4. Wayback forsider (plan B)  dr_wayback_forsider/dr_forside_supplering.csv
#   5. Wayback moderne (dit tidligere datasæt)  ~/dr_wayback_full/DR_MODERN_API_COMPLETE.rds
#   6. Wayback supplering (gamle .htm + moderne)  dr_wayback_supplering/dr_wayback_supplering.csv
#   7. Wayback gamle .htm (dit tidligere datasæt)  ~/dr_wayback_full/DR_7HOUR_DATASET.rds
#   8. DR øvrige hovedområder (Sport, Ligetil, DR Lær, P3 ...)  dr_ovrige/dr_ovrige_sektioner.csv
#
# DEDUPLIKERING
#   - Først på urn (DR's artikel-id).
#   - Derefter på dato + titel (normaliseret), så samme artikel i
#     gammel .htm-form og ny form kun tæller én gang. Rækker med urn
#     foretrækkes.
#
# SEKTION
#   Bestemmes ud fra URL'en (fx /nyheder/indland/ = Indland,
#   /nyheder/seneste/ = Kort nyt). Kilden kan afvige fra URL'en.


packages <- c("dplyr", "readr", "tidyr")
missing_packages <- packages[!packages %in% rownames(installed.packages())]
if (length(missing_packages) > 0) install.packages(missing_packages)
invisible(lapply(packages, library, character.only = TRUE))


TARGET_START <- as.Date("2005-01-01")
TARGET_END   <- as.Date("2025-12-31")

OUT <- "dr_endelig"
dir.create(OUT, showWarnings = FALSE)

home <- path.expand("~")

log_dr <- function(...) cat(format(Sys.time(), "%H:%M:%S"), "-", ..., "\n")


# ------------------------------------------------------------
# 1. INDLÆS KILDER
# ------------------------------------------------------------

as_chr <- function(df) mutate(df, across(everything(), as.character))

sources <- list()

sources$api <- read_csv(file.path(home, "dr_api_all_complete.csv"),
                        show_col_types = FALSE, col_types = cols(.default = "c")) |>
  transmute(urn, date = substr(startDate, 1, 10), section, title, url,
            source = "API-fil")

slugs <- c(indland = "Indland", udland = "Udland", regionalt = "Regionalt",
           kortnyt = "Kort nyt", nyheder = "Nyheder")

sources$supplering <- bind_rows(lapply(
  list.files("dr_sektion_supplering/ord", pattern = "\\.rds$", full.names = TRUE),
  function(f) {
    r <- tryCatch(readRDS(f)$rows, error = function(e) NULL)
    if (is.null(r) || nrow(r) == 0) return(NULL)
    r |> transmute(urn, date = substr(startDate, 1, 10),
                   section = unname(slugs[sub("_.*$", "", basename(f))]),
                   title, url = paste0("https://www.dr.dk", urlPathId),
                   source = "API sektion + søgeord")
  }
))

sources$valg <- read_csv("dr_valgsites_2005_2025.csv", show_col_types = FALSE,
                         col_types = cols(.default = "c")) |>
  transmute(urn, date, section, title, url, source = "Valgsites")

sources$forsider <- read_csv("dr_wayback_forsider/dr_forside_supplering.csv",
                             show_col_types = FALSE, col_types = cols(.default = "c")) |>
  transmute(urn, date, section, title, url, source = "Wayback forsider (plan B)")

sources$wayback_moderne <- readRDS(file.path(home, "dr_wayback_full", "DR_MODERN_API_COMPLETE.rds")) |>
  filter(!is.na(urn), !is.na(startDate)) |>
  transmute(urn, date = substr(startDate, 1, 10), section, title,
            url = paste0("https://www.dr.dk", urlPathId),
            source = "Wayback moderne (tidligere)") |>
  as_chr()

sources$wayback_supplering <- read_csv("dr_wayback_supplering/dr_wayback_supplering.csv",
                                       show_col_types = FALSE, col_types = cols(.default = "c")) |>
  transmute(urn, date, section, title, url, source)

sources$wayback_gammel <- readRDS(file.path(home, "dr_wayback_full", "DR_7HOUR_DATASET.rds")) |>
  filter(!is.na(title), !is.na(article_date)) |>
  transmute(urn = NA_character_, date = article_date, section, title, url = clean_url,
            source = "Wayback gamle .htm (tidligere)") |>
  as_chr()

# DR's øvrige hovedområder (Sport, Ligetil, DR Lær, P3 ...) fra dr_ovrige_sektioner.R
ovrige_file <- "dr_ovrige/dr_ovrige_sektioner.csv"
if (file.exists(ovrige_file)) {
  sources$ovrige <- read_csv(ovrige_file, show_col_types = FALSE, col_types = cols(.default = "c")) |>
    transmute(urn, date, section, title, url, source)
}

for (n in names(sources)) log_dr(n, ":", nrow(sources[[n]]), "rækker")


# ------------------------------------------------------------
# 2. SEKTION UD FRA URL
# ------------------------------------------------------------

section_from_url <- function(url, fallback) {
  u <- tolower(url)
  case_when(
    grepl("dr\\.dk/nyheder/politik/(valg|valg20[0-9]{2}|kv[0-9]{2}|kommunalvalg|ep-valg|folketingsvalg)/", u) ~ "Valg",
    grepl("dr\\.dk/nyheder/indland/", u) ~ "Indland",
    grepl("dr\\.dk/nyheder/udland/", u) ~ "Udland",
    grepl("dr\\.dk/nyheder/regionale/", u) ~ "Regionalt",
    grepl("dr\\.dk/nyheder/seneste/", u) ~ "Kort nyt",
    grepl("dr\\.dk/nyheder/politik/", u) ~ "Politik",
    grepl("dr\\.dk/nyheder/penge/", u) ~ "Penge",
    grepl("dr\\.dk/nyheder/kultur/", u) ~ "Kultur",
    grepl("dr\\.dk/nyheder/viden/", u) ~ "Viden",
    grepl("dr\\.dk/nyheder/vejret/", u) ~ "Vejret",
    grepl("dr\\.dk/nyheder/[^/]+/?$", u) ~ "Nyheder",
    TRUE ~ fallback
  )
}


# ------------------------------------------------------------
# 3. SAML OG DEDUPLIKÉR
# ------------------------------------------------------------

normalize_title <- function(x) tolower(gsub("[^[:alnum:]]", "", x))

raw <- bind_rows(sources) |>
  mutate(
    date_d = as.Date(substr(date, 1, 10)),
    section = section_from_url(url, section),
    title = trimws(title)
  ) |>
  filter(!is.na(date_d), date_d >= TARGET_START, date_d <= TARGET_END,
         !is.na(title), nzchar(title))

log_dr("Rækker i alt før deduplikering:", nrow(raw))

dr <- raw |>
  # 1) samme urn = samme artikel (første kilde vinder)
  mutate(key = ifelse(is.na(urn), paste("nourn", date, normalize_title(title)), urn)) |>
  distinct(key, .keep_all = TRUE) |>
  # 2) samme dato + titel = samme artikel; rækker med urn foretrækkes
  mutate(title_key = paste(date_d, normalize_title(title))) |>
  arrange(is.na(urn)) |>
  distinct(title_key, .keep_all = TRUE) |>
  transmute(
    urn,
    year = as.integer(format(date_d, "%Y")),
    date = format(date_d),
    section,
    title,
    url,
    source
  ) |>
  arrange(date, section, title)

log_dr("Unikke DR-artikler 2005-2025:", nrow(dr))


# ------------------------------------------------------------
# 4. GEM
# ------------------------------------------------------------

nyhedssektioner <- c("Indland", "Udland", "Kort nyt", "Politik", "Valg", "Nyheder")

write_csv(dr, file.path(OUT, "DR_2005_2025_endelig_alle_sektioner.csv"))
saveRDS(dr, file.path(OUT, "DR_2005_2025_endelig_alle_sektioner.rds"))

write_csv(filter(dr, section %in% nyhedssektioner),
          file.path(OUT, "DR_2005_2025_endelig_nyhedssektioner.csv"))
write_csv(filter(dr, section %in% c("Indland", "Udland")),
          file.path(OUT, "DR_2005_2025_endelig_indland_udland.csv"))
write_csv(filter(dr, section == "Regionalt"),
          file.path(OUT, "DR_2005_2025_endelig_regionalt.csv"))
write_csv(filter(dr, section == "Kort nyt"),
          file.path(OUT, "DR_2005_2025_endelig_kort_nyt.csv"))

pr_aar <- dr |>
  mutate(gruppe = ifelse(section %in% c(nyhedssektioner, "Regionalt", "Penge", "Kultur", "Viden", "Vejret", "Sport", "Ligetil", "DR Lær"),
                         section, "Øvrige")) |>
  count(year, gruppe) |>
  pivot_wider(names_from = gruppe, values_from = n, values_fill = 0) |>
  mutate(I_alt = rowSums(across(-year))) |>
  arrange(year)

write_csv(pr_aar, file.path(OUT, "DR_endelig_pr_aar_og_sektion.csv"))

kilder <- dr |> count(source, sort = TRUE)
write_csv(kilder, file.path(OUT, "DR_endelig_kilder.csv"))


# ------------------------------------------------------------
# 5. OPSUMMERING
# ------------------------------------------------------------

cat("\n\n============================================\n")
cat("FÆRDIG\n")
cat("============================================\n\n")

cat("Unikke DR-artikler 2005-2025:", nrow(dr), "\n")
cat("Heraf nyhedssektioner (", paste(nyhedssektioner, collapse = ", "), "):",
    sum(dr$section %in% nyhedssektioner), "\n")
cat("Heraf Indland + Udland:", sum(dr$section %in% c("Indland", "Udland")), "\n\n")

cat("Artikler pr. kilde (efter deduplikering):\n")
print(kilder, n = Inf)

cat("\nArtikler pr. år og sektion:\n")
print(pr_aar, n = Inf, width = 200)
