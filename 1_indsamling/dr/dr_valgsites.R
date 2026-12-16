# ============================================================
# DR - VALGSITES 2005-2025
# Små sektioner (under 10.000 artikler), som hentes helt
# ============================================================
#
# DR har lagt valgdækning på egne sites, som ikke er med i
# Politik-sektionen. De er alle små nok til at blive hentet
# helt med articleSearch(sites: [...]) uden søgeord.
#
# Resultatet bruges af dr_sektion_supplering.R, når det
# samlede DR-datasæt bygges.


library(dplyr)
library(tibble)
library(jsonlite)


VALG_SITES <- tribble(
  ~site,                 ~site_urn,
  "valg2011",            "urn:dr:drupal:site:bc1eb548-2a8c-4520-85dc-4eb8ca76e579",
  "Valg2015",            "urn:dr:drupal:site:44f56784-2715-45a7-81ff-e4ea21887a30",
  # Hedder "Folketingsvalg 2026", men indeholder valgene 2019 og 2022
  "Folketingsvalg 2026", "urn:dr:drupal:site:52ca7bec-835f-475b-9799-418f14d2820f",
  "KV05",                "urn:dr:drupal:site:14c54086-980f-4a73-be19-d4666cb060c9",
  "KV13",                "urn:dr:drupal:site:263bc3b1-667a-447f-af19-5baba283278a",
  "KV17",                "urn:dr:drupal:site:0b126fac-ae5e-4acf-9bc8-dbb323e13952",
  "KV25",                "urn:dr:drupal:site:edd22ef1-448c-46a1-85cc-71ff90f9f904",
  "EP14",                "urn:dr:drupal:site:fb0feb5c-f671-4a92-bb4f-f02d3c092257",
  "EP-valg 2019",        "urn:dr:drupal:site:07b39435-4c1f-4db5-87af-edebdbaf2e5a",
  "EU-valg 2024",        "urn:dr:drupal:site:f1378bcc-3e4c-4887-8129-d5f394750892"
)

LIMIT <- 50

# Sekunder mellem kald - hensyn til DR
PAUSE <- 2.5

OUT_FILE <- "dr_valgsites_2005_2025.csv"


fetch_valg_page <- function(site_urn, offset) {

  query <- paste0(
    '{ articleSearch(',
    'sites: ["', site_urn, '"], ',
    'onlyPrimary: true, ',
    'limit: ', LIMIT, ', ',
    'offset: ', offset,
    ') { totalCount nodes {',
    ' urn title startDate changedDate summary',
    ' wordCount urlPathId format',
    ' } } }'
  )

  api_url <- paste0(
    "https://www.dr.dk/tjenester/steffi/graphql?query=",
    URLencode(query, reserved = TRUE)
  )

  for (attempt in 1:10) {

    Sys.sleep(PAUSE)

    result <- tryCatch(
      fromJSON(api_url),
      error = function(e) NULL
    )

    if (!is.null(result$data$articleSearch)) {
      return(result$data$articleSearch)
    }

    Sys.sleep(min(attempt * 60, 900))
  }

  stop("DR svarer ikke. Kør scriptet igen senere.")
}


all_rows <- list()

for (i in seq_len(nrow(VALG_SITES))) {

  offset <- 0
  total <- Inf

  while (offset < min(total, 10000)) {

    page <- fetch_valg_page(VALG_SITES$site_urn[i], offset)

    total <- page$totalCount

    if (length(page$nodes) == 0) break

    all_rows[[length(all_rows) + 1]] <- as_tibble(page$nodes) |>
      mutate(site = VALG_SITES$site[i])

    offset <- offset + LIMIT
  }

  cat(
    format(Sys.time(), "%H:%M:%S"),
    "-", VALG_SITES$site[i],
    "- færdig, totalCount:", total, "\n"
  )
}


valg <- bind_rows(all_rows) |>
  distinct(urn, .keep_all = TRUE) |>
  mutate(
    year = as.integer(substr(startDate, 1, 4)),
    date = substr(startDate, 1, 10),
    section = "Valg",
    url = paste0("https://www.dr.dk", urlPathId)
  ) |>
  select(
    urn, year, date, section, site, title, url,
    summary, wordCount, format, startDate, changedDate
  ) |>
  arrange(date)

readr::write_csv(valg, OUT_FILE)

cat("\nFÆRDIG:", nrow(valg), "valgartikler gemt i", OUT_FILE, "\n\n")

print(count(valg, site, year), n = Inf)
