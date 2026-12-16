# Speciale
Replication code for a master's thesis on political bias in Danish online news, 2005–2025. Compares party visibility, tone and issue agendas in DR (public service) with TV2, Jyllands-Posten and Politiken, using about 4 million headlines coded with Claude Haiku and validated against human-coded gold standards.
# Replication material: Political balance in DR's news coverage

Code and aggregated results for the master's thesis *Demokrati, dagsordener og DR's røde lejesvende* (Political Science, 2026). The thesis examines the visibility, favourability and issue coverage of Danish political parties in DR's online political news headlines from 2005 to 2025. It compares DR with TV2, Jyllands-Posten and Politiken.

The repository only contains the scripts used in the final analysis. Earlier versions and models that were not selected have been left out.

## Structure

| Folder | Contents |
|---|---|
| `1_indsamling/` | Data collection of headlines from DR (API, sections, Wayback Machine), TV2, Jyllands-Posten and Politiken |
| `2_rensning/` | Merging the four media (`saml_ikke_renset.R`), cleaning and standardisation, comparison with Retriever |
| `3_guldstandarder/` | Sampling and intercoder reliability for gold standard 1 (coding 1) and gold standard 2 (codings 2–4) |
| `4_kodning/grunddata/` | Combined dataset with dates (`bert/kodning1_bert.rds`), which the later steps build on |
| `4_kodning/kodning1_politisk/` | Coding 1 (political yes/no) with Claude Haiku and validation against gold standard 1 |
| `4_kodning/kodning2_4_emne_parti_tone/` | Codings 2–4 (topic, party actors, tone) with Claude Haiku and validation against gold standard 2 |
| `4_kodning/partiskift/` | Correction of party affiliation for politicians who switched parties |
| `5_analyse/` | Analysis I (DR, `analyse_grafer.R`), analysis II (four media, `analyse2_grafer.R`), formal tests and robustness checks |
| `data/` | Public auxiliary data: governments, party switches and the topic distribution of party manifestos (aggregated) |
| `resultater/` | Figures, tables and aggregated data, including the panel `panel_parti_maaned.rds` (party × medium × month) |
| `dokumentation/` | The coding manual |

## Data

Raw data (news headlines) and gold standards with full text are **not** included, as the headlines are protected by copyright. The dataset can be recreated with the data collection scripts, but the sources may have changed since the data was collected. Manifesto Project data (`cap_data/manifesto_dk_1953_2015.csv`) must be obtained from the Manifesto Project.

## Running the code

The scripts were run from a single working directory containing both data and scripts. Data paths (e.g. `bert/kodning1_bert.rds`) and `source()` calls are relative to that directory. To run a script, place it in the working directory together with any helper scripts from the same subfolder.

- R (tidyverse, httr2, openxlsx and others) and Python (transformers, torch).
- Scripts that call Claude require an API key in the environment variable `ANTHROPIC_API_KEY`, e.g. in `~/.Renviron`. The key is not part of the repository.

Scripts, comments and file names are in Danish.
