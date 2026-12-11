# Two Parties, Two Agendas: What Congress Works On, 2017–2024 

Josh Cohn and Ethan Rosier, SURV 727 Final Project

Bills introduced in the 115th–118th Congresses, collected from the Congress.gov API, compared by party, policy area, title wording, election year, and majority status.

## Files

| File | What it does |
|---|---|
| `Get_CongressionalAPI_DATA_Final.R` | Pulls members, sponsored bills, and CRS summaries from the Congress.gov API and saves them to `data/` |
| `727_Analysis_Final.Rmd` | All analysis: policy areas, LDA topic model, title phrases, oppositional titles, and regressions. Saves figures to `figures_final/` and tables to `output/` |
| `727_Analysis_Final.pdf` | Knitted analysis, with code |
| `Final_Paper.Rmd` | The final report. Knits to `Final_Paper.pdf` (submitted as `727_Final_Paper.pdf`) |
| `727_Final_Paper.pdf` | The submitted report |
| `data/` | `bills.rds`, `summaries.rds`, `members.rds`, `bills.csv` |
| `output/` | Result tables and `lda_models.rds` (saved topic models) |
| `figures_final/` | All figures in the paper, including the Figure 1 flowchart |

## How to reproduce

1. *(Optional, about 5 hours)* Re-collect the data: get an API key at https://api.congress.gov/sign-up/, add `CONGRESS_API_KEY=your_key` to `.Renviron`, and run `Get_CongressionalAPI_DATA_Final.R`. The data in `data/` is already included, so this step can be skipped.
2. Knit `727_Analysis_Final.Rmd`. It uses the saved topic models in `output/lda_models.rds`, so the topics match the paper.
3. Knit `Final_Paper.Rmd`.

Packages: `tidyverse`, `httr2`, `tidytext`, `SnowballC`, `quanteda`, `seededlda`, `broom`, `knitr`, `rmarkdown`.
