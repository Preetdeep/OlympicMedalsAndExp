# Olympic medals: does experience win?

Using more than 120 years of Olympic results, this 2021 analysis finds that after 1950 medal winners are older on average than non-medallists, and the gap is widest for gold medallists. It treats age as a proxy for Olympic experience and shows that having competed at an earlier Games raises the probability of winning a medal.

**Working title:** *Olympic Medals: Matter of Nerves*, Dr Preet Deep Singh, August 2021. Tokyo 2020 (held in 2021) is not in the data.

## Files
| File | What it is |
|---|---|
| `202108008OlyAges.Rmd` / `.pdf` | The paper (R Markdown source and knitted PDF) |
| `20210807OlyAthletes.R` | Exploratory script: medal flags and mean age by year for medallists and non-medallists |
| `OlympicMedalsAndExp.Rproj` | RStudio project file |

## Data
The public Kaggle dataset "120 years of Olympic history: athletes and results" (`athlete_events.csv`). The scripts read it from `~/Downloads/archive/`; change that path to wherever you save it.

## Reproduce
Install `dplyr`, `readr` and `xtable`, download the dataset, and knit `202108008OlyAges.Rmd`.
