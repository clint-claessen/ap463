# Replication materials: When leaders dominate

**When leaders dominate: centralized personalism, centralized personalization and populism in parliamentary democracies**
Clint Claessen. *Acta Politica* (2026). https://doi.org/10.1057/s41269-026-00463-4

This repository reproduces **everything in the article from the original data sources**: the sample and all variables (`main_data.R`), the regression tables (Table 2 and Tables 5–13), the country selection and summary statistics (Tables 3 and 4), Figures 1–4 and the numbers quoted in the text. Table 1 (the definition and level of personalism and personalization) is conceptual. The same files are available as Supplementary Information of the article and at https://github.com/clint-claessen/ap463.

## Contents

| File | Purpose |
|---|---|
| `main_data.R` | Builds the analysis data in `data/` from the original sources: V-Dem and V-Party, POPPA, IPOD, Party Facts and PoPES (see *Data sources*) |
| `main_tables.R` | Table 3 (country selection) and Table 4 (summary statistics) |
| `main_figures.R` | Figures 1–4, as PDF (identical to the article's figure files) and as 300 dpi PNG |
| `main_models.R` | Table 2 and Tables 5–13, as LaTeX tables in the article's layout (coefficients, standard errors, significance stars, fixed-effect rows, N, AIC, R², notes) |
| `main_text_numbers.R` | The numbers quoted in the text (sample counts, correlations, confidence intervals, predictions, models reported in footnotes), each printed next to the value in the article |
| `helpers.R` | Packages, output file names and the functions the main scripts share (the models of Table 2, the table writer, figure saving) |
| `data/*.rds` | The prepared analysis data written by `main_data.R`; `data/*.csv` are the same data as plain text |
| `data/raw/` | The original data files that `main_data.R` reads (PoPES has to be downloaded, see below) |
| `output/` | The results: tables (`.tex`), figures (PDF and PNG) and `text_numbers.txt` |

## How to run

```r
# from the repository root, each script in a fresh R session
source("main_data.R")          # optional: rebuilds data/ from the original sources
source("main_tables.R")        # Tables 3 and 4
source("main_figures.R")       # Figures 1-4
source("main_models.R")        # Table 2 and Tables 5-13
source("main_text_numbers.R")  # numbers in the text (runs main_figures.R and main_models.R first)
```

The analysis scripts read the prepared data in `data/`, so `main_data.R` is only needed to rebuild them from the original sources. A full run takes about two minutes. ggplot2 reports that it removed one row in Figure 1: the Greek party KIDISO has no seat share in V-Party, so its point cannot be sized (as in the article's figure).

**Packages.** Analysis: `dplyr`, `ggplot2`, `estimatr`, `texreg`, `stargazer`, `ggeffects`, `marginaleffects`, `ggpubr`, `ggrepel`, `jtools`, `dbscan`, `broom`. Data preparation: `vdemdata` (from GitHub, see *Data sources*), `ltm`, `dplyr`, `readr`, `readxl`, `tibble`. Tested with R 4.6.1, vdemdata 16.0, ltm 1.2-0, estimatr 2.1.0, texreg 1.40, stargazer 5.2.3, ggplot2 4.0.3 and ggeffects 2.3.2. If Ghostscript is installed, the fonts are embedded in the figure PDFs, as in the article's files.

**Check.** Running `main_data.R` on the sources below rebuilds the files in `data/` exactly. The analysis scripts then reproduce all 914 numbers in Tables 2–13 (coefficients, standard errors, significance stars, N, AIC and R²), Figures 1–4 pixel for pixel and every number quoted in the text.

## Data sources

| Data | File and version | Source | Licence | In `data/raw/` |
|---|---|---|---|---|
| V-Dem (country-year) and V-Party | vdemdata R package 16.0 (V-Dem v16, V-Party V2) | `remotes::install_github("vdeminstitute/vdemdata", ref = "V16")` | see V-Dem | no (R package) |
| POPPA | `poppa_integrated.rds` (waves 2018 and 2023) | Harvard Dataverse, https://doi.org/10.7910/DVN/RMQREQ | CC0 | yes |
| IPOD | `data_ipod.RData`, version 2 | Harvard Dataverse, https://doi.org/10.7910/DVN/PE8TWP | CC0 | yes |
| Party Facts | `partyfacts-external-parties.csv`, downloaded on 13 April 2025 | https://partyfacts.herokuapp.com/download/external-parties-csv/ (updated over time, so the version used is included) | CC0 | yes |
| PoPES | `Dataset_Personalization of Politics Expert Survey (PoPES) 1985-2016_v1-0-0.xlsx`, version 1.0.0 | GESIS, https://doi.org/10.7802/2550 (free access, no registration) | see GESIS | no: download it and save it in `data/raw/` under this name |

`main_data.R` checks the files in `data/raw/` against the MD5 checksums of the versions used (listed in `data/raw/README.md`) and warns if one differs.

**Sample.** All V-Party party-years in 30 parliamentary democracies in the years that V-Dem's Regimes of the World classify as liberal democracies (v2x_regime = 3), from 1975 on. The V-Dem release used for the article coded Poland 1991 as a liberal democracy, whereas V-Dem v16 codes Poland 1990–1992 as an electoral democracy. `main_data.R` therefore sets Poland 1991 to a liberal democracy, which gives the published sample of 398 parties and 1,790 party-years (without this step: 394 parties and 1,781 party-years).

**Merges.** POPPA (wave 1, 2018), IPOD and PoPES are merged with V-Party by Party Facts id and year. IPOD identifies parties by their ParlGov id, which Party Facts links to the Party Facts id. For POPPA, countries without a V-Party observation in 2018 use their 2017 election, or else their 2019 election. In IPOD, the years between a party's observations take the value of the nearest observed year.

**Please cite the original data** when you use them:

- V-Party: Lindberg, S. I. et al. (2022). Varieties of Party Identity and Organization (V-Party) Dataset V2. Varieties of Democracy (V-Dem) Project. https://doi.org/10.23696/vpartydsv2
- V-Dem: Coppedge, M. et al. (2026). V-Dem Dataset v16. Varieties of Democracy (V-Dem) Project. https://doi.org/10.23696/vdemds26
- POPPA: Zaslove, A., Meijers, M., & Huber, R. (2024). Populism and Political Parties Expert Survey 2023 (POPPA). Harvard Dataverse. https://doi.org/10.7910/DVN/RMQREQ. See also Zaslove, A., Huber, R. A., & Meijers, M. J. (2026). The state of populism: Introducing the 2023 wave of the Populism and Political Parties Expert Survey. *Party Politics*, 32(5), 633–650. https://doi.org/10.1177/13540688251361813
- IPOD: Giger, N., & Schumacher, G. (2016). Integrated Party Organization Dataset (IPOD). Harvard Dataverse. https://doi.org/10.7910/DVN/PE8TWP. See also Schumacher, G., & Giger, N. (2017). Who leads the party? On membership size, selectorates and party oligarchy. *Political Studies*, 65(1_suppl), 162–181. https://doi.org/10.1177/0032321716667957
- PoPES: Marino, B., Martocchia Diodati, N., & Verzichelli, L. (2023). Personalization of Politics Expert Survey (PoPES) (1985–2016). GESIS, Cologne. https://doi.org/10.7802/2550
- Party Facts: Döring, H., & Regel, S. (2019). Party Facts: A database of political parties worldwide. *Party Politics*, 25(2), 97–109. https://doi.org/10.1177/1354068818820671

## Model specification

The outcome is a populism index (0–5) built from V-Party's anti-elitism (`v2paanteli`) and people-centrism (`v2papeople`) items, following Goertz: both ordinal items are recoded to 0–3 (the lowest two categories mean "absent"), and the index is their sum minus 1 if both are present, and 0 otherwise. Centralized personalism and centralized personalization are both measured with V-Party's ordinal personalization-of-party item (`v2paind_ord`, 0–4): between parties as personalism, within parties as personalization.

All party-year models are OLS with CR2 cluster-robust standard errors clustered by party (`estimatr::lm_robust`, Bell–McCaffrey degrees of freedom):

```
# Between parties (Table 2, Models 1-2): country and election-year fixed effects
populism ~ factor(personalism) + factor(year) + country                     # Model 1
populism ~ factor(personalism) + <controls> + factor(year) + country        # Model 2

# Within parties (Table 2, Models 3-4): party fixed effects,
# parties with more than two V-Party observations
populism ~ factor(personalization) + party                                  # Model 3
populism ~ factor(personalization) + <controls> + party                     # Model 4

# <controls> = cultural left-right + economic left-right + seat share +
#              total populist seat share + populists in government + party in government
```

Exceptions, as stated in the table notes: Table 6 re-estimates Models 1–2 of Table 2 with standard errors clustered by country, and the party-average models of Table 5 (Models 3–4) and the POPPA cross-section of Table 9 (Models 1–2) use HC2 standard errors. In Tables 7–8 the outcome is the sum of the two populism items (original scale or model estimates), personalism and personalization enter linearly, and cultural left–right is the first principal component of the three cultural items. Table 11 adds the previous election's values within the party (lags). Table 12 reports coefficients standardized by the within-party standard deviations of personalization and populism. Figure 3 shows average adjusted predictions (`ggeffects::ggaverage()`) from Models 2 and 4 of Table 2. Every model is fitted with `lm()` and with `lm_robust()`: the tables take their rows and the AIC from `lm()`, and the estimates, standard errors and p-values from `lm_robust()` (see `helpers.R`).

## Data description (`data/party_years.csv`)

One row is one party in one election year in the V-Party data (1,790 party-years).

| Variable | Description |
|---|---|
| `v2paid` | V-Party party identifier (the clustering variable and the party fixed effects) |
| `v2paenname`, `v2pashname` | Party name and V-Party abbreviation (the labels in Figures 1, 2 and 4) |
| `pf_party_id`, `party_year_id` | Party Facts identifier, and Party Facts identifier plus year (the key for the PoPES, IPOD and POPPA merges) |
| `country`, `country_name`, `country_text_id` | Country: the factor used for the country fixed effects (reference: Belgium), its name and its code |
| `year` | Election year |
| `populism` | Populism index (0–5), the outcome |
| `v2paind_ord` | Personalization of party (ordinal, 0–4): personalism between parties, personalization within parties |
| `n_years_en` | Number of V-Party observations of the party (the within-party models use parties with more than two) |
| `left_right_cult` | Cultural left–right: graded response model of the three V-Party cultural items (immigration `v2paimmig`, LGBT social equality `v2palgbt`, cultural superiority `v2paculsup`); higher is more right-wing |
| `v2pariglef_ord_centered` | Economic left–right (`v2pariglef`), centred on its mean |
| `v2paseatshare` | Seat share of the party (%) |
| `total_populist_shares_without_party` | Total seat share of strongly populist parties (index above 3) in the same country and year, without the party itself |
| `pop_government_self` | 1 if a strongly populist party is in government (0 for a strongly populist party that is itself in government) |
| `party_in_gov` | 1 if the party is in government (senior or junior partner) |
| `v2pa*`, `v2pa*_osp`, `v2pa*_ord`, `v2pa*_nr` | The V-Party items as measurement-model estimates, on the original scale (osp), as ordinal categories (ord) and the number of coders (nr); used in Tables 7–8 |

The other data sets have the same variables plus the measures they add: `bopla` (IPOD's leadership domination index) in `party_years_ipod`; `personalism_popes` and `personalization_popes` (the mean of PoPES's three measures of leader autonomy) in `party_years_popes_all` and `party_years_popes`; and POPPA's `personalised`, `populism_cfa_rescaled`, `lrecon` and `left_right_cult_poppa` (first principal component of POPPA's cultural items, oriented so that higher means more nativist) in `parties_poppa_2018`. Because both sides of a merge have a year or a country column, V-Party's election year is called `year.x` in `party_years_ipod` and V-Party's country factor `country.x` in `parties_poppa_2018`.

## Citation

> Claessen, C. (2026). When leaders dominate: centralized personalism, centralized personalization and populism in parliamentary democracies. *Acta Politica*. https://doi.org/10.1057/s41269-026-00463-4

## Contact

Clint Claessen, clint.claessen@politik.uni-freiburg.de
