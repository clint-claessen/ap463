# Replication materials: When leaders dominate

**When leaders dominate: centralized personalism, centralized personalization and populism in parliamentary democracies**
Clint Claessen. *Acta Politica* (2026). https://doi.org/10.1057/s41269-026-00463-4

This repository reproduces **everything in the article**: the regression tables (Table 2 and Tables 5–13), the country selection and summary statistics (Tables 3 and 4), Figures 1–4 and the numbers quoted in the text. Table 1 (the definition and level of personalism and personalization) is conceptual. The same files are available as Supplementary Information of the article and at https://github.com/clint-claessen/ap463.

## Contents

| File | Reproduces |
|---|---|
| `main_tables.R` | Table 3 (country selection) and Table 4 (summary statistics) |
| `main_figures.R` | Figures 1–4, written to `output/` as PDF (identical to the article's figure files) and as 300 dpi PNG |
| `main_models.R` | Table 2 and Tables 5–13, written to `output/` as LaTeX tables in the article's layout (coefficients, standard errors, significance stars, fixed-effect rows, N, AIC, R², notes) |
| `main_text_numbers.R` | The numbers quoted in the text (correlations, confidence intervals, predictions, sample sizes), each printed next to the value in the article and written to `output/text_numbers.txt` |
| `helpers.R` | Packages, output file names, the table writer and the figure helpers used by the main scripts |
| `data/party_years.rds` | Party-year input: 1,790 party-years of 398 parties in 30 parliamentary democracies, 1975–2019, with all model variables. Read by default. |
| `data/party_years_ipod.rds` | Party-years with the IPOD leadership domination index (Table 9) |
| `data/parties_poppa_2018.rds` | 2018 cross-section of parties merged with the first POPPA wave (Table 9) |
| `data/party_years_popes.rds` | Party-years with PoPES data in parties whose PoPES index varies (Table 10, within-party models) |
| `data/party_years_popes_all.rds` | All party-years with PoPES data (Table 10, between-party models) |
| `data/*.csv` | The same five data sets as plain text, for inspection or use outside R |
| `output/` | Generated tables (`.tex`), figures (PDF and PNG) and `text_numbers.txt` |

## How to run

```r
# from the repository root
source("main_tables.R")        # Tables 3 and 4
source("main_figures.R")       # Figures 1-4 -> output/
source("main_models.R")        # Table 2 and Tables 5-13 -> output/
source("main_text_numbers.R")  # numbers in the text (runs main_figures.R and main_models.R first)
```

Dependencies: `dplyr`, `ggplot2`, `estimatr`, `texreg`, `stargazer`, `ggeffects`, `marginaleffects`, `ggpubr`, `ggrepel`, `jtools`, `dbscan`, `broom`, `purrr`. Tested on R 4.6.1 (estimatr 2.1.0, texreg 1.40, ggplot2 4.0.3, ggeffects 2.3.2). If Ghostscript is installed, the fonts are embedded in the figure PDFs, as in the published files. A full run takes about a minute.

The code comments use the appendix numbering of the accepted manuscript: Tables A1–A11 are Tables 3–13 of the published article, and Figure A1 is Figure 4.

## Model specification

The outcome is the populism index (0–5) built from V-Party's anti-elitism (`v2paanteli`) and people-centrism (`v2papeople`) items, following Goertz: both ordinal items are recoded 0–3 (the lowest two categories = 0), and the index is their sum minus 1 if both are at least 1, and 0 otherwise. Centralized personalism and centralized personalization are both measured with V-Party's ordinal personalization-of-party item (`v2paind_ord`, 0–4): between parties as personalism, within parties as personalization.

All party-year models are OLS with CR2 cluster-robust standard errors clustered by party (`estimatr::lm_robust`, Bell–McCaffrey degrees of freedom):

```
# Between parties (Table 2, models 1-2): country and election-year fixed effects
populism ~ factor(personalism) + factor(year) + country                     # Model 1
populism ~ factor(personalism) + <controls> + factor(year) + country        # Model 2

# Within parties (Table 2, models 3-4): party fixed effects,
# parties with more than two V-Party observations
populism ~ factor(personalization) + party                                  # Model 3
populism ~ factor(personalization) + <controls> + party                     # Model 4

# <controls> = cultural left-right + economic left-right + seat share +
#              total populist seat share + populists in government + party in government
```

Exceptions, as stated in the table notes: Table 6 re-estimates models 1–2 with standard errors clustered by country, and the party-average models of Table 5 (models 3–4) and the POPPA cross-section of Table 9 (models 1–2) use HC2 standard errors. In Tables 7–8 the outcome is the sum of the two populism items (original scale or model estimates), personalism and personalization enter linearly, and cultural left-right is the first principal component of the three cultural items. Table 11 uses the previous election's value within the party (lags). Table 12 reports coefficients standardized by the within-party standard deviations of personalization and populism. Figure 3 shows average adjusted predictions (`ggeffects::ggaverage()`) from models 2 and 4 of Table 2.

## Data description (`data/party_years.csv`)

One row is one party in one election year in the V-Party data.

| Variable | Description |
|---|---|
| `v2paid` | V-Party party identifier (the clustering variable and the party fixed effects) |
| `v2paenname`, `v2pashname` | Party name and V-Party abbreviation (used for the labels in Figures 1, 2 and 4) |
| `pf_party_id`, `party_year_id` | Party Facts identifier, and `pf_party_id` plus year (the key for the PoPES, IPOD and POPPA merges) |
| `country`, `country_name`, `country_text_id` | Country (the factor used for the country fixed effects), its name and its code |
| `year`, `year_centered` | Election year, and year centred on its mean |
| `e_regiongeo` | V-Dem geographic region |
| `populism` | Populism index (0–5), the outcome |
| `v2paind_ord` | Personalization of party (ordinal, 0–4): personalism between parties, personalization within parties |
| `left_right_cult` | Cultural left–right: graded response model of the three V-Party cultural items (immigration `v2paimmig`, LGBT social equality `v2palgbt`, cultural superiority `v2paculsup`); higher is more right-wing |
| `v2pariglef_ord_centered` | Economic left–right (`v2pariglef`), centred |
| `v2paseatshare` | Seat share of the party (%) |
| `total_populist_shares_without_party` | Total seat share of strongly populist parties (index above 3) in the country and year, without the party itself |
| `pop_government_self` | 1 if a strongly populist party is in government (0 for a strongly populist party that is itself in government) |
| `party_in_gov` | 1 if the party is in government (senior or junior partner) |
| `n_years_en` | Number of V-Party observations of the party (the within-party models use parties with more than two) |
| `v2pa*`, `v2pa*_osp`, `v2pa*_ord`, `v2pa*_nr` | V-Party items as model estimates, on the original scale (osp), as ordinal categories (ord) and the number of coders (nr), used in Tables 7–8 |

The other data sets have the same columns plus the measure they add: `bopla` (IPOD leadership domination index; values between a party's IPOD observations are taken from the nearest observed year), `personalization_popes` and `personalism_popes` (mean of PoPES's three leadership-autonomy measures), and POPPA's `personalised`, `populism_cfa_rescaled`, `lrecon` and `left_right_cult_poppa` (first principal component of POPPA's cultural items).

**Sources.** The data are derived from the following sources. Please cite them when you use the data:

- V-Party: Lindberg, S. I. et al. (2022). Varieties of Party Identity and Organization (V-Party) Dataset V2. Varieties of Democracy (V-Dem) Project. https://doi.org/10.23696/vpartydsv2
- POPPA: Zaslove, A., Huber, R. A., & Meijers, M. J. (2026). The state of populism: Introducing the 2023 wave of the Populism and Political Parties Expert Survey. *Party Politics*, 32(5), 633–650. https://doi.org/10.1177/13540688251361813
- IPOD: Schumacher, G., & Giger, N. (2017). Who leads the party? On membership size, selectorates and party oligarchy. *Political Studies*, 65(1_suppl), 162–181. https://doi.org/10.1177/0032321716667957
- PoPES: Marino, B., Diodati, N. M., & Verzichelli, L. (2021). Candidate selection, personalization of politics, and political careers: Insights from Italy (2006–2016). In G. Sandri & A. Seddone (Eds.), *New Paths for Selecting Political Elites* (pp. 82–105). Routledge. https://doi.org/10.4324/9781003022893-5

The raw source files are not redistributed here. The data preparation (the sample of liberal democracies from V-Dem, the populism index, the cultural left–right scale and the merges with POPPA, IPOD and PoPES via Party Facts and ParlGov) is available from the author upon request.

## Citation

> Claessen, C. (2026). When leaders dominate: centralized personalism, centralized personalization and populism in parliamentary democracies. *Acta Politica*. https://doi.org/10.1057/s41269-026-00463-4

## Contact

Clint Claessen, clint.claessen@politik.uni-freiburg.de
