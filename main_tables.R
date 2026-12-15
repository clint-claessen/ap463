## =============================================================================
## main_tables.R: Tables 3 and 4
##
## Claessen, C. When leaders dominate: centralized personalism, centralized
## personalization and populism in parliamentary democracies. Acta Politica (2026).
## https://doi.org/10.1057/s41269-026-00463-4
##
## Produces  Table 3  Country selection   output/table3_country_selection.tex
##           Table 4  Summary statistics  output/table4_summary_statistics.tex
##           (Table 1 is conceptual; Table 2 and Tables 5-13 come from main_models.R)
## Input     data/party_years.rds
## Run       from the replication package root, in a fresh R session:
##           source("main_tables.R")
## =============================================================================

source("helpers.R")

# Party-years: one row per party and election year; 1,790 party-years of 398
# parties in 30 parliamentary democracies, 1975-2019
party_years <- readRDS("data/party_years.rds")


## =============================================================================
## Table 3: country selection
## =============================================================================
## One row per country: first and last election year and number of parties.
countries <- party_years %>%
  group_by(country = country_name) %>%
  summarise(start     = min(year, na.rm = TRUE),
            end       = max(year, na.rm = TRUE),
            n_parties = n_distinct(v2paid), .groups = "drop") %>%
  arrange(country)

# Rows after the first are indented by two spaces, as in the published file
row_no <- seq_len(nrow(countries))
table3_rows <- sprintf("%s%d & %s & %d & %d & %3d \\\\ ",
                       ifelse(row_no == 1, "", "  "), row_no, countries$country,
                       countries$start, countries$end, countries$n_parties)
writeLines(c(
  "\\begin{table}[ht]",
  "\\caption{Country Selection}",
  "\\label{country_selection}",
  "\\centering",
  "\\begin{tabular}{rllll}",
  "  \\hline",
  "No. & Country & Start & End & No. of \\\\ ",
  " &         &       &     & Parties \\\\ ",
  "  \\hline",
  table3_rows,
  "   \\hline",
  "\\end{tabular}",
  "\\end{table}"
), tab_path("case_selection"))
message("Table 3 written to ", tab_path("case_selection"))


## =============================================================================
## Table 4: summary statistics
## =============================================================================
## Personalization is v2paind_ord in the personalization sample (parties with at
## least three entries, see make_personalization_sample() in helpers.R); the other
## party-years are set to NA so that stargazer describes only that sample.
## The cultural left-right score is set to NA for the 63 party-years without any of
## its three items (immigration, LGBT equality, cultural superiority), which the
## data give the scale's prior mean of 0. None of them has a populism score, so no
## model uses them; Figure 1 and Table 5 average the score as it is in the data.
has_cultural_item <- !(is.na(party_years$v2paimmig_ord) & is.na(party_years$v2palgbt_ord) &
                         is.na(party_years$v2paculsup_ord))
summary_vars <- data.frame(
  Populism                    = party_years$populism,
  Personalism                 = party_years$v2paind_ord,
  Personalization             = ifelse(party_years$n_years_en > 2,
                                       party_years$v2paind_ord, NA),
  Year                        = party_years$year,
  `Cultural Left-Right`       = ifelse(has_cultural_item, party_years$left_right_cult, NA),
  `Economic Left-Right`       = party_years$v2pariglef_ord_centered,
  `Seat Share`                = party_years$v2paseatshare,
  `Party in Government`       = party_years$party_in_gov,
  `Total Populist Seat Share` = party_years$total_populist_shares_without_party,
  `Populists in Government`   = party_years$pop_government_self,
  check.names = FALSE
)

stargazer::stargazer(
  summary_vars,
  type         = "latex",
  summary.stat = c("n", "mean", "sd", "median", "min", "max"),
  title        = "Summary Statistics",
  label        = "tab:SummaryStatisticsCountry",
  digits       = 2,
  out          = tab_path("summary_statistics")
)

# stargazer prints thousands separators; in the Year row the published table keeps
# them only in the N column
table4 <- readLines(tab_path("summary_statistics"), warn = FALSE)
year_row <- grep("^Year &", table4)
cells <- strsplit(table4[year_row], " & ", fixed = TRUE)[[1]]
cells[-(1:2)] <- gsub(",", "", cells[-(1:2)], fixed = TRUE)
table4[year_row] <- paste(cells, collapse = " & ")
writeLines(table4, tab_path("summary_statistics"))
message("Table 4 written to ", tab_path("summary_statistics"))
