## -----------------------------------------------------------------------------
## main_tables.R: Tables 3 and 4 (written to output/)
##
## Claessen, C. When leaders dominate: centralized personalism, centralized
## personalization and populism in parliamentary democracies. Acta Politica (2026).
## https://doi.org/10.1057/s41269-026-00463-4
##
##   Table 3  Country selection   -> output/table3_country_selection.tex
##   Table 4  Summary statistics  -> output/table4_summary_statistics.tex
##   Table 1 (definition and level of personalism and personalization) is conceptual;
##   Table 2 and Tables 5-13 are regression tables and come from main_models.R.
##
## source("main_tables.R")
## Run from the repository root. Output is written to output/.
## -----------------------------------------------------------------------------

source("helpers.R")

## Party-year data: 1,790 party-years of 398 parties in 30 parliamentary democracies, 1975-2019
v_dem_country <- readRDS("data/party_years.rds")


## =============================================================================
## Table 3: Country selection (Table A1 in the code comments)
## =============================================================================

country_label <- if ("country_name" %in% names(v_dem_country)) "country_name" else "country_text_id"
year_range <- v_dem_country %>%
  dplyr::group_by(country = .data[[country_label]]) %>%
  dplyr::summarise(min_year = min(year, na.rm = TRUE),
                   max_year = max(year, na.rm = TRUE),
                   n_party  = dplyr::n_distinct(v2paid), .groups = "drop") %>%
  dplyr::arrange(country)
a1_rows <- sprintf("%s%d & %s & %d & %d & %3d \\\\ ",
                   ifelse(seq_len(nrow(year_range)) == 1, "", "  "), seq_len(nrow(year_range)),
                   year_range$country, year_range$min_year, year_range$max_year, year_range$n_party)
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
  a1_rows,
  "   \\hline",
  "\\end{tabular}",
  "\\end{table}"
), tab_path("case_selection"))
message("[01_data_prep_vdem] Wrote ", tab_path("case_selection"), " (", nrow(year_range),
        " countries, ", sum(year_range$n_party), " parties)")


## =============================================================================
## Table 4: Summary statistics (Table A2 in the code comments)
## =============================================================================


# Ten variables. Personalization is the same underlying `v2paind_ord` but
# restricted to parties with n_years_en > 2 (the personalization sample); rows
# outside that subset are coded NA so stargazer drops them from its counts.
#
# Cultural Left-Right: the GRM in 01 scores party-years without ANY of the three
# cultural items at the prior mean (0) instead of NA (63 party-years in the
# paper's sample, all with missing populism, so no regression uses them). They are
# set to NA here, as in the manuscript's Table A2 (N = 1,727). The party averages
# (Figure 1, Table A3) keep them, as in the manuscript.
cult_has_data <- !(is.na(v_dem_country$v2paimmig_ord) & is.na(v_dem_country$v2palgbt_ord) &
                     is.na(v_dem_country$v2paculsup_ord))
summary_stats <- data.frame(
  Populism                       = v_dem_country$populism,
  Personalism                    = v_dem_country$v2paind_ord,
  Personalization                = ifelse(v_dem_country$n_years_en > 2,
                                          v_dem_country$v2paind_ord, NA),
  Year                           = v_dem_country$year,
  `Cultural Left-Right`          = ifelse(cult_has_data, v_dem_country$left_right_cult, NA),
  `Economic Left-Right`          = v_dem_country$v2pariglef_ord_centered,
  `Seat Share`                   = v_dem_country$v2paseatshare,
  `Party in Government`          = v_dem_country$party_in_gov,
  `Total Populist Seat Share`    = v_dem_country$total_populist_shares_without_party,
  `Populists in Government`      = v_dem_country$pop_government_self,
  check.names = FALSE
)

stargazer::stargazer(
  as.data.frame(summary_stats),
  type         = "latex",
  summary.stat = c("n", "mean", "sd", "median", "min", "max"),
  title        = "Summary Statistics",
  label        = "tab:SummaryStatisticsCountry",
  digits       = 2,
  out          = tab_path("summary_statistics")
)
## Years without thousands separators (the N column keeps them), as in the paper.
a2 <- readLines(tab_path("summary_statistics"), warn = FALSE)
i  <- grep("^Year &", a2)
cells <- strsplit(a2[i], " & ", fixed = TRUE)[[1]]
cells[-(1:2)] <- gsub(",", "", cells[-(1:2)], fixed = TRUE)
a2[i] <- paste(cells, collapse = " & ")
writeLines(a2, tab_path("summary_statistics"))

message("[03_descriptives] Wrote ", tab_path("summary_statistics"))
