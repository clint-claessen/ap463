## -----------------------------------------------------------------------------
## main_models.R: regression tables (written to output/ as LaTeX tables)
##
## Claessen, C. When leaders dominate: centralized personalism, centralized
## personalization and populism in parliamentary democracies. Acta Politica (2026).
## https://doi.org/10.1057/s41269-026-00463-4
##
##   Table 2   Main models (personalism: models 1-2; personalization: models 3-4)
##   Table 5   Party-year and party-average models
##   Table 6   Models 1-2 with standard errors clustered by country
##   Tables 7-8  V-Party original scales and model estimates (all coders; four coders or more)
##   Table 9   POPPA and IPOD
##   Table 10  PoPES
##   Table 11  Lagged variables
##   Table 12  Beta-standardized coefficients
##   Table 13  Moderation by cultural right-wing position
##   Standard errors: CR2 cluster-robust, clustered by party (estimatr::lm_robust),
##   unless a table note says otherwise.
##
## source("main_models.R")
## Run from the repository root. Output is written to output/.
## -----------------------------------------------------------------------------

source("helpers.R")

## Party-year data: 1,790 party-years of 398 parties in 30 parliamentary democracies, 1975-2019
v_dem_country <- readRDS("data/party_years.rds")
## Samples merged with IPOD, PoPES and POPPA (robustness, Tables 9 and 10)
v_dem_country_ipod       <- readRDS("data/party_years_ipod.rds")
v_dem_country_popes      <- readRDS("data/party_years_popes.rds")
v_dem_country_popes3     <- readRDS("data/party_years_popes_all.rds")
v_dem_country_poppa_2018 <- readRDS("data/parties_poppa_2018.rds")


## =============================================================================
## Table 2: Main regressions; Table 6: country-clustered SEs; Table 12: beta-standardized
## =============================================================================

# Personalization subset (as built in 01)
v_dem_country_personalization        <- base::subset(v_dem_country, v_dem_country$n_years_en > 2)
v_dem_country_personalization$personalization <- v_dem_country_personalization$v2paind_ord
v_dem_country_personalization$v2paid <- as.factor(v_dem_country_personalization$v2paid)

v_dem_country_personalization_lagged <- v_dem_country_personalization %>%
  dplyr::group_by(v2paid) %>%
  dplyr::arrange(year, .by_group = TRUE) %>%
  dplyr::mutate(
    personalization_lag = dplyr::lag(personalization),
    populism_lag        = dplyr::lag(populism)
  ) %>%
  dplyr::ungroup()

# Model 1: Base Personalism (country and election-year FE)
model1        <- lm(populism ~ as.factor(v2paind_ord) + as.factor(year) + country, data = v_dem_country)
model1_robust <- lm_robust(populism ~ as.factor(v2paind_ord) + as.factor(year) + country,
                           data = v_dem_country, clusters = v2paid, se_type = "CR2")

# Model 2: Personalism with controls
model2        <- lm(populism ~ as.factor(v2paind_ord) + left_right_cult + v2pariglef_ord_centered +
                      v2paseatshare + total_populist_shares_without_party + pop_government_self +
                      party_in_gov + as.factor(year) + country,
                    data = v_dem_country)
model2_robust <- lm_robust(populism ~ as.factor(v2paind_ord) + left_right_cult + v2pariglef_ord_centered +
                             v2paseatshare + total_populist_shares_without_party + pop_government_self +
                             party_in_gov + as.factor(year) + country,
                           data = v_dem_country, clusters = v2paid, se_type = "CR2")

# Models 1-2 with CR2 standard errors clustered by country (Table A4)
model1_country_cr2 <- lm_robust(populism ~ as.factor(v2paind_ord) + as.factor(year) + country,
                                data = v_dem_country, clusters = country, se_type = "CR2")
model2_country_cr2 <- lm_robust(populism ~ as.factor(v2paind_ord) + left_right_cult + v2pariglef_ord_centered +
                                  v2paseatshare + total_populist_shares_without_party + pop_government_self +
                                  party_in_gov + as.factor(year) + country,
                                data = v_dem_country, clusters = country, se_type = "CR2")

# Model 3: Base Personalization (party FE)
model3        <- lm(populism ~ as.factor(personalization) + v2paid,
                    data = v_dem_country_personalization_lagged)
model3_robust <- lm_robust(populism ~ as.factor(personalization) + v2paid,
                           data = v_dem_country_personalization_lagged, clusters = v2paid, se_type = "CR2")

# Model 4: Personalization with controls (party FE)
model4        <- lm(populism ~ as.factor(personalization) + left_right_cult +
                      v2pariglef_ord_centered + v2paseatshare + total_populist_shares_without_party +
                      pop_government_self + party_in_gov + v2paid,
                    data = v_dem_country_personalization_lagged)
model4_robust <- lm_robust(populism ~ as.factor(personalization) + left_right_cult +
                             v2pariglef_ord_centered + v2paseatshare + total_populist_shares_without_party +
                             pop_government_self + party_in_gov + v2paid,
                           data = v_dem_country_personalization_lagged, clusters = v2paid, se_type = "CR2")

# Reverse-direction models (used for Table A10 beta-standardization)
model5_robust <- lm_robust(personalization ~ populism + v2paid,
                           data = v_dem_country_personalization_lagged, clusters = v2paid, se_type = "CR2")
model6        <- lm(personalization ~ populism + left_right_cult + v2pariglef_ord_centered +
                      v2paseatshare + total_populist_shares_without_party + pop_government_self +
                      party_in_gov + v2paid,
                    data = v_dem_country_personalization_lagged)
model6_robust <- lm_robust(personalization ~ populism + left_right_cult + v2pariglef_ord_centered +
                             v2paseatshare + total_populist_shares_without_party + pop_government_self +
                             party_in_gov + v2paid,
                           data = v_dem_country_personalization_lagged, clusters = v2paid, se_type = "CR2")
model7_robust <- lm_robust(personalization ~ populism + populism_lag + left_right_cult + v2pariglef_ord_centered +
                             v2paseatshare + total_populist_shares_without_party + pop_government_self +
                             party_in_gov + v2paid,
                           data = v_dem_country_personalization_lagged, clusters = v2paid, se_type = "CR2")

model8_robust <- lm_robust(populism ~ personalization + v2paid,
                           data = v_dem_country_personalization_lagged, clusters = v2paid, se_type = "CR2")
model9        <- lm(populism ~ personalization + left_right_cult + v2pariglef_ord_centered +
                      v2paseatshare + total_populist_shares_without_party + pop_government_self +
                      party_in_gov + v2paid,
                    data = v_dem_country_personalization_lagged)
model9_robust <- lm_robust(populism ~ personalization + left_right_cult + v2pariglef_ord_centered +
                             v2paseatshare + total_populist_shares_without_party + pop_government_self +
                             party_in_gov + v2paid,
                           data = v_dem_country_personalization_lagged, clusters = v2paid, se_type = "CR2")
model10_robust <- lm_robust(populism ~ personalization + personalization_lag + left_right_cult +
                              v2pariglef_ord_centered + v2paseatshare + total_populist_shares_without_party +
                              pop_government_self + party_in_gov + v2paid,
                            data = v_dem_country_personalization_lagged, clusters = v2paid, se_type = "CR2")

## Display labels shared by Table 2 and Table A4
coef_map_main <- list(
  "as.factor(v2paind_ord)1"             = "Personalism 1",
  "as.factor(v2paind_ord)2"             = "Personalism 2",
  "as.factor(v2paind_ord)3"             = "Personalism 3",
  "as.factor(v2paind_ord)4"             = "Personalism 4$^{\\dag}$",
  "as.factor(personalization)1"         = "Personalization 1",
  "as.factor(personalization)2"         = "Personalization 2",
  "as.factor(personalization)3"         = "Personalization 3",
  "as.factor(personalization)4"         = "Personalization 4$^{\\dag}$",
  "left_right_cult"                     = "Cultural Left-Right",
  "v2pariglef_ord_centered"             = "Economic Left-Right",
  "v2paseatshare"                       = "Seat Share",
  "total_populist_shares_without_party" = "Total Pop. Seat Share",
  "pop_government_self"                 = "Populists in Government",
  "party_in_gov"                        = "Party in Government",
  "year_centered"                       = "Year",
  "(Intercept)"                         = "(Intercept)"
)


## =============================================================================
## Table 2: Centralized personalism, centralized personalization and populism
## =============================================================================

model1_robust_tidy <- broom::tidy(model1_robust)
model2_robust_tidy <- broom::tidy(model2_robust)
model3_robust_tidy <- broom::tidy(model3_robust)
model4_robust_tidy <- broom::tidy(model4_robust)

se1     <- list(model1_robust_tidy$std.error, model2_robust_tidy$std.error,
                model3_robust_tidy$std.error, model4_robust_tidy$std.error)
p_vec1  <- list(model1_robust_tidy$p.value,   model2_robust_tidy$p.value,
                model3_robust_tidy$p.value,   model4_robust_tidy$p.value)
coefs1  <- list(model1_robust_tidy$estimate,  model2_robust_tidy$estimate,
                model3_robust_tidy$estimate,  model4_robust_tidy$estimate)

custom.gof.rows1 <- list(
  "Party FEs"         = c("no", "no", "yes", "yes"),
  "Country FEs"       = c("yes","yes","no",  "no"),
  "Election-year FEs" = c("yes","yes","no",  "no"),
  "N"                 = c(round(model1_robust$nobs, 0), round(model2_robust$nobs, 0),
                          round(model3_robust$nobs, 0), round(model4_robust$nobs, 0)),
  "AIC"               = c(round(AIC(model1),1), round(AIC(model2),1),
                          round(AIC(model3),1), round(AIC(model4),1)),
  'R$^2$'             = c(round(model1_robust$r.squared, 2),
                          round(model2_robust$r.squared, 2),
                          round(model3_robust$r.squared, 2),
                          round(model4_robust$r.squared, 2))
)

TABLE2_NOTES <- c(
  "$^{***}$p $<$ .001;$^{**}$p $<$ .01; $^{*}$p $<$ .05; $^{+}$p $<$ .1; Robust standard errors clustered by party (CR2);",
  "$\\dag$: Personalism and Personalization 0 are reference categories and 4 are personal parties."
)

write_paper_table(
  models             = list(model1, model2, model3, model4),
  out_file           = tab_path("main_regression"),
  caption            = "OLS Regressions of Personalism, Personalization and Populism",
  label              = "table:regression_results1",
  custom.model.names = c("Model 1", "Model 2", "Model 3", "Model 4"),
  ci.force           = FALSE,
  override.coef      = coefs1, override.se = se1, override.p = p_vec1,
  custom.coef.map    = coef_map_main,
  custom.gof.rows    = custom.gof.rows1,
  dv_header_text     = "Populism (Goertz Index)",
  resize_width       = "0.86\\textwidth",
  float_pos          = "!hp",
  vspace             = "-.1cm",
  note_lines         = TABLE2_NOTES
)
message("[05_analysis_main] Wrote ", tab_path("main_regression"))


## =============================================================================
## Table 6: Models 1-2 with standard errors clustered by country (Table A4 in the code comments)
## =============================================================================

t_cc1 <- broom::tidy(model1_country_cr2)
t_cc2 <- broom::tidy(model2_country_cr2)

TABLE_A4_LABEL <- "table:robust_country_cluster"
n_country_clusters <- unique(c(model1_country_cr2$nclusters, model2_country_cr2$nclusters))
stopifnot(length(n_country_clusters) == 1)
TABLE_A4_NOTES <- c(
  "$^{***}$p $<$ .001;$^{**}$p $<$ .01; $^{*}$p $<$ .05; $^{+}$p $<$ .1;",
  sprintf("Robust standard errors clustered by country (CR2, %d clusters);", n_country_clusters),
  "$\\dag$: Personalism 0 is the reference category and 4 are personal parties."
)

write_paper_table(
  models             = list(model1, model2),
  out_file           = tab_path("country_cluster"),
  caption            = "OLS Regressions of Personalism and Populism with Standard Errors Clustered by Country",
  label              = TABLE_A4_LABEL,
  custom.model.names = c("Model 1", "Model 2"),
  ci.force           = FALSE,
  override.coef      = list(t_cc1$estimate, t_cc2$estimate),
  override.se        = list(t_cc1$std.error, t_cc2$std.error),
  override.p         = list(t_cc1$p.value, t_cc2$p.value),
  custom.coef.map    = coef_map_main,
  custom.gof.rows    = list(
    "Party FEs"         = c("no", "no"),
    "Country FEs"       = c("yes", "yes"),
    "Election-year FEs" = c("yes", "yes"),
    "N"                 = c(round(model1_country_cr2$nobs, 0), round(model2_country_cr2$nobs, 0)),
    "AIC"               = c(round(AIC(model1), 1), round(AIC(model2), 1)),
    'R$^2$'             = c(round(model1_country_cr2$r.squared, 2), round(model2_country_cr2$r.squared, 2))
  ),
  dv_header_text     = "Populism (Goertz Index)",
  resize_width       = "0.74\\textwidth",
  vspace             = "-.1cm",
  note_lines         = TABLE_A4_NOTES
)
message("[05_analysis_main] Wrote ", tab_path("country_cluster"))


## =============================================================================
## Table 12: Beta-standardized coefficients (Table A10 in the code comments)
## =============================================================================

# Within-party SDs computed in the model-estimation sample (n = 1493).
model_data <- v_dem_country_personalization_lagged %>%
  dplyr::filter(!is.na(personalization), !is.na(populism),
                !is.na(left_right_cult), !is.na(v2pariglef_ord_centered),
                !is.na(v2paseatshare), !is.na(total_populist_shares_without_party),
                !is.na(pop_government_self), !is.na(party_in_gov))

within_sds_model6 <- model_data %>%
  dplyr::group_by(v2paid) %>%
  dplyr::mutate(
    personalization_within = personalization - mean(personalization, na.rm = TRUE),
    populism_within        = populism        - mean(populism,        na.rm = TRUE)
  ) %>%
  dplyr::ungroup() %>%
  dplyr::summarise(
    sd_personalization = sd(personalization_within, na.rm = TRUE),
    sd_populism        = sd(populism_within,        na.rm = TRUE)
  )

# Standardize: beta_std = beta x SD_x / SD_y. The focal coefficient is standardized;
# the other rows of each column are rescaled by the same factor.
model9_robust_tidy_std <- broom::tidy(model9_robust)
model6_robust_tidy_std <- broom::tidy(model6_robust)

model9_robust_tidy_std$estimate  <- model9_robust_tidy_std$estimate *
  (within_sds_model6$sd_personalization / within_sds_model6$sd_populism)
model9_robust_tidy_std$std.error <- model9_robust_tidy_std$std.error *
  (within_sds_model6$sd_personalization / within_sds_model6$sd_populism)

model6_robust_tidy_std$estimate  <- model6_robust_tidy_std$estimate *
  (within_sds_model6$sd_populism        / within_sds_model6$sd_personalization)
model6_robust_tidy_std$std.error <- model6_robust_tidy_std$std.error *
  (within_sds_model6$sd_populism        / within_sds_model6$sd_personalization)

se3     <- list(model9_robust_tidy_std$std.error, model6_robust_tidy_std$std.error)
p_vec3  <- list(model9_robust_tidy_std$p.value,   model6_robust_tidy_std$p.value)
coefs3  <- list(model9_robust_tidy_std$estimate,  model6_robust_tidy_std$estimate)

custom.gof.rows3 <- list(
  "Party FEs"         = c("yes", "yes"),
  "Country FEs"       = c("no",  "no"),
  "Election-year FEs" = c("no",  "no"),
  "N"                 = c(round(model9_robust$nobs, 0), round(model6_robust$nobs, 0)),
  "AIC"               = c(round(AIC(model9), 1),        round(AIC(model6), 1)),
  'R$^2$'             = c(round(model9_robust$r.squared, 2),
                          round(model6_robust$r.squared, 2))
)

# Column order: model9 has DV = Populism (IV Personalization), model6 has
# DV = Personalization (IV Populism); the paper calls them "Model 2 (std)" and
# "Model 5 (std)".
write_paper_table(
  models             = list(model9, model6),
  out_file           = tab_path("beta_standardized"),
  caption            = "OLS Regressions of Populism and Personalization with $\\beta$-standardized coefficients",
  label              = "table:robust_regression_results_betastd",
  custom.model.names = c("Model 2 (std)", "Model 5 (std)"),
  ci.force           = FALSE,
  override.coef      = coefs3, override.se = se3, override.p = p_vec3,
  custom.coef.map = list(
    "personalization"                     = "Personalization",
    "populism"                            = "Populism",
    "left_right_cult"                     = "Cultural Left-Right",
    "v2pariglef_ord_centered"             = "Economic Left-Right",
    "v2paseatshare"                       = "Seat Share",
    "total_populist_shares_without_party" = "Total Pop. Seat Share",
    "pop_government_self"                 = "Populists in Government",
    "party_in_gov"                        = "Party in Government",
    "(Intercept)"                         = "(Intercept)"
  ),
  custom.gof.rows  = custom.gof.rows3,
  dv_header_text   = "",                                   # bare "Dependent Variable:"
  extra_header_row = c("Populism", "Personalization"),     # actual DV of each model column
  resize_width     = "0.74\\textwidth",
  vspace           = "-.1cm",
  note_lines = c(
    "$^{***}$p $<$ .001;$^{**}$p $<$ .01; $^{*}$p $<$ .05; $^{+}$p $<$ .1; Personalization and Populism coefficients",
    "standardized by within-party SDs (other rows rescaled by the same factor);",
    "Robust standard errors clustered by party (CR2)"
  )
)
message("[05_analysis_main] Wrote ", tab_path("beta_standardized"))


## =============================================================================
## Table 5: Party-year and party-average models (Table A3 in the code comments)
## =============================================================================

# Party-averaged data, grouped by v2paid (398 party IDs; regression N 367/361).
get_mode <- function(x) {
  x <- na.omit(x)
  uniq_vals <- unique(x)
  uniq_vals[which.max(tabulate(match(x, uniq_vals)))]
}
v_dem_country_party <- v_dem_country %>%
  dplyr::group_by(v2paid) %>%
  dplyr::summarise(
    across(where(is.numeric),        ~ mean(.x, na.rm = TRUE)),
    across(where(~ !is.numeric(.x)), ~ get_mode(.x))
  )

## ---- Party-year spec (full panel), CR2 clustered by party --------------------------
vdem_model1_ism_original <- lm(populism ~ v2paind_ord + as.factor(year) + country,
                               data = v_dem_country)
vdem_model1_ism_results_original <- lm_robust(populism ~ v2paind_ord + as.factor(year) + country,
                                              data = v_dem_country, clusters = v2paid, se_type = "CR2")
vdem_model1.1_ism_original <- lm(populism ~ v2paind_ord + left_right_cult + v2pariglef_ord_centered +
                                   v2paseatshare + total_populist_shares_without_party +
                                   pop_government_self + party_in_gov + as.factor(year) + country,
                                 data = v_dem_country)
vdem_model1.1_ism_results_original <- lm_robust(populism ~ v2paind_ord + left_right_cult + v2pariglef_ord_centered +
                                                  v2paseatshare + total_populist_shares_without_party +
                                                  pop_government_self + party_in_gov + as.factor(year) + country,
                                                data = v_dem_country, clusters = v2paid, se_type = "CR2")

## ---- Party-averaged spec (HC2) ----------------------------------------------------
vdem_model1_ism_av           <- lm(populism ~ v2paind_ord + country, data = v_dem_country_party)
vdem_model1_ism_results_av   <- lm_robust(populism ~ v2paind_ord + country, data = v_dem_country_party)

vdem_model1.1_ism_av <- lm(populism ~ v2paind_ord + left_right_cult + v2pariglef_ord_centered +
                             v2paseatshare + total_populist_shares_without_party +
                             pop_government_self + party_in_gov + country,
                           data = v_dem_country_party)
vdem_model1.1_ism_results_av <- lm_robust(populism ~ v2paind_ord + left_right_cult + v2pariglef_ord_centered +
                                            v2paseatshare + total_populist_shares_without_party +
                                            pop_government_self + party_in_gov + country,
                                          data = v_dem_country_party)

## ---- Texreg -----------------------------------------------------------------
vdem_model1_ism_results_tidy_original   <- broom::tidy(vdem_model1_ism_results_original)
vdem_model1.1_ism_results_tidy_original <- broom::tidy(vdem_model1.1_ism_results_original)
vdem_model1_ism_results_tidy_av         <- broom::tidy(vdem_model1_ism_results_av)
vdem_model1.1_ism_results_tidy_av       <- broom::tidy(vdem_model1.1_ism_results_av)

se1     <- list(vdem_model1_ism_results_tidy_original$std.error,
                vdem_model1.1_ism_results_tidy_original$std.error,
                vdem_model1_ism_results_tidy_av$std.error,
                vdem_model1.1_ism_results_tidy_av$std.error)
p_vec1  <- list(vdem_model1_ism_results_tidy_original$p.value,
                vdem_model1.1_ism_results_tidy_original$p.value,
                vdem_model1_ism_results_tidy_av$p.value,
                vdem_model1.1_ism_results_tidy_av$p.value)
coefs1  <- list(vdem_model1_ism_results_tidy_original$estimate,
                vdem_model1.1_ism_results_tidy_original$estimate,
                vdem_model1_ism_results_tidy_av$estimate,
                vdem_model1.1_ism_results_tidy_av$estimate)

custom.gof.rows1 <- list(
  "Party FEs"         = c("no", "no", "no", "no"),
  "Country FEs"       = c("yes","yes","yes","yes"),
  "Election-year FEs" = c("yes","yes","no", "no"),
  "Observations"      = c(round(nobs(vdem_model1_ism_original), 1),
                          round(nobs(vdem_model1.1_ism_original), 1),
                          round(nobs(vdem_model1_ism_av), 1),
                          round(nobs(vdem_model1.1_ism_av), 1)),
  "AIC"               = c(round(AIC(vdem_model1_ism_original), 1),
                          round(AIC(vdem_model1.1_ism_original), 1),
                          round(AIC(vdem_model1_ism_av), 1),
                          round(AIC(vdem_model1.1_ism_av), 1)),
  'R$^2$'             = c(round(vdem_model1_ism_results_original$r.squared, 2),
                          round(vdem_model1.1_ism_results_original$r.squared, 2),
                          round(vdem_model1_ism_results_av$r.squared, 2),
                          round(vdem_model1.1_ism_results_av$r.squared, 2))
)

write_paper_table(
  models             = list(vdem_model1_ism_original, vdem_model1.1_ism_original,
                            vdem_model1_ism_av,       vdem_model1.1_ism_av),
  out_file           = tab_path("party_average"),
  caption            = "OLS Regressions of Personalism and Populism: Party-Year and Party-Average Models",
  label              = "table:regression_results_robust_average",
  custom.model.names = c("Model 1", "Model 2", "Model 3", "Model 4"),
  override.coef      = coefs1, override.se = se1, override.p = p_vec1,
  custom.coef.map = list(
    "v2paind_ord"                         = "Personalism",
    "left_right_cult"                     = "Cultural Left-Right",
    "v2pariglef_ord_centered"             = "Economic Left-Right",
    "v2paseatshare"                       = "Seat Share",
    "total_populist_shares_without_party" = "Total Pop. Seat Share",
    "pop_government_self"                 = "Populists in Government",
    "party_in_gov"                        = "Party in Government",
    "year_centered"                       = "Year",
    "(Intercept)"                         = "(Intercept)"
  ),
  custom.gof.rows  = custom.gof.rows1,
  dv_header_text   = "Populism (Goertz Index)",
  extra_header_row = c("party-year", "party-year", "party average", "party average"),
  resize_width     = "0.74\\textwidth",
  vspace           = "-.1cm",
  note_lines = c(
    "$^{***}$p $<$ .001;$^{**}$p $<$ .01; $^{*}$p $<$ .05; $^{+}$p $<$ .1; Robust standard errors clustered by party (CR2) in",
    "Models 1 and 2, HC2 robust standard errors in Models 3 and 4"
  )
)
message("[06_robustness_party_average] Wrote ", tab_path("party_average"))


## =============================================================================
## Tables 7 and 8: V-Party original scales and estimates (Tables A5 and A6 in the code comments)
## =============================================================================

run_osp_block <- function(dat, out_path, caption_text, label_text, note_lines) {
  dat <- as.data.frame(dat)
  dat$populism_osp  <- dat$v2paanteli_osp + dat$v2papeople_osp
  dat$populism_orig <- dat$v2paanteli     + dat$v2papeople

  cultural_items_osp <- dplyr::select(dat, v2paimmig_osp, v2palgbt_osp, v2paculsup_osp)
  pca_osp     <- stats::prcomp(na.omit(cultural_items_osp), scale. = TRUE)
  scores_osp  <- orient_pc1(pca_osp$x[, 1], dat$left_right_cult[complete.cases(cultural_items_osp)])
  dat$left_right_cult_osp <- NA
  dat$left_right_cult_osp[complete.cases(cultural_items_osp)] <- scores_osp

  cultural_items_orig <- dplyr::select(dat, v2paimmig, v2palgbt, v2paculsup)
  pca_orig    <- stats::prcomp(na.omit(cultural_items_orig), scale. = TRUE)
  scores_orig <- orient_pc1(pca_orig$x[, 1], dat$left_right_cult[complete.cases(cultural_items_orig)])
  dat$left_right_cult_orig <- NA
  dat$left_right_cult_orig[complete.cases(cultural_items_orig)] <- scores_orig
  message(sprintf("[07] %s: cor(PC1, GRM cultural scale) = %.3f (osp), %.3f (orig.)", label_text,
                  stats::cor(dat$left_right_cult_osp,  dat$left_right_cult, use = "complete.obs"),
                  stats::cor(dat$left_right_cult_orig, dat$left_right_cult, use = "complete.obs")))

  dat$v2pariglef_osp_centered  <- as.numeric(scale(dat$v2pariglef_osp,  center = TRUE, scale = FALSE))
  dat$v2pariglef_orig_centered <- as.numeric(scale(dat$v2pariglef,      center = TRUE, scale = FALSE))

  # Personalism (country and election-year FE), CR2 clustered by party
  m1_osp <- lm(populism_osp ~ v2paind_osp + as.factor(year) + country, data = dat)
  m1_osp_robust <- lm_robust(populism_osp ~ v2paind_osp + as.factor(year) + country,
                             data = dat, clusters = v2paid, se_type = "CR2")
  m1.1_osp <- lm(populism_osp ~ v2paind_osp + left_right_cult_osp + v2pariglef_osp_centered +
                   v2paseatshare + total_populist_shares_without_party + pop_government_self +
                   party_in_gov + as.factor(year) + country, data = dat)
  m1.1_osp_robust <- lm_robust(populism_osp ~ v2paind_osp + left_right_cult_osp + v2pariglef_osp_centered +
                                 v2paseatshare + total_populist_shares_without_party + pop_government_self +
                                 party_in_gov + as.factor(year) + country,
                               data = dat, clusters = v2paid, se_type = "CR2")
  m1.1_orig <- lm(populism_orig ~ v2paind + left_right_cult_orig + v2pariglef_orig_centered +
                    v2paseatshare + total_populist_shares_without_party + pop_government_self +
                    party_in_gov + as.factor(year) + country, data = dat)
  m1.1_orig_robust <- lm_robust(populism_orig ~ v2paind + left_right_cult_orig + v2pariglef_orig_centered +
                                  v2paseatshare + total_populist_shares_without_party + pop_government_self +
                                  party_in_gov + as.factor(year) + country,
                                data = dat, clusters = v2paid, se_type = "CR2")

  # Personalization (party FE), CR2 clustered by party
  dat_pers <- base::subset(dat, dat$n_years_en > 2)
  dat_pers$personalization_osp  <- dat_pers$v2paind_osp
  dat_pers$personalization_orig <- dat_pers$v2paind
  dat_pers$v2paid <- as.factor(dat_pers$v2paid)

  m1_ion_osp    <- lm(populism_osp ~ personalization_osp + v2paid, data = dat_pers)
  m1.1_ion_osp  <- lm(populism_osp ~ personalization_osp + left_right_cult_osp + v2pariglef_osp_centered +
                        v2paseatshare + total_populist_shares_without_party + pop_government_self +
                        party_in_gov + v2paid, data = dat_pers)
  m1.1_ion_orig <- lm(populism_orig ~ personalization_orig + left_right_cult_orig + v2pariglef_orig_centered +
                        v2paseatshare + total_populist_shares_without_party + pop_government_self +
                        party_in_gov + v2paid, data = dat_pers)

  m1.1_ion1_osp_robust <- lm_robust(populism_osp ~ personalization_osp + v2paid,
                                    data = dat_pers, clusters = v2paid, se_type = "CR2")
  m1.1_ion2_osp_robust <- lm_robust(populism_osp ~ personalization_osp + left_right_cult_osp + v2pariglef_osp_centered +
                                      v2paseatshare + total_populist_shares_without_party + pop_government_self +
                                      party_in_gov + v2paid,
                                    data = dat_pers, clusters = v2paid, se_type = "CR2")
  m1.1_ion2_orig_robust <- lm_robust(populism_orig ~ personalization_orig + left_right_cult_orig + v2pariglef_orig_centered +
                                       v2paseatshare + total_populist_shares_without_party + pop_government_self +
                                       party_in_gov + v2paid,
                                     data = dat_pers, clusters = v2paid, se_type = "CR2")

  # Tidies + texreg ------------------------------------------------------------
  t1 <- broom::tidy(m1_osp_robust)
  t2 <- broom::tidy(m1.1_osp_robust)
  t3 <- broom::tidy(m1.1_orig_robust)
  t4 <- broom::tidy(m1.1_ion1_osp_robust)
  t5 <- broom::tidy(m1.1_ion2_osp_robust)
  t6 <- broom::tidy(m1.1_ion2_orig_robust)

  se1     <- list(t1$std.error, t2$std.error, t3$std.error, t4$std.error, t5$std.error, t6$std.error)
  p_vec1  <- list(t1$p.value,   t2$p.value,   t3$p.value,   t4$p.value,   t5$p.value,   t6$p.value)
  coefs1  <- list(t1$estimate,  t2$estimate,  t3$estimate,  t4$estimate,  t5$estimate,  t6$estimate)

  custom.gof.rows1 <- list(
    "Party FEs"         = c("no",  "no",  "no",  "yes", "yes", "yes"),
    "Country FEs"       = c("yes", "yes", "yes", "no",  "no",  "no"),
    "Election-year FEs" = c("yes", "yes", "yes", "no",  "no",  "no"),
    "Observations"      = c(nobs(m1_osp), nobs(m1.1_osp), nobs(m1.1_orig),
                            nobs(m1_ion_osp), nobs(m1.1_ion_osp), nobs(m1.1_ion_orig)),
    "AIC"               = c(round(AIC(m1_osp), 1),       round(AIC(m1.1_osp), 1),
                            round(AIC(m1.1_orig), 1),    round(AIC(m1_ion_osp), 1),
                            round(AIC(m1.1_ion_osp), 1), round(AIC(m1.1_ion_orig), 1)),
    'R$^2$'             = c(round(m1_osp_robust$r.squared, 2),
                            round(m1.1_osp_robust$r.squared, 2),
                            round(m1.1_orig_robust$r.squared, 2),
                            round(m1.1_ion1_osp_robust$r.squared, 2),
                            round(m1.1_ion2_osp_robust$r.squared, 2),
                            round(m1.1_ion2_orig_robust$r.squared, 2))
  )

  write_paper_table(
    models             = list(m1_osp, m1.1_osp, m1.1_orig, m1_ion_osp, m1.1_ion_osp, m1.1_ion_orig),
    out_file           = out_path,
    caption            = caption_text,
    label              = label_text,
    custom.model.names = c("Model 1", "Model 2", "Model 3", "Model 4", "Model 5", "Model 6"),
    override.coef      = coefs1, override.se = se1, override.p = p_vec1,
    custom.coef.map = list(
      "v2paind_osp"                         = "Personalism",
      "personalization_osp"                 = "Personalization",
      "v2paind"                             = "Personalism",
      "personalization_orig"                = "Personalization",
      "left_right_cult_osp"                 = "Cultural Left-Right",
      "left_right_cult_orig"                = "Cultural Left-Right",
      "v2pariglef_osp_centered"             = "Economic Left-Right",
      "v2pariglef_orig_centered"            = "Economic Left-Right",
      "v2paseatshare"                       = "Seat Share",
      "total_populist_shares_without_party" = "Total Pop. Seat Share",
      "pop_government_self"                 = "Populists in Government",
      "party_in_gov"                        = "Party in Government",
      "year_centered"                       = "Year",
      "(Intercept)"                         = "(Intercept)"
    ),
    custom.gof.rows  = custom.gof.rows1,
    dv_header_text   = "Populist Rhetoric",
    extra_header_row = c("osp", "osp", "orig.", "osp", "osp", "orig."),
    resize_width     = "1\\textwidth",
    vspace           = "-.3cm",
    note_lines       = note_lines
  )
  message("[07_robustness_original_scales] Wrote ", out_path)
  invisible(list(m1_osp_robust = m1_osp_robust, m1.1_osp_robust = m1.1_osp_robust,
                 m1.1_orig_robust = m1.1_orig_robust, m1.1_ion1_osp_robust = m1.1_ion1_osp_robust))
}

osp_note_lines <- c(
  "$^{***}$p $<$ .001;$^{**}$p $<$ .01; $^{*}$p $<$ .05; $^{+}$p $<$ .1; Robust standard errors clustered by party (CR2);",
  "osp: V-Party original scales; orig.: V-Party original model estimates"
)

## ---- Table A5: full sample -------------------------------------------------------
osp_full <- run_osp_block(
  v_dem_country,
  tab_path("original_scales"),
  caption_text = "OLS Regressions of Personalism, Personalization and Populism with V-Party original scales and model estimates",
  label_text   = "table:robust_regression_results1",
  note_lines   = osp_note_lines
)

## ---- Table A6: >= 4 coders on all seven items --------------------------------------
v_dem_country_reduced <- subset(
  v_dem_country,
  v_dem_country$v2paanteli_nr > 3 & v_dem_country$v2papeople_nr > 3 &
    v_dem_country$v2paimmig_nr > 3 & v_dem_country$v2palgbt_nr > 3 &
    v_dem_country$v2paculsup_nr > 3 & v_dem_country$v2pariglef_nr > 3 &
    v_dem_country$v2paind_nr > 3
)
osp_reduced <- run_osp_block(
  v_dem_country_reduced,
  tab_path("original_scales_4plus_coders"),
  caption_text = "OLS Regressions of Personalism, Personalization and Populism with V-Party original scales and model estimates with four coders or more",
  label_text   = "table:robust_regression_results2",
  note_lines   = osp_note_lines
)


## =============================================================================
## Tables 9 and 10: POPPA, IPOD and PoPES (Tables A7 and A8 in the code comments)
## =============================================================================

## ============================================================================
## POPPA models (country FE on 2018 cross-section)
## ============================================================================
v_dem_country_poppa_2018$country <- v_dem_country_poppa_2018$country.x

poppa_1 <- lm(populism_cfa_rescaled ~ personalised + country, data = v_dem_country_poppa_2018)
poppa_1_robust <- lm_robust(populism_cfa_rescaled ~ personalised + country, data = v_dem_country_poppa_2018)

poppa_2 <- lm(populism_cfa_rescaled ~ personalised + left_right_cult_poppa + lrecon +
                v2paseatshare + total_populist_shares_without_party + pop_government_self +
                party_in_gov + country, data = v_dem_country_poppa_2018)
poppa_2_robust <- lm_robust(populism_cfa_rescaled ~ personalised + left_right_cult_poppa + lrecon +
                              v2paseatshare + total_populist_shares_without_party + pop_government_self +
                              party_in_gov + country, data = v_dem_country_poppa_2018)

## ============================================================================
## Schumacher/Giger IPOD models
## ============================================================================
v_dem_country_ipod$year <- v_dem_country_ipod$year.x

schugig_1 <- lm(populism ~ bopla + as.factor(year) + country, data = v_dem_country_ipod)
schugig_1.1_robust <- lm_robust(populism ~ bopla + as.factor(year) + country,
                                data = v_dem_country_ipod, clusters = v2paid, se_type = "CR2")

schugig_1.1_ism <- lm(populism ~ bopla + left_right_cult + v2pariglef_ord_centered +
                        v2paseatshare + total_populist_shares_without_party + pop_government_self +
                        party_in_gov + as.factor(year) + country, data = v_dem_country_ipod)
schugig_1.1_ism_robust <- lm_robust(populism ~ bopla + left_right_cult + v2pariglef_ord_centered +
                                      v2paseatshare + total_populist_shares_without_party + pop_government_self +
                                      party_in_gov + as.factor(year) + country,
                                    data = v_dem_country_ipod, clusters = v2paid, se_type = "CR2")

## IPOD party-FE -- requires party-year filter on within-party variation.
## The original Poppa & PopBERT Robustness.R script assumed v_dem_country_ipod
## had been re-loaded from start.RData (which already carried n_years_ipod), so
## the left_join below was expected to suffix to .x/.y. In this clean pipeline
## v_dem_country_ipod is built fresh, so we drop any pre-existing n_years_ipod
## before joining and then reference the unsuffixed column.
if ("n_years_ipod" %in% colnames(v_dem_country_ipod)) {
  v_dem_country_ipod <- dplyr::select(v_dem_country_ipod, -n_years_ipod)
}
year_count2 <- v_dem_country_ipod %>%
  dplyr::group_by(v2paid) %>%
  dplyr::summarise(n_years_ipod = dplyr::n_distinct(year))
v_dem_country_ipod <- dplyr::left_join(v_dem_country_ipod, year_count2, by = "v2paid")

v_dem_country_ipod2 <- v_dem_country_ipod %>%
  dplyr::filter(n_years_ipod > 1) %>%
  dplyr::group_by(partyfacts_id) %>%
  dplyr::filter(dplyr::n_distinct(bopla) > 1) %>%
  dplyr::ungroup()
v_dem_country_ipod2$v2paid                 <- as.factor(v_dem_country_ipod2$v2paid)
v_dem_country_ipod2$personalization_bopla  <- v_dem_country_ipod2$bopla

bopla_sd <- sd(v_dem_country_ipod2$personalization_bopla, na.rm = TRUE)
v_dem_country_ipod3 <- v_dem_country_ipod2 %>%
  dplyr::group_by(v2paid) %>%
  dplyr::filter((max(personalization_bopla, na.rm = TRUE) - min(personalization_bopla, na.rm = TRUE)) > bopla_sd) %>%
  dplyr::ungroup()
v_dem_country_ipod3$v2paid <- as.factor(v_dem_country_ipod3$v2paid)

schugig_model1_ion <- lm(populism ~ personalization_bopla + v2paid, data = v_dem_country_ipod3)
## FIX (30 Aug, audit C3): pop_government_self is constant within the party
## FEs in this restricted sample (aliased -> NA), which silently broke the
## CR2 override in texreg (OLS SEs were printed). Dropped from this model.
schugig_model1.1_ion <- lm(populism ~ personalization_bopla + left_right_cult + v2pariglef_ord_centered +
                             v2paseatshare + total_populist_shares_without_party +
                             party_in_gov + v2paid, data = v_dem_country_ipod3)

schugig_model1.1_ion1 <- lm_robust(populism ~ personalization_bopla + v2paid,
                                   data = v_dem_country_ipod3, clusters = v2paid, se_type = "CR2")
schugig_model1.1_ion2 <- lm_robust(populism ~ personalization_bopla + left_right_cult + v2pariglef_ord_centered +
                                     v2paseatshare + total_populist_shares_without_party +
                                     party_in_gov + v2paid,
                                   data = v_dem_country_ipod3, clusters = v2paid)

## ============================================================================
## Table A7: POPPA + Schumacher/Giger (IPOD)
## ============================================================================
poppa_1_robust_tidy        <- broom::tidy(poppa_1_robust)
poppa_2_robust_tidy        <- broom::tidy(poppa_2_robust)
schugig_1.1_robust_tidy    <- broom::tidy(schugig_1.1_robust)
schugig_1.1_ism_robust_tidy<- broom::tidy(schugig_1.1_ism_robust)
schugig_model1.1_ion1_tidy <- broom::tidy(schugig_model1.1_ion1)
schugig_model1.1_ion2_tidy <- broom::tidy(schugig_model1.1_ion2)

se1     <- list(poppa_1_robust_tidy$std.error, poppa_2_robust_tidy$std.error,
                schugig_1.1_robust_tidy$std.error, schugig_1.1_ism_robust_tidy$std.error,
                schugig_model1.1_ion1_tidy$std.error, schugig_model1.1_ion2_tidy$std.error)
p_vec1  <- list(poppa_1_robust_tidy$p.value, poppa_2_robust_tidy$p.value,
                schugig_1.1_robust_tidy$p.value, schugig_1.1_ism_robust_tidy$p.value,
                schugig_model1.1_ion1_tidy$p.value, schugig_model1.1_ion2_tidy$p.value)
coefs1  <- list(poppa_1_robust_tidy$estimate, poppa_2_robust_tidy$estimate,
                schugig_1.1_robust_tidy$estimate, schugig_1.1_ism_robust_tidy$estimate,
                schugig_model1.1_ion1_tidy$estimate, schugig_model1.1_ion2_tidy$estimate)

custom.gof.rows1 <- list(
  "Party FEs"         = c("no","no","no","no","yes","yes"),
  "Country FEs"       = c("yes","yes","yes","yes","no","no"),
  "Election-year FEs" = c("no","no","yes","yes","no","no"),
  "Observations"      = c(nobs(poppa_1), nobs(poppa_2),
                          nobs(schugig_1), nobs(schugig_1.1_ism),
                          nobs(schugig_model1_ion), nobs(schugig_model1.1_ion)),
  "AIC"               = c(round(AIC(poppa_1), 1), round(AIC(poppa_2), 1),
                          round(AIC(schugig_1), 1), round(AIC(schugig_1.1_ism), 1),
                          round(AIC(schugig_model1_ion), 1), round(AIC(schugig_model1.1_ion), 1)),
  'R$^2$'             = c(round(poppa_1_robust$r.squared, 2),
                          round(poppa_2_robust$r.squared, 2),
                          round(schugig_1.1_robust$r.squared, 2),
                          round(schugig_1.1_ism_robust$r.squared, 2),
                          round(schugig_model1.1_ion1$r.squared, 2),
                          round(schugig_model1.1_ion2$r.squared, 2))
)

write_paper_table(
  models             = list(poppa_1, poppa_2, schugig_1, schugig_1.1_ism, schugig_model1_ion, schugig_model1.1_ion),
  out_file           = tab_path("poppa_ipod"),
  caption            = "OLS Regressions of Personalism, Personalization, and Populism with POPPA or IPOD variables",
  label              = "table:robust_regression_results_poppa_ipod",
  custom.model.names = c("Model 1", "Model 2", "Model 3", "Model 4", "Model 5", "Model 6"),
  override.coef      = coefs1, override.se = se1, override.p = p_vec1,
  custom.coef.map = list(
    "personalised"                         = "Personalism",
    "bopla"                                = "Personalism",
    "personalization_bopla"                = "Personalization",
    "left_right_cult_poppa"                = "Cultural Left-Right",
    "lrecon"                               = "Economic Left-Right",
    "left_right_cult"                      = "Cultural Left-Right",
    "v2pariglef_ord_centered"              = "Economic Left-Right",
    "v2paseatshare"                        = "Seat Share",
    "total_populist_shares_without_party"  = "Total Pop. Seat Share",
    "pop_government_self"                  = "Populists in Government",
    "party_in_gov"                         = "Party in Government",
    "year_centered"                        = "Year",
    "(Intercept)"                          = "(Intercept)"
  ),
  custom.gof.rows  = custom.gof.rows1,
  dv_header_text   = "Populist Rhetoric",
  extra_header_row = c("POPPA", "POPPA", "IPOD", "IPOD", "IPOD", "IPOD"),
  resize_width     = "0.85\\textwidth",
  vspace           = "-.1cm",
  note_lines = c(
    "$^{***}$p $<$ .001;$^{**}$p $<$ .01; $^{*}$p $<$ .05; $^{+}$p $<$ .1; HC2 robust standard errors in Models 1-2;",
    "robust standard errors clustered by party (CR2) in Models 3-6;",
    "Models 5-6 constrained to parties with $>$ 1 sd change between min and max personalization."
  )
)
message("[08_robustness_poppa_ipod_popes] Wrote ", tab_path("poppa_ipod"))

## ============================================================================
## PoPES models
## ============================================================================
popes_sd <- sd(v_dem_country_popes$personalization_popes, na.rm = TRUE)
v_dem_country_popes2 <- v_dem_country_popes %>%
  dplyr::group_by(v2paid) %>%
  dplyr::filter((max(personalization_popes, na.rm = TRUE) - min(personalization_popes, na.rm = TRUE)) > popes_sd) %>%
  dplyr::ungroup()
v_dem_country_popes$v2paid  <- as.factor(v_dem_country_popes$v2paid)
v_dem_country_popes2$v2paid <- as.factor(v_dem_country_popes2$v2paid)
v_dem_country_popes3$country <- as.factor(v_dem_country_popes3$country)

# PoPES Personalism (country and election-year FE), CR2 clustered by party
popes_personalism_1 <- lm(populism ~ personalism_popes + as.factor(year) + country, data = v_dem_country_popes3)
popes_personalism_1_robust <- lm_robust(populism ~ personalism_popes + as.factor(year) + country,
                                        data = v_dem_country_popes3, clusters = v2paid, se_type = "CR2")

popes_personalism_2 <- lm(populism ~ personalism_popes + left_right_cult + v2pariglef_ord_centered +
                            v2paseatshare + total_populist_shares_without_party + pop_government_self +
                            party_in_gov + as.factor(year) + country,
                          data = v_dem_country_popes3)
popes_personalism_2_robust <- lm_robust(populism ~ personalism_popes + left_right_cult + v2pariglef_ord_centered +
                                          v2paseatshare + total_populist_shares_without_party + pop_government_self +
                                          party_in_gov + as.factor(year) + country,
                                        data = v_dem_country_popes3, clusters = v2paid, se_type = "CR2")

# PoPES Personalization (party FE) --------------------------------------------
popes_model1 <- lm(populism ~ personalization_popes + v2paid, data = v_dem_country_popes2)
popes_model1_robust <- lm_robust(populism ~ personalization_popes + v2paid,
                                 data = v_dem_country_popes2, clusters = v2paid, se_type = "CR2")

popes_model3 <- lm(populism ~ v2paind_ord + v2paid, data = v_dem_country_popes2)
popes_model3_robust <- lm_robust(populism ~ v2paind_ord + v2paid,
                                 data = v_dem_country_popes2, clusters = v2paid, se_type = "CR2")

popes_model2 <- lm(populism ~ personalization_popes + left_right_cult + v2pariglef_ord_centered +
                     v2paseatshare + total_populist_shares_without_party + pop_government_self +
                     party_in_gov + v2paid, data = v_dem_country_popes2)
popes_model2_robust <- lm_robust(populism ~ personalization_popes + left_right_cult + v2pariglef_ord_centered +
                                   v2paseatshare + total_populist_shares_without_party + pop_government_self +
                                   party_in_gov + v2paid,
                                 data = v_dem_country_popes2, clusters = v2paid, se_type = "CR2")

popes_model4 <- lm(populism ~ v2paind_ord + left_right_cult + v2pariglef_ord_centered +
                     v2paseatshare + total_populist_shares_without_party + pop_government_self +
                     party_in_gov + v2paid, data = v_dem_country_popes2)
popes_model4_robust <- lm_robust(populism ~ v2paind_ord + left_right_cult + v2pariglef_ord_centered +
                                   v2paseatshare + total_populist_shares_without_party + pop_government_self +
                                   party_in_gov + v2paid,
                                 data = v_dem_country_popes2, clusters = v2paid, se_type = "CR2")

## ============================================================================
## Table A8: PoPES
## ============================================================================
popes_personalism_1_robust_tidy <- broom::tidy(popes_personalism_1_robust)
popes_personalism_2_robust_tidy <- broom::tidy(popes_personalism_2_robust)
popes_model1_robust_tidy        <- broom::tidy(popes_model1_robust)
popes_model2_robust_tidy        <- broom::tidy(popes_model2_robust)
popes_model3_robust_tidy        <- broom::tidy(popes_model3_robust)
popes_model4_robust_tidy        <- broom::tidy(popes_model4_robust)

se_popes <- list(popes_personalism_1_robust_tidy$std.error, popes_personalism_2_robust_tidy$std.error,
                 popes_model1_robust_tidy$std.error, popes_model2_robust_tidy$std.error,
                 popes_model3_robust_tidy$std.error, popes_model4_robust_tidy$std.error)
p_vec_popes <- list(popes_personalism_1_robust_tidy$p.value, popes_personalism_2_robust_tidy$p.value,
                    popes_model1_robust_tidy$p.value, popes_model2_robust_tidy$p.value,
                    popes_model3_robust_tidy$p.value, popes_model4_robust_tidy$p.value)
coefs_popes <- list(popes_personalism_1_robust_tidy$estimate, popes_personalism_2_robust_tidy$estimate,
                    popes_model1_robust_tidy$estimate, popes_model2_robust_tidy$estimate,
                    popes_model3_robust_tidy$estimate, popes_model4_robust_tidy$estimate)

custom.gof.rows_popes <- list(
  "Party FEs"         = c("no", "no", "yes", "yes", "yes", "yes"),
  "Country FEs"       = c("yes","yes","no",  "no",  "no",  "no"),
  "Election-year FEs" = c("yes","yes","no",  "no",  "no",  "no"),
  "Observations"      = c(nobs(popes_personalism_1_robust),
                          nobs(popes_personalism_2_robust),
                          nobs(popes_model1_robust),
                          nobs(popes_model2_robust),
                          nobs(popes_model3_robust),
                          nobs(popes_model4_robust)),
  "AIC"               = c(round(AIC(popes_personalism_1), 1),
                          round(AIC(popes_personalism_2), 1),
                          round(AIC(popes_model1), 1),
                          round(AIC(popes_model2), 1),
                          round(AIC(popes_model3), 1),
                          round(AIC(popes_model4), 1)),
  'R$^2$'             = c(round(popes_personalism_1_robust$r.squared, 2),
                          round(popes_personalism_2_robust$r.squared, 2),
                          round(popes_model1_robust$r.squared, 2),
                          round(popes_model2_robust$r.squared, 2),
                          round(popes_model3_robust$r.squared, 2),
                          round(popes_model4_robust$r.squared, 2))
)

write_paper_table(
  models             = list(popes_personalism_1, popes_personalism_2, popes_model1, popes_model2, popes_model3, popes_model4),
  out_file           = tab_path("popes"),
  caption            = "OLS Regressions of Personalism, Personalization and Populism with PoPES variables",
  label              = "table:robust_regression_results_popes",
  custom.model.names = c("Model 1", "Model 2", "Model 3", "Model 4", "Model 5", "Model 6"),
  ci.force           = FALSE,
  override.coef      = coefs_popes, override.se = se_popes, override.p = p_vec_popes,
  custom.coef.map = list(
    "personalism_popes"                    = "Personalism (PoPES)",
    "personalization_popes"                = "Personalization",
    "v2paind_ord"                          = "Personalization",
    "left_right_cult"                      = "Cultural Left-Right",
    "v2pariglef_ord_centered"              = "Economic Left-Right",
    "v2paseatshare"                        = "Seat Share",
    "total_populist_shares_without_party"  = "Total Pop. Seat Share",
    "pop_government_self"                  = "Populists in Government",
    "party_in_gov"                         = "Party in Government",
    "year_centered"                        = "Year",
    "(Intercept)"                          = "(Intercept)"
  ),
  custom.gof.rows  = custom.gof.rows_popes,
  dv_header_text   = "Populist Rhetoric",
  extra_header_row = c("PoPES", "PoPES", "PoPES", "PoPES", "V-Party", "V-Party"),
  resize_width     = "0.85\\textwidth",
  vspace           = "-.1cm",
  note_lines = c(
    "$^{***}$p $<$ .001;$^{**}$p $<$ .01; $^{*}$p $<$ .05; $^{+}$p $<$ .1; Robust standard errors clustered by party (CR2);",
    "Models 3-6 constrained to parties with $>$ 1 sd change between min and max PoPES personalization."
  )
)
message("[08_robustness_poppa_ipod_popes] Wrote ", tab_path("popes"))


## =============================================================================
## Table 11: Lagged variables (Table A9 in the code comments)
## =============================================================================

## ---- Pop direction (DV = Populism) -----------------------------------------
lag_pop1_lm <- lm(populism ~ personalization + v2paid,
                  data = v_dem_country_personalization_lagged)
lag_pop1    <- lm_robust(populism ~ personalization + v2paid,
                         data = v_dem_country_personalization_lagged,
                         clusters = v2paid, se_type = "CR2")

lag_pop2_lm <- lm(populism ~ personalization + left_right_cult + v2pariglef_ord_centered +
                    v2paseatshare + total_populist_shares_without_party + pop_government_self +
                    party_in_gov + v2paid,
                  data = v_dem_country_personalization_lagged)
lag_pop2    <- lm_robust(populism ~ personalization + left_right_cult + v2pariglef_ord_centered +
                           v2paseatshare + total_populist_shares_without_party + pop_government_self +
                           party_in_gov + v2paid,
                         data = v_dem_country_personalization_lagged,
                         clusters = v2paid, se_type = "CR2")

lag_pop3_lm <- lm(populism ~ personalization + personalization_lag + left_right_cult +
                    v2pariglef_ord_centered + v2paseatshare + total_populist_shares_without_party +
                    pop_government_self + party_in_gov + v2paid,
                  data = v_dem_country_personalization_lagged)
lag_pop3    <- lm_robust(populism ~ personalization + personalization_lag + left_right_cult +
                           v2pariglef_ord_centered + v2paseatshare + total_populist_shares_without_party +
                           pop_government_self + party_in_gov + v2paid,
                         data = v_dem_country_personalization_lagged,
                         clusters = v2paid, se_type = "CR2")

## ---- Pers direction (DV = Personalization) ---------------------------------
lag_pers1_lm <- lm(personalization ~ populism + v2paid,
                   data = v_dem_country_personalization_lagged)
lag_pers1    <- lm_robust(personalization ~ populism + v2paid,
                          data = v_dem_country_personalization_lagged,
                          clusters = v2paid, se_type = "CR2")

lag_pers2_lm <- lm(personalization ~ populism + left_right_cult + v2pariglef_ord_centered +
                     v2paseatshare + total_populist_shares_without_party + pop_government_self +
                     party_in_gov + v2paid,
                   data = v_dem_country_personalization_lagged)
lag_pers2    <- lm_robust(personalization ~ populism + left_right_cult + v2pariglef_ord_centered +
                            v2paseatshare + total_populist_shares_without_party + pop_government_self +
                            party_in_gov + v2paid,
                          data = v_dem_country_personalization_lagged,
                          clusters = v2paid, se_type = "CR2")

lag_pers3_lm <- lm(personalization ~ populism + populism_lag + left_right_cult + v2pariglef_ord_centered +
                     v2paseatshare + total_populist_shares_without_party + pop_government_self +
                     party_in_gov + v2paid,
                   data = v_dem_country_personalization_lagged)
lag_pers3    <- lm_robust(personalization ~ populism + populism_lag + left_right_cult + v2pariglef_ord_centered +
                            v2paseatshare + total_populist_shares_without_party + pop_government_self +
                            party_in_gov + v2paid,
                          data = v_dem_country_personalization_lagged,
                          clusters = v2paid, se_type = "CR2")

## ---- Tidies + gof -----------------------------------------------------------
models_lm    <- list(lag_pop1_lm, lag_pop2_lm, lag_pop3_lm, lag_pers1_lm, lag_pers2_lm, lag_pers3_lm)
models_robust<- list(lag_pop1,    lag_pop2,    lag_pop3,    lag_pers1,    lag_pers2,    lag_pers3)
tidies       <- lapply(models_robust, broom::tidy)

se1     <- lapply(tidies, function(t) t$std.error)
p_vec1  <- lapply(tidies, function(t) t$p.value)
coefs1  <- lapply(tidies, function(t) t$estimate)

custom.gof.rows1 <- list(
  "Party FEs"         = c("yes","yes","yes","yes","yes","yes"),
  "Country FEs"       = c("no","no","no","no","no","no"),
  "Election-year FEs" = c("no","no","no","no","no","no"),
  "Observations"        = vapply(models_lm,    function(m) round(nobs(m), 1), numeric(1)),
  "AIC"                 = vapply(models_lm,    function(m) round(AIC(m),  1), numeric(1)),
  'R$^2$'               = vapply(models_robust, function(m) round(m$r.squared, 2), numeric(1))
)

write_paper_table(
  models             = models_lm,
  out_file           = tab_path("lagged"),
  caption            = "OLS Regressions of Populism and Personalization including lagged variables",
  label              = "table:robust_regression_results_lags",
  custom.model.names = c("Model 1","Model 2","Model 3","Model 4","Model 5","Model 6"),
  override.coef      = coefs1, override.se = se1, override.p = p_vec1,
  custom.coef.map = list(
    "personalization"                      = "Personalization",
    "personalization_lag"                  = "Personalization (lag)",
    "populism"                             = "Populism",
    "populism_lag"                         = "Populism (lag)",
    "left_right_cult"                      = "Cultural Left-Right",
    "v2pariglef_ord_centered"              = "Economic Left-Right",
    "v2paseatshare"                        = "Seat Share",
    "total_populist_shares_without_party"  = "Total Pop. Seat Share",
    "pop_government_self"                  = "Populists in Government",
    "party_in_gov"                         = "Party in Government",
    "(Intercept)"                          = "(Intercept)"
  ),
  custom.gof.rows  = custom.gof.rows1,
  dv_header_text   = "",   # bare "Dependent Variable:"
  extra_header_row = c("Populism", "Populism", "Populism",
                       "Personalization", "Personalization", "Personalization"),
  resize_width     = "1\\textwidth",
  vspace           = "-.1cm",
  note_lines = c(
    "$^{***}$p $<$ .001;$^{**}$p $<$ .01; $^{*}$p $<$ .05; $^{+}$p $<$ .1; Robust standard errors clustered by party (CR2)"
  )
)
message("[09_robustness_lags] Wrote ", tab_path("lagged"))


## =============================================================================
## Table 13: Moderation by cultural right-wing position (Table A11 in the code comments)
## =============================================================================

## Figure 1 grouping on party averages
party_means <- v_dem_country %>%
  dplyr::group_by(v2paid) %>%
  dplyr::summarise(left_right_cult         = mean(left_right_cult, na.rm = TRUE),
                   v2pariglef_ord_centered = mean(v2pariglef_ord_centered, na.rm = TRUE),
                   .groups = "drop")
party_group <- setNames(
  ifelse(party_means$left_right_cult > 1, "Cultural Right",
         ifelse(party_means$v2pariglef_ord_centered < -1.32, "Economic Left", "Center")),
  party_means$v2paid)

mod_between <- as.data.frame(v_dem_country)
mod_within  <- as.data.frame(v_dem_country_personalization_lagged)
mod_between$cult_right <- as.integer(party_group[as.character(mod_between$v2paid)] %in% "Cultural Right")
mod_within$cult_right  <- as.integer(party_group[as.character(mod_within$v2paid)]  %in% "Cultural Right")

ctrl <- "left_right_cult + v2pariglef_ord_centered + v2paseatshare + total_populist_shares_without_party + pop_government_self + party_in_gov"
ctrl_no_cult <- "v2pariglef_ord_centered + v2paseatshare + total_populist_shares_without_party + pop_government_self + party_in_gov"

mod_m1_formula <- as.formula(paste("populism ~ v2paind_ord * cult_right +", ctrl, "+ as.factor(year) + country"))
mod_m2_formula <- as.formula(paste("populism ~ v2paind_ord * left_right_cult +", ctrl_no_cult, "+ as.factor(year) + country"))
mod_m1 <- lm(mod_m1_formula, data = mod_between)
mod_m2 <- lm(mod_m2_formula, data = mod_between)
mod_m1_robust <- lm_robust(mod_m1_formula, data = mod_between, clusters = v2paid, se_type = "CR2")
mod_m2_robust <- lm_robust(mod_m2_formula, data = mod_between, clusters = v2paid, se_type = "CR2")
mod_m3_formula <- as.formula(paste("populism ~ personalization + personalization:cult_right +", ctrl, "+ v2paid"))
mod_m4_formula <- as.formula(paste("populism ~ personalization * left_right_cult +", ctrl_no_cult, "+ v2paid"))
mod_m3 <- lm(mod_m3_formula, data = mod_within)
mod_m4 <- lm(mod_m4_formula, data = mod_within)
mod_m3_robust <- lm_robust(mod_m3_formula, data = mod_within, clusters = v2paid, se_type = "CR2")
mod_m4_robust <- lm_robust(mod_m4_formula, data = mod_within, clusters = v2paid, se_type = "CR2")

tidy_r <- function(r) {
  t <- broom::tidy(r)
  data.frame(term = t$term, estimate = t$estimate, std.error = t$std.error, p.value = t$p.value,
             stringsAsFactors = FALSE)
}
moderation_results <- list(m1 = tidy_r(mod_m1_robust), m2 = tidy_r(mod_m2_robust),
                           m3 = tidy_r(mod_m3_robust), m4 = tidy_r(mod_m4_robust))
moderation_lm <- list(m1 = mod_m1, m2 = mod_m2, m3 = mod_m3, m4 = mod_m4)

rows <- c("Personalism" = "v2paind_ord", "Cultural Right" = "cult_right",
          "Personalism $\\times$ Cultural Right" = "v2paind_ord:cult_right",
          "Personalism $\\times$ Cultural Left-Right" = "v2paind_ord:left_right_cult",
          "Personalization" = "personalization",
          "Personalization $\\times$ Cultural Right" = "personalization:cult_right",
          "Personalization $\\times$ Cultural Left-Right" = "personalization:left_right_cult",
          "Cultural Left-Right" = "left_right_cult", "Economic Left-Right" = "v2pariglef_ord_centered",
          "Seat Share" = "v2paseatshare", "Total Pop. Seat Share" = "total_populist_shares_without_party",
          "Populists in Government" = "pop_government_self", "Party in Government" = "party_in_gov",
          "(Intercept)" = "(Intercept)")
star <- function(p) if (is.na(p)) "" else if (p < .001) "^{***}" else if (p < .01) "^{**}" else if (p < .05) "^{*}" else if (p < .1) "^{+}" else ""
cell <- function(tab, term) {
  i <- match(term, tab$term)
  if (is.na(i) || is.na(tab$estimate[i])) return(c("", ""))
  c(sprintf("$%.2f%s$", tab$estimate[i], star(tab$p.value[i])), sprintf("$(%.2f)$", tab$std.error[i]))
}
pad <- function(x, w) formatC(x, width = -w)
L <- c("\\begin{table}[!h]", "\\begin{center}",
       "  \\caption{OLS Regressions of Populism with Interactions between Personalism or Personalization and Cultural Right-Wing Position}",
       "  \\label{table:moderation}", "  \\vspace{-.1cm}", "  \\resizebox{0.86\\textwidth}{!}{%", "    \\begin{tabular}{l c c c c}",
       "      \\\\[-1.8ex]", "      \\toprule", "      \\\\[-1.8ex]",
       "      & \\multicolumn{4}{c}{\\textit{Dependent Variable: Populism (Goertz Index)}} \\\\", "      \\cline{2-5}", "      \\\\[-1.8ex]",
       " & Model 1 & Model 2 & Model 3 & Model 4 \\\\", "      \\midrule \\\\[-1.8ex]")
for (nm in names(rows)) {
  cs <- lapply(moderation_results, cell, term = rows[[nm]])
  if (all(sapply(cs, function(z) z[1] == ""))) next
  L <- c(L, paste0(pad(nm, 44), paste0(" & ", sapply(cs, `[`, 1), collapse = ""), " \\\\"),
            paste0(pad("", 44), paste0(" & ", sapply(cs, `[`, 2), collapse = ""), " \\\\"))
}
L <- c(L, "      \\midrule",
       "Party FEs & no & no & yes & yes \\\\", "Country FEs & yes & yes & no & no \\\\",
       "Election-year FEs & yes & yes & no & no \\\\",
       paste0("N", paste0(" & $", sapply(moderation_lm, nobs), "$", collapse = ""), " \\\\"),
       paste0("AIC", paste0(" & $", sprintf("%.1f", sapply(moderation_lm, AIC)), "$", collapse = ""), " \\\\"),
       paste0("R$^2$", paste0(" & $", sprintf("%.2f", sapply(moderation_lm, function(m) summary(m)$r.squared)), "$", collapse = ""), " \\\\"),
       "      \\bottomrule",
       "\\multicolumn{5}{l}{\\scriptsize{$^{***}$p $<$ .001;$^{**}$p $<$ .01; $^{*}$p $<$ .05; $^{+}$p $<$ .1; Robust standard errors clustered by party (CR2);}}\\\\",
       "\\multicolumn{5}{l}{\\scriptsize{Cultural Right: parties with an average cultural left-right score above 1 (as in Figure 1); its main}}\\\\",
       "\\multicolumn{5}{l}{\\scriptsize{effect is absorbed by the party fixed effects in Model 3.}}\\\\",
       "    \\end{tabular}%", "}", "\\end{center}", "\\end{table}")
writeLines(L, tab_path("moderation"), useBytes = TRUE)
message("[13_moderation] Wrote ", tab_path("moderation"))
