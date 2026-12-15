## =============================================================================
## main_models.R: regression tables (Table 2 and Tables 5-13)
##
## Claessen, C. When leaders dominate: centralized personalism, centralized
## personalization and populism in parliamentary democracies. Acta Politica (2026).
## https://doi.org/10.1057/s41269-026-00463-4
##
## Produces  Table 2   Personalism, personalization and populism (main models)
##           Table 5   Party-year and party-average models
##           Table 6   Table 2, Models 1-2, standard errors clustered by country
##           Table 7   V-Party original scales and model estimates
##           Table 8   Table 7 for party-years with four coders or more
##           Table 9   POPPA and IPOD measures
##           Table 10  PoPES measures
##           Table 11  Lagged variables
##           Table 12  Table 11, Models 2 and 5, beta-standardized
##           Table 13  Interactions with the cultural right-wing position
##           each as output/table<k>_*.tex
## Inputs    data/party_years.rds             party-years (all tables)
##           data/parties_poppa_2018.rds      parties in POPPA 2018 (Table 9)
##           data/party_years_ipod.rds        party-years with IPOD (Table 9)
##           data/party_years_popes_all.rds   party-years with PoPES personalism (Table 10)
##           data/party_years_popes.rds       party-years with PoPES personalization (Table 10)
## Run       from the replication package root, in a fresh R session:
##           source("main_models.R")
##
## Reading the code
##   - Each table is a list of its models, numbered as in the article:
##     table9$lm$model3 is Model 3 of Table 9 fitted with lm(), table9$robust$model3
##     the same model fitted with lm_robust(). Why every model is fitted twice: see
##     "Models" in helpers.R.
##   - The formula of each model is stored in f and then fitted with lm() and
##     lm_robust().
##   - The comment above each model gives its outcome, key regressor, controls,
##     fixed effects (FE) and standard errors: "CR2 by party" is CR2 cluster-robust,
##     clustered by party (v2paid); "HC2" is heteroskedasticity-robust, unclustered.
##   - "controls" are the six control variables listed in helpers.R.
## =============================================================================

source("helpers.R")

# Party-years: one row per party and election year
party_years <- readRDS("data/party_years.rds")

# Robustness data. The merged files keep V-Party's country and election year as
# country.x and year.x.
poppa_parties <- readRDS("data/parties_poppa_2018.rds")      # one row per party
poppa_parties$country <- poppa_parties$country.x
ipod_years <- readRDS("data/party_years_ipod.rds")
ipod_years$year <- ipod_years$year.x
popes_personalism     <- readRDS("data/party_years_popes_all.rds")
popes_personalization <- readRDS("data/party_years_popes.rds")

# Personalization sample: parties with at least three entries (see helpers.R)
personalization_sample <- make_personalization_sample(party_years)

# Party averages: one row per party (Table 5, Models 3-4; Figure 1 groups in Table 13)
party_avg <- party_averages(party_years)

# Row labels shared by the tables
CONTROL_LABELS <- list(
  "left_right_cult"                     = "Cultural Left-Right",
  "v2pariglef_ord_centered"             = "Economic Left-Right",
  "v2paseatshare"                       = "Seat Share",
  "total_populist_shares_without_party" = "Total Pop. Seat Share",
  "pop_government_self"                 = "Populists in Government",
  "party_in_gov"                        = "Party in Government"
)
INTERCEPT_LABEL <- list("(Intercept)" = "(Intercept)")

# Significance legend at the start of every table note
STARS <- "$^{***}$p $<$ .001;$^{**}$p $<$ .01; $^{*}$p $<$ .05; $^{+}$p $<$ .1;"


## =============================================================================
## Table 2: centralized personalism, centralized personalization and populism
## =============================================================================
## The models are fitted by fit_table2_models() in helpers.R (formulas there),
## because Figure 3 and the text numbers use them too:
##   Models 1-2  populism on personalism (categories 0-4, 0 = reference), all
##               party-years, country and election-year FE; Model 2 adds the controls
##   Models 3-4  populism on personalization (categories 0-4), personalization
##               sample, party FE; Model 4 adds the controls
table2 <- fit_table2_models(party_years, personalization_sample)

TABLE2_LABELS <- c(
  list("as.factor(v2paind_ord)1"     = "Personalism 1",
       "as.factor(v2paind_ord)2"     = "Personalism 2",
       "as.factor(v2paind_ord)3"     = "Personalism 3",
       "as.factor(v2paind_ord)4"     = "Personalism 4$^{\\dag}$",
       "as.factor(personalization)1" = "Personalization 1",
       "as.factor(personalization)2" = "Personalization 2",
       "as.factor(personalization)3" = "Personalization 3",
       "as.factor(personalization)4" = "Personalization 4$^{\\dag}$"),
  CONTROL_LABELS, INTERCEPT_LABEL
)

est <- robust_estimates(table2$robust)
write_paper_table(
  models             = table2$lm,
  out_file           = tab_path("main_regression"),
  caption            = "OLS Regressions of Personalism, Personalization and Populism",
  label              = "table:regression_results1",
  custom.model.names = c("Model 1", "Model 2", "Model 3", "Model 4"),
  custom.coef.map    = TABLE2_LABELS,
  override.coef      = est$coef, override.se = est$se, override.p = est$p,
  custom.gof.rows    = list(
    "Party FEs"         = c("no", "no", "yes", "yes"),
    "Country FEs"       = c("yes", "yes", "no", "no"),
    "Election-year FEs" = c("yes", "yes", "no", "no"),
    "N"                 = sapply(table2$robust, nobs),
    "AIC"               = round(sapply(table2$lm, AIC), 1),
    "R$^2$"             = round(sapply(table2$robust, function(m) m$r.squared), 2)
  ),
  resize_width       = "0.86\\textwidth",
  float_pos          = "!hp",
  note_lines         = c(
    paste(STARS, "Robust standard errors clustered by party (CR2);"),
    paste("$\\dag$: Personalism and Personalization 0 are reference categories and 4 are",
          "personal parties.")
  )
)
message("Table 2 written to ", tab_path("main_regression"))


## =============================================================================
## Table 5: party-year and party-average models
## =============================================================================
## Personalism enters as one linear term. Models 1-2 use the party-years, Models
## 3-4 one row per party (averages over its election years).
table5 <- list(lm = list(), robust = list())

# Model 1: populism on personalism; country and election-year FE; CR2 by party
f <- populism ~ v2paind_ord + as.factor(year) + country
table5$lm$model1     <- lm(f, data = party_years)
table5$robust$model1 <- lm_robust(f, data = party_years, clusters = v2paid, se_type = "CR2")

# Model 2: populism on personalism + controls; country and election-year FE; CR2 by party
f <- populism ~ v2paind_ord + left_right_cult + v2pariglef_ord_centered + v2paseatshare +
  total_populist_shares_without_party + pop_government_self + party_in_gov +
  as.factor(year) + country
table5$lm$model2     <- lm(f, data = party_years)
table5$robust$model2 <- lm_robust(f, data = party_years, clusters = v2paid, se_type = "CR2")

# Model 3: party averages: populism on personalism; country FE; HC2
f <- populism ~ v2paind_ord + country
table5$lm$model3     <- lm(f, data = party_avg)
table5$robust$model3 <- lm_robust(f, data = party_avg, se_type = "HC2")

# Model 4: party averages: populism on personalism + controls; country FE; HC2
f <- populism ~ v2paind_ord + left_right_cult + v2pariglef_ord_centered + v2paseatshare +
  total_populist_shares_without_party + pop_government_self + party_in_gov + country
table5$lm$model4     <- lm(f, data = party_avg)
table5$robust$model4 <- lm_robust(f, data = party_avg, se_type = "HC2")

est <- robust_estimates(table5$robust)
write_paper_table(
  models             = table5$lm,
  out_file           = tab_path("party_average"),
  caption            = paste("OLS Regressions of Personalism and Populism: Party-Year and",
                             "Party-Average Models"),
  label              = "table:regression_results_robust_average",
  custom.model.names = c("Model 1", "Model 2", "Model 3", "Model 4"),
  custom.coef.map    = c(list("v2paind_ord" = "Personalism"), CONTROL_LABELS, INTERCEPT_LABEL),
  override.coef      = est$coef, override.se = est$se, override.p = est$p,
  custom.gof.rows    = list(
    "Party FEs"         = c("no", "no", "no", "no"),
    "Country FEs"       = c("yes", "yes", "yes", "yes"),
    "Election-year FEs" = c("yes", "yes", "no", "no"),
    "Observations"      = sapply(table5$robust, nobs),
    "AIC"               = round(sapply(table5$lm, AIC), 1),
    "R$^2$"             = round(sapply(table5$robust, function(m) m$r.squared), 2)
  ),
  extra_header_row   = c("party-year", "party-year", "party average", "party average"),
  note_lines         = c(
    paste(STARS, "Robust standard errors clustered by party (CR2) in"),
    "Models 1 and 2, HC2 robust standard errors in Models 3 and 4"
  )
)
message("Table 5 written to ", tab_path("party_average"))


## =============================================================================
## Table 6: Table 2, Models 1-2, with standard errors clustered by country
## =============================================================================
## Same formulas and data as Table 2, Models 1-2 (the lm() fits are reused); CR2
## standard errors clustered by country instead of party.
table6 <- list(
  lm     = table2$lm[c("model1", "model2")],
  robust = list(
    # Model 1: populism on personalism; country and election-year FE; CR2 by country
    model1 = lm_robust(formula(table2$lm$model1), data = party_years,
                       clusters = country, se_type = "CR2"),
    # Model 2: populism on personalism + controls; country and election-year FE;
    # CR2 by country
    model2 = lm_robust(formula(table2$lm$model2), data = party_years,
                       clusters = country, se_type = "CR2")
  )
)
n_countries <- unique(sapply(table6$robust, function(m) m$nclusters))
stopifnot(length(n_countries) == 1)

est <- robust_estimates(table6$robust)
write_paper_table(
  models             = table6$lm,
  out_file           = tab_path("country_cluster"),
  caption            = paste("OLS Regressions of Personalism and Populism with Standard Errors",
                             "Clustered by Country"),
  label              = "table:robust_country_cluster",
  custom.model.names = c("Model 1", "Model 2"),
  custom.coef.map    = TABLE2_LABELS,
  override.coef      = est$coef, override.se = est$se, override.p = est$p,
  custom.gof.rows    = list(
    "Party FEs"         = c("no", "no"),
    "Country FEs"       = c("yes", "yes"),
    "Election-year FEs" = c("yes", "yes"),
    "N"                 = sapply(table6$robust, nobs),
    "AIC"               = round(sapply(table6$lm, AIC), 1),
    "R$^2$"             = round(sapply(table6$robust, function(m) m$r.squared), 2)
  ),
  note_lines         = c(
    STARS,
    sprintf("Robust standard errors clustered by country (CR2, %d clusters);", n_countries),
    "$\\dag$: Personalism 0 is the reference category and 4 are personal parties."
  )
)
message("Table 6 written to ", tab_path("country_cluster"))


## =============================================================================
## Tables 7 and 8: V-Party original scales and model estimates
## =============================================================================
## The other tables use V-Party's ordinal items (*_ord). Here the items enter on
## their original scales ("osp") or as V-Party's measurement-model estimates
## ("orig."): populism is the sum of the anti-elitism and people-centrism items,
## personalism and personalization are continuous, the cultural left-right position
## is the first principal component of the three cultural items (immigration, LGBT
## equality, cultural superiority), and the economic left-right position is centered.
## Table 7 uses all party-years, Table 8 those whose seven items were all rated by at
## least four coders.

# The sign of a principal component is arbitrary. orient_pc1() flips the first
# component if needed, so that it correlates positively with the cultural
# left-right scale of the main models (higher = more right-wing).
orient_pc1 <- function(scores, reference) {
  s <- sign(stats::cor(scores, reference, use = "complete.obs"))
  if (is.na(s) || s == 0) s <- 1
  s * scores
}

# Builds the variables, fits the six models and writes Table 7 or 8
original_scales_table <- function(data, out_file, caption, label) {
  data$populism_osp  <- data$v2paanteli_osp + data$v2papeople_osp
  data$populism_orig <- data$v2paanteli     + data$v2papeople

  # Cultural left-right: first principal component of the standardized items, for
  # the party-years with all three items (NA otherwise)
  items_osp    <- select(data, v2paimmig_osp, v2palgbt_osp, v2paculsup_osp)
  complete_osp <- complete.cases(items_osp)
  pc1_osp      <- stats::prcomp(na.omit(items_osp), scale. = TRUE)$x[, 1]
  data$left_right_cult_osp <- NA
  data$left_right_cult_osp[complete_osp] <-
    orient_pc1(pc1_osp, data$left_right_cult[complete_osp])

  items_orig    <- select(data, v2paimmig, v2palgbt, v2paculsup)
  complete_orig <- complete.cases(items_orig)
  pc1_orig      <- stats::prcomp(na.omit(items_orig), scale. = TRUE)$x[, 1]
  data$left_right_cult_orig <- NA
  data$left_right_cult_orig[complete_orig] <-
    orient_pc1(pc1_orig, data$left_right_cult[complete_orig])

  data$v2pariglef_osp_centered  <- as.numeric(scale(data$v2pariglef_osp,  center = TRUE,
                                                    scale = FALSE))
  data$v2pariglef_orig_centered <- as.numeric(scale(data$v2pariglef,      center = TRUE,
                                                    scale = FALSE))

  # Personalization sample: parties with at least three entries
  data_pers <- subset(data, n_years_en > 2)
  data_pers$personalization_osp  <- data_pers$v2paind_osp
  data_pers$personalization_orig <- data_pers$v2paind
  data_pers$v2paid <- as.factor(data_pers$v2paid)

  tab <- list(lm = list(), robust = list())

  # Model 1: populism (osp) on personalism (osp); country and election-year FE;
  # CR2 by party
  f <- populism_osp ~ v2paind_osp + as.factor(year) + country
  tab$lm$model1     <- lm(f, data = data)
  tab$robust$model1 <- lm_robust(f, data = data, clusters = v2paid, se_type = "CR2")

  # Model 2: populism (osp) on personalism (osp) + controls (cultural and economic
  # left-right as osp); country and election-year FE; CR2 by party
  f <- populism_osp ~ v2paind_osp + left_right_cult_osp + v2pariglef_osp_centered +
    v2paseatshare + total_populist_shares_without_party + pop_government_self +
    party_in_gov + as.factor(year) + country
  tab$lm$model2     <- lm(f, data = data)
  tab$robust$model2 <- lm_robust(f, data = data, clusters = v2paid, se_type = "CR2")

  # Model 3: as Model 2 with the model estimates (orig.); CR2 by party
  f <- populism_orig ~ v2paind + left_right_cult_orig + v2pariglef_orig_centered +
    v2paseatshare + total_populist_shares_without_party + pop_government_self +
    party_in_gov + as.factor(year) + country
  tab$lm$model3     <- lm(f, data = data)
  tab$robust$model3 <- lm_robust(f, data = data, clusters = v2paid, se_type = "CR2")

  # Model 4: populism (osp) on personalization (osp); party FE; CR2 by party
  f <- populism_osp ~ personalization_osp + v2paid
  tab$lm$model4     <- lm(f, data = data_pers)
  tab$robust$model4 <- lm_robust(f, data = data_pers, clusters = v2paid, se_type = "CR2")

  # Model 5: populism (osp) on personalization (osp) + controls (osp); party FE;
  # CR2 by party
  f <- populism_osp ~ personalization_osp + left_right_cult_osp + v2pariglef_osp_centered +
    v2paseatshare + total_populist_shares_without_party + pop_government_self +
    party_in_gov + v2paid
  tab$lm$model5     <- lm(f, data = data_pers)
  tab$robust$model5 <- lm_robust(f, data = data_pers, clusters = v2paid, se_type = "CR2")

  # Model 6: as Model 5 with the model estimates (orig.); CR2 by party
  f <- populism_orig ~ personalization_orig + left_right_cult_orig + v2pariglef_orig_centered +
    v2paseatshare + total_populist_shares_without_party + pop_government_self +
    party_in_gov + v2paid
  tab$lm$model6     <- lm(f, data = data_pers)
  tab$robust$model6 <- lm_robust(f, data = data_pers, clusters = v2paid, se_type = "CR2")

  est <- robust_estimates(tab$robust)
  write_paper_table(
    models             = tab$lm,
    out_file           = out_file,
    caption            = caption,
    label              = label,
    custom.model.names = paste("Model", 1:6),
    custom.coef.map    = list(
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
      "(Intercept)"                         = "(Intercept)"
    ),
    override.coef      = est$coef, override.se = est$se, override.p = est$p,
    custom.gof.rows    = list(
      "Party FEs"         = c("no",  "no",  "no",  "yes", "yes", "yes"),
      "Country FEs"       = c("yes", "yes", "yes", "no",  "no",  "no"),
      "Election-year FEs" = c("yes", "yes", "yes", "no",  "no",  "no"),
      "Observations"      = sapply(tab$robust, nobs),
      "AIC"               = round(sapply(tab$lm, AIC), 1),
      "R$^2$"             = round(sapply(tab$robust, function(m) m$r.squared), 2)
    ),
    dv_header_text     = "Populist Rhetoric",
    extra_header_row   = c("osp", "osp", "orig.", "osp", "osp", "orig."),
    resize_width       = "1\\textwidth",
    vspace             = "-.3cm",
    note_lines         = c(
      paste(STARS, "Robust standard errors clustered by party (CR2);"),
      "osp: V-Party original scales; orig.: V-Party original model estimates"
    )
  )
}

# Table 7: all party-years
original_scales_table(
  party_years,
  out_file = tab_path("original_scales"),
  caption  = paste("OLS Regressions of Personalism, Personalization and Populism with",
                   "V-Party original scales and model estimates"),
  label    = "table:robust_regression_results1"
)
message("Table 7 written to ", tab_path("original_scales"))

# Table 8: party-years whose seven items all have four coders or more (*_nr is the
# number of coders of an item)
party_years_4plus <- subset(
  party_years,
  v2paanteli_nr > 3 & v2papeople_nr > 3 & v2paimmig_nr > 3 & v2palgbt_nr > 3 &
    v2paculsup_nr > 3 & v2pariglef_nr > 3 & v2paind_nr > 3
)
original_scales_table(
  party_years_4plus,
  out_file = tab_path("original_scales_4plus_coders"),
  caption  = paste("OLS Regressions of Personalism, Personalization and Populism with",
                   "V-Party original scales and model estimates with four coders or more"),
  label    = "table:robust_regression_results2"
)
message("Table 8 written to ", tab_path("original_scales_4plus_coders"))


## =============================================================================
## Table 9: POPPA and IPOD measures
## =============================================================================
## Models 1-2  POPPA expert survey (2018, one row per party): POPPA populism index on
##             POPPA personalism ("personalised"); country FE; HC2 standard errors
## Models 3-4  IPOD leadership domination index (bopla, Schumacher and Giger) as
##             personalism; party-years; country and election-year FE
## Models 5-6  the same index within parties (personalization); party FE; parties
##             whose index changes by more than one standard deviation

# IPOD within-party sample: parties with more than one election year whose index
# takes more than one value (by PartyFacts ID), and then whose index range (max -
# min) exceeds the standard deviation of the index in that sample.
# personalization_bopla is a copy of bopla, so that the within-party estimates get
# their own row ("Personalization") in the table.
ipod_varying <- ipod_years %>%
  group_by(v2paid) %>%
  filter(n_distinct(year) > 1) %>%
  group_by(partyfacts_id) %>%
  filter(n_distinct(bopla) > 1) %>%
  ungroup()
ipod_varying$v2paid                <- as.factor(ipod_varying$v2paid)
ipod_varying$personalization_bopla <- ipod_varying$bopla
bopla_sd <- sd(ipod_varying$personalization_bopla, na.rm = TRUE)
ipod_within <- ipod_varying %>%
  group_by(v2paid) %>%
  filter((max(personalization_bopla, na.rm = TRUE) -
            min(personalization_bopla, na.rm = TRUE)) > bopla_sd) %>%
  ungroup()

table9 <- list(lm = list(), robust = list())

# Model 1: POPPA populism on POPPA personalism; country FE; HC2 standard errors
f <- populism_cfa_rescaled ~ personalised + country
table9$lm$model1     <- lm(f, data = poppa_parties)
table9$robust$model1 <- lm_robust(f, data = poppa_parties, se_type = "HC2")

# Model 2: POPPA populism on POPPA personalism + controls, with POPPA's cultural
# (left_right_cult_poppa) and economic (lrecon) left-right positions; country FE; HC2
f <- populism_cfa_rescaled ~ personalised + left_right_cult_poppa + lrecon + v2paseatshare +
  total_populist_shares_without_party + pop_government_self + party_in_gov + country
table9$lm$model2     <- lm(f, data = poppa_parties)
table9$robust$model2 <- lm_robust(f, data = poppa_parties, se_type = "HC2")

# Model 3: populism on IPOD personalism; country and election-year FE; CR2 by party
f <- populism ~ bopla + as.factor(year) + country
table9$lm$model3     <- lm(f, data = ipod_years)
table9$robust$model3 <- lm_robust(f, data = ipod_years, clusters = v2paid, se_type = "CR2")

# Model 4: populism on IPOD personalism + controls; country and election-year FE;
# CR2 by party
f <- populism ~ bopla + left_right_cult + v2pariglef_ord_centered + v2paseatshare +
  total_populist_shares_without_party + pop_government_self + party_in_gov +
  as.factor(year) + country
table9$lm$model4     <- lm(f, data = ipod_years)
table9$robust$model4 <- lm_robust(f, data = ipod_years, clusters = v2paid, se_type = "CR2")

# Model 5: populism on IPOD personalization; party FE; CR2 by party
f <- populism ~ personalization_bopla + v2paid
table9$lm$model5     <- lm(f, data = ipod_within)
table9$robust$model5 <- lm_robust(f, data = ipod_within, clusters = v2paid, se_type = "CR2")

# Model 6: populism on IPOD personalization + controls, without populists in
# government (as in the published Model 6); party FE; CR2 by party
f <- populism ~ personalization_bopla + left_right_cult + v2pariglef_ord_centered +
  v2paseatshare + total_populist_shares_without_party + party_in_gov + v2paid
table9$lm$model6     <- lm(f, data = ipod_within)
table9$robust$model6 <- lm_robust(f, data = ipod_within, clusters = v2paid, se_type = "CR2")

est <- robust_estimates(table9$robust)
write_paper_table(
  models             = table9$lm,
  out_file           = tab_path("poppa_ipod"),
  caption            = paste("OLS Regressions of Personalism, Personalization, and Populism",
                             "with POPPA or IPOD variables"),
  label              = "table:robust_regression_results_poppa_ipod",
  custom.model.names = paste("Model", 1:6),
  custom.coef.map    = c(
    list("personalised"          = "Personalism",
         "bopla"                 = "Personalism",
         "personalization_bopla" = "Personalization",
         "left_right_cult_poppa" = "Cultural Left-Right",
         "lrecon"                = "Economic Left-Right"),
    CONTROL_LABELS, INTERCEPT_LABEL
  ),
  override.coef      = est$coef, override.se = est$se, override.p = est$p,
  custom.gof.rows    = list(
    "Party FEs"         = c("no", "no", "no", "no", "yes", "yes"),
    "Country FEs"       = c("yes", "yes", "yes", "yes", "no", "no"),
    "Election-year FEs" = c("no", "no", "yes", "yes", "no", "no"),
    "Observations"      = sapply(table9$robust, nobs),
    "AIC"               = round(sapply(table9$lm, AIC), 1),
    "R$^2$"             = round(sapply(table9$robust, function(m) m$r.squared), 2)
  ),
  dv_header_text     = "Populist Rhetoric",
  extra_header_row   = c("POPPA", "POPPA", "IPOD", "IPOD", "IPOD", "IPOD"),
  resize_width       = "0.85\\textwidth",
  note_lines         = c(
    paste(STARS, "HC2 robust standard errors in Models 1-2;"),
    "robust standard errors clustered by party (CR2) in Models 3-6;",
    paste("Models 5-6 constrained to parties with $>$ 1 sd change between min and max",
          "personalization.")
  )
)
message("Table 9 written to ", tab_path("poppa_ipod"))


## =============================================================================
## Table 10: PoPES measures
## =============================================================================
## PoPES (Personalization of Politics Expert Survey) index of leadership autonomy.
## Models 1-2  PoPES personalism; party-years; country and election-year FE
## Models 3-4  PoPES personalization (within parties); party FE; parties whose
##             index changes by more than one standard deviation
## Models 5-6  V-Party personalization (v2paind_ord) in the sample of Models 3-4

# Within-party sample: parties whose index range (max - min) exceeds the standard
# deviation of the index across all party-years of the file
popes_sd <- sd(popes_personalization$personalization_popes, na.rm = TRUE)
popes_within <- popes_personalization %>%
  group_by(v2paid) %>%
  filter((max(personalization_popes, na.rm = TRUE) -
            min(personalization_popes, na.rm = TRUE)) > popes_sd) %>%
  ungroup()
popes_within$v2paid <- as.factor(popes_within$v2paid)

table10 <- list(lm = list(), robust = list())

# Model 1: populism on PoPES personalism; country and election-year FE; CR2 by party
f <- populism ~ personalism_popes + as.factor(year) + country
table10$lm$model1     <- lm(f, data = popes_personalism)
table10$robust$model1 <- lm_robust(f, data = popes_personalism, clusters = v2paid,
                                   se_type = "CR2")

# Model 2: populism on PoPES personalism + controls; country and election-year FE;
# CR2 by party
f <- populism ~ personalism_popes + left_right_cult + v2pariglef_ord_centered +
  v2paseatshare + total_populist_shares_without_party + pop_government_self +
  party_in_gov + as.factor(year) + country
table10$lm$model2     <- lm(f, data = popes_personalism)
table10$robust$model2 <- lm_robust(f, data = popes_personalism, clusters = v2paid,
                                   se_type = "CR2")

# Model 3: populism on PoPES personalization; party FE; CR2 by party
f <- populism ~ personalization_popes + v2paid
table10$lm$model3     <- lm(f, data = popes_within)
table10$robust$model3 <- lm_robust(f, data = popes_within, clusters = v2paid, se_type = "CR2")

# Model 4: populism on PoPES personalization + controls; party FE; CR2 by party
f <- populism ~ personalization_popes + left_right_cult + v2pariglef_ord_centered +
  v2paseatshare + total_populist_shares_without_party + pop_government_self +
  party_in_gov + v2paid
table10$lm$model4     <- lm(f, data = popes_within)
table10$robust$model4 <- lm_robust(f, data = popes_within, clusters = v2paid, se_type = "CR2")

# Model 5: populism on V-Party personalization; party FE; CR2 by party
f <- populism ~ v2paind_ord + v2paid
table10$lm$model5     <- lm(f, data = popes_within)
table10$robust$model5 <- lm_robust(f, data = popes_within, clusters = v2paid, se_type = "CR2")

# Model 6: populism on V-Party personalization + controls; party FE; CR2 by party
f <- populism ~ v2paind_ord + left_right_cult + v2pariglef_ord_centered + v2paseatshare +
  total_populist_shares_without_party + pop_government_self + party_in_gov + v2paid
table10$lm$model6     <- lm(f, data = popes_within)
table10$robust$model6 <- lm_robust(f, data = popes_within, clusters = v2paid, se_type = "CR2")

est <- robust_estimates(table10$robust)
write_paper_table(
  models             = table10$lm,
  out_file           = tab_path("popes"),
  caption            = paste("OLS Regressions of Personalism, Personalization and Populism",
                             "with PoPES variables"),
  label              = "table:robust_regression_results_popes",
  custom.model.names = paste("Model", 1:6),
  custom.coef.map    = c(
    list("personalism_popes"     = "Personalism (PoPES)",
         "personalization_popes" = "Personalization",
         "v2paind_ord"           = "Personalization"),
    CONTROL_LABELS, INTERCEPT_LABEL
  ),
  override.coef      = est$coef, override.se = est$se, override.p = est$p,
  custom.gof.rows    = list(
    "Party FEs"         = c("no", "no", "yes", "yes", "yes", "yes"),
    "Country FEs"       = c("yes", "yes", "no", "no", "no", "no"),
    "Election-year FEs" = c("yes", "yes", "no", "no", "no", "no"),
    "Observations"      = sapply(table10$robust, nobs),
    "AIC"               = round(sapply(table10$lm, AIC), 1),
    "R$^2$"             = round(sapply(table10$robust, function(m) m$r.squared), 2)
  ),
  dv_header_text     = "Populist Rhetoric",
  extra_header_row   = c("PoPES", "PoPES", "PoPES", "PoPES", "V-Party", "V-Party"),
  resize_width       = "0.85\\textwidth",
  note_lines         = c(
    paste(STARS, "Robust standard errors clustered by party (CR2);"),
    paste("Models 3-6 constrained to parties with $>$ 1 sd change between min and max",
          "PoPES personalization.")
  )
)
message("Table 10 written to ", tab_path("popes"))


## =============================================================================
## Table 11: lagged variables
## =============================================================================
## Personalization sample; party FE. A lag is the value at the party's previous
## entry. Models 1-3 explain populism, Models 4-6 personalization.
table11 <- list(lm = list(), robust = list())

# Model 1: populism on personalization; party FE; CR2 by party
f <- populism ~ personalization + v2paid
table11$lm$model1     <- lm(f, data = personalization_sample)
table11$robust$model1 <- lm_robust(f, data = personalization_sample, clusters = v2paid,
                                   se_type = "CR2")

# Model 2: populism on personalization + controls; party FE; CR2 by party
f <- populism ~ personalization + left_right_cult + v2pariglef_ord_centered +
  v2paseatshare + total_populist_shares_without_party + pop_government_self +
  party_in_gov + v2paid
table11$lm$model2     <- lm(f, data = personalization_sample)
table11$robust$model2 <- lm_robust(f, data = personalization_sample, clusters = v2paid,
                                   se_type = "CR2")

# Model 3: populism on personalization + lagged personalization + controls; party FE;
# CR2 by party
f <- populism ~ personalization + personalization_lag + left_right_cult +
  v2pariglef_ord_centered + v2paseatshare + total_populist_shares_without_party +
  pop_government_self + party_in_gov + v2paid
table11$lm$model3     <- lm(f, data = personalization_sample)
table11$robust$model3 <- lm_robust(f, data = personalization_sample, clusters = v2paid,
                                   se_type = "CR2")

# Model 4: personalization on populism; party FE; CR2 by party
f <- personalization ~ populism + v2paid
table11$lm$model4     <- lm(f, data = personalization_sample)
table11$robust$model4 <- lm_robust(f, data = personalization_sample, clusters = v2paid,
                                   se_type = "CR2")

# Model 5: personalization on populism + controls; party FE; CR2 by party
f <- personalization ~ populism + left_right_cult + v2pariglef_ord_centered +
  v2paseatshare + total_populist_shares_without_party + pop_government_self +
  party_in_gov + v2paid
table11$lm$model5     <- lm(f, data = personalization_sample)
table11$robust$model5 <- lm_robust(f, data = personalization_sample, clusters = v2paid,
                                   se_type = "CR2")

# Model 6: personalization on populism + lagged populism + controls; party FE;
# CR2 by party
f <- personalization ~ populism + populism_lag + left_right_cult + v2pariglef_ord_centered +
  v2paseatshare + total_populist_shares_without_party + pop_government_self +
  party_in_gov + v2paid
table11$lm$model6     <- lm(f, data = personalization_sample)
table11$robust$model6 <- lm_robust(f, data = personalization_sample, clusters = v2paid,
                                   se_type = "CR2")

est <- robust_estimates(table11$robust)
write_paper_table(
  models             = table11$lm,
  out_file           = tab_path("lagged"),
  caption            = "OLS Regressions of Populism and Personalization including lagged variables",
  label              = "table:robust_regression_results_lags",
  custom.model.names = paste("Model", 1:6),
  custom.coef.map    = c(
    list("personalization"     = "Personalization",
         "personalization_lag" = "Personalization (lag)",
         "populism"            = "Populism",
         "populism_lag"        = "Populism (lag)"),
    CONTROL_LABELS, INTERCEPT_LABEL
  ),
  override.coef      = est$coef, override.se = est$se, override.p = est$p,
  custom.gof.rows    = list(
    "Party FEs"         = rep("yes", 6),
    "Country FEs"       = rep("no", 6),
    "Election-year FEs" = rep("no", 6),
    "Observations"      = sapply(table11$robust, nobs),
    "AIC"               = round(sapply(table11$lm, AIC), 1),
    "R$^2$"             = round(sapply(table11$robust, function(m) m$r.squared), 2)
  ),
  dv_header_text     = "",
  extra_header_row   = rep(c("Populism", "Personalization"), each = 3),
  resize_width       = "1\\textwidth",
  note_lines         = paste(STARS, "Robust standard errors clustered by party (CR2)")
)
message("Table 11 written to ", tab_path("lagged"))


## =============================================================================
## Table 12: beta-standardized coefficients (Table 11, Models 2 and 5)
## =============================================================================
## Each column is multiplied by SD(x) / SD(y), where x is the key regressor
## (personalization in Model 2, populism in Model 5) and y the outcome. The SDs are
## within-party SDs (deviations from the party mean) in the estimation sample of the
## two models (the 1,493 party-years without missing values). All rows of a column
## are rescaled by the same factor; the p-values do not change.
estimation_sample <- personalization_sample %>%
  filter(!is.na(personalization), !is.na(populism),
         !is.na(left_right_cult), !is.na(v2pariglef_ord_centered),
         !is.na(v2paseatshare), !is.na(total_populist_shares_without_party),
         !is.na(pop_government_self), !is.na(party_in_gov))
within_sd <- estimation_sample %>%
  group_by(v2paid) %>%
  mutate(personalization_within = personalization - mean(personalization, na.rm = TRUE),
         populism_within        = populism        - mean(populism,        na.rm = TRUE)) %>%
  ungroup() %>%
  summarise(personalization = sd(personalization_within, na.rm = TRUE),
            populism        = sd(populism_within,        na.rm = TRUE))
scale_model2 <- within_sd$personalization / within_sd$populism  # x personalization, y populism
scale_model5 <- within_sd$populism / within_sd$personalization  # x populism, y personalization

table12 <- list(lm     = table11$lm[c("model2", "model5")],
                robust = table11$robust[c("model2", "model5")])
est <- robust_estimates(table12$robust)
est$coef <- list(est$coef[[1]] * scale_model2, est$coef[[2]] * scale_model5)
est$se   <- list(est$se[[1]]   * scale_model2, est$se[[2]]   * scale_model5)

write_paper_table(
  models             = table12$lm,
  out_file           = tab_path("beta_standardized"),
  caption            = paste("OLS Regressions of Populism and Personalization with",
                             "$\\beta$-standardized coefficients"),
  label              = "table:robust_regression_results_betastd",
  custom.model.names = c("Model 2 (std)", "Model 5 (std)"),
  custom.coef.map    = c(list("personalization" = "Personalization", "populism" = "Populism"),
                         CONTROL_LABELS, INTERCEPT_LABEL),
  override.coef      = est$coef, override.se = est$se, override.p = est$p,
  custom.gof.rows    = list(
    "Party FEs"         = c("yes", "yes"),
    "Country FEs"       = c("no", "no"),
    "Election-year FEs" = c("no", "no"),
    "N"                 = sapply(table12$robust, nobs),
    "AIC"               = round(sapply(table12$lm, AIC), 1),
    "R$^2$"             = round(sapply(table12$robust, function(m) m$r.squared), 2)
  ),
  dv_header_text     = "",
  extra_header_row   = c("Populism", "Personalization"),
  note_lines         = c(
    paste(STARS, "Personalization and Populism coefficients"),
    "standardized by within-party SDs (other rows rescaled by the same factor);",
    "Robust standard errors clustered by party (CR2)"
  )
)
message("Table 12 written to ", tab_path("beta_standardized"))


## =============================================================================
## Table 13: interactions with the cultural right-wing position
## =============================================================================
## cult_right = 1 for the parties of the Cultural Right group of Figure 1 (average
## cultural left-right score above 1).

# Figure 1 group of each party, looked up by party identifier
party_group <- setNames(figure1_group(party_avg$left_right_cult,
                                      party_avg$v2pariglef_ord_centered),
                        party_avg$v2paid)
t13_party_years <- party_years
t13_party_years$cult_right <-
  as.integer(party_group[as.character(t13_party_years$v2paid)] %in% "Cultural Right")
t13_personalization <- personalization_sample
t13_personalization$cult_right <-
  as.integer(party_group[as.character(t13_personalization$v2paid)] %in% "Cultural Right")

table13 <- list(lm = list(), robust = list())

# Model 1: populism on personalism x cultural right (0/1) + controls; country and
# election-year FE; CR2 by party
f <- populism ~ v2paind_ord * cult_right + left_right_cult + v2pariglef_ord_centered +
  v2paseatshare + total_populist_shares_without_party + pop_government_self +
  party_in_gov + as.factor(year) + country
table13$lm$model1     <- lm(f, data = t13_party_years)
table13$robust$model1 <- lm_robust(f, data = t13_party_years, clusters = v2paid,
                                   se_type = "CR2")

# Model 2: populism on personalism x cultural left-right (continuous) + the other
# controls; country and election-year FE; CR2 by party
f <- populism ~ v2paind_ord * left_right_cult + v2pariglef_ord_centered + v2paseatshare +
  total_populist_shares_without_party + pop_government_self + party_in_gov +
  as.factor(year) + country
table13$lm$model2     <- lm(f, data = t13_party_years)
table13$robust$model2 <- lm_robust(f, data = t13_party_years, clusters = v2paid,
                                   se_type = "CR2")

# Model 3: populism on personalization + personalization x cultural right + controls;
# party FE (they absorb the main effect of cultural right); CR2 by party
f <- populism ~ personalization + personalization:cult_right + left_right_cult +
  v2pariglef_ord_centered + v2paseatshare + total_populist_shares_without_party +
  pop_government_self + party_in_gov + v2paid
table13$lm$model3     <- lm(f, data = t13_personalization)
table13$robust$model3 <- lm_robust(f, data = t13_personalization, clusters = v2paid,
                                   se_type = "CR2")

# Model 4: populism on personalization x cultural left-right + the other controls;
# party FE; CR2 by party
f <- populism ~ personalization * left_right_cult + v2pariglef_ord_centered +
  v2paseatshare + total_populist_shares_without_party + pop_government_self +
  party_in_gov + v2paid
table13$lm$model4     <- lm(f, data = t13_personalization)
table13$robust$model4 <- lm_robust(f, data = t13_personalization, clusters = v2paid,
                                   se_type = "CR2")

# The table is written directly rather than with write_paper_table(), in the same
# layout but without texreg's column alignment. Each term gets a row with the
# estimate and stars and a row with the standard error; terms that are in none of
# the models are skipped. N, AIC and R-squared come from the lm() fits.
T13_ROWS <- c(
  "Personalism"                                  = "v2paind_ord",
  "Cultural Right"                               = "cult_right",
  "Personalism $\\times$ Cultural Right"         = "v2paind_ord:cult_right",
  "Personalism $\\times$ Cultural Left-Right"    = "v2paind_ord:left_right_cult",
  "Personalization"                              = "personalization",
  "Personalization $\\times$ Cultural Right"     = "personalization:cult_right",
  "Personalization $\\times$ Cultural Left-Right" = "personalization:left_right_cult",
  "Cultural Left-Right"                          = "left_right_cult",
  "Economic Left-Right"                          = "v2pariglef_ord_centered",
  "Seat Share"                                   = "v2paseatshare",
  "Total Pop. Seat Share"                        = "total_populist_shares_without_party",
  "Populists in Government"                      = "pop_government_self",
  "Party in Government"                          = "party_in_gov",
  "(Intercept)"                                  = "(Intercept)"
)
sig_stars <- function(p) {
  if (is.na(p)) "" else if (p < .001) "^{***}" else if (p < .01) "^{**}" else
    if (p < .05) "^{*}" else if (p < .1) "^{+}" else ""
}
# Estimate and standard error of one term, as LaTeX cells ("" if not in the model)
cell <- function(tidied, term) {
  i <- match(term, tidied$term)
  if (is.na(i) || is.na(tidied$estimate[i])) return(c("", ""))
  c(sprintf("$%.2f%s$", tidied$estimate[i], sig_stars(tidied$p.value[i])),
    sprintf("$(%.2f)$", tidied$std.error[i]))
}
pad <- function(x, w) formatC(x, width = -w)  # left-align x in w characters
table_row <- function(first, cells) paste0(first, paste0(" & ", cells, collapse = ""), " \\\\")

t13_tidied <- lapply(table13$robust, broom::tidy)
t13_n      <- sapply(table13$lm, nobs)
t13_aic    <- sapply(table13$lm, AIC)
t13_r2     <- sapply(table13$lm, function(m) summary(m)$r.squared)

coef_lines <- character(0)
for (row_label in names(T13_ROWS)) {
  cells <- lapply(t13_tidied, cell, term = T13_ROWS[[row_label]])
  if (all(sapply(cells, function(z) z[1] == ""))) next
  coef_lines <- c(coef_lines,
                  table_row(pad(row_label, 44), sapply(cells, `[`, 1)),
                  table_row(pad("", 44),        sapply(cells, `[`, 2)))
}
t13_notes <- c(
  paste(STARS, "Robust standard errors clustered by party (CR2);"),
  paste("Cultural Right: parties with an average cultural left-right score above 1",
        "(as in Figure 1); its main"),
  "effect is absorbed by the party fixed effects in Model 3."
)
t13_lines <- c(
  "\\begin{table}[!h]",
  "\\begin{center}",
  paste0("  \\caption{OLS Regressions of Populism with Interactions between Personalism or ",
         "Personalization and Cultural Right-Wing Position}"),
  "  \\label{table:moderation}",
  "  \\vspace{-.1cm}",
  "  \\resizebox{0.86\\textwidth}{!}{%",
  "    \\begin{tabular}{l c c c c}",
  "      \\\\[-1.8ex]",
  "      \\toprule",
  "      \\\\[-1.8ex]",
  "      & \\multicolumn{4}{c}{\\textit{Dependent Variable: Populism (Goertz Index)}} \\\\",
  "      \\cline{2-5}",
  "      \\\\[-1.8ex]",
  " & Model 1 & Model 2 & Model 3 & Model 4 \\\\",
  "      \\midrule \\\\[-1.8ex]",
  coef_lines,
  "      \\midrule",
  table_row("Party FEs",         c("no", "no", "yes", "yes")),
  table_row("Country FEs",       c("yes", "yes", "no", "no")),
  table_row("Election-year FEs", c("yes", "yes", "no", "no")),
  table_row("N",     paste0("$", t13_n, "$")),
  table_row("AIC",   paste0("$", sprintf("%.1f", t13_aic), "$")),
  table_row("R$^2$", paste0("$", sprintf("%.2f", t13_r2), "$")),
  "      \\bottomrule",
  sprintf("\\multicolumn{5}{l}{\\scriptsize{%s}}\\\\", t13_notes),
  "    \\end{tabular}%",
  "}",
  "\\end{center}",
  "\\end{table}"
)
writeLines(t13_lines, tab_path("moderation"), useBytes = TRUE)
message("Table 13 written to ", tab_path("moderation"))
