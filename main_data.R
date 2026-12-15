## -----------------------------------------------------------------------------
## main_data.R: build the analysis data in data/ from the original data sources
##
## Claessen, C. When leaders dominate: centralized personalism, centralized
## personalization and populism in parliamentary democracies. Acta Politica (2026).
## https://doi.org/10.1057/s41269-026-00463-4
##
## Inputs (sources, versions and checksums in README.md, "Data sources"):
##   - V-Dem and V-Party: the vdemdata R package, version 16.0
##   - data/raw/poppa_integrated.rds              POPPA, waves 2018 and 2023
##   - data/raw/data_ipod.RData                   IPOD
##   - data/raw/partyfacts-external-parties.csv   Party Facts (links ParlGov and Party Facts ids)
##   - data/raw/Dataset_Personalization of Politics Expert Survey (PoPES) 1985-2016_v1-0-0.xlsx
##                                                PoPES (download it from GESIS, see README.md)
##
## Output (replaces the prepared files in data/, as RDS and CSV):
##   - party_years             party-year sample: 1,790 party-years, 398 parties, 30 countries
##   - party_years_ipod        party-years with the IPOD leadership domination index (Table 9)
##   - parties_poppa_2018      2018 cross-section merged with POPPA wave 1 (Table 9)
##   - party_years_popes       PoPES party-years of parties whose PoPES index varies (Table 10)
##   - party_years_popes_all   all PoPES party-years (Table 10)
##
## Run from the repository root: source("main_data.R"). The other main scripts read
## the prepared files in data/, so this script is only needed to rebuild them.
## -----------------------------------------------------------------------------

## ---- Packages and input files ---------------------------------------------------
pkgs <- c("vdemdata", "ltm", "dplyr", "readr", "readxl", "tibble")
missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop("Please install the missing packages first: ", paste(missing_pkgs, collapse = ", "),
       "\n(vdemdata comes from GitHub; see README.md)")
}
suppressPackageStartupMessages(library(dplyr))
if (packageVersion("vdemdata") != "16.0") {
  warning("The data were built with vdemdata 16.0, this is version ", packageVersion("vdemdata"),
          ". Other V-Dem releases can change the sample (see README.md).")
}

RAW <- "data/raw"
raw_files <- c(
  poppa      = "poppa_integrated.rds",
  ipod       = "data_ipod.RData",
  partyfacts = "partyfacts-external-parties.csv",
  popes      = "Dataset_Personalization of Politics Expert Survey (PoPES) 1985-2016_v1-0-0.xlsx"
)
## MD5 checksums of the files used for the article
raw_md5 <- c(
  poppa      = "f4c935535f7e39f44f6017982bff0aec",
  ipod       = "160462137a4979f43d1a269c0cc7d6b0",
  partyfacts = "6b48593258cdb1d080aad8121eb55435",
  popes      = "bca7ed7021518f5d5879ef6657beba1a"
)
raw_paths <- setNames(file.path(RAW, raw_files), names(raw_files))
if (!all(file.exists(raw_paths))) {
  stop("Missing in data/raw/: ", paste(raw_files[!file.exists(raw_paths)], collapse = ", "),
       "\nSee README.md for where to download them.")
}
md5 <- tools::md5sum(raw_paths)
if (any(md5 != raw_md5)) {
  warning("These files differ from the versions used for the article: ",
          paste(raw_files[md5 != raw_md5], collapse = ", "))
}


## =============================================================================
## 1. Sample: parties in liberal democracies from 1975 on (V-Dem and V-Party)
## =============================================================================

## Country-years that V-Dem's Regimes of the World classify as liberal democracies
## (v2x_regime = 3). The V-Dem release used for the article coded Poland 1991 as a
## liberal democracy; V-Dem v16 codes Poland 1990-1992 as an electoral democracy.
## Poland 1991 is therefore set to 3, which gives the published sample (without
## this step: 394 parties and 1,781 party-years instead of 398 and 1,790).
vdem <- vdemdata::vdem
pol_1991 <- vdem$country_text_id == "POL" & vdem$year == 1991
stopifnot(sum(pol_1991) == 1)
vdem$v2x_regime[pol_1991] <- 3
liberal_democracies <- vdem %>%
  filter(v2x_regime == 3, year >= 1975) %>%
  select(country_id, year)

## The 30 parliamentary democracies of the article (Table 3)
COUNTRIES <- c("Australia", "Austria", "Belgium", "Canada", "Czech Republic", "Denmark",
               "Estonia", "Finland", "France", "Germany", "Greece", "Hungary", "Iceland",
               "Ireland", "Israel", "Italy", "Japan", "Latvia", "Luxembourg", "Netherlands",
               "New Zealand", "Norway", "Poland", "Portugal", "Slovakia", "Slovenia",
               "Spain", "Sweden", "Switzerland", "United Kingdom")

## V-Party: one row per party and election year in these countries
party_years <- liberal_democracies %>%
  inner_join(filter(vdemdata::vparty, country_name %in% COUNTRIES), by = c("country_id", "year"))


## =============================================================================
## 2. Populism index (Goertz)
## =============================================================================

## Anti-elitism (v2paanteli) and people-centrism (v2papeople) as ordinal items
## (0-4) are recoded to 0-3, so that the lowest two categories both mean "absent".
## A party is populist only if both elements are present; the index is then the
## sum of the two minus 1 (range 0-5), otherwise 0.
recode_0_3 <- function(x) ifelse(x == 1, 0, ifelse(x == 2, 1, ifelse(x == 3, 2, ifelse(x == 4, 3, x))))
party_years <- party_years %>%
  mutate(
    anti_elitism    = recode_0_3(v2paanteli_ord),
    people_centrism = recode_0_3(v2papeople_ord),
    populism        = ifelse(anti_elitism != 0 & people_centrism != 0,
                             anti_elitism + people_centrism - 1, 0),
    populism_strong = ifelse(populism > 3, 1, 0)   # strongly populist parties, see section 5
  )


## =============================================================================
## 3. Cultural left-right: graded response model of three V-Party items
## =============================================================================

## Immigration (v2paimmig), LGBT social equality (v2palgbt) and cultural
## superiority (v2paculsup), ordinal. The latent score is multiplied by -1 so that
## higher values mean more right-wing.
cultural_items <- as.data.frame(select(party_years, v2paimmig_ord, v2palgbt_ord, v2paculsup_ord))
grm_cultural   <- ltm::grm(cultural_items, constrained = FALSE)
grm_scores     <- ltm::factor.scores(grm_cultural, resp.patterns = cultural_items)$score.dat
party_years$left_right_cult <- as.numeric(-grm_scores$z1)


## =============================================================================
## 4. Controls and identifiers
## =============================================================================

party_years <- party_years %>%
  mutate(
    # economic left-right, centred on its mean
    v2pariglef_ord_centered = as.numeric(scale(v2pariglef_ord, center = TRUE, scale = FALSE)),
    # country fixed effects, with Belgium as the reference category
    country       = relevel(as.factor(country_text_id), ref = "BEL"),
    # merge key for POPPA, IPOD and PoPES: Party Facts id and year
    party_year_id = paste0(pf_party_id, "_", year)
  ) %>%
  # number of V-Party observations (elections) per party; the within-party
  # (personalization) models use parties observed more than twice
  group_by(v2paid) %>%
  mutate(n_years_en = n_distinct(year)) %>%
  ungroup()


## =============================================================================
## 5. Populist competition and government status
## =============================================================================

## Total seat share of the strongly populist parties (index above 3) in the same
## country and election year, without the party itself
populist_seats <- party_years %>%
  filter(populism_strong == 1) %>%
  group_by(country_text_id, year) %>%
  summarise(total_populist_shares = sum(v2paseatshare), .groups = "drop")
party_years <- party_years %>%
  left_join(populist_seats, by = c("country_text_id", "year")) %>%
  mutate(
    total_populist_shares = ifelse(is.na(total_populist_shares), 0, total_populist_shares),
    total_populist_shares_without_party = ifelse(populism_strong == 1,
                                                 total_populist_shares - v2paseatshare,
                                                 total_populist_shares)
  )

## Government parties are senior (v2pagovsup = 0) or junior (1) partners.
## Populists in government: a strongly populist party is in government (0 for a
## strongly populist party that is itself in government).
populists_in_government <- party_years %>%
  filter(v2pagovsup == 1 | v2pagovsup == 0) %>%
  group_by(country_text_id, year) %>%
  summarise(pop_government = sum(populism_strong), .groups = "drop") %>%
  mutate(pop_government = ifelse(pop_government > 0, 1, pop_government))
party_years <- party_years %>%
  left_join(populists_in_government, by = c("country_text_id", "year")) %>%
  mutate(
    party_in_gov        = ifelse(v2pagovsup == 1 | v2pagovsup == 0, 1, 0),
    pop_government_self = ifelse(pop_government == 1 & populism_strong == 1 & party_in_gov == 1,
                                 0, pop_government)
  )


## =============================================================================
## 6. POPPA: 2018 cross-section (Table 9)
## =============================================================================

poppa <- readRDS(raw_paths[["poppa"]])

## POPPA's cultural left-right: first principal component of four items, estimated
## on both waves. The sign of a principal component is arbitrary; it is oriented so
## that higher values mean more nativist (culturally right-wing) parties.
poppa_cultural <- select(poppa, immigration, nativism, lifestyle, laworder)
complete_rows  <- complete.cases(poppa_cultural)
pc1 <- stats::prcomp(na.omit(poppa_cultural), scale. = TRUE)$x[, 1]
pc1 <- sign(cor(pc1, poppa$nativism[complete_rows])) * pc1
poppa$left_right_cult_poppa <- NA
poppa$left_right_cult_poppa[complete_rows] <- pc1

## POPPA wave 1 was fielded in 2018. For countries without a V-Party observation in
## 2018, the 2017 election is used, or else the 2019 election.
poppa_wave1 <- poppa %>%
  filter(wave == "Wave 1 - 2018") %>%
  mutate(party_year_id = paste0(partyfacts_id, "_2018"))
countries_2018 <- function(d) unique(d$country_text_id[d$year == 2018])
recent <- filter(party_years, year %in% 2017:2019)
no_2018 <- setdiff(unique(recent$country_text_id), countries_2018(recent))
recent$year[recent$country_text_id %in% no_2018 & recent$year == 2017] <- 2018
still_no_2018 <- setdiff(no_2018, countries_2018(recent))
recent$year[recent$country_text_id %in% still_no_2018 & recent$year == 2019] <- 2018
parties_poppa_2018 <- recent %>%
  filter(year == 2018) %>%
  mutate(party_year_id = paste0(pf_party_id, "_", year)) %>%
  left_join(poppa_wave1, by = "party_year_id")   # both have "country": country.x is V-Dem's


## =============================================================================
## 7. IPOD: leadership domination index (Table 9)
## =============================================================================

ipod_env <- new.env()
load(raw_paths[["ipod"]], envir = ipod_env)

## IPOD identifies parties by their ParlGov id; Party Facts links these to the
## Party Facts ids that V-Party uses. (83 rows of the Party Facts file have
## malformed fields in columns not used here; readr's warning about them is
## suppressed. The ParlGov links are not affected.)
parlgov_links <- suppressWarnings(readr::read_csv(
  raw_paths[["partyfacts"]],
  col_types = readr::cols_only(dataset_key = "c", dataset_party_id = "c", partyfacts_id = "d")
)) %>%
  filter(dataset_key == "parlgov") %>%
  transmute(party_id = as.factor(dataset_party_id), partyfacts_id)
ipod <- ipod_env$data_ipod %>%
  mutate(party_id = as.factor(party_id)) %>%
  left_join(parlgov_links, by = "party_id") %>%
  select(partyfacts_id, year, bopla) %>%
  na.omit()

## Years between a party's IPOD observations take the value of the nearest
## observed year (the earlier one when two are equally near).
fill_nearest_year <- function(d) {
  all_years <- seq(min(d$year), max(d$year))
  nearest   <- vapply(all_years, function(y) which.min(abs(d$year - y)), integer(1))
  tibble::tibble(year = all_years, bopla = d$bopla[nearest])
}
ipod_filled <- ipod %>%
  arrange(partyfacts_id, year) %>%
  distinct(partyfacts_id, year, .keep_all = TRUE) %>%
  group_by(partyfacts_id) %>%
  group_modify(~ fill_nearest_year(.x)) %>%
  ungroup() %>%
  mutate(party_year_id = paste0(partyfacts_id, "_", year))

party_years_ipod <- party_years %>%
  inner_join(ipod_filled, by = "party_year_id")   # both have "year": year.x is V-Party's


## =============================================================================
## 8. PoPES: leader autonomy (Table 10)
## =============================================================================

## Index: mean of three PoPES measures of the leader's autonomy (candidate
## selection, policy-making agenda, party control)
popes <- readxl::read_excel(raw_paths[["popes"]]) %>%
  filter(!is.na(party_id_partyfacts) & party_id_partyfacts != "") %>%
  transmute(
    party_year_id     = paste0(party_id_partyfacts, "_", year),
    lead_aut_cand_sel = suppressWarnings(as.numeric(lead_aut_cand_sel)),
    lead_aut_pol_mak  = suppressWarnings(as.numeric(lead_aut_pol_mak)),
    lead_cont_party   = suppressWarnings(as.numeric(lead_cont_party))
  ) %>%
  filter(!is.na(lead_aut_cand_sel), !is.na(lead_aut_pol_mak), !is.na(lead_cont_party)) %>%
  mutate(popes_index = (lead_aut_cand_sel + lead_aut_pol_mak + lead_cont_party) / 3)
party_years_popes_all <- party_years %>%
  inner_join(popes, by = "party_year_id") %>%
  rename(personalism_popes = popes_index)

## The within-party models need parties with at least two PoPES observations
## whose index varies
party_years_popes <- party_years %>%
  inner_join(popes, by = "party_year_id") %>%
  rename(personalization_popes = popes_index) %>%
  group_by(v2paid) %>%
  filter(n() > 1, n_distinct(personalization_popes) > 1) %>%
  ungroup()


## =============================================================================
## 9. Save the variables used in the analysis
## =============================================================================

KEEP <- c(
  # identifiers
  "v2paid", "v2paenname", "v2pashname", "pf_party_id", "party_year_id",
  "country", "country_name", "country_text_id", "year",
  # populism and its items
  "populism", "v2paanteli", "v2paanteli_osp", "v2paanteli_ord", "v2paanteli_nr",
  "v2papeople", "v2papeople_osp", "v2papeople_ord", "v2papeople_nr",
  # personalism / personalization
  "v2paind", "v2paind_osp", "v2paind_ord", "v2paind_nr", "n_years_en",
  # cultural and economic left-right
  "left_right_cult",
  "v2paimmig", "v2paimmig_osp", "v2paimmig_ord", "v2paimmig_nr",
  "v2palgbt", "v2palgbt_osp", "v2palgbt_ord", "v2palgbt_nr",
  "v2paculsup", "v2paculsup_osp", "v2paculsup_ord", "v2paculsup_nr",
  "v2pariglef", "v2pariglef_osp", "v2pariglef_nr", "v2pariglef_ord_centered",
  # seat share, populist competition, government
  "v2paseatshare", "total_populist_shares_without_party", "pop_government_self", "party_in_gov"
)
## extra: variables added by a merge; renamed: columns that a merge suffixed
save_data <- function(d, name, extra = character(0), renamed = character(0), as_tibble = FALSE) {
  cols <- c(KEEP, extra)
  cols[cols %in% names(renamed)] <- renamed[cols[cols %in% names(renamed)]]
  d <- as.data.frame(d)[, cols]
  if (as_tibble) d <- tibble::as_tibble(d)
  saveRDS(d, file.path("data", paste0(name, ".rds")), compress = "xz")
  utils::write.csv(d, file.path("data", paste0(name, ".csv")), row.names = FALSE, na = "",
                   fileEncoding = "UTF-8")
  message(sprintf("%-22s %5d rows, %3d parties", name, nrow(d), n_distinct(d$v2paid)))
}
save_data(party_years,           "party_years")
save_data(party_years_ipod,      "party_years_ipod", c("partyfacts_id", "bopla"),
          renamed = c(year = "year.x"))
save_data(parties_poppa_2018,    "parties_poppa_2018",
          c("partyfacts_id", "personalised", "populism_cfa_rescaled", "lrecon", "left_right_cult_poppa"),
          renamed = c(country = "country.x"))
save_data(party_years_popes,     "party_years_popes", "personalization_popes", as_tibble = TRUE)
save_data(party_years_popes_all, "party_years_popes_all", "personalism_popes")
