## =============================================================================
## main_text_numbers.R: numbers quoted in the text
##
## Claessen, C. When leaders dominate: centralized personalism, centralized
## personalization and populism in parliamentary democracies. Acta Politica (2026).
## https://doi.org/10.1057/s41269-026-00463-4
##
## Produces  output/text_numbers.txt: the numbers in the article's text that are not
##           read off a table or figure (sample counts, correlations, confidence
##           intervals, predictions, models reported in footnotes), each followed by
##           the value as printed in the article ("| text: ...")
## Inputs    data/*.rds, through main_figures.R and main_models.R, which this script
##           runs first (so it also rewrites Figures 1-4 and Tables 2 and 5-13)
## Run       from the replication package root, in a fresh R session:
##           source("main_text_numbers.R")
##
## Objects used from main_figures.R: fig1_parties, fig1_points (Figure 1),
## first_last, within_party, fig4_r (Figures 2 and 4), pred_personalism,
## pred_personalization (Figure 3). From main_models.R: party_years,
## personalization_sample, ipod_within and the model lists table2, table9, table10,
## table11 and table13.
## =============================================================================

source("main_figures.R")
source("main_models.R")

## ---- Printing helpers -------------------------------------------------------
## print_estimate() prints a label, an estimate (3 decimals) and, where given, its
## 95% confidence interval (2 decimals), its p-value (4 decimals) and the value
## printed in the article. print_term() does so for one term of an lm_robust() fit
## (CR2 confidence interval and p-value).
print_header <- function(x) cat("\n==== ", x, " ====\n", sep = "")
fmt <- function(x, d = 2) formatC(x, format = "f", digits = d)
print_estimate <- function(label, est, lo = NA, hi = NA, p = NA, text = "") {
  s <- sprintf("%-58s %s", label, fmt(est, 3))
  if (!is.na(lo)) s <- paste0(s, sprintf("  CI %s to %s", fmt(lo), fmt(hi)))
  if (!is.na(p))  s <- paste0(s, sprintf("  p = %.4f", p))
  if (nzchar(text)) s <- paste0(s, "   | text: ", text)
  cat(s, "\n")
}
print_term <- function(label, model, term, text = "") {
  t <- broom::tidy(model)
  r <- t[t$term == term, ]
  print_estimate(label, r$estimate, r$conf.low, r$conf.high, r$p.value, text)
}

# The rows of `data` that an lm() fit used (the rows without missing values)
estimation_rows <- function(model, data) {
  data <- as.data.frame(data)
  used <- seq_len(nrow(data))
  if (!is.null(model$na.action)) used <- used[-as.integer(model$na.action)]
  data[used, ]
}
n_parties <- function(model, data) n_distinct(estimation_rows(model, data)$v2paid)

out_file <- tab_path("text_numbers", "txt")
sink(out_file, split = TRUE)  # from here on, all printed output goes to the file too


## ---- Sample -----------------------------------------------------------------
print_header("Sample")
cat(sprintf(paste0("Party-years %d, parties %d, countries %d, years %d-%d  | text: 398 parties, ",
                   "30 parliamentary democracies, 1975-2019\n"),
            nrow(party_years), n_distinct(party_years$v2paid),
            n_distinct(party_years$country_text_id), min(party_years$year),
            max(party_years$year)))
parties_m1 <- n_parties(table2$lm$model1, party_years)
parties_m2 <- n_parties(table2$lm$model2, party_years)
cat(sprintf(paste0("Parties in model 1 / model 2 / models 3-4: %d / %d / %d / %d  | text: ",
                   "367 (361 with all controls); 199\n"),
            parties_m1, parties_m2,
            n_parties(table2$lm$model3, personalization_sample),
            n_parties(table2$lm$model4, personalization_sample)))
cat(sprintf("Party clusters in models 1 / 2: %d / %d\n", parties_m1, parties_m2))


## ---- Descriptive results (Figures 1, 2 and 4) -------------------------------
print_header("Descriptive results (Figures 1, 2 and 4)")

# Figure 1: correlation of average personalism and populism over the plotted parties,
# overall and by panel
fig1 <- fig1_points[!is.na(fig1_points$v2paind_ord) & !is.na(fig1_points$populism), ]
ct <- cor.test(fig1$v2paind_ord, fig1$populism)
print_estimate(sprintf("Party-average r(personalism, populism), n = %d", nrow(fig1)),
               ct$estimate, ct$conf.int[1], ct$conf.int[2], ct$p.value,
               "0.33 (n = 364 parties; CI 0.24 to 0.42; p<0.001)")
for (g in c("Economic Left", "Center", "Cultural Right")) {
  s <- fig1[fig1$left_right == g, ]
  ct <- cor.test(s$v2paind_ord, s$populism)
  print_estimate(sprintf("  Figure 1 facet %s (n = %d)", g, nrow(s)),
                 ct$estimate, ct$conf.int[1], ct$conf.int[2], ct$p.value,
                 if (g == "Cultural Right") "0.45 (CI 0.22 to 0.63; p<0.001)" else "")
}
cat(sprintf("  Personal parties (average personalism = 4) on the economic left: %d\n",
            sum(fig1$left_right == "Economic Left" & fig1$v2paind_ord == 4)))

# Figures 2 and 4: change between the first and last entry (one row per party)
change <- first_last[first_last$timepoint == "last", ]
cat(sprintf(paste0("Parties with >= 2 entries: %d; vary in both between first and last ",
                   "entry: %d (increase %d, decrease %d)  | text: 244; 19\n"),
            n_distinct(first_last$v2paid),
            sum(change$delta_x != 0 & change$delta_y != 0),
            sum(change$delta_x != 0 & change$delta_y > 0),
            sum(change$delta_x != 0 & change$delta_y < 0)))

# Within-party correlations by panel of Figures 2 and 4 (deviations from the party
# means). The CI uses Fisher's z with N - G - 2 degrees of freedom, as G party means
# are absorbed.
for (g in c("Economic Left", "Center", "Cultural Right")) {
  s <- within_party[within_party$left_right == g, ]
  r <- stats::cor(s$v2paind_ord_within, s$populism_within)
  N <- nrow(s); G <- n_distinct(s$v2paid); dfa <- N - G - 2
  z <- atanh(r); se <- 1 / sqrt(dfa)
  p <- 2 * stats::pt(-abs(r * sqrt(dfa) / sqrt(1 - r^2)), dfa)
  print_estimate(sprintf("Within-party r, %s (N = %d, parties = %d)", g, N, G),
                 r, tanh(z - 1.96 * se), tanh(z + 1.96 * se), p,
                 switch(g, "Economic Left" = "0.27", "Center" = "0.10",
                        "Cultural Right" = "0.52 (CI 0.40 to 0.61; p<0.001)"))
}
cat(sprintf("Figure 4 facet r (displayed parties): %s  | text: r = 0.58 to 0.67\n",
            paste(sprintf("%s %.2f", fig4_r$left_right, fig4_r$r_subset), collapse = ", ")))

# Party-years of personal parties (personalism 4) by the Figure 1 group of the party
pp <- party_years[!is.na(party_years$v2paind_ord) & party_years$v2paind_ord == 4 &
                    !is.na(party_years$populism), ]
pp$group <- fig1_parties$left_right[match(pp$v2paid, fig1_parties$v2paid)]
cat(paste0("Personal-party observations by Figure 1 group and populism > 0 (claim: no ",
           "culturally right-wing personal party without populism):\n"))
print(table(group = pp$group, populist = pp$populism > 0, useNA = "ifany"))


## ---- Empirical analysis (Table 2, Figure 3 and footnotes) -------------------
print_header("Empirical analysis (Table 2; CR2 clustered by party)")
print_term("Model 2, personalism 3 vs 0", table2$robust$model2, "as.factor(v2paind_ord)3",
           "1.19 (CI 0.68 to 1.70; p<0.001)")
print_term("Model 2, personalism 1 vs 0", table2$robust$model2, "as.factor(v2paind_ord)1",
           "0.24 (CI -0.01 to 0.49; p<0.1)")
print_term("Model 2, personal party vs 0", table2$robust$model2, "as.factor(v2paind_ord)4",
           "2.07 (CI 1.43 to 2.71; p<0.001)")
print_term("Model 4, personalization 2 vs 0", table2$robust$model4,
           "as.factor(personalization)2", "0.32 (CI -0.02 to 0.66; p<0.1)")
print_term("Model 4, personal party vs 0", table2$robust$model4,
           "as.factor(personalization)4", "1.34 (CI 0.23 to 2.45; p<0.05)")

cat("\nAverage adjusted predictions (Figure 3)\n")
# x is the level of personalism (Model 2) or personalization (Model 4)
pred_m2 <- as.data.frame(pred_personalism)
pred_m4 <- as.data.frame(pred_personalization)
print_estimate("Model 2, personalism 0 (CR2 by party)", pred_m2$predicted[pred_m2$x == 0],
               pred_m2$conf.low[pred_m2$x == 0], pred_m2$conf.high[pred_m2$x == 0], NA,
               "0.33 (CI 0.13 to 0.53)")
print_estimate("Model 2, personal party (CR2 by party)", pred_m2$predicted[pred_m2$x == 4],
               pred_m2$conf.low[pred_m2$x == 4], pred_m2$conf.high[pred_m2$x == 4], NA,
               "2.40 (CI 1.85 to 2.95)")
print_estimate("Model 4, personal party (CR2)", pred_m4$predicted[pred_m4$x == 4],
               pred_m4$conf.low[pred_m4$x == 4], pred_m4$conf.high[pred_m4$x == 4], NA,
               "1.80 (CI 0.95 to 2.65)")
print_estimate("Model 4, personal party minus level 0",
               pred_m4$predicted[pred_m4$x == 4] - pred_m4$predicted[pred_m4$x == 0],
               NA, NA, NA, "1.34")

cat("\nWithin-party models with time effects (footnote)\n")
# Table 2, Models 3 and 4 plus election-year or decade fixed effects; CR2 standard
# errors clustered by party
time_sample <- personalization_sample
time_sample$decade <- factor(floor(time_sample$year / 10) * 10)
f <- populism ~ as.factor(personalization) + as.factor(year) + v2paid
model3_year <- lm_robust(f, data = time_sample, clusters = v2paid, se_type = "CR2")
f <- populism ~ as.factor(personalization) + left_right_cult + v2pariglef_ord_centered +
  v2paseatshare + total_populist_shares_without_party + pop_government_self +
  party_in_gov + as.factor(year) + v2paid
model4_year <- lm_robust(f, data = time_sample, clusters = v2paid, se_type = "CR2")
f <- populism ~ as.factor(personalization) + decade + v2paid
model3_decade <- lm_robust(f, data = time_sample, clusters = v2paid, se_type = "CR2")
f <- populism ~ as.factor(personalization) + left_right_cult + v2pariglef_ord_centered +
  v2paseatshare + total_populist_shares_without_party + pop_government_self +
  party_in_gov + decade + v2paid
model4_decade <- lm_robust(f, data = time_sample, clusters = v2paid, se_type = "CR2")

print_term("Model 4 + election-year FE, personalization 2", model4_year,
           "as.factor(personalization)2")
print_term("Model 4 + election-year FE, personalization 3", model4_year,
           "as.factor(personalization)3", "0.84, p<0.01")
print_term("Model 4 + election-year FE, personalization 4", model4_year,
           "as.factor(personalization)4", "1.26, p<0.05")
print_term("Model 3 + election-year FE, personal party", model3_year,
           "as.factor(personalization)4")
for (k in 2:4) {
  print_term(sprintf("Model 4 + decade FE, personalization %d", k), model4_decade,
             paste0("as.factor(personalization)", k), "same as with year FE")
}
print_term("Model 3 + decade FE, personal party", model3_decade,
           "as.factor(personalization)4")
print_term("Model 4 + decade FE, seat share", model4_decade, "v2paseatshare",
           "significant at the 5 percent level")

cat("\nControl variables\n")
print_term("Model 2, seat share", table2$robust$model2, "v2paseatshare",
           "-0.02 (CI -0.03 to -0.01; p<0.001)")
print_term("Model 2, total populist seat share", table2$robust$model2,
           "total_populist_shares_without_party", "negative, significant")
print_term("Model 2, party in government", table2$robust$model2, "party_in_gov",
           "negative, significant")
print_term("Model 4, seat share", table2$robust$model4, "v2paseatshare",
           "0.01 (CI -0.00 to 0.02; p<0.1)")
print_term("Model 4, party in government", table2$robust$model4, "party_in_gov",
           "negative, significant")

cat("\nModeration (Table 13, footnote 20)\n")
print_term("Personalism x continuous cultural left-right", table13$robust$model2,
           "v2paind_ord:left_right_cult", "0.17; p<0.01")
print_term("Personalism x culturally right-wing indicator", table13$robust$model1,
           "v2paind_ord:cult_right", "0.28; p<0.1")
print_term("Personalization x culturally right-wing indicator (CR2)", table13$robust$model3,
           "personalization:cult_right", "0.58; p<0.05")
print_term("Personalization x continuous cultural left-right (CR2)", table13$robust$model4,
           "personalization:left_right_cult", "not significant")

cat("\nComponents (conclusion: personal parties score significantly higher on both)\n")
# Table 2, Model 2 with each component of the populism index as outcome:
# anti-elitism (v2paanteli_ord) and people-centrism (v2papeople_ord); CR2 by party
f <- v2paanteli_ord ~ as.factor(v2paind_ord) + left_right_cult + v2pariglef_ord_centered +
  v2paseatshare + total_populist_shares_without_party + pop_government_self +
  party_in_gov + as.factor(year) + country
anti_elitism <- lm_robust(f, data = party_years, clusters = v2paid, se_type = "CR2")
f <- v2papeople_ord ~ as.factor(v2paind_ord) + left_right_cult + v2pariglef_ord_centered +
  v2paseatshare + total_populist_shares_without_party + pop_government_self +
  party_in_gov + as.factor(year) + country
people_centrism <- lm_robust(f, data = party_years, clusters = v2paid, se_type = "CR2")
print_term("Model 2 specification, v2paanteli_ord, personal party (0-4 item)", anti_elitism,
           "as.factor(v2paind_ord)4")
print_term("Model 2 specification, v2papeople_ord, personal party (0-4 item)", people_centrism,
           "as.factor(v2paind_ord)4")


## ---- Robustness (Tables 9-11) -----------------------------------------------
print_header("Robustness")
print_term("IPOD between, base model", table9$robust$model3, "bopla",
           "0.67 (CI -0.19 to 1.53), not significant")
print_term("IPOD between, with controls", table9$robust$model4, "bopla",
           "0.63 (CI -0.23 to 1.48), not significant")
print_term("IPOD within, base model", table9$robust$model5, "personalization_bopla",
           "negative, not significant")
print_term("IPOD within, with controls", table9$robust$model6, "personalization_bopla",
           "negative, not significant")
ipod_parties <- ipod_within %>%
  group_by(v2paid) %>%
  summarise(pop_varies = n_distinct(populism[!is.na(populism)]) > 1,
            name       = paste(unique(v2pashname), collapse = "/"), .groups = "drop")
cat(sprintf(paste0("IPOD within sample: %d parties; populism varies in %d (%s)  | text: ",
                   "one of the 27 parties (the FPO)\n"),
            nrow(ipod_parties), sum(ipod_parties$pop_varies),
            paste(ipod_parties$name[ipod_parties$pop_varies], collapse = ", ")))
print_term("PoPES within, base model", table10$robust$model3, "personalization_popes",
           "0.16 (CI 0.03 to 0.30; p<0.05)")
print_term("PoPES within, with controls", table10$robust$model4, "personalization_popes",
           "positive, not significant")
print_term("PoPES sample, V-Party personalization (model 5)", table10$robust$model5,
           "v2paind_ord", "p<0.1")
print_term("PoPES sample, V-Party personalization (model 6)", table10$robust$model6,
           "v2paind_ord", "p<0.1")
print_term("Lagged personalization -> populism", table11$robust$model3, "personalization_lag",
           "not significant")
print_term("Lagged populism -> personalization", table11$robust$model6, "populism_lag",
           "not significant")


## ---- Limitations paragraph --------------------------------------------------
## Within the estimation samples of Table 2, Models 3 and 4: parties whose
## personalization, populism or both vary, and parties with both personal-party
## (4) and other entries, which identify the personal-party coefficient
print_header("Limitations paragraph")
for (nm in c("model3", "model4")) {
  v <- estimation_rows(table2$lm[[nm]], personalization_sample) %>%
    group_by(v2paid) %>%
    summarise(var_pers = n_distinct(personalization) > 1,
              var_pop  = n_distinct(populism) > 1,
              id4      = any(personalization == 4) & any(personalization != 4),
              .groups  = "drop")
  cat(sprintf(paste0("%s sample: %d parties; vary in personalization %d, in populism %d, ",
                     "in both %d; personal-party level identified within %d parties  | ",
                     "text: 29 of the 199; six parties\n"),
              nm, nrow(v), sum(v$var_pers), sum(v$var_pop), sum(v$var_pers & v$var_pop),
              sum(v$id4)))
}

sink()
message("Text numbers written to ", out_file)
