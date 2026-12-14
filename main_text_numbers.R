## -----------------------------------------------------------------------------
## main_text_numbers.R: numbers quoted in the text (written to output/text_numbers.txt)
##
## Claessen, C. When leaders dominate: centralized personalism, centralized
## personalization and populism in parliamentary democracies. Acta Politica (2026).
## https://doi.org/10.1057/s41269-026-00463-4
##
##   Every number in the text that is not read off a table or figure (correlations,
##   confidence intervals, predictions, sample counts), printed next to the value as
##   printed in the article ("text:").
##
## source("main_text_numbers.R")  # runs main_figures.R and main_models.R first
## Run from the repository root. Output is written to output/.
## -----------------------------------------------------------------------------

source("main_figures.R")
source("main_models.R")

out_file <- tab_path("text_numbers", "txt")

## Values as printed in the manuscript (for side-by-side checking)
TXT <- list(
  m2_p1 = "0.24 (CI -0.01 to 0.49; p<0.1)", m2_p3 = "1.19 (CI 0.68 to 1.70; p<0.001)",
  m2_p4 = "2.07 (CI 1.43 to 2.71; p<0.001)", pred0 = "0.33 (CI 0.13 to 0.53)",
  pred4 = "2.40 (CI 1.85 to 2.95)", m2_seat = "-0.02 (CI -0.03 to -0.01; p<0.001)",
  mod_cont = "0.17; p<0.01", mod_ind = "0.28; p<0.1",
  ipod1 = "0.67 (CI -0.19 to 1.53), not significant", ipod2 = "0.63 (CI -0.23 to 1.48), not significant"
)
sink(out_file, split = TRUE)

hdr  <- function(x) cat("\n==== ", x, " ====\n", sep = "")
fmt  <- function(x, d = 2) formatC(x, format = "f", digits = d)
line <- function(label, est, lo = NA, hi = NA, p = NA, text = "") {
  s <- sprintf("%-58s %s", label, fmt(est, 3))
  if (!is.na(lo)) s <- paste0(s, sprintf("  CI %s to %s", fmt(lo), fmt(hi)))
  if (!is.na(p))  s <- paste0(s, sprintf("  p = %.4f", p))
  if (nzchar(text)) s <- paste0(s, "   | text: ", text)
  cat(s, "\n")
}
cr2_row <- function(m, term) { t <- broom::tidy(m); t[t$term == term, ] }

## ---------------------------------------------------------------------------
hdr("Sample")
cat(sprintf("Party-years %d, parties %d, countries %d, years %d-%d  | text: 398 parties, 30 parliamentary democracies, 1975-2019\n",
            nrow(v_dem_country), dplyr::n_distinct(v_dem_country$v2paid),
            dplyr::n_distinct(v_dem_country$country_text_id), min(v_dem_country$year), max(v_dem_country$year)))
n_parties <- function(m, data) {
  data <- as.data.frame(data); used <- seq_len(nrow(data))
  if (!is.null(m$na.action)) used <- used[-as.integer(m$na.action)]
  dplyr::n_distinct(data$v2paid[used])
}
cat(sprintf("Parties in model 1 / model 2 / models 3-4: %d / %d / %d / %d  | text: 367 (361 with all controls); 199\n",
            n_parties(model1, v_dem_country), n_parties(model2, v_dem_country),
            n_parties(model3, v_dem_country_personalization_lagged), n_parties(model4, v_dem_country_personalization_lagged)))
cat(sprintf("Party clusters in models 1 / 2: %d / %d\n", n_parties(model1, v_dem_country), n_parties(model2, v_dem_country)))

## ---------------------------------------------------------------------------
hdr("Descriptive results (Figure 1, Figures 2 and A1)")
pav <- v_dem_country %>%
  dplyr::group_by(v2paid) %>%
  dplyr::summarise(v2paind_ord = mean(v2paind_ord, na.rm = TRUE), populism = mean(populism, na.rm = TRUE),
                   left_right_cult = mean(left_right_cult, na.rm = TRUE),
                   v2pariglef_ord_centered = mean(v2pariglef_ord_centered, na.rm = TRUE), .groups = "drop")
pav$left_right <- ifelse(pav$left_right_cult > 1, "Cultural Right",
                         ifelse(pav$v2pariglef_ord_centered < -1.32, "Economic Left", "Center"))
fig1 <- pav[!is.na(pav$left_right) & !is.na(pav$v2paind_ord) & !is.na(pav$populism), ]
ct <- cor.test(fig1$v2paind_ord, fig1$populism)
line(sprintf("Party-average r(personalism, populism), n = %d", nrow(fig1)), ct$estimate, ct$conf.int[1], ct$conf.int[2], ct$p.value,
     "0.33 (n = 364 parties; CI 0.24 to 0.42; p<0.001)")
for (g in c("Economic Left", "Center", "Cultural Right")) {
  s <- fig1[fig1$left_right == g, ]
  c2 <- cor.test(s$v2paind_ord, s$populism)
  line(sprintf("  Figure 1 facet %s (n = %d)", g, nrow(s)), c2$estimate, c2$conf.int[1], c2$conf.int[2], c2$p.value,
       if (g == "Cultural Right") "0.45 (CI 0.22 to 0.63; p<0.001)" else "")
}
cat(sprintf("  Personal parties (average personalism = 4) on the economic left: %d\n",
            sum(fig1$left_right == "Economic Left" & fig1$v2paind_ord == 4)))

traj <- v_dem_country %>% dplyr::filter(!is.na(v2paind_ord) & !is.na(populism)) %>%
  dplyr::group_by(v2paid) %>% dplyr::filter(dplyr::n() >= 2) %>% dplyr::arrange(year, .by_group = TRUE)
fl <- traj %>% dplyr::slice(c(1, dplyr::n())) %>%
  dplyr::summarise(dx = diff(v2paind_ord), dy = diff(populism), .groups = "drop")
cat(sprintf("Parties with >= 2 entries: %d; vary in both between first and last entry: %d (increase %d, decrease %d)  | text: 244; 19\n",
            dplyr::n_distinct(traj$v2paid), sum(fl$dx != 0 & fl$dy != 0),
            sum(fl$dx != 0 & fl$dy > 0), sum(fl$dx != 0 & fl$dy < 0)))

## Within-party correlations (party-demeaned party-years, Figure 2 grouping by the
## last entry). CI from Fisher's z with N - G - 2 df (G absorbed party means).
for (g in c("Economic Left", "Center", "Cultural Right")) {
  s <- corr_data[corr_data$left_right == g, ]
  r <- stats::cor(s$v2paind_ord_within, s$populism_within)
  N <- nrow(s); G <- dplyr::n_distinct(s$v2paid); dfa <- N - G - 2
  z <- atanh(r); se <- 1 / sqrt(dfa)
  p <- 2 * stats::pt(-abs(r * sqrt(dfa) / sqrt(1 - r^2)), dfa)
  line(sprintf("Within-party r, %s (N = %d, parties = %d)", g, N, G), r, tanh(z - 1.96 * se), tanh(z + 1.96 * se), p,
       switch(g, "Economic Left" = "0.27", "Center" = "0.10", "Cultural Right" = "0.52 (CI 0.40 to 0.61; p<0.001)"))
}
cat(sprintf("Figure A1 facet r (displayed parties): %s  | text: r = 0.58 to 0.67\n",
            paste(sprintf("%s %.2f", corr_df_decreased$left_right, corr_df_decreased$r_subset), collapse = ", ")))
pp <- v_dem_country[!is.na(v_dem_country$v2paind_ord) & v_dem_country$v2paind_ord == 4 & !is.na(v_dem_country$populism), ]
pp$group <- pav$left_right[match(pp$v2paid, pav$v2paid)]
cat("Personal-party observations by Figure 1 group and populism > 0 (claim: no culturally right-wing personal party without populism):\n")
print(table(group = pp$group, populist = pp$populism > 0, useNA = "ifany"))

## ---------------------------------------------------------------------------
hdr("Empirical analysis (Table 2; CR2 clustered by party)")
r <- cr2_row(model2_robust, "as.factor(v2paind_ord)3")
line("Model 2, personalism 3 vs 0", r$estimate, r$conf.low, r$conf.high, r$p.value, TXT$m2_p3)
r <- cr2_row(model2_robust, "as.factor(v2paind_ord)1")
line("Model 2, personalism 1 vs 0", r$estimate, r$conf.low, r$conf.high, r$p.value, TXT$m2_p1)
r <- cr2_row(model2_robust, "as.factor(v2paind_ord)4")
line("Model 2, personal party vs 0", r$estimate, r$conf.low, r$conf.high, r$p.value, TXT$m2_p4)
r <- cr2_row(model4_robust, "as.factor(personalization)2")
line("Model 4, personalization 2 vs 0", r$estimate, r$conf.low, r$conf.high, r$p.value, "0.32 (CI -0.02 to 0.66; p<0.1)")
r <- cr2_row(model4_robust, "as.factor(personalization)4")
line("Model 4, personal party vs 0", r$estimate, r$conf.low, r$conf.high, r$p.value, "1.34 (CI 0.23 to 2.45; p<0.05)")

cat("\nAverage adjusted predictions (Figure 3)\n")
pr <- as.data.frame(dat_personalism)
line("Model 2, personalism 0 (CR2 by party)", pr$predicted[pr$x == 0], pr$conf.low[pr$x == 0], pr$conf.high[pr$x == 0], NA, TXT$pred0)
line("Model 2, personal party (CR2 by party)", pr$predicted[pr$x == 4], pr$conf.low[pr$x == 4], pr$conf.high[pr$x == 4], NA, TXT$pred4)
dz <- as.data.frame(dat_personalization)
line("Model 4, personal party (CR2)", dz$predicted[dz$x == 4], dz$conf.low[dz$x == 4], dz$conf.high[dz$x == 4], NA, "1.80 (CI 0.95 to 2.65)")
line("Model 4, personal party minus level 0", dz$predicted[dz$x == 4] - dz$predicted[dz$x == 0], NA, NA, NA, "1.34")

cat("\nWithin-party models with time effects (footnote)\n")
ctrl <- "left_right_cult + v2pariglef_ord_centered + v2paseatshare + total_populist_shares_without_party + pop_government_self + party_in_gov"
tdat <- v_dem_country_personalization_lagged
tdat$decade <- factor(floor(tdat$year / 10) * 10)
for (spec in c("as.factor(year)", "decade")) {
  m3t <- lm_robust(as.formula(paste("populism ~ as.factor(personalization) +", spec, "+ v2paid")),
                   data = tdat, clusters = v2paid, se_type = "CR2")
  m4t <- lm_robust(as.formula(paste("populism ~ as.factor(personalization) +", ctrl, "+", spec, "+ v2paid")),
                   data = tdat, clusters = v2paid, se_type = "CR2")
  for (k in 2:4) {
    r <- cr2_row(m4t, paste0("as.factor(personalization)", k))
    line(sprintf("Model 4 + %s FE, personalization %d", if (spec == "decade") "decade" else "election-year", k),
         r$estimate, r$conf.low, r$conf.high, r$p.value,
         if (spec == "decade") "same as with year FE" else switch(as.character(k), "2" = "", "3" = "0.84, p<0.01", "4" = "1.26, p<0.05"))
  }
  r <- cr2_row(m3t, "as.factor(personalization)4")
  line(sprintf("Model 3 + %s FE, personal party", if (spec == "decade") "decade" else "election-year"), r$estimate, r$conf.low, r$conf.high, r$p.value)
  if (spec == "decade") {
    r <- cr2_row(m4t, "v2paseatshare")
    line("Model 4 + decade FE, seat share", r$estimate, r$conf.low, r$conf.high, r$p.value, "significant at the 5 percent level")
  }
}

cat("\nControl variables\n")
r <- cr2_row(model2_robust, "v2paseatshare")
line("Model 2, seat share", r$estimate, r$conf.low, r$conf.high, r$p.value, TXT$m2_seat)
r <- cr2_row(model2_robust, "total_populist_shares_without_party")
line("Model 2, total populist seat share", r$estimate, r$conf.low, r$conf.high, r$p.value, "negative, significant")
r <- cr2_row(model2_robust, "party_in_gov")
line("Model 2, party in government", r$estimate, r$conf.low, r$conf.high, r$p.value, "negative, significant")
r <- cr2_row(model4_robust, "v2paseatshare")
line("Model 4, seat share", r$estimate, r$conf.low, r$conf.high, r$p.value, "0.01 (CI -0.00 to 0.02; p<0.1)")
r <- cr2_row(model4_robust, "party_in_gov")
line("Model 4, party in government", r$estimate, r$conf.low, r$conf.high, r$p.value, "negative, significant")

cat("\nModeration (Table A11, footnote)\n")
r <- cr2_row(mod_m2_robust, "v2paind_ord:left_right_cult")
line("Personalism x continuous cultural left-right", r$estimate, r$conf.low, r$conf.high, r$p.value, TXT$mod_cont)
r <- cr2_row(mod_m1_robust, "v2paind_ord:cult_right")
line("Personalism x culturally right-wing indicator", r$estimate, r$conf.low, r$conf.high, r$p.value, TXT$mod_ind)
r <- cr2_row(mod_m3_robust, "personalization:cult_right")
line("Personalization x culturally right-wing indicator (CR2)", r$estimate, r$conf.low, r$conf.high, r$p.value, "0.58; p<0.05")
r <- cr2_row(mod_m4_robust, "personalization:left_right_cult")
line("Personalization x continuous cultural left-right (CR2)", r$estimate, r$conf.low, r$conf.high, r$p.value, "not significant")

cat("\nComponents (conclusion: personal parties score significantly higher on both)\n")
for (dv in c("v2paanteli_ord", "v2papeople_ord")) {
  mc <- lm_robust(as.formula(paste(dv, "~ as.factor(v2paind_ord) +", ctrl, "+ as.factor(year) + country")),
                  data = v_dem_country, clusters = v2paid, se_type = "CR2")
  r <- cr2_row(mc, "as.factor(v2paind_ord)4")
  line(paste0("Model 2 specification, ", dv, ", personal party (0-4 item)"), r$estimate, r$conf.low, r$conf.high, r$p.value)
}

## ---------------------------------------------------------------------------
hdr("Robustness")
r <- cr2_row(schugig_1.1_robust, "bopla")
line("IPOD between, base model", r$estimate, r$conf.low, r$conf.high, r$p.value, TXT$ipod1)
r <- cr2_row(schugig_1.1_ism_robust, "bopla")
line("IPOD between, with controls", r$estimate, r$conf.low, r$conf.high, r$p.value, TXT$ipod2)
r <- cr2_row(schugig_model1.1_ion1, "personalization_bopla")
line("IPOD within, base model", r$estimate, r$conf.low, r$conf.high, r$p.value, "negative, not significant")
r <- cr2_row(schugig_model1.1_ion2, "personalization_bopla")
line("IPOD within, with controls", r$estimate, r$conf.low, r$conf.high, r$p.value, "negative, not significant")
iv <- v_dem_country_ipod3 %>% dplyr::group_by(v2paid) %>%
  dplyr::summarise(pop_varies = dplyr::n_distinct(populism[!is.na(populism)]) > 1,
                   name = paste(unique(v2pashname), collapse = "/"), .groups = "drop")
cat(sprintf("IPOD within sample: %d parties; populism varies in %d (%s)  | text: one of the 27 parties (the FPO)\n",
            nrow(iv), sum(iv$pop_varies), paste(iv$name[iv$pop_varies], collapse = ", ")))
r <- cr2_row(popes_model1_robust, "personalization_popes")
line("PoPES within, base model", r$estimate, r$conf.low, r$conf.high, r$p.value, "0.16 (CI 0.03 to 0.30; p<0.05)")
r <- cr2_row(popes_model2_robust, "personalization_popes")
line("PoPES within, with controls", r$estimate, r$conf.low, r$conf.high, r$p.value, "positive, not significant")
r <- cr2_row(popes_model3_robust, "v2paind_ord")
line("PoPES sample, V-Party personalization (model 5)", r$estimate, r$conf.low, r$conf.high, r$p.value, "p<0.1")
r <- cr2_row(popes_model4_robust, "v2paind_ord")
line("PoPES sample, V-Party personalization (model 6)", r$estimate, r$conf.low, r$conf.high, r$p.value, "p<0.1")
r <- cr2_row(lag_pop3, "personalization_lag")
line("Lagged personalization -> populism", r$estimate, r$conf.low, r$conf.high, r$p.value, "not significant")
r <- cr2_row(lag_pers3, "populism_lag")
line("Lagged populism -> personalization", r$estimate, r$conf.low, r$conf.high, r$p.value, "not significant")

## ---------------------------------------------------------------------------
hdr("Limitations paragraph")
for (nm in c("model3", "model4")) {
  m <- get(nm)
  d <- as.data.frame(v_dem_country_personalization_lagged)
  used <- seq_len(nrow(d)); if (!is.null(m$na.action)) used <- used[-as.integer(m$na.action)]
  u <- d[used, ]
  v <- u %>% dplyr::group_by(v2paid) %>%
    dplyr::summarise(var_pers = dplyr::n_distinct(personalization) > 1,
                     var_pop  = dplyr::n_distinct(populism) > 1,
                     id4      = any(personalization == 4) & any(personalization != 4), .groups = "drop")
  cat(sprintf("%s sample: %d parties; vary in personalization %d, in populism %d, in both %d; personal-party level identified within %d parties  | text: 29 of the 199; six parties\n",
              nm, nrow(v), sum(v$var_pers), sum(v$var_pop), sum(v$var_pers & v$var_pop), sum(v$id4)))
}

sink()
message("[14_text_numbers] Wrote ", out_file)
