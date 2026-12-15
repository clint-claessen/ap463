## =============================================================================
## helpers.R: packages, output files and functions shared by the main scripts
##
## Claessen, C. When leaders dominate: centralized personalism, centralized
## personalization and populism in parliamentary democracies. Acta Politica (2026).
## https://doi.org/10.1057/s41269-026-00463-4
##
## Sourced at the top of main_tables.R, main_figures.R and main_models.R; there is
## nothing to run here.
##
##   Packages      check that the required packages are installed; attach dplyr,
##                 ggplot2 and estimatr
##   Output files  OUTPUT_NAMES, out_path(), fig_path(), tab_path()
##   Figures       ggsave() (PDF and 300 dpi PNG), embed_fonts_pdf()
##   Data          the main variables; get_mode(), party_averages(),
##                 figure1_group(), make_personalization_sample()
##   Models        why every model is fitted twice; fit_table2_models(),
##                 robust_estimates()
##   Tables        write_paper_table()
## =============================================================================


## ---- Packages ---------------------------------------------------------------
## marginaleffects is not called directly: ggeffects uses it for Figure 3.
PKGS <- c("dplyr", "ggplot2", "estimatr", "texreg", "stargazer", "ggeffects",
          "marginaleffects", "ggpubr", "ggrepel", "jtools", "dbscan", "broom")
missing_pkgs <- PKGS[!vapply(PKGS, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop("Please install the missing packages first:\n  install.packages(c(\"",
       paste(missing_pkgs, collapse = "\", \""), "\"))")
}
suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(estimatr)
})


## ---- Output files -----------------------------------------------------------
## Every result is written to output/ under the article's numbering. The scripts
## refer to the files by short stems: tab_path("popes") is output/table10_popes.tex,
## fig_path("AMEs") is output/figure3_average_predictions.pdf.
OUT_DIR <- "output"
dir.create(OUT_DIR, showWarnings = FALSE)
OUTPUT_NAMES <- c(
  Inter_Party_Personalism              = "figure1_inter_party_personalism",
  Intra_Party_Personalization_increase = "figure2_intra_party_personalization_increase",
  AMEs                                 = "figure3_average_predictions",
  Intra_Party_Personalization_decrease = "figure4_intra_party_personalization_decrease",
  main_regression                      = "table2_main_regression",
  case_selection                       = "table3_country_selection",
  summary_statistics                   = "table4_summary_statistics",
  party_average                        = "table5_party_average",
  country_cluster                      = "table6_country_cluster",
  original_scales                      = "table7_original_scales",
  original_scales_4plus_coders         = "table8_original_scales_4plus_coders",
  poppa_ipod                           = "table9_poppa_ipod",
  popes                                = "table10_popes",
  lagged                               = "table11_lagged",
  beta_standardized                    = "table12_beta_standardized",
  moderation                           = "table13_moderation",
  text_numbers                         = "text_numbers"
)
out_path <- function(stem, ext) {
  if (!stem %in% names(OUTPUT_NAMES)) stop("Unknown output: ", stem)
  file.path(OUT_DIR, paste0(OUTPUT_NAMES[[stem]], ".", ext))
}
fig_path <- function(stem, ext = "pdf") out_path(stem, ext)
tab_path <- function(stem, ext = "tex") out_path(stem, ext)


## ---- Figures: PDF as published, plus a 300 dpi PNG --------------------------
## Every figure is written with ggsave() and then passed to embed_fonts_pdf().

# This wrapper masks ggplot2::ggsave(). After writing the PDF it restores the
# random-number state, so the PNG has the same jittered points and repelled labels
# as the PDF. The PNG uses the cairo png device, which prints the soft hyphens that
# the labels use for "V-Party" (the ragg device would drop them).
ggsave <- function(filename, plot = ggplot2::last_plot(), ...) {
  seed <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
  ggplot2::ggsave(filename, plot = plot, ...)
  if (grepl("\\.pdf$", filename)) {
    if (!is.null(seed)) assign(".Random.seed", seed, envir = globalenv())
    ggplot2::ggsave(sub("\\.pdf$", ".png", filename), plot = plot, ..., dpi = 300,
                    device = grDevices::png, type = "cairo")
  }
  invisible(filename)
}

# The published figure PDFs have their fonts embedded (Ghostscript pdfwrite,
# /prepress). embed_fonts_pdf() does the same when Ghostscript is installed and
# otherwise leaves the PDF as written by R; the content is the same either way.
# Set EMBED_FIG_FONTS <- FALSE to skip this step.
EMBED_FIG_FONTS <- TRUE
embed_fonts_pdf <- function(path) {
  if (!isTRUE(EMBED_FIG_FONTS)) return(invisible(FALSE))
  gs <- tools::find_gs_cmd()
  if (!nzchar(gs)) gs <- unname(Sys.which("rungs"))
  if (!nzchar(gs)) {
    message("[fonts] Ghostscript not found; fonts in ", basename(path), " left unembedded")
    return(invisible(FALSE))
  }
  tmp <- tempfile(fileext = ".pdf")
  status <- system2(gs, c("-q", "-dNOPAUSE", "-dBATCH", "-sDEVICE=pdfwrite",
                          "-dPDFSETTINGS=/prepress", "-dEmbedAllFonts=true",
                          "-dSubsetFonts=true", "-dCompatibilityLevel=1.5",
                          paste0("-sOutputFile=", tmp), shQuote(path)))
  if (status == 0 && file.exists(tmp) && file.size(tmp) > 0) {
    file.copy(tmp, path, overwrite = TRUE)
    message("[fonts] embedded fonts in ", basename(path))
    return(invisible(TRUE))
  }
  message("[fonts] Ghostscript failed for ", basename(path), "; file left as is")
  invisible(FALSE)
}


## ---- Data -------------------------------------------------------------------
## The main variables of data/party_years.rds (V-Party):
##   populism         populism index (Goertz index of anti-elitism and
##                    people-centrism), 0-5
##   v2paind_ord      personalization of the party, 0-4. Compared between parties it
##                    measures centralized personalism; followed within a party over
##                    time, centralized personalization.
##   v2paid           party identifier
##   year             election year
##   country          country (factor)
##   n_years_en       number of election years of the party in the data
## The six control variables:
##   left_right_cult                      cultural left-right position
##   v2pariglef_ord_centered              economic left-right position (centered)
##   v2paseatshare                        seat share
##   total_populist_shares_without_party  seat share of the other populist parties
##   pop_government_self                  populists in government
##   party_in_gov                         party in government

# Most frequent value of x, ignoring NA
get_mode <- function(x) {
  x <- na.omit(x)
  uniq_vals <- unique(x)
  uniq_vals[which.max(tabulate(match(x, uniq_vals)))]
}

# One row per party: the mean of every numeric variable over the party's election
# years, and the most frequent value of every other variable (country, party
# abbreviation, ...). Used for Figure 1, Tables 5 and 13 and the text numbers.
party_averages <- function(party_years) {
  party_years %>%
    group_by(v2paid) %>%
    summarise(across(where(is.numeric),        ~ mean(.x, na.rm = TRUE)),
              across(where(~ !is.numeric(.x)), ~ get_mode(.x)))
}

# The three groups of Figure 1, from a party's average positions: "Cultural Right"
# if its cultural left-right score is above 1, otherwise "Economic Left" if its
# economic left-right score is below -1.32, otherwise "Center" (NA if a score needed
# for the decision is missing).
figure1_group <- function(cultural, economic) {
  ifelse(cultural > 1, "Cultural Right",
         ifelse(economic < -1.32, "Economic Left", "Center"))
}

# Personalization sample: the party-years of parties with at least three entries
# (n_years_en > 2), sorted by party and year. personalization is a copy of
# v2paind_ord, named for what it measures within parties; the lags are the values
# at the party's previous entry. v2paid becomes a factor for the party fixed effects.
make_personalization_sample <- function(party_years) {
  party_years %>%
    filter(n_years_en > 2) %>%
    mutate(personalization = v2paind_ord,
           v2paid          = as.factor(v2paid)) %>%
    group_by(v2paid) %>%
    arrange(year, .by_group = TRUE) %>%
    mutate(personalization_lag = dplyr::lag(personalization),  # dplyr's lag, not stats::lag
           populism_lag        = dplyr::lag(populism)) %>%
    ungroup()
}


## ---- Models -----------------------------------------------------------------
## Every regression is fitted twice, with the same formula and data:
##   lm()         gives texreg the table skeleton (the coefficient rows) and the AIC
##                (lm_robust() objects have no AIC);
##   lm_robust()  gives the estimates, robust standard errors and p-values that the
##                tables print (texreg's override arguments, see robust_estimates()),
##                and N and R-squared.
## Both fits have the same coefficients, N and R-squared; they differ only in the
## standard errors and hence the p-values.

# Table 2. Fitted here because Figure 3 and the text numbers use the same models.
# Personalism (Models 1-2) varies between parties: all party-years, country and
# election-year fixed effects. Personalization (Models 3-4) varies within parties:
# personalization sample, party fixed effects. Both enter as categories (0 is the
# reference, 4 a personal party). CR2 standard errors clustered by party.
fit_table2_models <- function(party_years, personalization_sample) {
  # Model 1: populism on personalism; country and election-year FE; CR2 by party
  f1 <- populism ~ as.factor(v2paind_ord) + as.factor(year) + country
  # Model 2: populism on personalism + controls; country and election-year FE;
  # CR2 by party
  f2 <- populism ~ as.factor(v2paind_ord) + left_right_cult + v2pariglef_ord_centered +
    v2paseatshare + total_populist_shares_without_party + pop_government_self +
    party_in_gov + as.factor(year) + country
  # Model 3: populism on personalization; party FE; CR2 by party
  f3 <- populism ~ as.factor(personalization) + v2paid
  # Model 4: populism on personalization + controls; party FE; CR2 by party
  f4 <- populism ~ as.factor(personalization) + left_right_cult + v2pariglef_ord_centered +
    v2paseatshare + total_populist_shares_without_party + pop_government_self +
    party_in_gov + v2paid
  list(
    lm = list(
      model1 = lm(f1, data = party_years),
      model2 = lm(f2, data = party_years),
      model3 = lm(f3, data = personalization_sample),
      model4 = lm(f4, data = personalization_sample)
    ),
    robust = list(
      model1 = lm_robust(f1, data = party_years, clusters = v2paid, se_type = "CR2"),
      model2 = lm_robust(f2, data = party_years, clusters = v2paid, se_type = "CR2"),
      model3 = lm_robust(f3, data = personalization_sample, clusters = v2paid,
                         se_type = "CR2"),
      model4 = lm_robust(f4, data = personalization_sample, clusters = v2paid,
                         se_type = "CR2")
    )
  )
}

# Estimates, standard errors and p-values of a list of lm_robust() fits, one vector
# per model, for the override.coef, override.se and override.p arguments of
# write_paper_table()
robust_estimates <- function(robust_models) {
  tidied <- lapply(robust_models, broom::tidy)
  list(coef = lapply(tidied, function(t) t$estimate),
       se   = lapply(tidied, function(t) t$std.error),
       p    = lapply(tidied, function(t) t$p.value))
}


## ---- Tables: regression tables in the article's layout ----------------------
## write_paper_table() runs texreg::texreg() and rearranges its output into this
## layout:
##   \begin{table}[!h]
##   \begin{center}
##     \caption{...}
##     \label{...}
##     \vspace{...}
##     \resizebox{...\textwidth}{!}{%
##       \begin{tabular}{l c c ... }
##         \\[-1.8ex]
##         \toprule
##         \\[-1.8ex]
##         & \multicolumn{N}{c}{\textit{Dependent Variable: ...}} \\
##         \cline{2-N+1}
##         \\[-1.8ex]
##         & <optional extra header row> \\     e.g. "osp & osp & orig. & ..."
##         & Model 1 & Model 2 & ... \\
##         \midrule \\[-1.8ex]
##         ...coefficient rows...
##         \midrule
##         ...goodness-of-fit rows...
##         \bottomrule
##         \multicolumn{N+1}{l}{\scriptsize{...note line 1...}}\\
##       \end{tabular}%
##     }
##   \end{center}
##   \end{table}

# Arguments:
#   models             list of fitted models (texreg builds the table from them)
#   out_file           path of the .tex file to write
#   caption, label     table caption and label (without \caption{} / \label{})
#   custom.model.names one name per model (texreg argument)
#   custom.coef.map    named list, model term = row label; rows appear in this order,
#                      and terms with the same label share a row (texreg argument)
#   custom.gof.rows    named list of goodness-of-fit rows (texreg argument)
#   override.coef, override.se, override.p
#                      lists of coefficient, standard-error and p-value vectors that
#                      replace those of `models` (see robust_estimates())
#   dv_header_text     text after "Dependent Variable: "; "" gives a bare
#                      "Dependent Variable:" header
#   extra_header_row   optional row above the model names, one entry per model
#   resize_width       width passed to \resizebox{...}{!}
#   vspace             passed to \vspace{...}
#   float_pos          float placement (Table 2 uses "!hp")
#   one_decimal_rows   goodness-of-fit rows printed with one decimal (texreg prints
#                      two; the values are rounded to one decimal beforehand)
#   note_lines         one \multicolumn{N+1}{l}{\scriptsize{...}}\\ row per element
#   ...                further arguments for texreg::texreg()
write_paper_table <- function(
  models,
  out_file,
  caption,
  label,
  custom.model.names,
  custom.coef.map,
  custom.gof.rows    = NULL,
  override.coef      = NULL,
  override.se        = NULL,
  override.p         = NULL,
  dv_header_text     = "Populism (Goertz Index)",
  extra_header_row   = NULL,
  resize_width       = "0.74\\textwidth",
  vspace             = "-.1cm",
  float_pos          = "!h",
  one_decimal_rows   = "AIC",
  note_lines,
  ...
) {
  stopifnot(is.list(models), length(models) >= 1)
  n_models <- length(models)
  n_cols   <- n_models + 1L

  if (!is.null(extra_header_row)) {
    stopifnot(length(extra_header_row) == n_models)
  }

  ## ---- 1) Write texreg's output to a temporary file -------------------------
  tmp <- tempfile(fileext = ".tex")
  on.exit(unlink(tmp), add = TRUE)

  texreg_args <- list(
    l                  = models,
    file               = tmp,
    booktabs           = TRUE,
    caption            = caption,
    label              = label,
    caption.above      = TRUE,
    custom.model.names = custom.model.names,
    custom.coef.map    = custom.coef.map,
    custom.gof.rows    = custom.gof.rows,
    custom.note        = paste(note_lines, collapse = " "),
    stars              = c(0.001, 0.01, 0.05, 0.1),
    symbol             = "+",
    # No default goodness-of-fit rows: only the rows in custom.gof.rows appear.
    include.rsquared   = FALSE,
    include.adjrs      = FALSE,
    include.nobs       = FALSE,
    include.rmse       = FALSE,
    include.aic        = FALSE,
    include.bic        = FALSE,
    include.deviance   = FALSE,
    include.loglik     = FALSE
  )
  if (!is.null(override.coef)) texreg_args$override.coef   <- override.coef
  if (!is.null(override.se))   texreg_args$override.se     <- override.se
  if (!is.null(override.p))    texreg_args$override.pvalues <- override.p
  extra <- list(...)
  for (nm in names(extra)) texreg_args[[nm]] <- extra[[nm]]

  do.call(texreg::texreg, texreg_args)

  raw <- readLines(tmp)

  ## ---- 2) Take the tabular body apart ---------------------------------------
  tab_start <- grep("^\\s*\\\\begin\\{tabular\\}", raw)
  tab_end   <- grep("^\\s*\\\\end\\{tabular\\}",   raw)
  if (length(tab_start) != 1L || length(tab_end) != 1L) {
    stop("[write_paper_table] expected one \\begin{tabular} / \\end{tabular} ",
         "pair, got start=", length(tab_start), " end=", length(tab_end))
  }

  tabular_inner  <- raw[(tab_start + 1L):(tab_end - 1L)]

  # Column specification: l + one centred column per model
  tabular_open <- paste0(
    "\\begin{tabular}{l ",
    paste(rep("c", n_models), collapse = " "),
    "}"
  )

  # Positions of the booktabs rules inside the tabular
  top_idx  <- grep("^\\s*\\\\toprule",   tabular_inner)[1L]
  mid_idxs <- grep("^\\s*\\\\midrule\\s*$", tabular_inner)
  bot_idx  <- grep("^\\s*\\\\bottomrule", tabular_inner)[1L]
  if (any(is.na(c(top_idx, bot_idx))) || length(mid_idxs) < 1L) {
    stop("[write_paper_table] could not locate booktabs rules in texreg output")
  }

  first_midrule <- mid_idxs[mid_idxs > top_idx][1L]
  if (is.na(first_midrule)) stop("[write_paper_table] no \\midrule after \\toprule")

  model_names_rows <- tabular_inner[(top_idx + 1L):(first_midrule - 1L)]
  coef_rows        <- tabular_inner[(first_midrule + 1L):(bot_idx - 1L)]

  # Coefficient rows and goodness-of-fit rows are separated by the last \midrule.
  last_midrule_in_coefs <- which(grepl("^\\s*\\\\midrule\\s*$", coef_rows))
  if (length(last_midrule_in_coefs) >= 1L) {
    split_at  <- tail(last_midrule_in_coefs, 1L)
    coef_part <- coef_rows[seq_len(split_at - 1L)]
    gof_part  <- coef_rows[(split_at + 1L):length(coef_rows)]
  } else {
    coef_part <- coef_rows
    gof_part  <- character(0)
  }

  # Rows such as AIC: one decimal (texreg prints two; values were rounded to one)
  for (r in one_decimal_rows) {
    i <- grep(paste0("^\\s*", r, "\\s*&"), gof_part)
    gof_part[i] <- gsub("\\$(-?[0-9]+\\.[0-9])0\\$", "$\\1$", gof_part[i])
  }

  ## ---- 3) Header: dependent variable, \cline, optional extra row ------------
  if (nzchar(dv_header_text)) {
    dv_full <- sprintf("\\textit{Dependent Variable: %s}", dv_header_text)
  } else {
    dv_full <- "\\textit{Dependent Variable:}"
  }
  header_block <- c(
    "      \\\\[-1.8ex]",
    "      \\toprule",
    "      \\\\[-1.8ex]",
    sprintf("      & \\multicolumn{%d}{c}{%s} \\\\", n_models, dv_full),
    sprintf("      \\cline{2-%d}", n_cols),
    "      \\\\[-1.8ex]"
  )
  if (!is.null(extra_header_row)) {
    header_block <- c(
      header_block,
      sprintf("      & %s \\\\", paste(extra_header_row, collapse = " & "))
    )
  }
  model_names_clean <- sub("^\\s*", " ", model_names_rows)
  header_block <- c(header_block, model_names_clean, "      \\midrule \\\\[-1.8ex]")

  ## ---- 4) Body: coefficients, \midrule, goodness of fit, \bottomrule --------
  body_block <- c(coef_part)
  if (length(gof_part) > 0L) {
    body_block <- c(body_block, "      \\midrule", gof_part)
  }
  body_block <- c(body_block, "      \\bottomrule")

  ## ---- 5) Notes: one \multicolumn row per note line -------------------------
  note_block <- vapply(
    note_lines,
    function(s) sprintf("\\multicolumn{%d}{l}{\\scriptsize{%s}}\\\\", n_cols, s),
    character(1)
  )

  ## ---- 6) Assemble and write ------------------------------------------------
  out <- c(
    sprintf("\\begin{table}[%s]", float_pos),
    "\\begin{center}",
    sprintf("  \\caption{%s}", caption),
    sprintf("  \\label{%s}",  label),
    sprintf("  \\vspace{%s}", vspace),
    sprintf("  \\resizebox{%s}{!}{%%", resize_width),
    paste0("    ", tabular_open),
    header_block,
    body_block,
    unname(note_block),
    "    \\end{tabular}%",
    "}",
    "\\end{center}",
    "\\end{table}"
  )

  writeLines(out, out_file)
  invisible(out_file)
}
