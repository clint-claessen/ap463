## -----------------------------------------------------------------------------
## helpers.R: packages, output paths and helper functions for the main scripts
##
## Sourced at the top of main_tables.R, main_figures.R, main_models.R and
## main_text_numbers.R. Run everything from the repository root.
## -----------------------------------------------------------------------------

## ---- Packages ------------------------------------------------------------------
PKGS <- c("dplyr", "ggplot2", "estimatr", "texreg", "stargazer", "ggeffects",
          "marginaleffects", "ggpubr", "ggrepel", "jtools", "dbscan", "broom", "purrr")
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

## ---- Output files --------------------------------------------------------------
## All results are written to output/ under the article's numbering. The analysis
## code refers to them by short stems (fig_path("AMEs"), tab_path("popes"), ...).
## Code comments use the accepted manuscript's appendix numbering: Tables A1-A11
## are Tables 3-13 of the published article, and Figure A1 is Figure 4.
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

## ---- Figures: PDF as published, plus a 300 dpi PNG -------------------------------
## This wrapper masks ggplot2::ggsave(). After writing the PDF it resets the random
## number state, so the jittered points and repelled labels of the PNG are the same
## as in the PDF. The PNG uses the cairo png device, which prints the soft hyphens
## that the labels use for "V-Party" (the ragg device would drop them).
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

## The published figure PDFs have their fonts embedded (Ghostscript pdfwrite,
## /prepress). embed_fonts_pdf() does the same when Ghostscript is installed and
## otherwise leaves the PDF as written by R. The content is the same either way.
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
  status <- system2(gs, c("-q", "-dNOPAUSE", "-dBATCH", "-sDEVICE=pdfwrite", "-dPDFSETTINGS=/prepress",
                          "-dEmbedAllFonts=true", "-dSubsetFonts=true", "-dCompatibilityLevel=1.5",
                          paste0("-sOutputFile=", tmp), shQuote(path)))
  if (status == 0 && file.exists(tmp) && file.size(tmp) > 0) {
    file.copy(tmp, path, overwrite = TRUE)
    message("[fonts] embedded fonts in ", basename(path))
    return(invisible(TRUE))
  }
  message("[fonts] Ghostscript failed for ", basename(path), "; file left as is")
  invisible(FALSE)
}


## -----------------------------------------------------------------------------
## _helpers.R  --  Shared utilities for the clean pipeline
##
## Used by main_models.R.
##   write_paper_table()   texreg output in the paper's exact regression-table format
##   orient_pc1()          give a first principal component a substantive sign
##
## Table layout written by write_paper_table():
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
##         & <optional extra header row> \\     -- e.g. "osp & osp & orig. & ..."
##         & Model 1 & Model 2 & ... \\
##         \midrule \\[-1.8ex]
##         ...coef rows...
##         \midrule
##         ...gof rows...
##         \bottomrule
##         \multicolumn{N+1}{l}{\scriptsize{...note line 1...}}\\
##       \end{tabular}%
##     }
##   \end{center}
##   \end{table}
## -----------------------------------------------------------------------------

#' Write a regression table in the paper's exact format.
#'
#' @param models             list of fitted models (passed to texreg)
#' @param out_file           absolute path for the output .tex
#' @param caption            table caption (string, no `\caption{}` wrapper)
#' @param label              table label (string, no `\label{}` wrapper)
#' @param custom.model.names character vector, one per model (texreg arg)
#' @param custom.coef.map    named list (texreg arg) - keys are raw coef names,
#'                           values are the display labels
#' @param custom.gof.rows    named list (texreg arg) of additional GOF rows
#' @param override.coef      optional list of coefficient vectors (texreg arg)
#' @param override.se        optional list of SE vectors (texreg arg)
#' @param override.p         optional list of p-value vectors (texreg arg)
#' @param dv_header_text     text after "Dependent Variable: ". Pass "" to get
#'                           a bare "Dependent Variable:" header.
#' @param extra_header_row   optional character vector, length = length(models).
#'                           Becomes an extra row above the Model-names row, e.g.
#'                           c("osp", "osp", "orig.", "osp", "osp", "orig.").
#' @param resize_width       string passed to \resizebox{...}{!}, default 0.74\textwidth.
#' @param vspace             string passed to \vspace{...}, default -.1cm.
#' @param float_pos          float placement, default "!h" (Table 2 uses "!hp").
#' @param one_decimal_rows   GOF rows printed with one decimal (texreg prints two;
#'                           the values are rounded to one decimal beforehand).
#' @param note_lines         character vector; each element becomes one
#'                           `\multicolumn{N+1}{l}{\scriptsize{...}}\\` row.
#' @param ...                further args forwarded to texreg::texreg().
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

  ## ---- 1) Capture texreg's raw output to a temp file -----------------------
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
    # Suppress texreg's default GOF rows so only the rows in custom.gof.rows appear.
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

  ## ---- 2) Carve out the tabular body --------------------------------------
  tab_start <- grep("^\\s*\\\\begin\\{tabular\\}", raw)
  tab_end   <- grep("^\\s*\\\\end\\{tabular\\}",   raw)
  if (length(tab_start) != 1L || length(tab_end) != 1L) {
    stop("[write_paper_table] expected one \\begin{tabular} / \\end{tabular} ",
         "pair, got start=", length(tab_start), " end=", length(tab_end))
  }

  tabular_inner  <- raw[(tab_start + 1L):(tab_end - 1L)]

  # Force the column spec we want: l + n_models centred columns
  tabular_open <- paste0(
    "\\begin{tabular}{l ",
    paste(rep("c", n_models), collapse = " "),
    "}"
  )

  # Index of the structural rules inside the tabular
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

  # Split coef_rows into coefficients vs gof rows at the \midrule above \bottomrule.
  last_midrule_in_coefs <- which(grepl("^\\s*\\\\midrule\\s*$", coef_rows))
  if (length(last_midrule_in_coefs) >= 1L) {
    split_at  <- tail(last_midrule_in_coefs, 1L)
    coef_part <- coef_rows[seq_len(split_at - 1L)]
    gof_part  <- coef_rows[(split_at + 1L):length(coef_rows)]
  } else {
    coef_part <- coef_rows
    gof_part  <- character(0)
  }

  # GOF rows such as AIC: one decimal (texreg prints two; values were rounded to one)
  for (r in one_decimal_rows) {
    i <- grep(paste0("^\\s*", r, "\\s*&"), gof_part)
    gof_part[i] <- gsub("\\$(-?[0-9]+\\.[0-9])0\\$", "$\\1$", gof_part[i])
  }

  ## ---- 3) Build the header (DV multicolumn + cline + optional row) --------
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

  ## ---- 4) Body: coefficients + \midrule + gof + \bottomrule ---------------
  body_block <- c(coef_part)
  if (length(gof_part) > 0L) {
    body_block <- c(body_block, "      \\midrule", gof_part)
  }
  body_block <- c(body_block, "      \\bottomrule")

  ## ---- 5) Note: one \multicolumn{N+1}{l}{\scriptsize{...}}\\ per line -----
  note_block <- vapply(
    note_lines,
    function(s) sprintf("\\multicolumn{%d}{l}{\\scriptsize{%s}}\\\\", n_cols, s),
    character(1)
  )

  ## ---- 6) Assemble ---------------------------------------------------------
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

## The sign of a first principal component is arbitrary; orient it so that it
## correlates positively with a reference variable (here: the GRM cultural
## left-right scale, higher = more right-wing).
orient_pc1 <- function(scores, reference) {
  s <- sign(stats::cor(scores, reference, use = "complete.obs"))
  if (is.na(s) || s == 0) s <- 1
  s * scores
}
