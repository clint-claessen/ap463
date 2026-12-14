## -----------------------------------------------------------------------------
## main_figures.R: Figures 1-4 (written to output/ as PDF and 300 dpi PNG)
##
## Claessen, C. When leaders dominate: centralized personalism, centralized
## personalization and populism in parliamentary democracies. Acta Politica (2026).
## https://doi.org/10.1057/s41269-026-00463-4
##
##   Figure 1  Centralized personalism and populist rhetoric (party averages)
##   Figure 2  Parties whose personalization increased (within-party change)
##   Figure 3  Average adjusted predictions of populism (Table 2, models 2 and 4)
##   Figure 4  Parties whose personalization decreased (Appendix A)
##
## source("main_figures.R")
## Run from the repository root. Output is written to output/.
## -----------------------------------------------------------------------------

source("helpers.R")

## Party-year data: 1,790 party-years of 398 parties in 30 parliamentary democracies, 1975-2019
v_dem_country <- readRDS("data/party_years.rds")


## =============================================================================
## Figure 1: Centralized personalism and populist rhetoric
## =============================================================================

get_mode <- function(x) {
  x <- na.omit(x)
  uniq_vals <- unique(x)
  uniq_vals[which.max(tabulate(match(x, uniq_vals)))]
}

v_dem_country$e_regiongeo <- as.factor(v_dem_country$e_regiongeo)
v_dem_country_party <- v_dem_country %>%
  dplyr::group_by(v2paid) %>%
  dplyr::summarise(
    across(where(is.numeric),         ~ mean(.x, na.rm = TRUE)),
    across(where(~ !is.numeric(.x)),  ~ get_mode(.x))
  )

# 0-1 rescaled left-right components ------------------------------------------
v_dem_country_party$v2pariglef_0_1 <- (v_dem_country_party$v2pariglef_ord_centered -
                                         min(v_dem_country_party$v2pariglef_ord_centered, na.rm = TRUE)) /
  (max(v_dem_country_party$v2pariglef_ord_centered, na.rm = TRUE) -
     min(v_dem_country_party$v2pariglef_ord_centered, na.rm = TRUE))

v_dem_country_party$left_right_cult_0_1 <- (v_dem_country_party$left_right_cult -
                                              min(v_dem_country_party$left_right_cult, na.rm = TRUE)) /
  (max(v_dem_country_party$left_right_cult, na.rm = TRUE) -
     min(v_dem_country_party$left_right_cult, na.rm = TRUE))

# Three-facet left-right binary -----------------------------------------------
v_dem_country_party$left_right <- ifelse(
  v_dem_country_party$left_right_cult > 1, 'Cultural Right',
  ifelse(v_dem_country_party$v2pariglef_ord_centered < -1.32, 'Economic Left', 'Center')
)

# Continuous left-right for fill colour ---------------------------------------
v_dem_country_party$left_right_general <- (v_dem_country_party$left_right_cult +
                                             v_dem_country_party$v2pariglef_ord_centered) / 2
v_dem_country_party$left_right_general <- ifelse(
  abs(v_dem_country_party$left_right_cult_0_1) > abs(v_dem_country_party$v2pariglef_0_1) &
    v_dem_country_party$left_right_cult > 1,
  v_dem_country_party$left_right_cult,
  ifelse(v_dem_country_party$v2pariglef_ord_centered < -1.32,
         scale(v_dem_country_party$v2pariglef_ord_centered, scale = TRUE),
         (v_dem_country_party$left_right_cult + scale(v_dem_country_party$v2pariglef_ord_centered, scale = TRUE)) / 2)
)

v_dem_country_party2 <- subset(v_dem_country_party, !is.na(v_dem_country_party$left_right))
v_dem_country_party2$party_name <- paste0(
  v_dem_country_party2$country_text_id, "_", v_dem_country_party2$v2pashname
)
v_dem_country_party2$left_right <- factor(
  v_dem_country_party2$left_right,
  levels = c("Economic Left", "Center", "Cultural Right")
)

# Predicted-CI ribbons per facet ----------------------------------------------
ci_data <- v_dem_country_party2 %>%
  dplyr::group_by(left_right) %>%
  dplyr::do({
    fit <- lm(populism ~ v2paind_ord, data = .)
    newdata <- data.frame(
      v2paind_ord = seq(min(.$v2paind_ord, na.rm = TRUE),
                        max(.$v2paind_ord, na.rm = TRUE),
                        length.out = 100)
    )
    preds <- predict(fit, newdata = newdata, interval = "confidence")
    cbind(newdata, preds, left_right = unique(.$left_right))
  }) %>%
  dplyr::ungroup()

# DBSCAN cluster for label deduplication -------------------------------------
v_dem_country_party2.1 <- v_dem_country_party2 %>%
  dplyr::mutate(
    x = v2paind_ord,
    y = populism,
    x_std = as.vector(v2paind_ord),
    y_std = as.vector(populism),
    left_right_binary_num = as.numeric(as.factor(left_right))
  )

db <- dbscan::dbscan(v_dem_country_party2.1 %>% dplyr::select(x_std, y_std, left_right_binary_num),
                     eps = 0.005, minPts = 1)
v_dem_country_party2.1$cluster <- db$cluster
label_data <- v_dem_country_party2.1 %>%
  dplyr::group_by(cluster) %>%
  dplyr::filter(v2paseatshare == max(v2paseatshare)) %>%
  dplyr::ungroup()

# Deterministic label thinning ------------------------------------------------
# The dbscan step above only de-duplicates *exactly* coincident points, so it
# still hands ggrepel ~90 candidates in the Center facet. ggrepel then silently
# dropped 3-45 of them per facet via `max.overlaps`, which meant many points
# that look unlabelled were still members of `label_data` and were therefore
# drawn at full opacity. To make "has a visible label" and "is fully opaque"
# the same set, we thin the candidates ourselves and then draw *every* survivor
# (max.overlaps = Inf below).
#
# Within each facet: walk candidates from largest to smallest seat share and
# keep one only if it sits at least one label-footprint away from every
# candidate already kept. The required horizontal clearance is the sum of the
# two labels' rendered half-widths, so long names ("ISR_MiHam / CP") claim more
# room than short ones. This keeps the largest-seat-share party per dense
# neighbourhood and is fully deterministic.
#
# Candidates that fall inside an annotation footprint (the "Populism Threshold"
# caption, the "r = ..." boxes) are dropped outright so no label is ever drawn
# on top of them; those points simply render faded like any other unlabelled
# point.
LABEL_CHAR_W <- 0.055  # width of one character at size 3, in x data units
LABEL_PAD_X  <- 0.05   # extra horizontal breathing room, in x data units
LABEL_RY     <- 0.30   # half-height of a label footprint, in y data units

# Annotation footprints, in data units, as xmin/xmax/ymin/ymax.
# `corr_data`  : geom_label at x = 3.5, y = 0   (hjust = 0, vjust = 1.12), all facets.
# `thresh_data`: geom_text  at x = 4,   y = 1   (hjust = 1, vjust = -.5), non-Center facets.
reserved_zones <- function(facet) {
  z <- list(c(-0.20, 1.20, 5.60, 6.60))                    # r = ... box (moved above the data)
  if (facet != "Center") z <- c(z, list(c(2.70, 4.05, 0.90, 1.40)))  # threshold caption
  z
}

## Parties named in the prose must always carry a label (author request, 31 Aug 2026).
MUST_LABEL <- c('FRA_PS', 'ESP_PSOE', 'SVN_LZJPS')

thin_labels <- function(df, facet) {
  df <- df[!is.na(df$v2paind_ord) & !is.na(df$populism), , drop = FALSE]

  # 1. drop candidates sitting under a plot annotation
  for (z in reserved_zones(facet)) {
    inside <- df$v2paind_ord >= z[1] & df$v2paind_ord <= z[2] &
              df$populism    >= z[3] & df$populism    <= z[4]
    inside <- inside & !(df$party_name %in% MUST_LABEL)
    df <- df[!inside, , drop = FALSE]
  }

  # 2. greedy, seat-share-ordered spacing pass
  df <- df[order(-(df$party_name %in% MUST_LABEL), -df$v2paseatshare, df$party_name), , drop = FALSE]
  half_w <- nchar(df$party_name) * LABEL_CHAR_W / 2
  keep <- logical(nrow(df))
  for (i in seq_len(nrow(df))) {
    if (df$party_name[i] %in% MUST_LABEL) { keep[i] <- TRUE; next }
    if (!any(keep)) { keep[i] <- TRUE; next }
    req_dx <- half_w[i] + half_w[keep] + LABEL_PAD_X
    dx <- (df$v2paind_ord[i] - df$v2paind_ord[keep]) / req_dx
    dy <- (df$populism[i]    - df$populism[keep])    / LABEL_RY
    if (all(sqrt(dx^2 + dy^2) >= 1)) keep[i] <- TRUE
  }
  df[keep, , drop = FALSE]
}

label_data <- label_data %>%
  dplyr::group_by(left_right) %>%
  dplyr::group_modify(~ thin_labels(.x, as.character(.y$left_right))) %>%
  dplyr::ungroup()

message("[03_descriptives] labels drawn per facet: ",
        paste(sprintf("%s=%d", levels(label_data$left_right),
                      as.integer(table(label_data$left_right))), collapse = ", "))

# Refresh v_dem_country_party2 (matches original ordering pattern) ------------
v_dem_country_party2 <- subset(v_dem_country_party, !is.na(v_dem_country_party$left_right))
v_dem_country_party2$party_name <- paste0(
  v_dem_country_party2$country_text_id, "_", v_dem_country_party2$v2pashname
)
v_dem_country_party2$left_right <- factor(
  v_dem_country_party2$left_right,
  levels = c("Economic Left", "Center", "Cultural Right")
)

# Fade points that do not receive a text label (author request, 30 Aug) -------
label_key <- intersect(c("v2paid", "party_name"),
                       intersect(names(label_data), names(v_dem_country_party2)))[1]
stopifnot(!is.na(label_key))
v_dem_country_party2$is_labeled <-
  v_dem_country_party2[[label_key]] %in% label_data[[label_key]]

# Invariant: the opaque set and the drawn-label set must be identical. With
# max.overlaps = Inf every row of label_data is drawn, so these counts can only
# diverge if the join key stops being unique.
stopifnot(sum(v_dem_country_party2$is_labeled) == nrow(label_data))

corr_data <- v_dem_country_party2 %>%
  dplyr::group_by(left_right) %>%
  dplyr::summarise(
    correlation = cor(v2paind_ord, populism, use = "complete.obs"),
    x_pos = -0.1,
    y_pos = 6.4
  ) %>%
  dplyr::mutate(label = paste0("r = ", round(correlation, 2)))

thresh_data <- v_dem_country_party2 %>%
  dplyr::group_by(left_right) %>%
  dplyr::summarise(x = 4) %>%
  dplyr::mutate(y = 1, label = "Populism threshold") %>%
  dplyr::filter(left_right != "Center")

# Plot ------------------------------------------------------------------------
inter_party_plot <- ggplot(v_dem_country_party2, aes(x = v2paind_ord, y = populism)) +
  geom_hline(yintercept = 1, linetype = "longdash", color = "grey15") +
  geom_point(aes(size = v2paseatshare, fill = left_right_general, alpha = is_labeled),
             shape = 21, position = 'jitter') +
  scale_alpha_manual(values = c(`FALSE` = 0.22, `TRUE` = 1), guide = "none") +
  geom_text(data = thresh_data,
            aes(x = x, y = y, label = label),
            inherit.aes = FALSE,
            hjust = 1, vjust = -.5,
            color = "black", size = 4) +
  ggrepel::geom_text_repel(
    data = label_data,
    aes(label = gsub("-", "\u00ad", party_name, fixed = TRUE)),  # real hyphen in the pdf
    size = 3,
    max.overlaps = Inf,   # every candidate in label_data is drawn, so that
                          # `is_labeled` (opacity) matches what is visible
    segment.size = 0.2,
    box.padding = unit(0.25, "lines"),
    point.padding = unit(0.25, "lines"),
    force_pull = .9
  ) +
  geom_smooth(method = "lm", fullrange = FALSE, se = FALSE, color = 'black') +
  geom_line(data = ci_data, aes(x = v2paind_ord, y = lwr),
            linetype = "dashed", color = "darkgrey") +
  geom_label(data = corr_data,
             aes(x = x_pos, y = y_pos, label = label),
             hjust = 0, vjust = 1,
             size = 4, fontface = "italic", color = "black", fill = "white",
             label.padding = unit(0.25, "lines"), label.r = unit(0.15, "lines")) +
  geom_line(data = ci_data, aes(x = v2paind_ord, y = upr),
            linetype = "dashed", color = "darkgrey") +
  facet_wrap(~ left_right, nrow = 1) +
  jtools::theme_apa(legend.use.title = TRUE) +
  scale_size_continuous(name = "Seat Share") +
  scale_fill_gradient2(
    name = "Left\u2013Right",
    low  = "red",
    mid  = "white",
    high = "black",
    breaks = c(
      min(v_dem_country_party2$left_right_general + 0.1, na.rm = TRUE),
      max(v_dem_country_party2$left_right_general - 0.1, na.rm = TRUE)
    ),
    labels = c("far left", "far right")
  ) +
  guides(size = guide_legend(order = 1), fill = guide_colourbar(order = 2)) +  # fixed legend order
  labs(x = "Party Personalism (V\u00adParty)", y = "Populism Goertz Index (V\u00adParty)") +  # soft hyphen: the pdf device prints "-" as a minus sign
  theme(legend.position = "bottom",
        plot.title = element_text(size = 16, hjust = 0.5)) +
  scale_y_continuous(breaks = c(0, 1, 2, 3, 4, 5), limits = c(NA, 6.45)) +
  ggtitle('Centralized Personalism and Populist Rhetoric')

# Save -- width/height chosen to match the committed PDF's aspect ratio
set.seed(42)  # stable jitter across reruns
ggsave(fig_path("Inter_Party_Personalism"),
       plot = inter_party_plot,
       width = 14, height = 7, units = "in")
embed_fonts_pdf(fig_path("Inter_Party_Personalism"))

message("[03_descriptives] Wrote ", fig_path("Inter_Party_Personalism"))


## =============================================================================
## Figures 2 and 4: Intra-party personalization (Figure A1 in the code comments)
## =============================================================================

library(ggplot2)
library(ggrepel)

## ---- 1. Party-level last-observation data -----------------------------------
v_dem_country_party3 <- v_dem_country %>%
  dplyr::arrange(v2paid, year) %>%
  dplyr::group_by(v2paid) %>%
  dplyr::slice_tail(n = 1) %>%
  dplyr::ungroup()

v_dem_country_party3 <- v_dem_country_party3 %>%
  dplyr::mutate(
    v2pariglef_0_1 = (v2pariglef_ord_centered - min(v2pariglef_ord_centered, na.rm = TRUE)) /
      (max(v2pariglef_ord_centered, na.rm = TRUE) - min(v2pariglef_ord_centered, na.rm = TRUE)),
    left_right_cult_0_1 = (left_right_cult - min(left_right_cult, na.rm = TRUE)) /
      (max(left_right_cult, na.rm = TRUE) - min(left_right_cult, na.rm = TRUE))
  )

v_dem_country_party3 <- v_dem_country_party3 %>%
  dplyr::mutate(
    left_right = dplyr::case_when(
      left_right_cult > 1                  ~ "Cultural Right",
      v2pariglef_ord_centered < -1         ~ "Economic Left",
      TRUE                                  ~ "Center"
    )
  )

v_dem_country_party3$left_right_general <- ifelse(
  abs(v_dem_country_party3$left_right_cult_0_1) > abs(v_dem_country_party3$v2pariglef_0_1) &
    v_dem_country_party3$left_right_cult > 1,
  v_dem_country_party3$left_right_cult,
  ifelse(
    v_dem_country_party3$v2pariglef_ord_centered < -1,
    scale(v_dem_country_party3$v2pariglef_ord_centered, scale = TRUE),
    (v_dem_country_party3$left_right_cult + scale(v_dem_country_party3$v2pariglef_ord_centered, scale = TRUE)) / 2
  )
)

## ---- 2. Party trajectories (parties that change in both x and y) ------------
party_trajectory <- v_dem_country %>%
  dplyr::filter(!is.na(v2paind_ord) & !is.na(populism)) %>%
  dplyr::group_by(v2paid) %>%
  dplyr::filter(dplyr::n() >= 2) %>%
  dplyr::arrange(year, .by_group = TRUE) %>%
  dplyr::slice(c(1, dplyr::n())) %>%
  dplyr::mutate(
    timepoint = dplyr::if_else(dplyr::row_number() == 1, "first", "last"),
    delta_x   = diff(v2paind_ord),
    delta_y   = diff(populism)
  ) %>%
  dplyr::filter(delta_x != 0 & delta_y != 0) %>%
  dplyr::ungroup()

party_trajectory <- party_trajectory %>%
  dplyr::left_join(
    v_dem_country_party3 %>% dplyr::select(v2paid, left_right, left_right_general),
    by = "v2paid"
  )
party_trajectory$v2paseatshare[is.na(party_trajectory$v2paseatshare)] <- 1

## ---- 3. Within-party correlations by left-right facet -----------------------
corr_data <- v_dem_country %>%
  dplyr::filter(!is.na(v2paind_ord) & !is.na(populism)) %>%
  dplyr::left_join(
    v_dem_country_party3 %>% dplyr::select(v2paid, left_right),
    by = "v2paid"
  ) %>%
  dplyr::filter(!is.na(left_right)) %>%
  dplyr::group_by(v2paid) %>%
  dplyr::mutate(
    v2paind_ord_within = v2paind_ord - mean(v2paind_ord, na.rm = TRUE),
    populism_within    = populism    - mean(populism,    na.rm = TRUE)
  ) %>%
  dplyr::ungroup()

corr_df <- corr_data %>%
  dplyr::group_by(left_right) %>%
  dplyr::summarise(
    n        = dplyr::n(),
    test     = list(cor.test(v2paind_ord_within, populism_within, method = "pearson")),
    .groups  = "drop"
  ) %>%
  dplyr::mutate(
    r_overall = purrr::map_dbl(test, ~ .x$estimate),
    p_value   = purrr::map_dbl(test, ~ .x$p.value),
    ci_lower  = purrr::map_dbl(test, ~ .x$conf.int[1]),
    ci_upper  = purrr::map_dbl(test, ~ .x$conf.int[2])
  ) %>%
  dplyr::select(-test)

## r labels as plotmath strings: two decimals kept ("0.10", not "0.1") and a true minus sign
fmt_r <- function(x) ifelse(x < 0, sprintf('-"%.2f"', abs(x)), sprintf('"%.2f"', x))

corr_df_increased <- corr_data %>%
  dplyr::semi_join(
    party_trajectory %>%
      dplyr::group_by(v2paid) %>%
      dplyr::filter(populism[timepoint == "last"] > populism[timepoint == "first"]) %>%
      dplyr::ungroup(),
    by = "v2paid"
  ) %>%
  dplyr::group_by(left_right) %>%
  dplyr::summarise(
    r_subset = cor(v2paind_ord_within, populism_within, use = "complete.obs"),
    .groups  = "drop"
  ) %>%
  dplyr::left_join(corr_df, by = "left_right") %>%
  dplyr::mutate(label = sprintf("atop(italic(r) == %s, italic(r)[overall] == %s)", fmt_r(r_subset), fmt_r(r_overall)))

corr_df_decreased <- corr_data %>%
  dplyr::semi_join(
    party_trajectory %>%
      dplyr::group_by(v2paid) %>%
      dplyr::filter(populism[timepoint == "last"] < populism[timepoint == "first"]) %>%
      dplyr::ungroup(),
    by = "v2paid"
  ) %>%
  dplyr::group_by(left_right) %>%
  dplyr::summarise(
    r_subset = cor(v2paind_ord_within, populism_within, use = "complete.obs"),
    .groups  = "drop"
  ) %>%
  dplyr::left_join(corr_df, by = "left_right") %>%
  dplyr::mutate(label = sprintf("atop(italic(r) == %s, italic(r)[overall] == %s)", fmt_r(r_subset), fmt_r(r_overall)))

## ---- 4. Jitter (consistent within party, bounded to 0-4) --------------------
set.seed(42)
jit_w <- 0.25
party_trajectory <- party_trajectory %>%
  dplyr::group_by(v2paid) %>%
  dplyr::mutate(
    jitter_base = runif(1, -jit_w, jit_w),
    x_jit       = pmax(0.05, pmin(3.95, v2paind_ord + jitter_base))
  ) %>%
  dplyr::ungroup() %>%
  dplyr::select(-jitter_base)

party_trajectory <- party_trajectory %>%
  dplyr::mutate(
    v2pashname_clean = dplyr::recode(v2pashname, 'L' = 'Likud'),
    party_name       = paste0(country_text_id, "_", v2pashname_clean, "\n", year)
  )

## ---- 5. Nudge direction (above/below for max/min populism) ------------------
party_trajectory <- party_trajectory %>%
  dplyr::group_by(v2paid) %>%
  dplyr::mutate(
    max_pop = max(populism),
    min_pop = min(populism),
    nudge_direction = dplyr::case_when(
      populism == max_pop ~  0.4,
      populism == min_pop ~ -0.4,
      TRUE                ~  0.4
    )
  ) %>%
  dplyr::ungroup()

## ---- 6. Arrow segments (shortened to clear the points) ----------------------
segments_df <- party_trajectory %>%
  dplyr::arrange(v2paid, year) %>%
  dplyr::group_by(v2paid, left_right) %>%
  dplyr::summarise(
    x    = dplyr::first(x_jit),
    xend = dplyr::last(x_jit),
    y    = dplyr::first(populism),
    yend = dplyr::last(populism),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    dx     = xend - x,
    dy     = yend - y,
    length = sqrt(dx^2 + dy^2),
    shorten_start = 0.12,
    shorten_end   = 0.15,
    x_short = dplyr::if_else(
      length > (shorten_start + shorten_end) & length > 0,
      x + (dx / length) * shorten_start, x
    ),
    y_short = dplyr::if_else(
      length > (shorten_start + shorten_end) & length > 0,
      y + (dy / length) * shorten_start, y
    ),
    xend_short = dplyr::if_else(
      length > (shorten_start + shorten_end) & length > 0,
      xend - (dx / length) * shorten_end, xend
    ),
    yend_short = dplyr::if_else(
      length > (shorten_start + shorten_end) & length > 0,
      yend - (dy / length) * shorten_end, yend
    )
  ) %>%
  dplyr::filter(!is.na(x) & !is.na(xend) & !is.na(y) & !is.na(yend) & length > 0)

## ---- 7. Factor levels for faceting -----------------------------------------
facet_levels <- c("Economic Left", "Center", "Cultural Right")
party_trajectory   <- party_trajectory   %>% dplyr::mutate(left_right = factor(left_right, levels = facet_levels))
segments_df        <- segments_df        %>% dplyr::mutate(left_right = factor(left_right, levels = facet_levels))
corr_df            <- corr_df            %>% dplyr::mutate(left_right = factor(left_right, levels = facet_levels))
corr_df_increased  <- corr_df_increased  %>% dplyr::mutate(left_right = factor(left_right, levels = facet_levels))
corr_df_decreased  <- corr_df_decreased  %>% dplyr::mutate(left_right = factor(left_right, levels = facet_levels))

thresh_data <- data.frame(
  x = 0.1, y = 1, label = "Populism threshold",
  left_right = factor("Economic Left", levels = facet_levels)
)

## ============================================================================
## Figure 2: Intra-Party Personalization (populism increase)
## ============================================================================

party_trajectory_increased <- party_trajectory %>%
  dplyr::group_by(v2paid) %>%
  dplyr::filter(populism[timepoint == "last"] > populism[timepoint == "first"]) %>%
  dplyr::ungroup()

segments_df_increased <- segments_df %>% dplyr::filter(yend > y)

plot_increased <- ggplot() +
  geom_hline(yintercept = 1, linetype = "longdash") +
  geom_point(
    data = party_trajectory_increased %>% dplyr::filter(timepoint == "first"),
    aes(x = x_jit, y = populism, size = v2paseatshare, fill = left_right_general, shape = "First entry"),
    stroke = 0.5
  ) +
  geom_point(
    data = party_trajectory_increased %>% dplyr::filter(timepoint == "last"),
    aes(x = x_jit, y = populism, size = v2paseatshare, fill = left_right_general, shape = "Last entry"),
    stroke = 0.5
  ) +
  geom_segment(
    data = segments_df_increased,
    aes(x = x_short, y = y_short, xend = xend_short, yend = yend_short),
    arrow = arrow(length = unit(0.25, "cm"), type = "closed", angle = 25),
    alpha = 0.8, colour = "grey20", linewidth = 1
  ) +
  ggrepel::geom_label_repel(
    data = party_trajectory_increased,
    aes(x = x_jit, y = populism, label = gsub("-", "\u00ad", party_name, fixed = TRUE)),
    nudge_y          = party_trajectory_increased$nudge_direction * 0.5,
    box.padding      = 0.6,
    label.padding    = 0.2,
    point.padding    = 1,
    min.segment.length = 0,
    label.size       = 0.15,
    segment.size     = 0.2,
    size             = 3,
    max.overlaps     = Inf,
    force            = 0.5,
    force_pull       = 1.5
  ) +
  geom_text(data = thresh_data,
            aes(x = x, y = y, label = label),
            hjust = 0.1, vjust = -0.5,
            color = "black", size = 4.5) +
  geom_label(data = corr_df_increased,
             aes(x = 0.02, y = 7.25, label = label),
             parse = TRUE,
             hjust = 0, vjust = 1, size = 4.5,
             fill = "white", colour = "black",
             label.padding = unit(0.2, "lines")) +
  facet_wrap(~ left_right, nrow = 1) +
  scale_size_continuous(name = "Seat Share", breaks = c(5, 15, 25, 35), range = c(2, 8)) +
  scale_fill_gradient2(
    name = "Left–Right", low = "red", mid = "white", high = "black",
    breaks = c(min(party_trajectory$left_right_general, na.rm = TRUE),
               max(party_trajectory$left_right_general, na.rm = TRUE)),
    labels = c("far left", "far right")
  ) +
  scale_shape_manual(name = "Time Point",
                     values = c("First entry" = 24, "Last entry" = 21)) +
  labs(
    x = "Party Personalization (V\u00adParty)",
    y = "Populism Goertz Index (V\u00adParty)",
    title = "Centralized Personalization and Increase in Populism"
  ) +
  scale_x_continuous(breaks = 0:4) +
  scale_y_continuous(breaks = 0:5) +
  coord_cartesian(xlim = c(0, 4.2), ylim = c(0, 7.3)) +
  jtools::theme_apa(legend.use.title = TRUE,
                    legend.font.size = 12,
                    facet.title.size = 14,
                    y.font.size = 13, x.font.size = 13) +
  theme(
    legend.position = "bottom",
    plot.title      = element_text(size = 20, hjust = 0.5, face = "bold"),
    axis.title.x    = element_text(size = 15),
    axis.title.y    = element_text(size = 15),
    axis.text.x     = element_text(size = 12),
    axis.text.y     = element_text(size = 12),
    legend.box      = "horizontal",
    complete        = FALSE
  ) +
  guides(
    size  = guide_legend(order = 1, nrow = 1, override.aes = list(shape = 21, fill = "white")),  # mapped sizes, open circles as in Figure 1
    fill  = guide_colorbar(order = 2),
    shape = guide_legend(order = 3, nrow = 1, override.aes = list(size = 5))
  )

ggsave(fig_path("Intra_Party_Personalization_increase"),
       plot = plot_increased,
       width = 14, height = 7, units = "in")
embed_fonts_pdf(fig_path("Intra_Party_Personalization_increase"))
message("[04_graphs_intra_party] Wrote ", fig_path("Intra_Party_Personalization_increase"))

## ============================================================================
## Figure 3: Intra-Party Personalization (populism decrease)
## ============================================================================

party_trajectory_decreased <- party_trajectory %>%
  dplyr::group_by(v2paid) %>%
  dplyr::filter(populism[timepoint == "last"] < populism[timepoint == "first"]) %>%
  dplyr::ungroup()

segments_df_decreased <- segments_df %>% dplyr::filter(yend < y)

plot_decreased <- ggplot() +
  geom_hline(yintercept = 1, linetype = "longdash") +
  geom_point(
    data = party_trajectory_decreased %>% dplyr::filter(timepoint == "first"),
    aes(x = x_jit, y = populism, size = v2paseatshare, fill = left_right_general, shape = "First entry"),
    stroke = 0.5
  ) +
  geom_point(
    data = party_trajectory_decreased %>% dplyr::filter(timepoint == "last"),
    aes(x = x_jit, y = populism, size = v2paseatshare, fill = left_right_general, shape = "Last entry"),
    stroke = 0.5
  ) +
  geom_segment(
    data = segments_df_decreased,
    aes(x = x_short, y = y_short, xend = xend_short, yend = yend_short),
    arrow = arrow(length = unit(0.25, "cm"), type = "closed", angle = 25),
    alpha = 0.8, colour = "grey20", linewidth = 1
  ) +
  ggrepel::geom_label_repel(
    data = party_trajectory_decreased,
    aes(x = x_jit, y = populism, label = gsub("-", "\u00ad", party_name, fixed = TRUE)),
    nudge_y          = party_trajectory_decreased$nudge_direction * 0.5,
    box.padding      = 0.6,
    label.padding    = 0.2,
    point.padding    = 1,
    min.segment.length = 0,
    label.size       = 0.15,
    segment.size     = 0.2,
    size             = 3,
    max.overlaps     = Inf,
    force            = 0.5,
    force_pull       = 1.5
  ) +
  geom_text(data = thresh_data,
            aes(x = x, y = y, label = label),
            hjust = 0.1, vjust = -0.5,
            color = "black", size = 4.5) +
  geom_label(data = corr_df_decreased,
             aes(x = 0.02, y = 7.25, label = label),
             parse = TRUE,
             hjust = 0, vjust = 1, size = 4.5,
             fill = "white", colour = "black",
             label.padding = unit(0.2, "lines")) +
  facet_wrap(~ left_right, nrow = 1) +
  scale_size_continuous(name = "Seat Share", breaks = c(5, 15, 25, 35), range = c(2, 8)) +
  scale_fill_gradient2(
    name = "Left–Right", low = "red", mid = "white", high = "black",
    breaks = c(min(party_trajectory$left_right_general, na.rm = TRUE),
               max(party_trajectory$left_right_general, na.rm = TRUE)),
    labels = c("far left", "far right")
  ) +
  scale_shape_manual(name = "Time Point",
                     values = c("First entry" = 24, "Last entry" = 21)) +
  labs(
    x = "Party Personalization (V\u00adParty)",
    y = "Populism Goertz Index (V\u00adParty)",
    title = "Centralized Personalization and Decrease in Populism"
  ) +
  scale_x_continuous(breaks = 0:4) +
  scale_y_continuous(breaks = 0:5) +
  coord_cartesian(xlim = c(0, 4.2), ylim = c(0, 7.3)) +
  jtools::theme_apa(legend.use.title = TRUE,
                    legend.font.size = 12,
                    facet.title.size = 14,
                    y.font.size = 13, x.font.size = 13) +
  theme(
    legend.position = "bottom",
    plot.title      = element_text(size = 20, hjust = 0.5, face = "bold"),
    axis.title.x    = element_text(size = 15),
    axis.title.y    = element_text(size = 15),
    axis.text.x     = element_text(size = 12),
    axis.text.y     = element_text(size = 12),
    legend.box      = "horizontal",
    complete        = FALSE
  ) +
  guides(
    size  = guide_legend(order = 1, nrow = 1, override.aes = list(shape = 21, fill = "white")),  # mapped sizes, open circles as in Figure 1
    fill  = guide_colorbar(order = 2),
    shape = guide_legend(order = 3, nrow = 1, override.aes = list(size = 5))
  )

ggsave(fig_path("Intra_Party_Personalization_decrease"),
       plot = plot_decreased,
       width = 14, height = 7, units = "in")
embed_fonts_pdf(fig_path("Intra_Party_Personalization_decrease"))
message("[04_graphs_intra_party] Wrote ", fig_path("Intra_Party_Personalization_decrease"))


## =============================================================================
## Figure 3: Average adjusted predictions (models 2 and 4 of Table 2)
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

ames_theme <- theme_classic() +
  theme(
    axis.text       = element_text(size = 13),
    axis.title.x    = element_text(size = 13),
    axis.title.y    = element_text(size = 13),
    legend.text     = element_text(size = 13),
    legend.title    = element_text(size = 13),
    plot.title      = element_blank(),
    legend.position = "right",
    strip.text.x    = element_text(face = "bold", size = 12),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    strip.background = element_rect(fill = "#EEEEEE")
  )

dat_personalism <- ggeffects::ggaverage(model2_robust, terms = "v2paind_ord [0,1,2,3,4]")
plot_personalism <- plot(dat_personalism, facets = FALSE, connect_lines = TRUE) +
  scale_x_continuous(
    labels = c("0", "1", "2", "3", "Personal\nParty"),
    breaks = c(0, 1, 2, 3, 4),
    expand = c(0.000001, 0.25)
  ) +
  ames_theme +
  ylab("Predicted Populist Rhetoric") +
  coord_cartesian(ylim = c(0, 4)) +
  xlab("Personalism") +
  scale_y_continuous(expand = c(0.001, 0.001))

dat_personalization <- ggeffects::ggaverage(model4_robust, terms = "personalization [0,1,2,3,4]")
plot_personalization <- plot(dat_personalization, connect_lines = TRUE) +
  scale_x_continuous(
    labels = c("0", "1", "2", "3", "Personal\nParty"),
    breaks = c(0, 1, 2, 3, 4),
    expand = c(0.000001, 0.25)
  ) +
  ames_theme +
  ylab("Predicted Populist Rhetoric") +
  coord_cartesian(ylim = c(0, 4)) +
  xlab("Personalization") +
  scale_y_continuous(expand = c(0.001, 0.001))

ames <- ggpubr::ggarrange(plot_personalism, plot_personalization, nrow = 1, common.legend = TRUE)
ames_annot <- ggpubr::annotate_figure(
  ames,
  top = ggpubr::text_grob("Predictions of Populist Rhetoric",
                          color = "black", face = "bold", size = 14)
)

ggsave(fig_path("AMEs"), plot = ames_annot, width = 13, height = 5, units = "in")
embed_fonts_pdf(fig_path("AMEs"))
message("[05_analysis_main] Wrote ", fig_path("AMEs"))
