## =============================================================================
## main_figures.R: Figures 1-4
##
## Claessen, C. When leaders dominate: centralized personalism, centralized
## personalization and populism in parliamentary democracies. Acta Politica (2026).
## https://doi.org/10.1057/s41269-026-00463-4
##
## Produces  Figure 1  Centralized personalism and populism (party averages)
##           Figure 2  Change in personalization and populism within parties whose
##                     populism increased
##           Figure 3  Average adjusted predictions of populism (Table 2, Models 2, 4)
##           Figure 4  As Figure 2, for parties whose populism decreased (Appendix)
##           each as output/figure<k>_*.pdf (fonts embedded) and a 300 dpi .png
## Input     data/party_years.rds
## Run       from the replication package root, in a fresh R session:
##           source("main_figures.R")
##
## Random numbers: Figure 1 jitters its points, and ggrepel starts the labels of
## Figures 1, 2 and 4 from random positions. The seed is set before Figure 1 and
## before the jitter of Figures 2 and 4. Figure 4 continues the random-number
## sequence of Figure 2, so the two figures are drawn one after the other, and
## Figure 3 (which uses no random numbers) comes last.
## =============================================================================

source("helpers.R")

# Party-years: one row per party and election year
party_years <- readRDS("data/party_years.rds")

# Panel order of Figures 1, 2 and 4
PANELS <- c("Economic Left", "Center", "Cultural Right")

# Rescale to 0-1 (for the fill colours of Figures 1, 2 and 4)
rescale01 <- function(x) {
  (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
}

# Labels write hyphens as soft hyphens ("\u00ad"): the pdf device prints a plain
# "-" as a minus sign, a soft hyphen as a hyphen.


## =============================================================================
## Figure 1: centralized personalism and populism (party averages)
## =============================================================================
## One point per party: its average personalism (x) and populism (y) over its
## election years, sized by seat share and filled by its left-right position, in the
## three panels of figure1_group(). Solid line: linear fit; dashed lines: its 95%
## confidence band; box: the correlation r in the panel.

fig1_parties <- party_averages(party_years)
fig1_parties$v2pariglef_0_1      <- rescale01(fig1_parties$v2pariglef_ord_centered)
fig1_parties$left_right_cult_0_1 <- rescale01(fig1_parties$left_right_cult)
fig1_parties$left_right <- figure1_group(fig1_parties$left_right_cult,
                                         fig1_parties$v2pariglef_ord_centered)

# Fill colour, one left-right value per party: the cultural score for parties with
# a cultural score above 1 that sit further right on the cultural than on the
# economic dimension (both rescaled to 0-1); the standardized economic score for
# parties with an economic score below -1.32; otherwise the mean of the cultural
# score and the standardized economic score.
fig1_parties$left_right_general <- ifelse(
  abs(fig1_parties$left_right_cult_0_1) > abs(fig1_parties$v2pariglef_0_1) &
    fig1_parties$left_right_cult > 1,
  fig1_parties$left_right_cult,
  ifelse(fig1_parties$v2pariglef_ord_centered < -1.32,
         scale(fig1_parties$v2pariglef_ord_centered, scale = TRUE),
         (fig1_parties$left_right_cult +
            scale(fig1_parties$v2pariglef_ord_centered, scale = TRUE)) / 2)
)

# The parties plotted: those with a Figure 1 group
fig1_points <- subset(fig1_parties, !is.na(left_right))
fig1_points$party_name <- paste0(fig1_points$country_text_id, "_", fig1_points$v2pashname)
fig1_points$left_right <- factor(fig1_points$left_right, levels = PANELS)

# 95% confidence band of the linear fit in each panel (dashed lines)
fig1_ci <- fig1_points %>%
  group_by(left_right) %>%
  do({
    fit <- lm(populism ~ v2paind_ord, data = .)
    newdata <- data.frame(
      v2paind_ord = seq(min(.$v2paind_ord, na.rm = TRUE),
                        max(.$v2paind_ord, na.rm = TRUE),
                        length.out = 100)
    )
    preds <- predict(fit, newdata = newdata, interval = "confidence")
    cbind(newdata, preds, left_right = unique(.$left_right))
  }) %>%
  ungroup()

## ---- Figure 1: which parties get a label ------------------------------------
## Candidates: of each set of (practically) identical points, the party with the
## largest seat share. dbscan with a tiny radius (eps = 0.005) finds these sets; the
## panel number in the third column keeps parties of different panels apart.
clusters <- dbscan::dbscan(
  cbind(fig1_points$v2paind_ord, fig1_points$populism, as.numeric(fig1_points$left_right)),
  eps = 0.005, minPts = 1
)
fig1_labels <- fig1_points %>%
  mutate(cluster = clusters$cluster) %>%
  group_by(cluster) %>%
  filter(v2paseatshare == max(v2paseatshare)) %>%
  ungroup()

# Label thinning. The candidates are still too dense (about 90 in the Center panel),
# and ggrepel would silently drop overlapping labels, leaving points that are drawn
# as labelled but carry no visible label. So the candidates are thinned here and
# every remaining label is drawn (max.overlaps = Inf); labelled points are opaque,
# all others faded. Within each panel:
#   1. drop candidates under an annotation (the "r = ..." box and the "Populism
#      threshold" caption);
#   2. go through the candidates from the largest to the smallest seat share and
#      keep one only if it is at least one label footprint away from every label
#      kept so far. The horizontal clearance is the sum of the two half label widths
#      (long names need more room) plus a margin; the vertical clearance is LABEL_RY.
# This keeps the largest party of each crowded neighbourhood and involves no
# random numbers. The parties named in the text (MUST_LABEL) are always labelled.
LABEL_CHAR_W <- 0.055  # width of one character at text size 3, in x-axis units
LABEL_PAD_X  <- 0.05   # extra horizontal margin, in x-axis units
LABEL_RY     <- 0.30   # half the height of a label, in y-axis units
MUST_LABEL   <- c("FRA_PS", "ESP_PSOE", "SVN_LZJPS")

# Areas covered by annotations, as c(xmin, xmax, ymin, ymax) in data units: the
# "r = ..." box (all panels) and the "Populism threshold" caption (not in Center)
reserved_zones <- function(facet) {
  z <- list(c(-0.20, 1.20, 5.60, 6.60))
  if (facet != "Center") z <- c(z, list(c(2.70, 4.05, 0.90, 1.40)))
  z
}

thin_labels <- function(df, facet) {
  df <- df[!is.na(df$v2paind_ord) & !is.na(df$populism), , drop = FALSE]

  # 1. drop candidates under an annotation
  for (z in reserved_zones(facet)) {
    inside <- df$v2paind_ord >= z[1] & df$v2paind_ord <= z[2] &
              df$populism    >= z[3] & df$populism    <= z[4]
    inside <- inside & !(df$party_name %in% MUST_LABEL)
    df <- df[!inside, , drop = FALSE]
  }

  # 2. greedy spacing pass, largest seat share first
  df <- df[order(-(df$party_name %in% MUST_LABEL), -df$v2paseatshare, df$party_name), ,
           drop = FALSE]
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

fig1_labels <- fig1_labels %>%
  group_by(left_right) %>%
  group_modify(~ thin_labels(.x, as.character(.y$left_right))) %>%
  ungroup()

# Labelled points are opaque, all others faded. Each label belongs to one point.
fig1_points$is_labeled <- fig1_points$v2paid %in% fig1_labels$v2paid
stopifnot(sum(fig1_points$is_labeled) == nrow(fig1_labels))

## ---- Figure 1: annotations and plot -----------------------------------------
## "r = ..." box: correlation of average personalism and populism in each panel
fig1_r <- fig1_points %>%
  group_by(left_right) %>%
  summarise(correlation = cor(v2paind_ord, populism, use = "complete.obs"),
            x_pos = -0.1,
            y_pos = 6.4) %>%
  mutate(label = paste0("r = ", round(correlation, 2)))

# "Populism threshold" caption above the dashed line at populism = 1 (not in Center)
fig1_threshold <- data.frame(
  left_right = factor(c("Economic Left", "Cultural Right"), levels = PANELS),
  x = 4, y = 1, label = "Populism threshold"
)

figure1 <- ggplot(fig1_points, aes(x = v2paind_ord, y = populism)) +
  geom_hline(yintercept = 1, linetype = "longdash", color = "grey15") +
  geom_point(aes(size = v2paseatshare, fill = left_right_general, alpha = is_labeled),
             shape = 21, position = 'jitter') +
  scale_alpha_manual(values = c(`FALSE` = 0.22, `TRUE` = 1), guide = "none") +
  geom_text(data = fig1_threshold,
            aes(x = x, y = y, label = label),
            inherit.aes = FALSE,
            hjust = 1, vjust = -.5,
            color = "black", size = 4) +
  ggrepel::geom_text_repel(
    data = fig1_labels,
    aes(label = gsub("-", "\u00ad", party_name, fixed = TRUE)),
    size = 3,
    max.overlaps = Inf,   # draw every label left after thinning
    segment.size = 0.2,
    box.padding = unit(0.25, "lines"),
    point.padding = unit(0.25, "lines"),
    force_pull = .9
  ) +
  geom_smooth(method = "lm", fullrange = FALSE, se = FALSE, color = 'black') +
  geom_line(data = fig1_ci, aes(x = v2paind_ord, y = lwr),
            linetype = "dashed", color = "darkgrey") +
  geom_label(data = fig1_r,
             aes(x = x_pos, y = y_pos, label = label),
             hjust = 0, vjust = 1,
             size = 4, fontface = "italic", color = "black", fill = "white",
             label.padding = unit(0.25, "lines"), label.r = unit(0.15, "lines")) +
  geom_line(data = fig1_ci, aes(x = v2paind_ord, y = upr),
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
      min(fig1_points$left_right_general + 0.1, na.rm = TRUE),
      max(fig1_points$left_right_general - 0.1, na.rm = TRUE)
    ),
    labels = c("far left", "far right")
  ) +
  guides(size = guide_legend(order = 1), fill = guide_colourbar(order = 2)) +
  labs(x = "Party Personalism (V\u00adParty)", y = "Populism Goertz Index (V\u00adParty)") +
  theme(legend.position = "bottom",
        plot.title = element_text(size = 16, hjust = 0.5)) +
  scale_y_continuous(breaks = c(0, 1, 2, 3, 4, 5), limits = c(NA, 6.45)) +
  ggtitle('Centralized Personalism and Populist Rhetoric')

set.seed(42)  # the jitter of the points and the label positions depend on it
ggsave(fig_path("Inter_Party_Personalism"), plot = figure1,
       width = 14, height = 7, units = "in")
embed_fonts_pdf(fig_path("Inter_Party_Personalism"))
message("Figure 1 written to ", fig_path("Inter_Party_Personalism"))


## =============================================================================
## Figures 2 and 4: change in personalization and populism within parties
## =============================================================================
## Parties whose personalization and populism both differ between their first and
## last entry; an arrow runs from the first entry (triangle) to the last (circle).
## Figure 2 shows the parties whose populism increased, Figure 4 those whose
## populism decreased. Panels and fill colours come from each party's last entry.

## ---- Panel and fill colour of each party, from its last entry ---------------
## As in Figure 1, but with -1 as the economic cut-off, and a missing score never
## leads to a missing group (case_when() falls through to "Center").
last_entry <- party_years %>%
  arrange(v2paid, year) %>%
  group_by(v2paid) %>%
  slice_tail(n = 1) %>%
  ungroup() %>%
  mutate(
    v2pariglef_0_1      = rescale01(v2pariglef_ord_centered),
    left_right_cult_0_1 = rescale01(left_right_cult),
    left_right          = case_when(left_right_cult > 1          ~ "Cultural Right",
                                    v2pariglef_ord_centered < -1 ~ "Economic Left",
                                    TRUE                         ~ "Center")
  )
last_entry$left_right_general <- ifelse(
  abs(last_entry$left_right_cult_0_1) > abs(last_entry$v2pariglef_0_1) &
    last_entry$left_right_cult > 1,
  last_entry$left_right_cult,
  ifelse(last_entry$v2pariglef_ord_centered < -1,
         scale(last_entry$v2pariglef_ord_centered, scale = TRUE),
         (last_entry$left_right_cult +
            scale(last_entry$v2pariglef_ord_centered, scale = TRUE)) / 2)
)

## ---- First and last entry of each party -------------------------------------
## Parties with at least two entries with personalism and populism observed;
## delta_x and delta_y are the changes from the first to the last entry.
first_last <- party_years %>%
  filter(!is.na(v2paind_ord) & !is.na(populism)) %>%
  group_by(v2paid) %>%
  filter(n() >= 2) %>%
  arrange(year, .by_group = TRUE) %>%
  slice(c(1, n())) %>%
  mutate(timepoint = if_else(row_number() == 1, "first", "last"),
         delta_x   = diff(v2paind_ord),
         delta_y   = diff(populism)) %>%
  ungroup()

# The parties shown: personalization and populism both changed
trajectories <- first_last %>%
  filter(delta_x != 0 & delta_y != 0) %>%
  left_join(select(last_entry, v2paid, left_right, left_right_general), by = "v2paid")
trajectories$v2paseatshare[is.na(trajectories$v2paseatshare)] <- 1  # point size if missing

## ---- Within-party correlations (the r labels) -------------------------------
## All party-years with personalism and populism, as deviations from the party mean
within_party <- party_years %>%
  filter(!is.na(v2paind_ord) & !is.na(populism)) %>%
  left_join(select(last_entry, v2paid, left_right), by = "v2paid") %>%
  group_by(v2paid) %>%
  mutate(v2paind_ord_within = v2paind_ord - mean(v2paind_ord, na.rm = TRUE),
         populism_within    = populism    - mean(populism,    na.rm = TRUE)) %>%
  ungroup()

# r over all parties of a panel
r_overall <- within_party %>%
  group_by(left_right) %>%
  summarise(r_overall = cor(v2paind_ord_within, populism_within), .groups = "drop")

# Panel labels: r among the parties shown and r over all parties, as plotmath
# strings with two decimals and a true minus sign
fmt_r <- function(x) ifelse(x < 0, sprintf('-"%.2f"', abs(x)), sprintf('"%.2f"', x))
panel_r <- function(parties_shown) {
  within_party %>%
    semi_join(parties_shown, by = "v2paid") %>%
    group_by(left_right) %>%
    summarise(r_subset = cor(v2paind_ord_within, populism_within, use = "complete.obs"),
              .groups  = "drop") %>%
    left_join(r_overall, by = "left_right") %>%
    mutate(label = sprintf("atop(italic(r) == %s, italic(r)[overall] == %s)",
                           fmt_r(r_subset), fmt_r(r_overall)),
           left_right = factor(left_right, levels = PANELS))
}

## ---- Point positions, labels and arrows -------------------------------------
## Horizontal jitter: one random shift per party (the same for both of its entries),
## kept within 0.05-3.95
set.seed(42)
trajectories <- trajectories %>%
  group_by(v2paid) %>%
  mutate(x_jit = pmax(0.05, pmin(3.95, v2paind_ord + runif(1, -0.25, 0.25)))) %>%
  ungroup()

# Labels: party abbreviation (Likud's "L" written out) and year, nudged above the
# entry with the higher populism and below the one with the lower populism
trajectories <- trajectories %>%
  mutate(party_name = paste0(country_text_id, "_", recode(v2pashname, "L" = "Likud"),
                             "\n", year)) %>%
  group_by(v2paid) %>%
  mutate(nudge_direction = case_when(populism == max(populism) ~  0.4,
                                     populism == min(populism) ~ -0.4,
                                     TRUE                      ~  0.4)) %>%
  ungroup()

# Arrows from the first to the last entry, shortened at both ends so that they do
# not cover the points
SHORTEN_START <- 0.12  # in data units
SHORTEN_END   <- 0.15
arrow_data <- trajectories %>%
  arrange(v2paid, year) %>%
  group_by(v2paid, left_right) %>%
  summarise(x    = first(x_jit),
            xend = last(x_jit),
            y    = first(populism),
            yend = last(populism),
            .groups = "drop") %>%
  mutate(dx         = xend - x,
         dy         = yend - y,
         length     = sqrt(dx^2 + dy^2),
         shorten    = length > (SHORTEN_START + SHORTEN_END),
         x_short    = if_else(shorten, x    + (dx / length) * SHORTEN_START, x),
         y_short    = if_else(shorten, y    + (dy / length) * SHORTEN_START, y),
         xend_short = if_else(shorten, xend - (dx / length) * SHORTEN_END,   xend),
         yend_short = if_else(shorten, yend - (dy / length) * SHORTEN_END,   yend))

trajectories$left_right <- factor(trajectories$left_right, levels = PANELS)
arrow_data$left_right   <- factor(arrow_data$left_right,   levels = PANELS)

# The fill scale spans the parties of both figures
fill_breaks <- c(min(trajectories$left_right_general, na.rm = TRUE),
                 max(trajectories$left_right_general, na.rm = TRUE))

# Figures 2 and 4 differ only in the parties shown, their arrows, the r labels and
# the title
trajectory_plot <- function(points, arrow_data, r_labels, title) {
  threshold <- data.frame(x = 0.1, y = 1, label = "Populism threshold",
                          left_right = factor("Economic Left", levels = PANELS))
  ggplot() +
    geom_hline(yintercept = 1, linetype = "longdash") +
    geom_point(
      data = points %>% filter(timepoint == "first"),
      aes(x = x_jit, y = populism, size = v2paseatshare, fill = left_right_general,
          shape = "First entry"),
      stroke = 0.5
    ) +
    geom_point(
      data = points %>% filter(timepoint == "last"),
      aes(x = x_jit, y = populism, size = v2paseatshare, fill = left_right_general,
          shape = "Last entry"),
      stroke = 0.5
    ) +
    geom_segment(
      data = arrow_data,
      aes(x = x_short, y = y_short, xend = xend_short, yend = yend_short),
      arrow = arrow(length = unit(0.25, "cm"), type = "closed", angle = 25),
      alpha = 0.8, colour = "grey20", linewidth = 1
    ) +
    ggrepel::geom_label_repel(
      data = points,
      aes(x = x_jit, y = populism, label = gsub("-", "\u00ad", party_name, fixed = TRUE)),
      nudge_y          = points$nudge_direction * 0.5,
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
    geom_text(data = threshold,
              aes(x = x, y = y, label = label),
              hjust = 0.1, vjust = -0.5,
              color = "black", size = 4.5) +
    geom_label(data = r_labels,
               aes(x = 0.02, y = 7.25, label = label),
               parse = TRUE,
               hjust = 0, vjust = 1, size = 4.5,
               fill = "white", colour = "black",
               label.padding = unit(0.2, "lines")) +
    facet_wrap(~ left_right, nrow = 1) +
    scale_size_continuous(name = "Seat Share", breaks = c(5, 15, 25, 35), range = c(2, 8)) +
    scale_fill_gradient2(
      name = "Left\u2013Right", low = "red", mid = "white", high = "black",
      breaks = fill_breaks,
      labels = c("far left", "far right")
    ) +
    scale_shape_manual(name = "Time Point",
                       values = c("First entry" = 24, "Last entry" = 21)) +
    labs(
      x = "Party Personalization (V\u00adParty)",
      y = "Populism Goertz Index (V\u00adParty)",
      title = title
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
      # seat-share legend with open circles, as in Figure 1
      size  = guide_legend(order = 1, nrow = 1, override.aes = list(shape = 21, fill = "white")),
      fill  = guide_colorbar(order = 2),
      shape = guide_legend(order = 3, nrow = 1, override.aes = list(size = 5))
    )
}

## ---- Figure 2: parties whose populism increased -----------------------------
fig2_points <- trajectories %>%
  group_by(v2paid) %>%
  filter(populism[timepoint == "last"] > populism[timepoint == "first"]) %>%
  ungroup()
fig2_r <- panel_r(fig2_points)
figure2 <- trajectory_plot(fig2_points, filter(arrow_data, yend > y), fig2_r,
                           "Centralized Personalization and Increase in Populism")
ggsave(fig_path("Intra_Party_Personalization_increase"), plot = figure2,
       width = 14, height = 7, units = "in")
embed_fonts_pdf(fig_path("Intra_Party_Personalization_increase"))
message("Figure 2 written to ", fig_path("Intra_Party_Personalization_increase"))

## ---- Figure 4: parties whose populism decreased -----------------------------
fig4_points <- trajectories %>%
  group_by(v2paid) %>%
  filter(populism[timepoint == "last"] < populism[timepoint == "first"]) %>%
  ungroup()
fig4_r <- panel_r(fig4_points)
figure4 <- trajectory_plot(fig4_points, filter(arrow_data, yend < y), fig4_r,
                           "Centralized Personalization and Decrease in Populism")
ggsave(fig_path("Intra_Party_Personalization_decrease"), plot = figure4,
       width = 14, height = 7, units = "in")
embed_fonts_pdf(fig_path("Intra_Party_Personalization_decrease"))
message("Figure 4 written to ", fig_path("Intra_Party_Personalization_decrease"))


## =============================================================================
## Figure 3: average adjusted predictions (Table 2, Models 2 and 4)
## =============================================================================
## Predicted populism at each level of personalism (Model 2) and personalization
## (Model 4), averaged over the observed values of all other variables
## (ggeffects::ggaverage), with 95% confidence intervals from the CR2 standard errors.
personalization_sample <- make_personalization_sample(party_years)
table2 <- fit_table2_models(party_years, personalization_sample)

pred_personalism     <- ggeffects::ggaverage(table2$robust$model2,
                                             terms = "v2paind_ord [0,1,2,3,4]")
pred_personalization <- ggeffects::ggaverage(table2$robust$model4,
                                             terms = "personalization [0,1,2,3,4]")

prediction_theme <- theme_classic() +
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

# Axes and theme of both panels; level 4 is labelled "Personal Party"
prediction_panel <- function(base_plot, x_title) {
  base_plot +
    scale_x_continuous(
      labels = c("0", "1", "2", "3", "Personal\nParty"),
      breaks = c(0, 1, 2, 3, 4),
      expand = c(0.000001, 0.25)
    ) +
    prediction_theme +
    ylab("Predicted Populist Rhetoric") +
    coord_cartesian(ylim = c(0, 4)) +
    xlab(x_title) +
    scale_y_continuous(expand = c(0.001, 0.001))
}
fig3_personalism     <- prediction_panel(
  plot(pred_personalism, facets = FALSE, connect_lines = TRUE), "Personalism")
fig3_personalization <- prediction_panel(
  plot(pred_personalization, connect_lines = TRUE), "Personalization")

figure3 <- ggpubr::annotate_figure(
  ggpubr::ggarrange(fig3_personalism, fig3_personalization, nrow = 1, common.legend = TRUE),
  top = ggpubr::text_grob("Predictions of Populist Rhetoric",
                          color = "black", face = "bold", size = 14)
)
ggsave(fig_path("AMEs"), plot = figure3, width = 13, height = 5, units = "in")
embed_fonts_pdf(fig_path("AMEs"))
message("Figure 3 written to ", fig_path("AMEs"))
