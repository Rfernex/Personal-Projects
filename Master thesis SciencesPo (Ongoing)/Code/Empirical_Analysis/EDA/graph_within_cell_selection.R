# ======= Selection within gender x education cells ============================
# For 8 cells (2 genders x 4 education levels), share in SE vs Wage + SE and in
# Micro vs Wage + Micro. One graph for 2016-2019, one with arrows from 2016-17
# to 2018-19 (the figure used in the thesis). Weights extri.
# ==============================================================================

cat("Generating within-cell selection plots (combined + pre→post arrow)...\n")

reform_date <- as.Date("2018-01-01")
win_start   <- as.Date("2016-01-01")
win_end     <- as.Date("2019-12-31")

educ_levels <- c("High (Licence+)", "Upper-interm (Bac+2)", "Upper-sec (Bac)",
                 "Lower-sec / None")

base <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    age >= 15, age < 65,
    date >= win_start, date <= win_end,
    coalesce(nafg010n, "")     != "AZ",
    coalesce(nafg010pro2n, "") != "AZ",
    !is.na(sexe)
  ) |>
  mutate(
    period = if_else(date < reform_date, "pre", "post"),
    gender = factor(if_else(sexe == 1, "Men", "Women"), levels = c("Men", "Women")),
    educ = factor(case_when(
      dip %in% c("10","12","21","22") ~ educ_levels[1],
      dip %in% c("30","31","32","33") ~ educ_levels[2],
      dip %in% c("41","42","43","44") ~ educ_levels[3],
      dip %in% c("50","60","70","71") ~ educ_levels[4],
      TRUE                            ~ NA_character_
    ), levels = educ_levels)
  ) |>
  filter(!is.na(educ))

# Helper: cell shares for a given subset
cell_shares <- function(d) {
  d |>
    mutate(
      is_Micro  = !is.na(micro_type) & micro_type == "Micro only",
      is_WMicro = !is.na(micro_type) & micro_type == "Wage + Micro",
      is_SE  = (!is.na(indep_type) & indep_type == "Independent only")  | is_Micro,
      is_WSE = (!is.na(indep_type) & indep_type == "Wage + Independent") | is_WMicro
    ) |>
    group_by(gender, educ) |>
    summarise(
      total         = sum(extri, na.rm = TRUE),
      SE_share      = sum(extri[is_SE],      na.rm = TRUE) / total * 100,
      WSE_share     = sum(extri[is_WSE],     na.rm = TRUE) / total * 100,
      Micro_share   = sum(extri[is_Micro],   na.rm = TRUE) / total * 100,
      WMicro_share  = sum(extri[is_WMicro],  na.rm = TRUE) / total * 100,
      n             = n(),
      .groups = "drop"
    )
}

cs_combined <- cell_shares(base)
cs_pre      <- cell_shares(base |> filter(period == "pre"))
cs_post     <- cell_shares(base |> filter(period == "post"))

# Wide pre/post for arrow segments: each row = one cell with pre_X and post_X
cs_evol <- cs_pre |>
  select(gender, educ,
         SE_share, WSE_share, Micro_share, WMicro_share) |>
  rename_with(~ paste0(.x, "_pre"),
              .cols = -c(gender, educ)) |>
  inner_join(
    cs_post |>
      select(gender, educ,
             SE_share, WSE_share, Micro_share, WMicro_share) |>
      rename_with(~ paste0(.x, "_post"),
                  .cols = -c(gender, educ)),
    by = c("gender", "educ")
  )

# --- Plotting common bits ---------------------------------------------------
gender_colors <- c(Men = "#1F78B4", Women = "#E31A1C")
educ_shapes   <- c(16, 17, 15, 18)
names(educ_shapes) <- educ_levels

panel_theme <- theme_minimal() +
  theme(
    plot.title       = element_text(face = "bold", size = 12),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA)
  )

shared_legend_theme <- theme(
  plot.background    = element_rect(fill = "white", color = NA),
  legend.position    = "right",
  legend.box         = "vertical",
  legend.box.just    = "left",
  legend.background  = element_rect(fill = "white", color = "grey60", linewidth = 0.4),
  legend.box.margin  = margin(4, 6, 4, 6),
  legend.margin      = margin(4, 6, 4, 6),
  legend.title       = element_text(face = "bold", size = 10),
  legend.text        = element_text(size = 9),
  legend.key.size    = unit(0.9, "lines")
)

# --- (A) Combined plot -------------------------------------------------------
build_panel <- function(d, x, y, title, x_lab, y_lab) {
  ggplot(d, aes(x = .data[[x]], y = .data[[y]],
                color = gender, shape = educ)) +
    geom_point(size = 4.5, stroke = 1.3) +
    scale_color_manual(values = gender_colors) +
    scale_shape_manual(values = educ_shapes) +
    labs(title = title, x = x_lab, y = y_lab,
         color = "Gender", shape = "Education") +
    panel_theme
}

p1 <- build_panel(cs_combined, "SE_share", "WSE_share",
                  "SE vs Wage + SE",
                  "SE share, % (Independent only, broad)",
                  "Wage + SE share, % (W+I, broad)")
p2 <- build_panel(cs_combined, "Micro_share", "WMicro_share",
                  "Micro vs Wage + Micro",
                  "Micro share, %",
                  "Wage + Micro share, %")

p_combined <- (p1 + p2) +
  patchwork::plot_layout(guides = "collect") +
  patchwork::plot_annotation(
    title    = "Within-cell selection — combined (2016Q1-2019Q4)",
    subtitle = "Each point = (gender × education) cell; 8 cells per panel",
    caption  = paste0(
      "Weighted by extri. acteu=1, age 15-64, no agriculture. ",
      "SE/Wage + SE broad."
    )
  ) &
  shared_legend_theme

print(p_combined)
out_combined <- file.path(output_dir, "graph_within_cell_selection_combined.png")
ggsave(out_combined, plot = p_combined, width = 16, height = 6, dpi = 300)
cat(paste0("Saved: ", out_combined, "\n"))

# --- (B) Pre->Post evolution plot, with arrows --------------------------------
arrow_spec <- arrow(length = unit(0.20, "cm"), type = "closed")

build_arrow_panel <- function(d, x_pre, x_post, y_pre, y_post,
                              title, x_lab, y_lab) {
  ggplot(d) +
    # Arrow extends from the pre marker centre to the post marker centre.
    # The post marker (drawn afterward, larger and filled) visually
    # terminates the arrow uniformly, irrespective of segment length.
    geom_segment(aes(x = .data[[x_pre]],  y = .data[[y_pre]],
                     xend = .data[[x_post]], yend = .data[[y_post]]),
                 color = "black", linewidth = 0.5,
                 arrow = arrow_spec, lineend = "butt") +
    # Pre marker (open / smaller)
    geom_point(aes(x = .data[[x_pre]], y = .data[[y_pre]],
                   color = gender, shape = educ),
               size = 3.0, stroke = 1.0, fill = NA, alpha = 0.6) +
    # Post marker (filled)
    geom_point(aes(x = .data[[x_post]], y = .data[[y_post]],
                   color = gender, shape = educ),
               size = 4.5, stroke = 1.3) +
    scale_color_manual(values = gender_colors) +
    scale_shape_manual(values = educ_shapes) +
    labs(title = title, x = x_lab, y = y_lab,
         color = "Gender", shape = "Education") +
    panel_theme
}

q1 <- build_arrow_panel(cs_evol,
                        "SE_share_pre",  "SE_share_post",
                        "WSE_share_pre", "WSE_share_post",
                        "SE vs Wage + SE",
                        "SE share, % (broad)", "Wage + SE share, %")
q2 <- build_arrow_panel(cs_evol,
                        "Micro_share_pre",  "Micro_share_post",
                        "WMicro_share_pre", "WMicro_share_post",
                        "Micro vs Wage + Micro",
                        "Micro share, %", "Wage + Micro share, %")

p_evol <- (q1 + q2) +
  patchwork::plot_layout(guides = "collect") +
  patchwork::plot_annotation(
    title    = "Within-cell selection — evolution: Pre (2016-17) → Post (2018-19)",
    subtitle = "Open marker = pre-reform, filled = post-reform; black arrow shows direction of change",
    caption  = paste0(
      "Weighted by extri. acteu=1, age 15-64, no agriculture. ",
      "Each cell = (gender × education); 8 cells per panel. ",
      "SE/Wage + SE broad."
    )
  ) &
  shared_legend_theme

print(p_evol)
out_evol <- file.path(output_dir, "graph_within_cell_selection_evolution.png")
ggsave(out_evol, plot = p_evol, width = 16, height = 6, dpi = 300)
cat(paste0("Saved: ", out_evol, "\n"))

cat("Within-cell selection graphs (combined + pre→post evolution) completed!\n")
