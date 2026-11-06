# ======= Regression discontinuity in time (supplementary) =====================
# Same level and slope-change terms as the ITS, but estimated only on quarters
# close to 2018Q1, weighted by a triangular kernel K(u) = max(0, 1 - |u| / h).
# Bandwidths h = 6, 8, 10, 12 quarters, HC1 SEs, plus a fit without 2018Q1
# (donut). Outcomes: Wage + Independent, Independent only, Wage + Micro, Micro only.
# ==============================================================================

cat("Starting RDiT kink-RDD supplementary on 4 main share outcomes...\n")

source(file.path(script_dir, "utils", "its_helpers.R"))
source(file.path(script_dir, "utils", "latex_helpers.R"))

reform_date <- as.Date("2018-01-01")
win_start   <- as.Date("2014-04-01")  # full available window for sensitivity
win_end     <- as.Date("2020-12-31")

bandwidths   <- c(6L, 8L, 10L, 12L)   # quarters on each side of T*
default_bw   <- 8L                     # used for the figure

# 
# 1. Build the quarterly share series for each of the 4 outcomes
# 

build_share_series <- function(type_col, target_cat) {
  base <- df_arrow |>
    filter(
      acteu %in% ACTEU_FILTER,
      !is.na(age), age >= 15L, age < 65L,
      coalesce(nafg010n, "")     != "AZ",
      coalesce(nafg010pro2n, "") != "AZ",
      date >= win_start, date <= win_end
    )
  denom <- base |>
    group_by(date) |>
    summarise(total = sum(extri, na.rm = TRUE), .groups = "drop")
  numer <- base |>
    filter(!is.na(.data[[type_col]]),
           .data[[type_col]] == target_cat) |>
    group_by(date) |>
    summarise(count = sum(extri, na.rm = TRUE), .groups = "drop")
  denom |>
    left_join(numer, by = "date") |>
    mutate(
      count = if_else(is.na(count), 0, count),
      share = count / total * 100,
      T_t   = (year(date) - year(reform_date)) * 4L +
              (quarter(date) - quarter(reform_date)),  # 0 at T*
      D_t   = as.integer(T_t >= 0L),
      quarter = quarter(date),
      q2 = as.integer(quarter == 2L),
      q3 = as.integer(quarter == 3L),
      q4 = as.integer(quarter == 4L)
    )
}

outcomes <- list(
  list(slug = "wsi",  type = "indep_type", cat = "Wage + Independent",
       label = "Share Wage + Independent"),
  list(slug = "se",   type = "indep_type", cat = "Independent only",
       label = "Share Independent only"),
  list(slug = "wm",   type = "micro_type", cat = "Wage + Micro",
       label = "Share Wage + Micro"),
  list(slug = "me",   type = "micro_type", cat = "Micro only",
       label = "Share Micro only")
)

# 
# 2. Kink-RDD fit at one bandwidth
# 

triangular_kernel <- function(u) pmax(0, 1 - abs(u))

fit_kink <- function(series, h, drop_cutoff = FALSE) {
  dat <- series |>
    filter(abs(T_t) <= h)
  if (drop_cutoff) dat <- dat |> filter(T_t != 0L)
  dat <- dat |> mutate(k = triangular_kernel(T_t / h))
  if (nrow(dat) < 6L) return(NULL)

  m <- lm(share ~ T_t + D_t + I(T_t * D_t) + q2 + q3 + q4,
          data = dat, weights = k)
  v <- sandwich::vcovHC(m, type = "HC1")
  list(model = m, vcov = v, h = h, n = nrow(dat),
       drop_cutoff = drop_cutoff, data = dat)
}

# 
# 3. Per-outcome run: coefficient table + figure
# 

format_coef_row <- function(res, label) {
  ct  <- summary(res$model)$coefficients
  rse <- sqrt(diag(res$vcov))
  est <- function(name, fmt = "%.3f") {
    if (!(name %in% rownames(ct))) return("---")
    b  <- ct[name, 1]
    se <- rse[name]
    z  <- b / se
    p  <- 2 * (1 - pnorm(abs(z)))
    star <- if (p < 0.001) "***" else if (p < 0.01) "**" else if (p < 0.05) "*" else ""
    sprintf("%s%s [%.3f]", sprintf(fmt, b), star, se)
  }
  data.frame(
    Bandwidth = label,
    `Level shift ($\\tau$)` = est("D_t"),
    `Slope change ($\\delta$)` = est("I(T_t * D_t)"),
    N = res$n,
    check.names = FALSE
  )
}

write_kink_table <- function(rows, slug, outcome_label) {
  tex <- c(
    "\\begin{table}[H]",
    "\\centering",
    "\\caption{RDiT (kink) — ", outcome_label, "}",
    "\\begin{tabular}{lccc}",
    "\\toprule",
    "Bandwidth & $\\tau$ (level) & $\\delta$ (slope) & $N$\\\\",
    "\\midrule"
  )
  body <- apply(rows, 1, function(r)
    paste0(r["Bandwidth"], " & ",
           r["Level shift ($\\tau$)"], " & ",
           r["Slope change ($\\delta$)"], " & ",
           r["N"], "\\\\"))
  tex <- c(tex, body,
           "\\bottomrule",
           "\\end{tabular}",
           "\\begin{minipage}{0.95\\linewidth}",
           "\\footnotesize\\textit{Notes:} Local-linear weighted least squares with triangular kernel; ",
           "running variable = quarters from $T^* = $ 2018-Q1. ",
           "Heteroskedasticity-robust SEs (HC1) in brackets. ",
           "Donut row drops the cutoff quarter ($T_t = 0$). ",
           "$^{***}p<0.001$, $^{**}p<0.01$, $^{*}p<0.05$.",
           "\\end{minipage}",
           "\\end{table}")
  out <- file.path(output_dir, paste0("table_rdit_kink_", slug, ".tex"))
  writeLines(tex, out)
  cat(paste0("   Table: ", basename(out), "\n"))
  write_standalone_tex(paste(tex, collapse = "\n"),
                       sub("\\.tex$", "_standalone.tex", out))
  compile_pdf(paste0("rdit_kink_", slug), output_dir, file_prefix = "table")
}

make_kink_plot <- function(series, res_default, slug, outcome_label) {
  d <- res_default$data
  pre <- d |> filter(D_t == 0L)
  pst <- d |> filter(D_t == 1L)
  fit_pre  <- lm(share ~ T_t, data = pre,  weights = pre$k)
  fit_post <- lm(share ~ T_t, data = pst,  weights = pst$k)

  pre_line <- data.frame(T_t = seq(min(pre$T_t),  0, length.out = 50)) |>
    mutate(fit = predict(fit_pre, newdata = data.frame(T_t = T_t)),
           side = "Pre")
  post_line <- data.frame(T_t = seq(0, max(pst$T_t), length.out = 50)) |>
    mutate(fit = predict(fit_post, newdata = data.frame(T_t = T_t)),
           side = "Post")

  p <- ggplot() +
    geom_point(data = series, aes(x = T_t, y = share),
               color = "#777777", alpha = 0.6, size = 1.6) +
    geom_line(data = pre_line,  aes(x = T_t, y = fit), linewidth = 1.0,
              color = "#377EB8") +
    geom_line(data = post_line, aes(x = T_t, y = fit), linewidth = 1.0,
              color = "#E41A1C") +
    geom_vline(xintercept = 0, linetype = "dotted", color = "black") +
    annotate("text", x = 0, y = Inf, label = "T* (2018-Q1)",
             hjust = -0.07, vjust = 1.6, size = 3.1, fontface = "italic") +
    labs(
      title    = paste0("RDiT (kink) — ", outcome_label),
      subtitle = paste0("Local-linear, triangular kernel, h = ", res_default$h, " quarters"),
      x        = "Quarters from reform (T_t − T*)",
      y        = outcome_label,
      caption  = paste0(
        "Each point = one quarterly share. Coloured lines: kernel-weighted local linear fits ",
        "on each side of T*. Pre-trend (blue), post-trend (red). ",
        "n = ", res_default$n, " quarters within bandwidth."
      )
    ) +
    theme_minimal() +
    theme(
      plot.title       = element_text(face = "bold", size = 13),
      plot.caption     = element_text(hjust = 0, size = 8),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background  = element_rect(fill = "white", color = NA)
    )
  out <- file.path(output_dir, paste0("graph_rdit_kink_", slug, ".png"))
  ggsave(out, plot = p, width = 11, height = 6, dpi = 300)
  cat(paste0("   Graph: ", basename(out), "\n"))
}

# 
# 4. Run for each outcome
# 

for (oc in outcomes) {
  cat(sprintf("\n  Outcome: %s (%s)\n", oc$label, oc$slug))
  series <- build_share_series(oc$type, oc$cat)

  rows <- do.call(rbind, lapply(bandwidths, function(h) {
    res <- fit_kink(series, h)
    if (is.null(res)) return(NULL)
    format_coef_row(res, label = paste0("h = ", h))
  }))
  res_donut <- fit_kink(series, default_bw, drop_cutoff = TRUE)
  if (!is.null(res_donut)) {
    rows <- rbind(rows, format_coef_row(res_donut,
                                        label = paste0("h = ", default_bw, " (donut)")))
  }
  write_kink_table(rows, oc$slug, oc$label)

  res_default <- fit_kink(series, default_bw)
  if (!is.null(res_default)) make_kink_plot(series, res_default, oc$slug, oc$label)
}

cat("\n========================================\n")
cat("RDiT kink-RDD supplementary — completed!\n")
cat("========================================\n")
