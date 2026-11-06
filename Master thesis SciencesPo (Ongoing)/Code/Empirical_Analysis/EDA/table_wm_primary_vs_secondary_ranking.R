# ======= Wage + Micro: main job vs side business ==============================
# Share whose two jobs share a sector or a CSP, and sector / CSP rankings of the
# main and the secondary job, before and after the reform (stylised fact 3).
# ==============================================================================

cat("Starting EDA: Wage + Micro primary vs secondary composition tables...\n")

source(file.path(script_dir, "utils", "latex_helpers.R"))

reform_date <- as.Date("2018-01-01")

# ======= 1. Restrict df_arrow to Wage + Micro and split pre / post =============

wm_full <- df_arrow |>
  filter(
    acteu %in% ACTEU_FILTER,
    age >= 15L, age < 65L,
    !is.na(micro_type),
    micro_type == "Wage + Micro"
  )

wm_pre  <- wm_full |> filter(date <  reform_date)
wm_post <- wm_full |> filter(date >= reform_date)

# Comparison categories for the match-shares table (same period split).
ww_full <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, age >= 15L, age < 65L,
         !is.na(indep_type), indep_type == "Wage + Wage")
wi_full <- df_arrow |>
  filter(acteu %in% ACTEU_FILTER, age >= 15L, age < 65L,
         !is.na(indep_type), indep_type == "Wage + Independent")
ww_pre  <- ww_full |> filter(date <  reform_date)
ww_post <- ww_full |> filter(date >= reform_date)
wi_pre  <- wi_full |> filter(date <  reform_date)
wi_post <- wi_full |> filter(date >= reform_date)

cat(sprintf("  Wage + Wage:        pre n=%d, post n=%d\n", nrow(ww_pre), nrow(ww_post)))
cat(sprintf("  Wage + Independent: pre n=%d, post n=%d\n", nrow(wi_pre), nrow(wi_post)))
cat(sprintf("  Wage + Micro:       pre n=%d, post n=%d\n", nrow(wm_pre), nrow(wm_post)))

# ======= 2. Label dictionaries =================================================

naf_label <- c(
  "AZ" = "Agriculture, forestry, fishing",
  "BE" = "Industry (manuf., extractive, util.)",
  "FZ" = "Construction",
  "GI" = "Trade, transport, hospitality",
  "JZ" = "Information \\& communication",
  "KZ" = "Finance \\& insurance",
  "LZ" = "Real estate",
  "MN" = "Specialised \\& admin services",
  "OQ" = "Public admin., education, health",
  "RU" = "Other services"
)
csp_label <- c(
  "0"  = "Other / unspecified",
  "11" = "Farmers (small)",
  "12" = "Farmers (medium)",
  "13" = "Farmers (large)",
  "21" = "Artisans",
  "22" = "Commercants",
  "23" = "Chefs d'entreprise ($\\geq$10 sal.)",
  "31" = "Professions liberales",
  "33" = "Cadres de la fonction publique",
  "34" = "Professeurs, prof. scientifiques",
  "35" = "Prof. info / arts / spectacles",
  "37" = "Cadres administratifs et commerciaux",
  "38" = "Ingenieurs et cadres techniques",
  "42" = "Professeurs des ecoles, instituteurs",
  "43" = "Prof. interm. sante et social",
  "45" = "Clerge, religieux",
  "46" = "Prof. interm. admin/comm. d'entr.",
  "47" = "Techniciens",
  "48" = "Contremaitres, agents de maitrise",
  "52" = "Employes civils fonction publique",
  "53" = "Policiers, militaires",
  "54" = "Employes administratifs d'entreprise",
  "55" = "Employes de commerce",
  "56" = "Pers. services directs aux particuliers",
  "62" = "Ouvriers qualifies (industriel)",
  "63" = "Ouvriers qualifies (artisanal)",
  "64" = "Chauffeurs",
  "65" = "Ouvriers qualifies (manutention)",
  "67" = "Ouvriers non qualifies (industriel)",
  "68" = "Ouvriers non qualifies (artisanal)",
  "69" = "Ouvriers agricoles"
)
label_for <- function(code, label_map) {
  s   <- as.character(code)
  out <- label_map[s]
  out[is.na(out)] <- s[is.na(out)]
  paste0(s, " ", out)
}

# ======= 3. Match share + full ranking helpers =================================

match_share <- function(d, var_p, var_s, auto_mask = NULL) {
  vp <- as.character(d[[var_p]])
  vs <- as.character(d[[var_s]])
  ok <- !is.na(vp) & trimws(vp) != "" & !is.na(vs) & trimws(vs) != ""
  if (is.null(auto_mask)) auto_mask <- rep(FALSE, nrow(d))
  auto_mask <- auto_mask & !ok          # only kicks in when fields are missing
  incl      <- ok | auto_mask
  if (!any(incl))
    return(list(n_in = nrow(d), n_used = 0L, unw = NA_real_, wt = NA_real_))
  is_match <- (ok & vp == vs) | auto_mask
  is_match <- is_match[incl]
  w        <- d$extri[incl]
  list(
    n_in   = nrow(d),
    n_used = sum(incl),
    unw    = mean(is_match) * 100,
    wt     = sum(is_match * w, na.rm = TRUE) / sum(w, na.rm = TRUE) * 100
  )
}

match_categories <- list(
  list(name = "Wage + Wage",        pre = ww_pre, post = ww_post, auto = TRUE),
  list(name = "Wage + Independent", pre = wi_pre, post = wi_post, auto = FALSE),
  list(name = "Wage + Micro",       pre = wm_pre, post = wm_post, auto = FALSE)
)
match_specs <- list(
  list(label = "Sector \\textemdash{} Pre",  side = "pre",  vp = "nafg010n", vs = "nafg010pro2n"),
  list(label = "Sector \\textemdash{} Post", side = "post", vp = "nafg010n", vs = "nafg010pro2n"),
  list(label = "CSP \\textemdash{} Pre",     side = "pre",  vp = "csp",      vs = "css2"),
  list(label = "CSP \\textemdash{} Post",    side = "post", vp = "csp",      vs = "css2")
)
match_rows <- list()
for (cat_spec in match_categories) {
  for (sp in match_specs) {
    d <- if (sp$side == "pre") cat_spec$pre else cat_spec$post
    # For Wage + Wage, single-profession-multi-employer rows (uneprof == 1)
    # are auto-classified as match: by construction the only difference is
    # the employer, so primary and secondary professions / sectors agree.
    auto_mask <- if (isTRUE(cat_spec$auto)) (!is.na(d$uneprof) & d$uneprof == 1L) else NULL
    res <- match_share(d, sp$vp, sp$vs, auto_mask = auto_mask)
    match_rows[[length(match_rows) + 1L]] <- data.frame(
      cat     = cat_spec$name,
      label   = sp$label,
      n_in    = res$n_in,
      n_used  = res$n_used,
      unw_pct = sprintf("%.2f\\%%", res$unw),
      wt_pct  = sprintf("%.2f\\%%", res$wt),
      stringsAsFactors = FALSE
    )
  }
}
match_df <- do.call(rbind, match_rows)

full_ranking <- function(d, var_p, var_s, label_map) {
  vp <- as.character(d[[var_p]])
  vs <- as.character(d[[var_s]])
  vp <- vp[!is.na(vp) & trimws(vp) != ""]
  vs <- vs[!is.na(vs) & trimws(vs) != ""]
  pt <- sort(table(vp), decreasing = TRUE)
  st <- sort(table(vs), decreasing = TRUE)
  np <- sum(pt); ns <- sum(st)
  k  <- max(length(pt), length(st))
  pcodes <- names(pt); scodes <- names(st)
  while (length(pcodes) < k) pcodes <- c(pcodes, "")
  while (length(scodes) < k) scodes <- c(scodes, "")
  pn <- as.integer(pt[pcodes]); pn[is.na(pn)] <- 0L
  sn <- as.integer(st[scodes]); sn[is.na(sn)] <- 0L
  data.frame(
    rank  = seq_len(k),
    p_lab = ifelse(pcodes == "", "--", label_for(pcodes, label_map)),
    p_n   = pn,
    p_pct = ifelse(pcodes == "", "--", sprintf("%.1f\\%%", pn / np * 100)),
    s_lab = ifelse(scodes == "", "--", label_for(scodes, label_map)),
    s_n   = sn,
    s_pct = ifelse(scodes == "", "--", sprintf("%.1f\\%%", sn / ns * 100)),
    np    = np, ns = ns,
    stringsAsFactors = FALSE
  )
}

# ======= 4. LaTeX writers ======================================================

write_match_table <- function(tab) {
  body <- c(
    "\\begin{table}[!htbp]",
    "\\centering",
    "\\small",
    "\\caption{Match shares (primary $==$ secondary) --- Wage + Wage / Wage + Independent / Wage + Micro}",
    "\\begin{tabular}{lrrrr}",
    "\\toprule",
    "Variable / Period & n total & n used & Unweighted & Weighted (extri) \\\\",
    "\\midrule"
  )
  cats <- unique(tab$cat)
  for (j in seq_along(cats)) {
    cn  <- cats[j]
    sub <- tab[tab$cat == cn, , drop = FALSE]
    body <- c(body, paste0(
      "\\multicolumn{5}{l}{\\textit{", cn, "}} \\\\"))
    for (i in seq_len(nrow(sub))) {
      body <- c(body, paste0(
        "\\quad ", sub$label[i], " & ",
        format(sub$n_in[i],   big.mark = ","), " & ",
        format(sub$n_used[i], big.mark = ","), " & ",
        sub$unw_pct[i], " & ", sub$wt_pct[i], " \\\\"
      ))
      if (i == 2) body <- c(body, "\\addlinespace[1pt]")
    }
    if (j < length(cats)) body <- c(body, "\\midrule")
  }
  c(body,
    "\\bottomrule",
    "\\end{tabular}",
    "\\vspace{1mm}",
    "\\begin{minipage}{0.95\\linewidth}",
    "\\footnotesize Share of person-quarters with the same code on primary and secondary job. ",
    "Rows where either field is missing (NA or empty) are dropped from the denominator, ",
    "\\emph{except} for Wage + Wage rows with a single professional activity but multiple employers ",
    "(\\texttt{uneprof = 1}, \\texttt{nbtemp} $\\in \\{2, 3\\}$): by construction the only difference is the employer, ",
    "so these rows are kept in the denominator and counted as a match. ",
    "Wage + Wage and Wage + Independent are taken from \\texttt{indep\\_type}; Wage + Micro from \\texttt{micro\\_type}. ",
    "AZ-sector observations excluded on either primary or secondary side.",
    "\\end{minipage}",
    "\\end{table}")
}

write_ranking_table <- function(tab, caption) {
  np <- tab$np[1]; ns <- tab$ns[1]
  body <- c(
    "\\begin{table}[!htbp]",
    "\\centering",
    "\\footnotesize",
    paste0("\\caption{", caption, "}"),
    "\\begin{tabular}{rp{4.6cm}rrp{4.6cm}rr}",
    "\\toprule",
    paste0("\\multirow{2}{*}{Rank} & ",
           "\\multicolumn{3}{c}{Primary job (n=", format(np, big.mark = ","), ")} & ",
           "\\multicolumn{3}{c}{Secondary job (n=", format(ns, big.mark = ","), ")} \\\\"),
    "\\cmidrule(lr){2-4} \\cmidrule(lr){5-7}",
    "& Category & n & \\% & Category & n & \\% \\\\",
    "\\midrule"
  )
  for (i in seq_len(nrow(tab))) {
    body <- c(body, paste0(
      tab$rank[i], " & ",
      tab$p_lab[i], " & ", format(tab$p_n[i], big.mark = ","), " & ", tab$p_pct[i], " & ",
      tab$s_lab[i], " & ", format(tab$s_n[i], big.mark = ","), " & ", tab$s_pct[i], " \\\\"
    ))
  }
  c(body,
    "\\bottomrule",
    "\\end{tabular}",
    "\\end{table}")
}

# ======= 5. Assemble document and write standalone TeX =========================

tex <- c(
  "\\begin{center}",
  "{\\large\\bfseries Wage + Micro: full primary vs secondary composition}\\par",
  "{\\normalsize Pre vs post reform (2018-Q1)}\\par",
  "{\\footnotesize AZ-sector observations excluded on either primary or secondary side.}",
  "\\end{center}",
  "\\vspace{6pt}",

  write_match_table(match_df),

  "\\clearpage",
  write_ranking_table(
    full_ranking(wm_pre,  "nafg010n", "nafg010pro2n", naf_label),
    "Wage + Micro --- Sector (NAF-10) ranking, Pre-reform"),
  write_ranking_table(
    full_ranking(wm_post, "nafg010n", "nafg010pro2n", naf_label),
    "Wage + Micro --- Sector (NAF-10) ranking, Post-reform"),

  "\\clearpage",
  write_ranking_table(
    full_ranking(wm_pre,  "csp", "css2", csp_label),
    "Wage + Micro --- CSP (PCS 2-digit) ranking, Pre-reform"),
  "\\clearpage",
  write_ranking_table(
    full_ranking(wm_post, "csp", "css2", csp_label),
    "Wage + Micro --- CSP (PCS 2-digit) ranking, Post-reform")
)

out_tex <- file.path(output_dir, "table_wm_primary_vs_secondary_ranking.tex")
writeLines(tex, out_tex)
cat(paste0("   Table: ", basename(out_tex), "\n"))

# Use the standard standalone wrapper. Portrait_compact keeps the multi-page
# CSP ranking tables compact.
write_standalone_tex(paste(tex, collapse = "\n"),
                     sub("\\.tex$", "_standalone.tex", out_tex),
                     orientation = "portrait_compact")
compile_pdf("wm_primary_vs_secondary_ranking",
            output_dir, file_prefix = "table")

cat("\n========================================\n")
cat("Wage + Micro primary-vs-secondary ranking — completed!\n")
cat("  output/EDA/table_wm_primary_vs_secondary_ranking.pdf\n")
cat("========================================\n")
