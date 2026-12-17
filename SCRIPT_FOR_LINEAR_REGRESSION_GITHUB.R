## ============================================================
## Lineaire regressies: DFA/Hurst, SampEn, PermEn -> Stress
## APA 7: alle FIGUREN in grijstinten, Times New Roman 12 pt, Engelse tekst,
## geen titels in de afbeelding (nummer + titel komen boven de figuur in je
## document), panelen gelabeld met A, B, C, ...
##
## In de figuren heet de Hurst-maat "DFA Scaling Exponent".
## In de scatterplots (Figuur 1) staan nu R^2, standaardized beta en p
## (APA 7, zonder voorloopnul) in plaats van de regressieformule.
## Het script print aan het einde kant-en-klare Engelse bijschriften.
## (De Word-/PNG-tabellen zijn ongewijzigd t.o.v. de vorige versie.)
## ============================================================

# --- Packages -------------------------------------------------
if (!require(pacman)) install.packages("pacman")
pacman::p_load(tidyverse, readxl, writexl, patchwork, nortest, broom, gridExtra, grid)

for (pkg in c("officer", "flextable", "gtable")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}

# --- INSTELLINGEN -----------------------------------------------
excel_file <- "Pad naar de data"
sheet_name <- "Werklbad excel"

col_stress <- "Stress_M1"
col_hurst  <- "Hurst_EC_F_M1"
col_sampen <- "SampEN_EC_F_M1"
col_permen <- "PermEN_EC_F_M1"
col_id     <- "Participantnummer"

results_dir <- "Pad voor de uitkomsten"
if (!dir.exists(results_dir)) dir.create(results_dir, recursive = TRUE)

corr_dir <- paste0(results_dir, "../Correlatie_plots/")
if (!dir.exists(corr_dir)) dir.create(corr_dir, recursive = TRUE)

# Toon naast de Bonferroni-gecorrigeerde p ook de ongecorrigeerde p? (TRUE/FALSE)
toon_ongecorrigeerde_p <- TRUE
# Tabelnummer en titel in het Word-bestand
tabel_nummer <- 1
tabel_titel  <- "Lineaire regressies van complexiteitsmaten op stress"

# --- Participanten die worden uitgesloten (psychoactieve medicatie) ----
# Op dit moment worden ZE NIET UITGESLOTEN (lege vector).
# Wil je de uitsluiting later weer aanzetten? Vervang de regel hieronder door:
# excluded_ids <- c("MECS_021", "MECS_026", "MECS_035", "MECS_037",
#                    "MECS_042", "MECS_022", "MECS_030", "MECS_028")
excluded_ids <- character(0)

# --- Kleuren voor de figuren (APA: grijstinten) --------------------
kleur_punten <- "grey60"   # datapunten
kleur_band   <- "grey70"   # betrouwbaarheidsband
kleur_staaf  <- "grey75"   # histogram

# Label per maat voor de FIGUREN (Engels)
get_var_meta <- function(colname) {
  if (colname == col_hurst)  return(list(label = "DFA Scaling Exponent"))
  if (colname == col_sampen) return(list(label = "Sample Entropy"))
  if (colname == col_permen) return(list(label = "Permutation Entropy"))
  stop("Onbekende variabele: ", colname)
}

# --- APA 7-theme (figuren) ------------------------------------------
theme_apa <- function(base_size = 12, base_family = "serif") {
  theme_classic(base_size = base_size, base_family = base_family) +
    theme(
      panel.grid      = element_blank(),
      axis.line       = element_line(color = "black", linewidth = 0.5),
      axis.ticks      = element_line(color = "black"),
      axis.text       = element_text(color = "black", size = base_size),
      axis.title      = element_text(color = "black", size = base_size),   # niet vet
      plot.title      = element_blank(),      # titel komt boven de figuur in je document
      plot.subtitle   = element_blank(),
      plot.tag        = element_text(face = "bold", family = base_family, size = base_size),
      legend.position = "none",
      plot.margin     = margin(10, 12, 10, 10)
    )
}

# --- DATA INLADEN -----------------------------------------------
df_all <- read_excel(excel_file, sheet = sheet_name)

cat(sprintf("Data ingeladen: %d participanten, kolommen: %s\n",
            nrow(df_all), paste(names(df_all), collapse = ", ")))

expected_cols <- c(col_stress, col_hurst, col_sampen, col_permen, col_id)
missing_cols <- setdiff(expected_cols, names(df_all))
if (length(missing_cols) > 0) {
  stop(sprintf("De volgende kolommen ontbreken in je Excel-bestand: %s",
               paste(missing_cols, collapse = ", ")))
}

# --- Participanten met psychoactieve medicatie uitsluiten -----------
niet_gevonden <- setdiff(excluded_ids, df_all[[col_id]])
if (length(niet_gevonden) > 0) {
  warning(sprintf("De volgende participantnummers uit 'excluded_ids' zijn niet gevonden in de data: %s",
                  paste(niet_gevonden, collapse = ", ")))
}

df <- df_all %>% filter(!(.data[[col_id]] %in% excluded_ids))

cat(sprintf("\n%d participant(en) uitgesloten (psychoactieve medicatie): %s\n",
            length(excluded_ids) - length(niet_gevonden),
            paste(setdiff(excluded_ids, niet_gevonden), collapse = ", ")))
cat(sprintf("Resterend aantal participanten voor de regressies: %d (van oorspronkelijk %d)\n",
            nrow(df), nrow(df_all)))

# ============================================================
# REGRESSIES: Hurst, SampEn, PermEn -> Stress
# ============================================================
run_regression <- function(data, y, x) {
  f <- as.formula(paste(y, "~", x))
  mdl <- lm(f, data = data)
  print(summary(mdl))
  mdl
}

cat("\n===== Regressie 1: Hurst exponent -> Stress =====\n")
mdl_hurst <- run_regression(df, col_stress, col_hurst)

cat("\n===== Regressie 2: Sample Entropy -> Stress =====\n")
mdl_sampen <- run_regression(df, col_stress, col_sampen)

cat("\n===== Regressie 3: Permutation Entropy -> Stress =====\n")
mdl_permen <- run_regression(df, col_stress, col_permen)

# --- Coefficienten extraheren -------------------------------------
# "beta" = ongestandaardiseerde helling (B); "beta_std" = gestandaardiseerde beta
get_stats <- function(mdl, data, xvar, yvar) {
  tt   <- tidy(mdl)[2, ]
  ci   <- confint(mdl)[2, ]
  fstat <- summary(mdl)$fstatistic   # c(value, numdf, dendf)
  
  x <- data[[xvar]]
  y <- data[[yvar]]
  
  list(
    intercept = unname(coef(mdl)[1]),
    beta      = tt$estimate,
    beta_std  = tt$estimate * (sd(x, na.rm = TRUE) / sd(y, na.rm = TRUE)),
    se        = tt$std.error,
    ci_low    = unname(ci[1]),
    ci_high   = unname(ci[2]),
    p         = tt$p.value,
    r2        = summary(mdl)$r.squared,
    f_value   = unname(fstat["value"]),
    f_df1     = unname(fstat["numdf"]),
    f_df2     = unname(fstat["dendf"])
  )
}
s_hurst  <- get_stats(mdl_hurst,  df, col_hurst,  col_stress)
s_sampen <- get_stats(mdl_sampen, df, col_sampen, col_stress)
s_permen <- get_stats(mdl_permen, df, col_permen, col_stress)

cat(sprintf("\nHurst  --> B = %.4f, p = %.4f, R^2 = %.4f\n", s_hurst$beta,  s_hurst$p,  s_hurst$r2))
cat(sprintf("SampEn --> B = %.4f, p = %.4f, R^2 = %.4f\n", s_sampen$beta, s_sampen$p, s_sampen$r2))
cat(sprintf("PermEn --> B = %.4f, p = %.4f, R^2 = %.4f\n", s_permen$beta, s_permen$p, s_permen$r2))

# --- APA-opmaak helpers: geen voorloopnul bij p, R2, beta, echte minteken ---
fmt_num <- function(x, digits = 3) {
  sub("^-", "\u2212", sprintf(paste0("%.", digits, "f"), x))
}
fmt_no_zero <- function(x, digits = 3) {
  s <- sprintf(paste0("%.", digits, "f"), x)
  s <- sub("^(-?)0\\.", "\\1.", s)
  sub("^-", "\u2212", s)
}
fmt_p_apa <- function(p) ifelse(p < .001, "< .001", fmt_no_zero(p, 3))

# --- Statistieken als label in de scatterplots (APA 7, Engels) --------
# R^2, gestandaardiseerde beta en (ongecorrigeerde) p; R^2 en p cursief
stat_label_reg <- function(stats) {
  p_txt <- ifelse(stats$p < .001, "< .001", paste0("= ", fmt_no_zero(stats$p, 3)))
  sprintf("italic(R)^2~'= %s'*', '*beta~'= %s'*', '*italic(p)~'%s'",
          fmt_no_zero(stats$r2, 2),
          fmt_no_zero(stats$beta_std, 2),
          p_txt)
}

label_hurst  <- stat_label_reg(s_hurst)
label_sampen <- stat_label_reg(s_sampen)
label_permen <- stat_label_reg(s_permen)

# --- Samenvattingstabel (met correctie voor multiple testing) -------
summaryTbl <- tibble(
  Voorspeller = c("Hurst", "SampEn", "PermEn"),
  Beta        = c(s_hurst$beta, s_sampen$beta, s_permen$beta),
  p_waarde    = c(s_hurst$p, s_sampen$p, s_permen$p),
  R_squared   = c(s_hurst$r2, s_sampen$r2, s_permen$r2)
)

summaryTbl <- summaryTbl %>%
  mutate(
    p_bonferroni = p.adjust(p_waarde, method = "bonferroni"),
    p_FDR_BH     = p.adjust(p_waarde, method = "BH")
  )
print(summaryTbl)

write_xlsx(summaryTbl, paste0(results_dir, "Regressie_samenvatting_stress.xlsx"))
cat(sprintf("\nSamenvatting opgeslagen: %sRegressie_samenvatting_stress.xlsx\n", results_dir))

# ============================================================
# APA-TABEL: Predictor, B, beta, SE, 95%-CI, p, p (Bonferroni), R^2, F
# ============================================================
apa_stats_list <- list(Hurst = s_hurst, SampEn = s_sampen, PermEn = s_permen)

get_col <- function(f) unlist(lapply(apa_stats_list, f), use.names = FALSE)

f_df_same <- length(unique(vapply(apa_stats_list,
                                  function(s) paste(s$f_df1, s$f_df2), character(1)))) == 1
f_header  <- if (f_df_same) {
  sprintf("F(%d, %d)", apa_stats_list[[1]]$f_df1, apa_stats_list[[1]]$f_df2)
} else {
  "F"
}

apa_df <- tibble(
  Predictor = names(apa_stats_list),
  B         = get_col(function(s) fmt_num(s$beta)),
  beta      = get_col(function(s) fmt_no_zero(s$beta_std)),
  SE        = get_col(function(s) fmt_num(s$se)),
  CI        = get_col(function(s) sprintf("[%s, %s]", fmt_num(s$ci_low), fmt_num(s$ci_high))),
  p         = get_col(function(s) fmt_p_apa(s$p)),
  p_bonf    = fmt_p_apa(summaryTbl$p_bonferroni[match(names(apa_stats_list), summaryTbl$Voorspeller)]),
  R2        = get_col(function(s) fmt_no_zero(s$r2)),
  F         = get_col(function(s) {
    if (f_df_same) sprintf("%.2f", s$f_value)
    else sprintf("%.2f (%d, %d)", s$f_value, s$f_df1, s$f_df2)
  })
)

if (!toon_ongecorrigeerde_p) apa_df <- dplyr::select(apa_df, -p)

display_names <- c(Predictor = "Predictor", B = "B", beta = "\u03b2", SE = "SE",
                   CI = "95% CI", p = "p", p_bonf = "p (Bonferroni)",
                   R2 = "R\u00b2", F = f_header)

apa_tabel <- apa_df
colnames(apa_tabel) <- unname(display_names[colnames(apa_df)])

print(apa_tabel)

write_xlsx(apa_tabel, paste0(results_dir, "APA_regressietabel.xlsx"))
cat(sprintf("APA-tabel (Excel) opgeslagen: %sAPA_regressietabel.xlsx\n", results_dir))

# Als PNG-figuur, in APA-stijl (geen verticale lijnen, dunne horizontale lijnen)
apa_table_theme <- gridExtra::ttheme_minimal(
  core    = list(fg_params = list(hjust = 0.5, x = 0.5, fontsize = 11, fontfamily = "serif")),
  colhead = list(fg_params = list(hjust = 0.5, x = 0.5, fontsize = 11, fontface = "bold", fontfamily = "serif")),
  padding = unit(c(10, 6), "mm")
)

apa_table_grob <- gridExtra::tableGrob(as.data.frame(apa_tabel), rows = NULL, theme = apa_table_theme)

apa_table_grob <- gtable::gtable_add_grob(
  apa_table_grob,
  grobs = grid::segmentsGrob(x0 = unit(0, "npc"), y0 = unit(0, "npc"),
                             x1 = unit(1, "npc"), y1 = unit(0, "npc"),
                             gp = grid::gpar(lwd = 1.5)),
  t = 1, b = 1, l = 1, r = ncol(apa_table_grob)
)
apa_table_grob <- gtable::gtable_add_grob(
  apa_table_grob,
  grobs = grid::segmentsGrob(x0 = unit(0, "npc"), y0 = unit(1, "npc"),
                             x1 = unit(1, "npc"), y1 = unit(1, "npc"),
                             gp = grid::gpar(lwd = 1.5)),
  t = 1, b = 1, l = 1, r = ncol(apa_table_grob)
)
apa_table_grob <- gtable::gtable_add_grob(
  apa_table_grob,
  grobs = grid::segmentsGrob(x0 = unit(0, "npc"), y0 = unit(0, "npc"),
                             x1 = unit(1, "npc"), y1 = unit(0, "npc"),
                             gp = grid::gpar(lwd = 1)),
  t = nrow(apa_table_grob), b = nrow(apa_table_grob), l = 1, r = ncol(apa_table_grob)
)

w_in <- grid::convertWidth(sum(apa_table_grob$widths),  "in", valueOnly = TRUE) + 0.4
h_in <- grid::convertHeight(sum(apa_table_grob$heights), "in", valueOnly = TRUE) + 0.4

out_apa_table <- paste0(results_dir, "APA_regressietabel.png")
png(out_apa_table, width = w_in, height = h_in, units = "in", res = 600)
grid::grid.newpage()
grid::grid.draw(apa_table_grob)
dev.off()

cat(sprintf("APA-tabel (PNG) opgeslagen: %s\n", out_apa_table))

# ============================================================
# APA-TABEL IN WORD (.docx) -- klaar om in je thesis te plakken
# ============================================================
as_p <- flextable::as_paragraph
as_i <- flextable::as_i

ft <- flextable::flextable(as.data.frame(apa_df))

header_labels <- list(Predictor = "Voorspeller", B = "B", beta = "\u03b2", SE = "SE",
                      CI = "95% CI", p = "p", p_bonf = "p (Bonferroni)",
                      R2 = "R\u00b2", F = f_header)
header_labels <- header_labels[names(header_labels) %in% names(apa_df)]
ft <- do.call(flextable::set_header_labels, c(list(ft), header_labels))

ft <- flextable::bold(ft, part = "header", bold = FALSE)
ital_cols <- intersect(c("B", "SE", "p"), names(apa_df))
if (length(ital_cols) > 0) ft <- flextable::italic(ft, j = ital_cols, part = "header")
ft <- flextable::compose(ft, j = "R2", part = "header",
                         value = as_p(as_i("R"), "\u00b2"))
ft <- flextable::compose(ft, j = "p_bonf", part = "header",
                         value = as_p(as_i("p"), " (Bonferroni)"))
if (f_df_same) {
  ft <- flextable::compose(ft, j = "F", part = "header",
                           value = as_p(as_i("F"),
                                        sprintf("(%d, %d)", apa_stats_list[[1]]$f_df1, apa_stats_list[[1]]$f_df2)))
} else {
  ft <- flextable::compose(ft, j = "F", part = "header", value = as_p(as_i("F")))
}

ft <- flextable::border_remove(ft)
ft <- flextable::hline_top(ft,    part = "header", border = officer::fp_border(width = 1.5))
ft <- flextable::hline_bottom(ft, part = "header", border = officer::fp_border(width = 1))
ft <- flextable::hline_bottom(ft, part = "body",   border = officer::fp_border(width = 1.5))

ft <- flextable::font(ft, fontname = "Times New Roman", part = "all")
ft <- flextable::fontsize(ft, size = 11, part = "all")
ft <- flextable::align(ft, align = "center", part = "all")
ft <- flextable::align(ft, j = 1, align = "left", part = "all")
ft <- flextable::padding(ft, padding.top = 3, padding.bottom = 3, part = "all")
ft <- flextable::autofit(ft)

n_models <- c(Hurst = nobs(mdl_hurst), SampEn = nobs(mdl_sampen), PermEn = nobs(mdl_permen))
n_txt <- if (length(unique(n_models)) == 1) {
  sprintf("N = %d.", n_models[[1]])
} else {
  paste0(paste(sprintf("%s: n = %d", names(n_models), n_models), collapse = ", "), ".")
}

noot_tekst <- paste0(
  n_txt,
  " B = ongestandaardiseerde regressieco\u00ebffici\u00ebnt; \u03b2 = gestandaardiseerde regressieco\u00ebffici\u00ebnt;",
  " SE = standaardfout; CI = betrouwbaarheidsinterval.",
  " Elke complexiteitsmaat is in een apart enkelvoudig regressiemodel met stress als uitkomstvariabele getoetst.",
  " De p-waarden in de kolom \u2018p (Bonferroni)\u2019 zijn met de Bonferroni-methode gecorrigeerd voor 3 toetsen."
)

fp_nr     <- officer::fp_text(font.size = 12, bold = TRUE,   font.family = "Times New Roman")
fp_titel  <- officer::fp_text(font.size = 12, italic = TRUE, font.family = "Times New Roman")
fp_noot_i <- officer::fp_text(font.size = 10, italic = TRUE, font.family = "Times New Roman")
fp_noot   <- officer::fp_text(font.size = 10,                font.family = "Times New Roman")

doc <- officer::read_docx()
doc <- officer::body_add_fpar(doc, officer::fpar(
  officer::ftext(sprintf("Tabel %d", tabel_nummer), fp_nr)))
doc <- officer::body_add_fpar(doc, officer::fpar(
  officer::ftext(tabel_titel, fp_titel)))
doc <- flextable::body_add_flextable(doc, ft)
doc <- officer::body_add_fpar(doc, officer::fpar(
  officer::ftext("Noot. ", fp_noot_i),
  officer::ftext(noot_tekst, fp_noot)))

out_word <- paste0(results_dir, "APA_regressietabel.docx")
print(doc, target = out_word)
cat(sprintf("APA-tabel (Word) opgeslagen: %s\n", out_word))

# ============================================================
# FIGUUR 1: SCATTERPLOTS MET REGRESSIELIJN + 95%-CI (APA 7)
# In elk paneel: R^2, beta (gestandaardiseerd) en p
# ============================================================
make_scatter <- function(data, x_var, y_var, x_label, label) {
  ggplot(data, aes(x = .data[[x_var]], y = .data[[y_var]])) +
    geom_point(shape = 21, fill = kleur_punten, color = "black", size = 2.2, alpha = 0.85) +
    geom_smooth(method = "lm", formula = y ~ x, color = "black", fill = kleur_band,
                linewidth = 0.7, alpha = 0.35) +
    annotate("text", x = -Inf, y = Inf, label = label, parse = TRUE,
             hjust = -0.05, vjust = 1.4, family = "serif", size = 12 / .pt) +
    scale_y_continuous(expand = expansion(mult = c(0.05, 0.30))) +
    labs(x = x_label, y = "Stress") +
    theme_apa()
}

p_scatter_hurst  <- make_scatter(df, col_hurst,  col_stress, "DFA Scaling Exponent", label_hurst)
p_scatter_sampen <- make_scatter(df, col_sampen, col_stress, "Sample Entropy",       label_sampen)
p_scatter_permen <- make_scatter(df, col_permen, col_stress, "Permutation Entropy",  label_permen)

fig_scatter <- wrap_plots(p_scatter_hurst, p_scatter_sampen, p_scatter_permen, nrow = 1) +
  plot_annotation(tag_levels = "A")
fig_scatter

ggsave(paste0(results_dir, "Stress_regressies_scatterplots.png"), fig_scatter,
       width = 12, height = 4.2, dpi = 600, bg = "white")
cat(sprintf("Scatterplots opgeslagen: %sStress_regressies_scatterplots.png\n", results_dir))

# ============================================================
# FIGUUR 2: RESIDUEN VS FITTED (APA 7)
# ============================================================
make_resid_plot <- function(mdl) {
  rd <- tibble(fitted = fitted(mdl), resid = resid(mdl))
  ggplot(rd, aes(x = fitted, y = resid)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "black", linewidth = 0.4) +
    geom_point(shape = 21, fill = kleur_punten, color = "black", size = 2.2, alpha = 0.85) +
    labs(x = "Fitted Values", y = "Residuals") +
    theme_apa()
}

fig_resid <- wrap_plots(make_resid_plot(mdl_hurst), make_resid_plot(mdl_sampen),
                        make_resid_plot(mdl_permen), nrow = 1) +
  plot_annotation(tag_levels = "A")
fig_resid

ggsave(paste0(results_dir, "Residuendiagnostiek.png"), fig_resid,
       width = 12, height = 4.2, dpi = 600, bg = "white")
cat(sprintf("Residuenplots opgeslagen: %sResiduendiagnostiek.png\n", results_dir))

# ============================================================
# FIGUUR 3: NORMALITEIT RESIDUEN (QQ-plot + Histogram + Lilliefors)
# ============================================================
models      <- list(mdl_hurst, mdl_sampen, mdl_permen)
model_names <- c("Hurst", "SampEn", "PermEn")

normalityResults <- tibble(Model = character(), h = integer(),
                           p_waarde = double(), KSstat = double())

qq_plots   <- list()
hist_plots <- list()

for (m in seq_along(models)) {
  mdl <- models[[m]]
  res <- resid(mdl)
  res <- res[!is.na(res)]
  
  # QQ-plot
  qq_plots[[m]] <- ggplot(tibble(res = res), aes(sample = res)) +
    stat_qq(shape = 21, fill = kleur_punten, color = "black", size = 2) +
    stat_qq_line(color = "black", linewidth = 0.6) +
    labs(x = "Theoretical Quantiles", y = "Sample Quantiles") +
    theme_apa()
  
  # Histogram met normaalcurve
  hist_plots[[m]] <- ggplot(tibble(res = res), aes(x = res)) +
    geom_histogram(aes(y = after_stat(density)), bins = 15,
                   fill = kleur_staaf, color = "black", linewidth = 0.3) +
    stat_function(fun = dnorm, args = list(mean = mean(res), sd = sd(res)),
                  color = "black", linewidth = 0.6) +
    labs(x = "Residual", y = "Density") +
    theme_apa()
  
  # Lilliefors-test
  lt <- lillie.test(res)
  h  <- as.integer(lt$p.value < 0.05)
  normalityResults <- add_row(normalityResults, Model = model_names[m],
                              h = h, p_waarde = lt$p.value, KSstat = unname(lt$statistic))
  
  cat(sprintf("\n%s: Lilliefors-test - h = %d, p = %.4f, KSstat = %.4f\n",
              model_names[m], h, lt$p.value, lt$statistic))
  if (h == 1) {
    cat("   --> Residuen wijken significant af van normaliteit (p < 0.05)\n")
  } else {
    cat("   --> Geen significante afwijking van normaliteit (p >= 0.05)\n")
  }
}

# Rij 1 = QQ-plots (A-C), rij 2 = histogrammen (D-F)
fig_norm <- wrap_plots(c(qq_plots, hist_plots), nrow = 2, ncol = 3) +
  plot_annotation(tag_levels = "A")
fig_norm

ggsave(paste0(results_dir, "Normaliteit_residuen_QQplots_Histogrammen.png"), fig_norm,
       width = 12, height = 8, dpi = 600, bg = "white")
cat(sprintf("\nQQ-plots + histogrammen opgeslagen: %sNormaliteit_residuen_QQplots_Histogrammen.png\n", results_dir))

print(normalityResults)
write_xlsx(normalityResults, paste0(results_dir, "Normaliteit_residuen_Lilliefors.xlsx"))
cat(sprintf("Normaliteitstoets opgeslagen: %sNormaliteit_residuen_Lilliefors.xlsx\n", results_dir))

# ============================================================
# FIGUUR 4: CORRELATIE STRESS vs HERSENMATEN (lineair + LOESS, APA 7)
# ============================================================
brainVars <- c(col_hurst, col_sampen, col_permen)

cat(sprintf("Testen van %d hersenmaten tegen \"%s\":\n", length(brainVars), col_stress))
print(brainVars)

stat_label <- function(r, p, n) {
  sprintf("italic(r)~'= %s'*', '*italic(p)~'%s'*', '*italic(n)~'= %d'",
          fmt_no_zero(r, 2),
          ifelse(p < .001, "< .001", paste0("= ", fmt_no_zero(p, 3))),
          n)
}

resultRows <- list()
corr_plots <- list()

for (i in seq_along(brainVars)) {
  varName <- brainVars[i]
  meta    <- get_var_meta(varName)
  
  sub <- df %>% select(x = all_of(col_stress), y = all_of(varName)) %>% drop_na()
  n <- nrow(sub)
  
  if (n < 3) {
    warning(sprintf("Te weinig geldige datapunten voor %s (n=%d), overslaan.", varName, n))
    next
  }
  
  ct <- cor.test(sub$x, sub$y, method = "pearson")
  r <- unname(ct$estimate)
  p <- ct$p.value
  
  resultRows[[length(resultRows) + 1]] <- tibble(
    Hersenmaat = varName, PearsonR = r, PValue = p, N = n, Significant_p05 = p < 0.05
  )
  
  corr_plots[[i]] <- ggplot(sub, aes(x = x, y = y)) +
    geom_point(shape = 21, fill = kleur_punten, color = "black", size = 2.2, alpha = 0.85) +
    geom_smooth(method = "lm", formula = y ~ x, se = FALSE, color = "black",
                linewidth = 0.7, linetype = "solid") +
    geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = "grey40",
                linewidth = 0.6, linetype = "dashed") +
    annotate("text", x = -Inf, y = Inf, label = stat_label(r, p, n), parse = TRUE,
             hjust = -0.05, vjust = 1.4, family = "serif", size = 12 / .pt) +
    scale_y_continuous(expand = expansion(mult = c(0.05, 0.30))) +
    labs(x = "Stress", y = meta$label) +
    theme_apa()
}

fig_corr <- wrap_plots(corr_plots, nrow = 1) + plot_annotation(tag_levels = "A")
fig_corr

ggsave(paste0(corr_dir, "Correlatie_scatterplots.png"), fig_corr,
       width = 12, height = 4.2, dpi = 600, bg = "white")
cat(sprintf("\n[OK] Correlatie-scatterplots opgeslagen: %sCorrelatie_scatterplots.png\n", corr_dir))

resultTbl <- bind_rows(resultRows) %>% arrange(PValue)
print(resultTbl)

write_xlsx(resultTbl, paste0(corr_dir, "Correlatie_resultaten.xlsx"))
cat(sprintf("[OK] Overzichtstabel opgeslagen: %sCorrelatie_resultaten.xlsx\n", corr_dir))

# ============================================================
# FIGUUR 5: COOK'S DISTANCE (UITSCHIETERS, APA 7)
# ============================================================
predictorCols <- c(col_hurst, col_sampen, col_permen)
cooks_plots <- list()
cooksOutlierRows <- list()

for (m in seq_along(models)) {
  mdl <- models[[m]]
  n <- nobs(mdl)
  cooksD <- cooks.distance(mdl)
  threshold <- 4 / n
  isOutlier <- cooksD > threshold
  
  cd_df <- tibble(idx = seq_along(cooksD), cooksD = cooksD, outlier = isOutlier)
  
  cooks_plots[[m]] <- ggplot(cd_df, aes(x = idx, y = cooksD)) +
    geom_segment(aes(xend = idx, yend = 0), color = "grey50", linewidth = 0.4) +
    geom_point(aes(fill = outlier), shape = 21, color = "black", size = 2.2) +
    scale_fill_manual(values = c(`FALSE` = "white", `TRUE` = "black"), guide = "none") +
    geom_hline(yintercept = threshold, linetype = "dashed", color = "black", linewidth = 0.4) +
    annotate("text", x = Inf, y = Inf,
             label = sprintf("4/n = %s", fmt_no_zero(threshold, 3)),
             hjust = 1.05, vjust = 1.4, family = "serif", size = 12 / .pt) +
    scale_y_continuous(expand = expansion(mult = c(0.05, 0.30))) +
    labs(x = "Observation Index", y = "Cook's Distance") +
    theme_apa()
  
  outlierIdx <- which(isOutlier)
  cat(sprintf("\n%s: %d invloedrijke observatie(s) (Cook's D > %.4f)\n",
              model_names[m], length(outlierIdx), threshold))
  if (length(outlierIdx) > 0) {
    for (idx in outlierIdx) {
      participantID <- df[[col_id]][idx]
      cat(sprintf("   Rij %d (Participantnummer %s): Cook's D = %.4f (waarde %s = %.4f, %s = %.4f)\n",
                  idx, participantID, cooksD[idx],
                  predictorCols[m], df[[predictorCols[m]]][idx],
                  col_stress, df[[col_stress]][idx]))
      cooksOutlierRows[[length(cooksOutlierRows) + 1]] <- tibble(
        Model = model_names[m], RijIndex = idx, Participantnummer = participantID,
        CooksDistance = cooksD[idx], Drempel_4_over_n = threshold
      )
    }
  }
}

fig_cooks <- wrap_plots(cooks_plots, nrow = 1) + plot_annotation(tag_levels = "A")
fig_cooks

ggsave(paste0(results_dir, "CooksDistance_diagnostiek.png"), fig_cooks,
       width = 12, height = 4.2, dpi = 600, bg = "white")
cat(sprintf("\nCook's distance plots opgeslagen: %sCooksDistance_diagnostiek.png\n", results_dir))

if (length(cooksOutlierRows) > 0) {
  cooksTbl <- bind_rows(cooksOutlierRows)
  write_xlsx(cooksTbl, paste0(results_dir, "CooksDistance_uitschieters.xlsx"))
  cat(sprintf("Overzicht uitschieters opgeslagen: %sCooksDistance_uitschieters.xlsx\n", results_dir))
  
  # --- APA-tabel (Word) voor Cook's distance-uitschieters ---
  cooks_apa <- cooksTbl %>%
    transmute(
      Model             = ifelse(duplicated(Model), "", Model),
      Participantnummer = as.character(Participantnummer),
      RijIndex          = as.character(RijIndex),
      CooksD            = fmt_num(CooksDistance),
      Drempel           = fmt_num(Drempel_4_over_n)
    )
  
  ft_c <- flextable::flextable(as.data.frame(cooks_apa))
  ft_c <- flextable::set_header_labels(ft_c, Model = "Model",
                                       Participantnummer = "Participantnummer", RijIndex = "Rij",
                                       CooksD = "Cook\u2019s D", Drempel = "Drempel (4/n)")
  ft_c <- flextable::compose(ft_c, j = "CooksD", part = "header",
                             value = as_p("Cook\u2019s ", as_i("D")))
  ft_c <- flextable::compose(ft_c, j = "Drempel", part = "header",
                             value = as_p("Drempel (4/", as_i("n"), ")"))
  
  ft_c <- flextable::bold(ft_c, part = "header", bold = FALSE)
  ft_c <- flextable::border_remove(ft_c)
  ft_c <- flextable::hline_top(ft_c,    part = "header", border = officer::fp_border(width = 1.5))
  ft_c <- flextable::hline_bottom(ft_c, part = "header", border = officer::fp_border(width = 1))
  ft_c <- flextable::hline_bottom(ft_c, part = "body",   border = officer::fp_border(width = 1.5))
  ft_c <- flextable::font(ft_c, fontname = "Times New Roman", part = "all")
  ft_c <- flextable::fontsize(ft_c, size = 11, part = "all")
  ft_c <- flextable::align(ft_c, align = "center", part = "all")
  ft_c <- flextable::align(ft_c, j = 1, align = "left", part = "all")
  ft_c <- flextable::padding(ft_c, padding.top = 3, padding.bottom = 3, part = "all")
  ft_c <- flextable::autofit(ft_c)
  
  noot_cooks <- paste0(
    " Observaties met Cook\u2019s D boven de drempel 4/n (n = aantal observaties in het model) ",
    "worden als invloedrijk beschouwd. Rij = rijnummer in de dataset."
  )
  
  doc_c <- officer::read_docx()
  doc_c <- officer::body_add_fpar(doc_c, officer::fpar(
    officer::ftext(sprintf("Tabel %d", tabel_nummer + 1), fp_nr)))
  doc_c <- officer::body_add_fpar(doc_c, officer::fpar(
    officer::ftext("Invloedrijke observaties volgens Cook\u2019s distance", fp_titel)))
  doc_c <- flextable::body_add_flextable(doc_c, ft_c)
  doc_c <- officer::body_add_fpar(doc_c, officer::fpar(
    officer::ftext("Noot.", fp_noot_i),
    officer::ftext(noot_cooks, fp_noot)))
  
  out_cooks_word <- paste0(results_dir, "APA_CooksDistance_uitschieters.docx")
  print(doc_c, target = out_cooks_word)
  cat(sprintf("Cook's distance-tabel (Word) opgeslagen: %s\n", out_cooks_word))
} else {
  cat("Geen invloedrijke uitschieters gevonden in een van de drie modellen.\n")
}

# ============================================================
# GEVOELIGHEIDSANALYSE: SPEARMAN (niet-parametrisch)
# ============================================================
spearmanRows <- list()

for (v in c(col_hurst, col_sampen, col_permen)) {
  d  <- df %>% select(x = all_of(v), y = all_of(col_stress)) %>% drop_na()
  sp <- cor.test(d$x, d$y, method = "spearman", exact = FALSE)
  cat(sprintf("%s: rho = %.3f, p = %.3f\n", v, sp$estimate, sp$p.value))
  spearmanRows[[length(spearmanRows) + 1]] <- tibble(
    Maat = get_var_meta(v)$label, rho = unname(sp$estimate), p = sp$p.value, n = nrow(d)
  )
}

spearmanTbl <- bind_rows(spearmanRows) %>%
  mutate(p_bonferroni = p.adjust(p, method = "bonferroni"))
print(spearmanTbl)
write_xlsx(spearmanTbl, paste0(results_dir, "Spearman_gevoeligheidsanalyse.xlsx"))

# ============================================================
# BIJSCHRIFTEN VOOR JE DOCUMENT (APA 7, Engels)
# Plak boven de figuur: "Figure X" vet, titel cursief (Title Case);
# "Note." cursief, noot onder de figuur.
# ============================================================
cat("\n----- Captions (paste above each figure) -----\n")
cat(paste0(
  "\nFigure 1  (bold)\n",
  "Linear Regressions of the Complexity Measures on Stress  (italic)\n",
  "Note. Panels: (A) DFA scaling exponent, (B) sample entropy, (C) permutation entropy. ",
  "Lines show the linear regression line with its 95% confidence band. ",
  "R\u00b2 = proportion of variance explained; \u03b2 = standardized regression coefficient; ",
  "p = uncorrected p value.\n",
  "\nFigure 2  (bold)\n",
  "Residuals Versus Fitted Values of the Regression Models  (italic)\n",
  "Note. Panels: (A) DFA scaling exponent, (B) sample entropy, (C) permutation entropy. ",
  "The dashed line indicates zero.\n",
  "\nFigure 3  (bold)\n",
  "Normality of the Regression Residuals  (italic)\n",
  "Note. Top row: Q-Q plots of the residuals for (A) DFA scaling exponent, (B) sample entropy, ",
  "and (C) permutation entropy. Bottom row: histograms of the residuals for (D) DFA scaling exponent, ",
  "(E) sample entropy, and (F) permutation entropy, with the normal distribution curve overlaid.\n",
  "\nFigure 4  (bold)\n",
  "Association Between Stress and the Complexity Measures  (italic)\n",
  "Note. Panels: (A) DFA scaling exponent, (B) sample entropy, (C) permutation entropy. ",
  "Solid line = linear fit; dashed line = LOESS fit. ",
  "r = Pearson correlation; p = uncorrected p value.\n",
  "\nFigure 5  (bold)\n",
  "Cook's Distance for the Regression Models  (italic)\n",
  "Note. Panels: (A) DFA scaling exponent, (B) sample entropy, (C) permutation entropy. ",
  "The dashed line indicates the 4/n threshold; filled points exceed the threshold.\n"
))

cat(sprintf("\n\u2713 Klaar! Alle resultaten opgeslagen in: %s\n", results_dir))