## ============================================================
## Lineaire regressies: DeltaHurst/DFA, DeltaSampEn, DeltaPermEn -> DeltaStress (M2 - M1)
## Hoofdmodel per maat:  DeltaStress = b0 + b1 x DeltaComplexity
## Robuustheid:          + Complexity M1 (beginniveau / grenseffecten)
##                       + Stress M1 (= Stress M2 als uitkomst, b voor Stress M1 vrij geschat)
##
## Zelfde output als het stress-regressiescript:
## APA 7: alle FIGUREN in grijstinten, Times New Roman 12 pt, Engelse tekst,
## geen titels in de afbeelding (nummer + titel komen boven de figuur in je
## document), panelen gelabeld met A, B, C, ...
##
## In de figuren heet de Hurst-maat "DFA Scaling Exponent".
## In de scatterplots (Figuur 1) staan R^2, gestandaardiseerde beta en p
## (APA 7, zonder voorloopnul).
## Het script print aan het einde kant-en-klare Engelse bijschriften.
##
## Participanten: niemand wordt op ID uitgesloten. Alleen participanten
## zonder complete M1 en M2 vallen af (een verschilscore vereist beide).
## ============================================================

# --- Packages -------------------------------------------------
if (!require(pacman)) install.packages("pacman")
pacman::p_load(tidyverse, readxl, writexl, patchwork, nortest, broom, gridExtra, grid)

for (pkg in c("officer", "flextable", "gtable")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}

# --- INSTELLINGEN -----------------------------------------------
excel_file <- "Pad naar bestand met de data"
sheet_name <- "Excel werkblad"

col_id        <- "Participantnummer"
col_stress_m1 <- "Stress_M1"
col_stress_m2 <- "Stress_M2"

maten <- list(
  Hurst  = list(base = "Hurst_EC_F",  label = "DFA Scaling Exponent"),
  SampEn = list(base = "SampEN_EC_F", label = "Sample Entropy"),
  PermEn = list(base = "PermEN_EC_F", label = "Permutation Entropy")
)

label_y <- "\u0394Stress"

results_dir <- "Pad voor de uitkomsten"
if (!dir.exists(results_dir)) dir.create(results_dir, recursive = TRUE)

# Correlatie-figuren in een eigen submap (zodat de stress-versie niet wordt overschreven)
corr_dir <- paste0(results_dir, "Correlatie_plots/")
if (!dir.exists(corr_dir)) dir.create(corr_dir, recursive = TRUE)

# Toon naast de Bonferroni-gecorrigeerde p ook de ongecorrigeerde p? (TRUE/FALSE)
toon_ongecorrigeerde_p <- TRUE
# Tabelnummer en titel in het Word-bestand
tabel_nummer <- 1
tabel_titel  <- "Lineaire regressies van verandering in stress op veranderingen in complexiteitsmaten"

# --- Participanten die worden uitgesloten (op ID) -------------------
# Op dit moment wordt NIEMAND uitgesloten (lege vector).
# Wil je de uitsluiting later weer aanzetten? Vervang de laatste regel door:
# excluded_ids <- c("MECS_021", "MECS_026", "MECS_035", "MECS_037",
#                    "MECS_042", "MECS_022", "MECS_030", "MECS_028")
excluded_ids <- character(0)

# --- Kleuren voor de figuren (APA: grijstinten) --------------------
kleur_punten <- "grey60"   # datapunten
kleur_band   <- "grey70"   # betrouwbaarheidsband
kleur_staaf  <- "grey75"   # histogram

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

# --- DATA INLADEN -----------------------------------------------
df_all <- read_excel(excel_file, sheet = sheet_name)
cat(sprintf("Data ingeladen: %d participanten\n", nrow(df_all)))

needed <- c(col_id, col_stress_m1, col_stress_m2,
            unlist(lapply(maten, function(m) paste0(m$base, c("_M1", "_M2")))))
missing_cols <- setdiff(needed, names(df_all))
if (length(missing_cols) > 0) {
  stop("Ontbrekende kolommen in Excel: ", paste(missing_cols, collapse = ", "))
}

# --- Uitsluiten op ID (indien ingesteld) ------------------------------
niet_gevonden <- setdiff(excluded_ids, df_all[[col_id]])
if (length(niet_gevonden) > 0) {
  warning(sprintf("De volgende participantnummers uit 'excluded_ids' zijn niet gevonden in de data: %s",
                  paste(niet_gevonden, collapse = ", ")))
}
df <- df_all %>% filter(!(.data[[col_id]] %in% excluded_ids))

n_excl <- length(excluded_ids) - length(niet_gevonden)
if (n_excl == 0) {
  cat("\nGeen participanten uitgesloten op basis van ID.\n")
} else {
  cat(sprintf("\n%d participant(en) uitgesloten: %s\n", n_excl,
              paste(setdiff(excluded_ids, niet_gevonden), collapse = ", ")))
}
cat(sprintf("Participanten na ID-uitsluiting: %d (van oorspronkelijk %d)\n",
            nrow(df), nrow(df_all)))

# --- Data per maat: DeltaComplexity en DeltaStress -------------------------
prep_data <- function(base) {
  df %>%
    transmute(
      id = .data[[col_id]],
      s1 = .data[[col_stress_m1]], s2 = .data[[col_stress_m2]],
      c1 = .data[[paste0(base, "_M1")]], c2 = .data[[paste0(base, "_M2")]]
    ) %>%
    mutate(dC = c2 - c1, dS = s2 - s1) %>%
    drop_na()
}
dat <- lapply(maten, function(m) prep_data(m$base))

# Verlies door ontbrekende data (een verschilscore vereist M1 en M2)
for (nm in names(dat)) {
  cat(sprintf("%s: n = %d in analyse (%d zonder complete M1 en M2 weggelaten)\n",
              nm, nrow(dat[[nm]]), nrow(df) - nrow(dat[[nm]])))
}

# ============================================================
# REGRESSIES
# ============================================================
mdl_main <- lapply(dat, function(d) lm(dS ~ dC, data = d))              # hoofdmodel
mdl_sens <- lapply(dat, function(d) lm(dS ~ dC + c1, data = d))         # + Complexity M1
mdl_ancv <- lapply(dat, function(d) lm(s2 ~ dC + s1, data = d))         # Stress M1 als vrije covariaat

for (nm in names(maten)) {
  cat(sprintf("\n===== \u0394%s -> %s (n = %d) =====\n", nm, label_y, nrow(dat[[nm]])))
  print(summary(mdl_main[[nm]]))
}

models      <- unname(mdl_main)            # in volgorde Hurst, SampEn, PermEn
model_names <- paste0("\u0394", names(maten))

# --- Coefficienten extraheren -------------------------------------
# "beta" = ongestandaardiseerde helling (B); "beta_std" = gestandaardiseerde beta
get_stats <- function(mdl, d) {
  tt    <- tidy(mdl, conf.int = TRUE) %>% filter(term == "dC")
  fstat <- summary(mdl)$fstatistic   # c(value, numdf, dendf)
  list(
    intercept = unname(coef(mdl)[1]),
    beta      = tt$estimate,
    beta_std  = tt$estimate * sd(d$dC) / sd(d$dS),
    se        = tt$std.error,
    ci_low    = tt$conf.low,
    ci_high   = tt$conf.high,
    p         = tt$p.value,
    r2        = summary(mdl)$r.squared,
    f_value   = unname(fstat["value"]),
    f_df1     = unname(fstat["numdf"]),
    f_df2     = unname(fstat["dendf"]),
    n         = nrow(d)
  )
}
stats <- mapply(get_stats, mdl_main, dat, SIMPLIFY = FALSE)

for (nm in names(stats)) {
  s <- stats[[nm]]
  cat(sprintf("\u0394%s --> B = %.4f, p = %.4f, R^2 = %.4f\n", nm, s$beta, s$p, s$r2))
}

# --- Statistieken als label in de scatterplots (APA 7, Engels) --------
# R^2, gestandaardiseerde beta en (ongecorrigeerde) p; R^2 en p cursief
stat_label_reg <- function(s) {
  p_txt <- ifelse(s$p < .001, "< .001", paste0("= ", fmt_no_zero(s$p, 3)))
  sprintf("italic(R)^2~'= %s'*', '*beta~'= %s'*', '*italic(p)~'%s'",
          fmt_no_zero(s$r2, 2),
          fmt_no_zero(s$beta_std, 2),
          p_txt)
}
labels_reg <- lapply(stats, stat_label_reg)

# --- Samenvattingstabel (met correctie voor multiple testing) -------
summaryTbl <- tibble(
  Voorspeller = paste0("\u0394", names(stats)),
  n           = sapply(stats, `[[`, "n"),
  Beta        = sapply(stats, `[[`, "beta"),
  p_waarde    = sapply(stats, `[[`, "p"),
  R_squared   = sapply(stats, `[[`, "r2")
) %>%
  mutate(p_bonferroni = p.adjust(p_waarde, "bonferroni"),
         p_FDR_BH     = p.adjust(p_waarde, "BH"))
print(summaryTbl)
write_xlsx(summaryTbl, paste0(results_dir, "Regressie_samenvatting_deltaStress.xlsx"))
cat(sprintf("\nSamenvatting opgeslagen: %sRegressie_samenvatting_deltaStress.xlsx\n", results_dir))

# --- Robuustheidsmodellen naast het hoofdmodel ---------------------
extract_dC <- function(mdl, model_naam, maat) {
  tidy(mdl, conf.int = TRUE) %>% filter(term == "dC") %>%
    transmute(Maat = maat, Model = model_naam, B = estimate, SE = std.error,
              CI_low = conf.low, CI_high = conf.high, p = p.value)
}
vergelijk <- bind_rows(lapply(names(maten), function(nm) {
  bind_rows(
    extract_dC(mdl_main[[nm]], "dStress ~ dC (hoofdmodel)",              nm),
    extract_dC(mdl_sens[[nm]], "dStress ~ dC + Complexity M1",           nm),
    extract_dC(mdl_ancv[[nm]], "Stress M2 ~ dC + Stress M1",             nm)
  )
}))
print(vergelijk)
write_xlsx(vergelijk, paste0(results_dir, "Modelvergelijking_deltaStress.xlsx"))

# ============================================================
# APA-TABEL: Predictor, B, beta, SE, 95%-CI, p, p (Bonferroni), R^2, F
# ============================================================
apa_stats_list <- stats
get_col <- function(f) unlist(lapply(apa_stats_list, f), use.names = FALSE)

f_df_same <- length(unique(vapply(apa_stats_list,
                                  function(s) paste(s$f_df1, s$f_df2), character(1)))) == 1
f_header  <- if (f_df_same) {
  sprintf("F(%d, %d)", apa_stats_list[[1]]$f_df1, apa_stats_list[[1]]$f_df2)
} else {
  "F"
}

apa_df <- tibble(
  Predictor = paste0("\u0394", names(apa_stats_list)),
  B         = get_col(function(s) fmt_num(s$beta)),
  beta      = get_col(function(s) fmt_no_zero(s$beta_std)),
  SE        = get_col(function(s) fmt_num(s$se)),
  CI        = get_col(function(s) sprintf("[%s, %s]", fmt_num(s$ci_low), fmt_num(s$ci_high))),
  p         = get_col(function(s) fmt_p_apa(s$p)),
  p_bonf    = fmt_p_apa(summaryTbl$p_bonferroni[match(paste0("\u0394", names(apa_stats_list)),
                                                      summaryTbl$Voorspeller)]),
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

write_xlsx(apa_tabel, paste0(results_dir, "APA_regressietabel_deltaStress.xlsx"))
cat(sprintf("APA-tabel (Excel) opgeslagen: %sAPA_regressietabel_deltaStress.xlsx\n", results_dir))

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

out_apa_table <- paste0(results_dir, "APA_regressietabel_deltaStress.png")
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

n_models <- sapply(models, nobs)
names(n_models) <- model_names
n_txt <- if (length(unique(n_models)) == 1) {
  sprintf("N = %d.", n_models[[1]])
} else {
  paste0(paste(sprintf("%s: n = %d", names(n_models), n_models), collapse = ", "), ".")
}

noot_tekst <- paste0(
  n_txt,
  " \u0394 = verandering tussen meetmoment 1 en 2 (M2 \u2212 M1).",
  " B = ongestandaardiseerde regressieco\u00ebffici\u00ebnt; \u03b2 = gestandaardiseerde regressieco\u00ebffici\u00ebnt;",
  " SE = standaardfout; CI = betrouwbaarheidsinterval.",
  " Elke verandering in een complexiteitsmaat is in een apart enkelvoudig regressiemodel met verandering in stress als uitkomstvariabele getoetst.",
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

out_word <- paste0(results_dir, "APA_regressietabel_deltaStress.docx")
print(doc, target = out_word)
cat(sprintf("APA-tabel (Word) opgeslagen: %s\n", out_word))

# ============================================================
# FIGUUR 1: SCATTERPLOTS MET REGRESSIELIJN + 95%-CI (APA 7)
# In elk paneel: R^2, beta (gestandaardiseerd) en p
# ============================================================
make_scatter <- function(d, x_label, label) {
  ggplot(d, aes(x = dC, y = dS)) +
    geom_point(shape = 21, fill = kleur_punten, color = "black", size = 2.2, alpha = 0.85) +
    geom_smooth(method = "lm", formula = y ~ x, color = "black", fill = kleur_band,
                linewidth = 0.7, alpha = 0.35) +
    annotate("text", x = -Inf, y = Inf, label = label, parse = TRUE,
             hjust = -0.05, vjust = 1.4, family = "serif", size = 12 / .pt) +
    scale_y_continuous(expand = expansion(mult = c(0.05, 0.30))) +
    labs(x = x_label, y = label_y) +
    theme_apa()
}

sc <- lapply(names(maten), function(nm)
  make_scatter(dat[[nm]], sprintf("\u0394 %s", maten[[nm]]$label), labels_reg[[nm]]))

fig_scatter <- wrap_plots(sc, nrow = 1) + plot_annotation(tag_levels = "A")
fig_scatter

ggsave(paste0(results_dir, "DeltaStress_regressies_scatterplots.png"), fig_scatter,
       width = 12, height = 4.2, dpi = 600, bg = "white")
cat(sprintf("Scatterplots opgeslagen: %sDeltaStress_regressies_scatterplots.png\n", results_dir))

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

fig_resid <- wrap_plots(lapply(models, make_resid_plot), nrow = 1) +
  plot_annotation(tag_levels = "A")
fig_resid

ggsave(paste0(results_dir, "Residuendiagnostiek_deltaStress.png"), fig_resid,
       width = 12, height = 4.2, dpi = 600, bg = "white")
cat(sprintf("Residuenplots opgeslagen: %sResiduendiagnostiek_deltaStress.png\n", results_dir))

# ============================================================
# FIGUUR 3: NORMALITEIT RESIDUEN (QQ-plot + Histogram + Lilliefors)
# ============================================================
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
fig_norm