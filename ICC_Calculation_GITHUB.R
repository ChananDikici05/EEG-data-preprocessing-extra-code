############################################################
# ICC(2,1) test-hertest (M1 vs M2)
# Hurst (DFA), PermEN, SampEN - Eyes Closed (EC) - frontaal (F)
# Output: Excel (Engelse kolomnamen) + APA 7-tabellen in Word
# (Times New Roman, Engelse tekst, geen voorloopnul bij p/ICC/r)
############################################################

library(psych)
library(readxl)
library(dplyr)
library(writexl)

for (pkg in c("officer", "flextable")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}

# ----------------------------------------------------------
# CONFIG
# ----------------------------------------------------------
input_file  <- "Pad naar de complexiteitsmaten"  # pas aan
sheet_name  <- "Werkblad in excel"
output_dir  <- "Pad voor de uitkomsten"             # pas aan
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

output_file <- paste0(output_dir, "ICC_results.xlsx")
output_word <- paste0(output_dir, "APA_ICC_tables.docx")

id_col <- "Participantnummer"

# Per maat: de kolomnaam zonder _M1 / _M2
measures <- c("Hurst_EC_F", "PermEN_EC_F", "SampEN_EC_F")

# Label per maat in de tabellen (Engels)
measure_labels <- c(Hurst_EC_F  = "DFA Scaling Exponent",
                    PermEN_EC_F = "Permutation Entropy",
                    SampEN_EC_F = "Sample Entropy")

# Wil je later ook de _M_ kolommen doen? Vul dan aan (en voeg labels toe):
# measures <- c(measures, "Hurst_EC_M", "PermEN_EC_M", "SampEN_EC_M")

# Tabelnummer van de eerste tabel in je document
tabel_nummer <- 1

# ----------------------------------------------------------
# Data inlezen en controleren
# ----------------------------------------------------------
df <- read_excel(input_file, sheet = sheet_name)

needed_cols <- c(id_col, paste0(rep(measures, each = 2), c("_M1", "_M2")))
missing_cols <- setdiff(needed_cols, names(df))
if (length(missing_cols) > 0) {
  stop("Deze kolommen ontbreken in het bestand: ",
       paste(missing_cols, collapse = ", "))
}

if (anyDuplicated(df[[id_col]]) > 0) {
  warning("Er zijn dubbele waarden in ", id_col, " - controleer je data.")
}

# Controleer dat de kolommen numeriek zijn (komma's als decimaalteken
# kunnen ervoor zorgen dat Excel-waarden als tekst worden ingelezen)
value_cols <- setdiff(needed_cols, id_col)
not_numeric <- value_cols[!sapply(df[value_cols], is.numeric)]
if (length(not_numeric) > 0) {
  stop("Deze kolommen zijn niet numeriek: ",
       paste(not_numeric, collapse = ", "))
}

# ----------------------------------------------------------
# Functie: ICC(2,1) voor één maat
# ----------------------------------------------------------
calculate_icc <- function(data, measure) {
  
  col_M1 <- paste0(measure, "_M1")
  col_M2 <- paste0(measure, "_M2")
  
  subset_data <- data %>%
    select(all_of(c(col_M1, col_M2))) %>%
    na.omit()
  
  n_participants <- nrow(subset_data)
  
  if (n_participants < 3) {
    return(data.frame(
      Measure = measure, N = n_participants,
      ICC = NA, Lower_CI = NA, Upper_CI = NA, F_value = NA, df1 = NA, df2 = NA,
      p_value = NA, Mean_diff = NA, SEM = NA, SDC = NA, SDC_pct = NA
    ))
  }
  
  icc_result <- ICC(as.data.frame(subset_data), lmer = FALSE)
  icc2_row <- icc_result$results[icc_result$results$type == "ICC2", ]
  
  # SEM en SDC
  x1 <- subset_data[[1]]
  x2 <- subset_data[[2]]
  sd_pooled <- sqrt((var(x1) + var(x2)) / 2)
  sem <- sd_pooled * sqrt(1 - icc2_row$ICC)
  sdc <- 1.96 * sqrt(2) * sem
  grand_mean <- mean(c(x1, x2))
  
  data.frame(
    Measure   = measure,
    N         = n_participants,
    ICC       = icc2_row$ICC,
    Lower_CI  = icc2_row$`lower bound`,
    Upper_CI  = icc2_row$`upper bound`,
    F_value   = icc2_row$F,
    df1       = icc2_row$df1,
    df2       = icc2_row$df2,
    p_value   = icc2_row$p,
    Mean_diff = mean(x2 - x1),              # systematische verschuiving M2 - M1
    SEM       = sem,
    SDC       = sdc,
    SDC_pct   = sdc / grand_mean * 100      # SDC als % van het gemiddelde
  )
}

# ----------------------------------------------------------
# Berekenen
# ----------------------------------------------------------
final_results <- do.call(rbind, lapply(measures, function(m) calculate_icc(df, m)))
rownames(final_results) <- NULL

print(final_results)

# ----------------------------------------------------------
# Verandering per participant t.o.v. de SDC
# ----------------------------------------------------------
individual_changes <- df %>% select(all_of(id_col))

for (m in measures) {
  col_M1 <- paste0(m, "_M1")
  col_M2 <- paste0(m, "_M2")
  sdc_m  <- final_results$SDC[final_results$Measure == m]
  
  diff_m <- df[[col_M2]] - df[[col_M1]]
  
  individual_changes[[paste0(m, "_diff")]] <- round(diff_m, 4)
  individual_changes[[paste0(m, "_beyond_SDC")]] <- ifelse(
    is.na(diff_m), NA,
    ifelse(abs(diff_m) > sdc_m, "yes", "no")
  )
}

# Samenvatting: hoeveel participanten veranderen buiten de meetfout
change_summary <- do.call(rbind, lapply(measures, function(m) {
  col_M1 <- paste0(m, "_M1")
  col_M2 <- paste0(m, "_M2")
  sdc_m  <- final_results$SDC[final_results$Measure == m]
  diff_m <- (df[[col_M2]] - df[[col_M1]])
  diff_m <- diff_m[!is.na(diff_m)]
  
  data.frame(
    Measure       = m,
    N             = length(diff_m),
    SDC           = sdc_m,
    N_increase    = sum(diff_m >  sdc_m),
    N_decrease    = sum(diff_m < -sdc_m),
    N_within_SDC  = sum(abs(diff_m) <= sdc_m),
    Pct_beyond_SDC = sum(abs(diff_m) > sdc_m) / length(diff_m) * 100
  )
}))

print(change_summary)

# ----------------------------------------------------------
# Is de spreiding in delta meer dan meetfout?
# ----------------------------------------------------------
delta_check <- do.call(rbind, lapply(measures, function(m) {
  col_M1 <- paste0(m, "_M1")
  col_M2 <- paste0(m, "_M2")
  sem_m  <- final_results$SEM[final_results$Measure == m]
  
  pair <- na.omit(df[, c(col_M1, col_M2)])
  delta <- pair[[2]] - pair[[1]]
  
  sd_delta      <- sd(delta)
  sd_noise      <- sqrt(2) * sem_m          # verwachte SD van delta bij alleen meetfout
  var_noise     <- sd_noise^2
  rel_delta     <- max(0, 1 - var_noise / var(delta))  # aandeel "echte" variantie in delta
  
  data.frame(
    Measure              = m,
    N                    = nrow(pair),
    r_M1_M2              = cor(pair[[1]], pair[[2]]),
    SD_delta             = sd_delta,
    SD_delta_noise_only  = sd_noise,
    Ratio                = sd_delta / sd_noise,
    Reliability_delta    = rel_delta
  )
}))

print(delta_check)

# ----------------------------------------------------------
# Excel-output (afgeronde waarden, Engelse kolomnamen)
# ----------------------------------------------------------
final_results_xl <- final_results %>%
  mutate(across(c(ICC, Lower_CI, Upper_CI), ~ round(.x, 3)),
         F_value = round(F_value, 2), p_value = signif(p_value, 3),
         across(c(Mean_diff, SEM, SDC), ~ round(.x, 4)), SDC_pct = round(SDC_pct, 1))
change_summary_xl <- change_summary %>%
  mutate(SDC = round(SDC, 4), Pct_beyond_SDC = round(Pct_beyond_SDC, 1))
delta_check_xl <- delta_check %>%
  mutate(r_M1_M2 = round(r_M1_M2, 3), SD_delta = round(SD_delta, 4),
         SD_delta_noise_only = round(SD_delta_noise_only, 4),
         Ratio = round(Ratio, 2), Reliability_delta = round(Reliability_delta, 3))

write_xlsx(
  list(
    ICC_SEM_SDC     = final_results_xl,
    Change_summary  = change_summary_xl,
    Delta_check     = delta_check_xl,
    Per_participant = individual_changes
  ),
  output_file
)
cat("\nExcel opgeslagen in:", output_file, "\n")

# ============================================================
# APA 7-TABELLEN IN WORD (.docx)
# ============================================================
as_p <- flextable::as_paragraph
as_i <- flextable::as_i

# APA-opmaak: geen voorloopnul, echt minteken
fmt_num <- function(x, digits = 3) sub("^-", "\u2212", sprintf(paste0("%.", digits, "f"), x))
fmt_no_zero <- function(x, digits = 3) {
  s <- sprintf(paste0("%.", digits, "f"), x)
  s <- sub("^(-?)0\\.", "\\1.", s)
  sub("^-", "\u2212", s)
}
fmt_p_apa <- function(p) ifelse(p < .001, "< .001", fmt_no_zero(p, 3))

# Opmaak van een APA-tabel (alleen horizontale lijnen, Times New Roman 11 pt)
style_apa <- function(ft) {
  ft <- flextable::bold(ft, part = "header", bold = FALSE)
  ft <- flextable::border_remove(ft)
  ft <- flextable::hline_top(ft,    part = "header", border = officer::fp_border(width = 1.5))
  ft <- flextable::hline_bottom(ft, part = "header", border = officer::fp_border(width = 1))
  ft <- flextable::hline_bottom(ft, part = "body",   border = officer::fp_border(width = 1.5))
  ft <- flextable::font(ft, fontname = "Times New Roman", part = "all")
  ft <- flextable::fontsize(ft, size = 11, part = "all")
  ft <- flextable::align(ft, align = "center", part = "all")
  ft <- flextable::align(ft, j = 1, align = "left", part = "all")
  ft <- flextable::padding(ft, padding.top = 3, padding.bottom = 3, part = "all")
  flextable::autofit(ft)
}

fp_nr     <- officer::fp_text(font.size = 12, bold = TRUE,   font.family = "Times New Roman")
fp_titel  <- officer::fp_text(font.size = 12, italic = TRUE, font.family = "Times New Roman")
fp_noot_i <- officer::fp_text(font.size = 10, italic = TRUE, font.family = "Times New Roman")
fp_noot   <- officer::fp_text(font.size = 10,                font.family = "Times New Roman")

add_apa_table <- function(doc, nr, titel, ft, noot) {
  doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(sprintf("Table %d", nr), fp_nr)))
  doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(titel, fp_titel)))
  doc <- flextable::body_add_flextable(doc, ft)
  officer::body_add_fpar(doc, officer::fpar(officer::ftext("Note. ", fp_noot_i),
                                            officer::ftext(noot, fp_noot)))
}

lab <- function(m) unname(measure_labels[m])

# --- Tabel 1: ICC, meetfout en SDC ---------------------------------
f_df_same <- nrow(unique(final_results[, c("df1", "df2")])) == 1
df1_txt <- final_results$df1[1]; df2_txt <- final_results$df2[1]

t1 <- tibble(
  Measure = lab(final_results$Measure),
  N       = as.character(final_results$N),
  ICC     = fmt_no_zero(final_results$ICC, 2),
  CI      = sprintf("[%s, %s]", fmt_no_zero(final_results$Lower_CI, 2),
                    fmt_no_zero(final_results$Upper_CI, 2)),
  F       = if (f_df_same) sprintf("%.2f", final_results$F_value) else
    sprintf("%.2f (%d, %d)", final_results$F_value, final_results$df1, final_results$df2),
  p       = fmt_p_apa(final_results$p_value),
  Mdiff   = fmt_num(final_results$Mean_diff, 3),
  SEM     = fmt_num(final_results$SEM, 3),
  SDC     = fmt_num(final_results$SDC, 3),
  SDCpct  = sprintf("%.1f", final_results$SDC_pct)
)

ft1 <- flextable::flextable(as.data.frame(t1))
ft1 <- flextable::set_header_labels(ft1, Measure = "Measure", N = "N", ICC = "ICC", CI = "95% CI",
                                    F = "F", p = "p", Mdiff = "Mean difference",
                                    SEM = "SEM", SDC = "SDC", SDCpct = "SDC (%)")
ft1 <- style_apa(ft1)
ft1 <- flextable::compose(ft1, j = "N", part = "header", value = as_p(as_i("N")))
ft1 <- flextable::compose(ft1, j = "p", part = "header", value = as_p(as_i("p")))
ft1 <- flextable::compose(ft1, j = "F", part = "header",
                          value = if (f_df_same) as_p(as_i("F"), sprintf("(%d, %d)", df1_txt, df2_txt))
                          else as_p(as_i("F")))
ft1 <- flextable::autofit(ft1)

noot1 <- paste0(
  "ICC = intraclass correlation coefficient, ICC(2,1): two-way random-effects model, single measures, ",
  "absolute agreement; CI = confidence interval; Mean difference = mean of Measurement 2 \u2212 Measurement 1; ",
  "SEM = standard error of measurement (pooled SD \u00d7 \u221a(1 \u2212 ICC)); ",
  "SDC = smallest detectable change (1.96 \u00d7 \u221a2 \u00d7 SEM); ",
  "SDC (%) = SDC as a percentage of the grand mean."
)

# --- Tabel 2: verandering t.o.v. SDC -------------------------------
t2 <- tibble(
  Measure = lab(change_summary$Measure),
  N       = as.character(change_summary$N),
  SDC     = fmt_num(change_summary$SDC, 3),
  Inc     = as.character(change_summary$N_increase),
  Dec     = as.character(change_summary$N_decrease),
  Within  = as.character(change_summary$N_within_SDC),
  Pct     = sprintf("%.1f", change_summary$Pct_beyond_SDC)
)

ft2 <- flextable::flextable(as.data.frame(t2))
ft2 <- flextable::set_header_labels(ft2, Measure = "Measure", N = "N", SDC = "SDC",
                                    Inc = "Increase", Dec = "Decrease",
                                    Within = "Within SDC", Pct = "Beyond SDC (%)")
ft2 <- style_apa(ft2)
ft2 <- flextable::compose(ft2, j = "N", part = "header", value = as_p(as_i("N")))
ft2 <- flextable::autofit(ft2)

noot2 <- paste0(
  "SDC = smallest detectable change. Increase and Decrease = number of participants whose change from ",
  "Measurement 1 to Measurement 2 exceeded the SDC upwards or downwards; Within SDC = number of participants ",
  "whose change did not exceed the SDC; Beyond SDC (%) = percentage of participants with a change larger than the SDC."
)

# --- Tabel 3: spreiding van het verschil vs. meetfout ---------------
t3 <- tibble(
  Measure = lab(delta_check$Measure),
  N       = as.character(delta_check$N),
  r       = fmt_no_zero(delta_check$r_M1_M2, 2),
  SDd     = fmt_num(delta_check$SD_delta, 3),
  SDn     = fmt_num(delta_check$SD_delta_noise_only, 3),
  Ratio   = sprintf("%.2f", delta_check$Ratio),
  Rel     = fmt_no_zero(delta_check$Reliability_delta, 2)
)

ft3 <- flextable::flextable(as.data.frame(t3))
ft3 <- flextable::set_header_labels(ft3, Measure = "Measure", N = "N", r = "r", SDd = "SD", SDn = "SD",
                                    Ratio = "Ratio", Rel = "Reliability")
ft3 <- style_apa(ft3)
ft3 <- flextable::compose(ft3, j = "N",   part = "header", value = as_p(as_i("N")))
ft3 <- flextable::compose(ft3, j = "r",   part = "header", value = as_p(as_i("r")))
ft3 <- flextable::compose(ft3, j = "SDd", part = "header",
                          value = as_p(as_i("SD"), " observed difference"))
ft3 <- flextable::compose(ft3, j = "SDn", part = "header",
                          value = as_p(as_i("SD"), " expected from measurement error"))
ft3 <- flextable::compose(ft3, j = "Rel", part = "header", value = as_p("Reliability of difference"))
ft3 <- flextable::autofit(ft3)

noot3 <- paste0(
  "r = Pearson correlation between Measurement 1 and Measurement 2; ",
  "SD observed difference = standard deviation of the difference scores (Measurement 2 \u2212 Measurement 1); ",
  "SD expected from measurement error = \u221a2 \u00d7 SEM; ",
  "Ratio = observed SD / expected SD; ",
  "Reliability of difference = 1 \u2212 (expected variance / observed variance), set to 0 when negative."
)

# --- Word-document samenstellen -----------------------------------
doc <- officer::read_docx()
doc <- add_apa_table(doc, tabel_nummer,
                     "Test\u2013Retest Reliability, Measurement Error, and Smallest Detectable Change", ft1, noot1)
doc <- officer::body_add_break(doc)
doc <- add_apa_table(doc, tabel_nummer + 1,
                     "Number of Participants With a Change Beyond the Smallest Detectable Change", ft2, noot2)
doc <- officer::body_add_break(doc)
doc <- add_apa_table(doc, tabel_nummer + 2,
                     "Spread of Difference Scores Compared With Expected Measurement Error", ft3, noot3)

print(doc, target = output_word)
cat("APA-tabellen (Word) opgeslagen in:", output_word, "\n")
cat("\nKlaar!\n")