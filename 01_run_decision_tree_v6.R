# ==============================================================================
# 01_run_decision_tree_v6.R
# Implementasi PRD ANSTAT v6 — Koherensi Regresi, Dummy Fase, & ANOVA
# Cakupan Terkonfirmasi:
#   - 3 Komoditas HS-6 : Kelapa Sawit (151190), Karet Alam (400122), Kakao (180400)
#   - 5 Prediktor      : Kurs IDR/USD, Tarif Efektif %, Minyak Brent, Indeks ONI, US INDPRO
#   - 3 Batas Fase CSV : F1 Pra-Tarif (Jan 22-Mar 25, n=39)
#                        F2 Tarif Resiprokal (Apr 25-Jan 26, n=10)
#                        F3 ART (Feb 26-Sep 26, n=8)
# Alur Pohon Keputusan:
#   - Skenario A: Regresi + Dummy Fase -> Lolos Asumsi & F Simultan -> Langsung Post-Hoc Tukey (Marginal Means)
#   - Skenario B: Regresi Tanpa Dummy  -> Lolos Asumsi & F Simultan -> Turunkan ANOVA Fase + Post-Hoc Tukey
#   - Skenario C: Fallback ANOVA (Komoditas + Fase) + Statistika Deskriptif
# ==============================================================================

suppressPackageStartupMessages({
  library(car)
  library(lmtest)
  library(sandwich)
  library(writexl)
})

base_dir <- "D:/IPB/KULIAH/S1/ANSTAT/info_v6"
out_dir  <- file.path(base_dir, "analysis_v6")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# 1. SIAPKAN DATASET TERPADU (3 KOMODITAS x 5 PREDIKTOR x 3 FASE SESUAI CSV)
d_csv <- read.csv(file.path(base_dir, "master_panel_2022_202609.csv"), colClasses = c(hs6 = "character"))
d_ext <- read.csv("D:/IPB/KULIAH/S1/ANSTAT/Tugas/iv_5/analisis_3kom_5var/master_panel_3kom_5var_2022_202609.csv",
                  colClasses = c(hs6 = "character"))

target_hs6 <- c("151190", "400122", "180400")
df <- d_csv[d_csv$hs6 %in% target_hs6, ]
ext_macro <- unique(d_ext[, c("period", "oni_index", "indpro")])
df <- merge(df, ext_macro, by = "period", all.x = TRUE)
df <- df[order(df$hs6, df$period), ]
rownames(df) <- NULL

# Pastikan urutan 3 fase persis sesuai batas CSV
fase_lvls <- c(
  "Fase 1: Pra-Tarif (Jan 22-Mar 25)",
  "Fase 2: Tarif Resiprokal (Apr 25-Jan 26)",
  "Fase 3: ART (Feb 26-Sep 26)"
)
df$regime <- factor(df$regime, levels = fase_lvls)
df$fase_short <- factor(
  ifelse(df$regime == fase_lvls[1], "F1_PraTarif",
         ifelse(df$regime == fase_lvls[2], "F2_TarifResip", "F3_ART")),
  levels = c("F1_PraTarif", "F2_TarifResip", "F3_ART")
)

kom_map <- c(
  "151190" = "Kelapa Sawit (1511.90)",
  "400122" = "Karet Alam (4001.22)",
  "180400" = "Kakao (1804.00)"
)
df$kom_label <- factor(kom_map[df$hs6], levels = unname(kom_map))

# Tambahkan transformasi ln & lag-1 (per komoditas)
lag_vec <- function(x, k = 1) c(rep(NA_real_, k), head(x, length(x) - k))
df_list <- lapply(split(df, df$hs6), function(sub) {
  sub <- sub[order(sub$period), ]
  sub$ln_qty    <- log(sub$qty_mt)
  sub$ln_kurs   <- log(sub$kurs_idr_usd)
  sub$ln_tau    <- log(1 + sub$tau_pct / 100)
  sub$ln_brent  <- log(sub$brent_usd_bbl)
  sub$ln_indpro <- log(sub$indpro)
  sub$kurs_lag1   <- lag_vec(sub$kurs_idr_usd, 1)
  sub$brent_lag1  <- lag_vec(sub$brent_usd_bbl, 1)
  sub$oni_lag1    <- lag_vec(sub$oni_index, 1)
  sub
})
df <- do.call(rbind, df_list)
rownames(df) <- NULL

write.csv(df, file.path(out_dir, "master_panel_v6_3kom_5var.csv"), row.names = FALSE)
cat("=== DATA V6 SIAP ===\n")
cat("Total baris:", nrow(df), "| Missing ONI/INDPRO:", sum(is.na(df$oni_index)), sum(is.na(df$indpro)), "\n")
print(table(df$kom_label, df$fase_short))

# Helper: hitung Max VIF ekuivalen (tangani vector VIF dan matrix GVIF dari car::vif)
calc_max_vif <- function(m) {
  v <- vif(m)
  if (is.matrix(v)) {
    # Kolom ke-3 adalah GVIF^(1/(2*Df)); kuadratkan agar setara skala VIF klasik (ambang <= 5)
    vals <- v[, 3]^2
    list(max_vif = max(vals), detail = paste(sprintf("%s=%.2f", rownames(v), vals), collapse = "; "))
  } else {
    list(max_vif = max(v), detail = paste(sprintf("%s=%.2f", names(v), v), collapse = "; "))
  }
}

# Helper: audit asumsi klasik regresi & ringkasan model
audit_lm <- function(m, kom, skenario, varian) {
  sm <- summary(m)
  fst <- sm$fstatistic
  p_f <- pf(fst[1], fst[2], fst[3], lower.tail = FALSE)
  vf  <- calc_max_vif(m)
  sw  <- shapiro.test(resid(m))
  bp  <- bptest(m)
  rst <- resettest(m, power = 2:3)
  dw  <- dwtest(m)
  bg1 <- bgtest(m, order = 1)

  # 4 asumsi pokok Kuliah 04-05 (Normal, Homosked, Linear RESET, VIF <= 5) + cek Autokorelasi DW/BG
  ok_norm <- sw$p.value >= 0.05
  ok_homo <- bp$p.value >= 0.05
  ok_lin  <- rst$p.value >= 0.05
  ok_vif  <- vf$max_vif <= 5.0
  ok_dw   <- dw$p.value >= 0.05
  ok_bg   <- bg1$p.value >= 0.05

  lolos_4 <- ok_norm && ok_homo && ok_lin && ok_vif
  lolos_5 <- lolos_4 && ok_dw

  data.frame(
    Komoditas      = as.character(kom),
    Skenario       = skenario,
    Varian         = varian,
    n              = nobs(m),
    R2             = round(sm$r.squared, 4),
    Adj_R2         = round(sm$adj.r.squared, 4),
    F_Simultan     = round(unname(fst[1]), 3),
    p_F_Simultan   = p_f,
    Sig_Simultan   = ifelse(p_f < 0.05, "YA (p<0,05)", "Tidak"),
    Shapiro_p      = sw$p.value,
    BP_p           = bp$p.value,
    RESET_p        = rst$p.value,
    Max_VIF_Eq     = round(vf$max_vif, 3),
    DW_Stat        = round(unname(dw$statistic), 3),
    DW_p           = dw$p.value,
    BG1_p          = bg1$p.value,
    Lolos_4_Asumsi = ifelse(lolos_4, "LOLOS (4/4)", "GAGAL"),
    Lolos_5_Asumsi = ifelse(lolos_5, "LOLOS (5/5)", paste0(sum(c(ok_norm, ok_homo, ok_lin, ok_vif, ok_dw)), "/5")),
    Catatan_Gagal  = paste(c(
      if (!ok_norm) "Normal",
      if (!ok_homo) "Homosked",
      if (!ok_lin)  "RESET",
      if (!ok_vif)  "VIF>5",
      if (!ok_dw)   "Autokor(DW)"
    ), collapse = ", "),
    Detail_VIF     = vf$detail,
    stringsAsFactors = FALSE
  )
}

# Helper: Post-hoc Tukey & Bonferroni langsung dari model Regresi Dummy (Estimated Marginal Means)
posthoc_from_dummy_lm <- function(m, kom, varian) {
  cf  <- coef(m)
  vc  <- vcov(m)
  dfr <- df.residual(m)
  nm2 <- "fase_shortF2_TarifResip"
  nm3 <- "fase_shortF3_ART"

  # 3 kontras antar-fase (dengan 5 kovariat makro dikendalikan konstan)
  # 1) F2 - F1 = b_F2
  # 2) F3 - F1 = b_F3
  # 3) F3 - F2 = b_F3 - b_F2
  contrasts <- list(
    list("F2 (Tarif Resip.) - F1 (Pra-Tarif)", cf[nm2], sqrt(vc[nm2, nm2])),
    list("F3 (ART) - F1 (Pra-Tarif)",          cf[nm3], sqrt(vc[nm3, nm3])),
    list("F3 (ART) - F2 (Tarif Resip.)",       cf[nm3] - cf[nm2],
         sqrt(vc[nm3, nm3] + vc[nm2, nm2] - 2 * vc[nm2, nm3]))
  )

  q_crit_tukey <- qtukey(0.95, nmeans = 3, df = dfr) / sqrt(2)
  t_crit_bonf  <- qt(1 - 0.05 / (2 * 3), df = dfr)

  rows <- lapply(contrasts, function(ct) {
    est <- unname(ct[[2]])
    se  <- unname(ct[[3]])
    t_v <- est / se
    p_raw   <- 2 * pt(abs(t_v), df = dfr, lower.tail = FALSE)
    p_tukey <- ptukey(abs(t_v) * sqrt(2), nmeans = 3, df = dfr, lower.tail = FALSE)
    p_bonf  <- min(1, p_raw * 3)
    data.frame(
      Komoditas     = as.character(kom),
      Varian        = varian,
      Kontras_Fase  = ct[[1]],
      Selisih_Est   = round(est, 4),
      SE            = round(se, 4),
      t_hitung      = round(t_v, 3),
      CI95_Tukey_Lo = round(est - q_crit_tukey * se, 4),
      CI95_Tukey_Hi = round(est + q_crit_tukey * se, 4),
      p_Tukey       = p_tukey,
      p_Bonferroni  = p_bonf,
      Sig_Tukey     = ifelse(p_tukey < 0.05, "SIGNIFIKAN (p<0,05)", "Tidak Signifikan"),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

# Helper: ekstrak koefisien & ANOVA Parsial Type II
extract_coefs_type2 <- function(m, kom, skenario, varian) {
  sm <- summary(m)$coefficients
  av <- Anova(m, type = "II")
  out <- list()
  for (i in seq_len(nrow(sm))) {
    term <- rownames(sm)[i]
    # Cocokkan ke nama baris di Type II Anova
    av_key <- if (term %in% rownames(av)) term else if (grepl("^fase_short", term)) "fase_short" else NA_character_
    f_val  <- if (!is.na(av_key)) av[av_key, "F value"] else NA_real_
    p_anv  <- if (!is.na(av_key)) av[av_key, "Pr(>F)"] else NA_real_
    out[[i]] <- data.frame(
      Komoditas   = as.character(kom),
      Skenario    = skenario,
      Varian      = varian,
      Variabel    = term,
      Koefisien   = round(sm[i, 1], 4),
      Std_Error   = round(sm[i, 2], 4),
      t_hitung    = round(sm[i, 3], 3),
      p_t_OLS     = sm[i, 4],
      F_ANOVA_T2  = round(f_val, 3),
      p_ANOVA_T2  = p_anv,
      Signifikan  = ifelse(sm[i, 4] < 0.05, "YA (p<0,05)", ifelse(sm[i, 4] < 0.10, "Marginal", "Tidak")),
      stringsAsFactors = FALSE
    )
  }
  do.call(rbind, out)
}

# ==============================================================================
# EKSEKUSI SKENARIO A (REGRESI + DUMMY FASE) & SKENARIO B (REGRESI TANPA DUMMY)
# ==============================================================================
audit_list    <- list()
coef_list     <- list()
ph_scenA_list <- list()
anova_B_list  <- list()
ph_scenB_list <- list()

for (h in target_hs6) {
  sub <- df[df$hs6 == h, ]
  sub56 <- sub[-1, ]
  kom <- as.character(sub$kom_label[1])

  # --- SKENARIO A: REGRESI + DUMMY FASE ---
  mA_lvl  <- lm(qty_mt ~ kurs_idr_usd + tau_pct + brent_usd_bbl + oni_index + indpro + fase_short, data = sub)
  mA_ln   <- lm(ln_qty ~ ln_kurs + ln_tau + ln_brent + oni_index + ln_indpro + fase_short, data = sub)
  mA_lag1 <- lm(qty_mt ~ kurs_lag1 + tau_pct + brent_lag1 + oni_lag1 + indpro + fase_short, data = sub56)

  for (info in list(
    list(mA_lvl,  "Level_t"),
    list(mA_ln,   "Log_ln_t"),
    list(mA_lag1, "Level_Lag1")
  )) {
    audit_list[[length(audit_list) + 1]]       <- audit_lm(info[[1]], kom, "Skenario_A_Dummy", info[[2]])
    coef_list[[length(coef_list) + 1]]         <- extract_coefs_type2(info[[1]], kom, "Skenario_A_Dummy", info[[2]])
    ph_scenA_list[[length(ph_scenA_list) + 1]] <- posthoc_from_dummy_lm(info[[1]], kom, info[[2]])
  }

  # --- SKENARIO B: REGRESI TANPA DUMMY FASE ---
  mB_lvl  <- lm(qty_mt ~ kurs_idr_usd + tau_pct + brent_usd_bbl + oni_index + indpro, data = sub)
  mB_ln   <- lm(ln_qty ~ ln_kurs + ln_tau + ln_brent + oni_index + ln_indpro, data = sub)
  mB_lag1 <- lm(qty_mt ~ kurs_lag1 + tau_pct + brent_lag1 + oni_lag1 + indpro, data = sub56)

  for (info in list(
    list(mB_lvl,  "Level_t"),
    list(mB_ln,   "Log_ln_t"),
    list(mB_lag1, "Level_Lag1")
  )) {
    audit_list[[length(audit_list) + 1]] <- audit_lm(info[[1]], kom, "Skenario_B_TanpaDummy", info[[2]])
    coef_list[[length(coef_list) + 1]]   <- extract_coefs_type2(info[[1]], kom, "Skenario_B_TanpaDummy", info[[2]])
  }

  # --- ANOVA FASE TURUNAN SKENARIO B (Level & ln) ---
  for (sc_info in list(list("Level_MT", sub$qty_mt), list("Log_ln", sub$ln_qty))) {
    yv <- sc_info[[2]]
    fit_av <- aov(yv ~ sub$fase_short)
    sm_av  <- summary(fit_av)[[1]]
    sw_av  <- shapiro.test(resid(fit_av))
    bt_av  <- bartlett.test(yv ~ sub$fase_short)
    lv_av  <- leveneTest(yv ~ sub$fase_short, center = median)
    w_av   <- oneway.test(yv ~ sub$fase_short, var.equal = FALSE)
    kw_av  <- kruskal.test(yv ~ sub$fase_short)

    ok_prasyarat <- (sw_av$p.value >= 0.05) && (bt_av$p.value >= 0.05)
    anova_B_list[[length(anova_B_list) + 1]] <- data.frame(
      Komoditas        = kom,
      Skala            = sc_info[[1]],
      Mean_F1          = round(mean(yv[sub$fase_short == "F1_PraTarif"]), 3),
      Mean_F2          = round(mean(yv[sub$fase_short == "F2_TarifResip"]), 3),
      Mean_F3          = round(mean(yv[sub$fase_short == "F3_ART"]), 3),
      Shapiro_p        = sw_av$p.value,
      Bartlett_p       = bt_av$p.value,
      Levene_p         = lv_av$`Pr(>F)`[1],
      Lolos_Prasyarat  = ifelse(ok_prasyarat, "LOLOS", "GAGAL"),
      ANOVA_F          = round(sm_av[1, "F value"], 4),
      ANOVA_p          = sm_av[1, "Pr(>F)"],
      Welch_p          = w_av$p.value,
      Kruskal_p        = kw_av$p.value,
      stringsAsFactors = FALSE
    )

    tk <- TukeyHSD(fit_av)[[1]]
    pt_b <- pairwise.t.test(yv, sub$fase_short, p.adjust.method = "bonferroni")$p.value
    pw_b <- suppressWarnings(pairwise.wilcox.test(yv, sub$fase_short, p.adjust.method = "bonferroni", exact = FALSE)$p.value)
    pairs <- list(
      c("F2_TarifResip-F1_PraTarif", "F2_TarifResip", "F1_PraTarif", "F2 (Tarif Resip.) - F1 (Pra-Tarif)"),
      c("F3_ART-F1_PraTarif",        "F3_ART",        "F1_PraTarif", "F3 (ART) - F1 (Pra-Tarif)"),
      c("F3_ART-F2_TarifResip",      "F3_ART",        "F2_TarifResip", "F3 (ART) - F2 (Tarif Resip.)")
    )
    for (pr in pairs) {
      ph_scenB_list[[length(ph_scenB_list) + 1]] <- data.frame(
        Komoditas     = kom,
        Skala         = sc_info[[1]],
        Kontras_Fase  = pr[4],
        Selisih_Mean  = round(tk[pr[1], "diff"], 3),
        CI95_Tukey_Lo = round(tk[pr[1], "lwr"], 3),
        CI95_Tukey_Hi = round(tk[pr[1], "upr"], 3),
        p_Tukey       = tk[pr[1], "p adj"],
        p_Bonferroni  = pt_b[pr[2], pr[3]],
        p_Wilcox_Bonf = pw_b[pr[2], pr[3]],
        Sig_Tukey     = ifelse(tk[pr[1], "p adj"] < 0.05, "SIGNIFIKAN (p<0,05)", "Tidak Signifikan"),
        stringsAsFactors = FALSE
      )
    }
  }
}

df_audit    <- do.call(rbind, audit_list)
df_coef     <- do.call(rbind, coef_list)
df_ph_A     <- do.call(rbind, ph_scenA_list)
df_anova_B  <- do.call(rbind, anova_B_list)
df_ph_B     <- do.call(rbind, ph_scenB_list)

# ==============================================================================
# EKSEKUSI SKENARIO C: FALLBACK TWO-WAY ANOVA (KOMODITAS + FASE) & DESKRIPTIF
# ==============================================================================
mC_lvl_add <- aov(qty_mt ~ kom_label + fase_short, data = df)
mC_lvl_int <- aov(qty_mt ~ kom_label * fase_short, data = df)
mC_ln_add  <- aov(ln_qty ~ kom_label + fase_short, data = df)
mC_ln_int  <- aov(ln_qty ~ kom_label * fase_short, data = df)

scenC_rows <- list()
for (c_info in list(
  list("Level_Aditif",    mC_lvl_add, df$qty_mt),
  list("Level_Interaksi", mC_lvl_int, df$qty_mt),
  list("Ln_Aditif",       mC_ln_add,  df$ln_qty),
  list("Ln_Interaksi",    mC_ln_int,  df$ln_qty)
)) {
  fit <- c_info[[2]]
  sm  <- summary(fit)[[1]]
  sw  <- shapiro.test(resid(fit))
  lv  <- leveneTest(c_info[[3]] ~ interaction(df$kom_label, df$fase_short), center = median)
  for (rn in trimws(rownames(sm))) {
    if (rn == "Residuals") next
    scenC_rows[[length(scenC_rows) + 1]] <- data.frame(
      Model_Skenario_C = c_info[[1]],
      Sumber           = rn,
      df               = sm[rn, "Df"],
      F_value          = round(sm[rn, "F value"], 4),
      p_value          = sm[rn, "Pr(>F)"],
      Shapiro_Res_p    = sw$p.value,
      Levene_Sel_p     = lv$`Pr(>F)`[1],
      stringsAsFactors = FALSE
    )
  }
}
df_scenC <- do.call(rbind, scenC_rows)

# Statistika Deskriptif Lengkap per Komoditas x Fase
desc_rows <- list()
for (k in levels(df$kom_label)) {
  for (f_lv in levels(df$fase_short)) {
    sub <- df[df$kom_label == k & df$fase_short == f_lv, ]
    desc_rows[[length(desc_rows) + 1]] <- data.frame(
      Komoditas    = k,
      Fase         = f_lv,
      n            = nrow(sub),
      Mean_MT      = round(mean(sub$qty_mt), 1),
      SD_MT        = round(sd(sub$qty_mt), 1),
      CV_Persen    = round(100 * sd(sub$qty_mt) / mean(sub$qty_mt), 1),
      Median_MT    = round(median(sub$qty_mt), 1),
      Min_MT       = round(min(sub$qty_mt), 1),
      Max_MT       = round(max(sub$qty_mt), 1),
      Mean_Tarif   = round(mean(sub$tau_pct), 2),
      Mean_Kurs    = round(mean(sub$kurs_idr_usd), 0),
      Mean_Brent   = round(mean(sub$brent_usd_bbl), 2),
      Mean_ONI     = round(mean(sub$oni_index), 2),
      Mean_INDPRO  = round(mean(sub$indpro), 2),
      stringsAsFactors = FALSE
    )
  }
}
df_desc <- do.call(rbind, desc_rows)

# Simpan ke CSV & Excel
write.csv(df_audit,   file.path(out_dir, "01_audit_asumsi_skenario_A_vs_B.csv"), row.names = FALSE)
write.csv(df_coef,    file.path(out_dir, "02_koefisien_dan_anova_parsial.csv"), row.names = FALSE)
write.csv(df_ph_A,    file.path(out_dir, "03_posthoc_tukey_skenario_A_dummy.csv"), row.names = FALSE)
write.csv(df_anova_B, file.path(out_dir, "04_anova_fase_turunan_skenario_B.csv"), row.names = FALSE)
write.csv(df_ph_B,    file.path(out_dir, "05_posthoc_tukey_skenario_B.csv"), row.names = FALSE)
write.csv(df_scenC,   file.path(out_dir, "06_fallback_skenario_C_twoway_anova.csv"), row.names = FALSE)
write.csv(df_desc,    file.path(out_dir, "07_statistika_deskriptif_komoditas_fase.csv"), row.names = FALSE)

write_xlsx(
  list(
    "Audit_Asumsi_A_vs_B"     = df_audit,
    "Koefisien_dan_ANOVA_T2"  = df_coef,
    "PostHoc_SkenarioA_Dummy" = df_ph_A,
    "ANOVA_Turunan_SkenarioB" = df_anova_B,
    "PostHoc_SkenarioB"       = df_ph_B,
    "Fallback_SkenarioC_2Way" = df_scenC,
    "Deskriptif_Komoditas"    = df_desc
  ),
  file.path(out_dir, "Hasil_Decision_Tree_ANSTAT_v6.xlsx")
)

cat("\n=== 1. AUDIT ASUMSI & UJI F SIMULTAN: SKENARIO A (DUMMY) vs SKENARIO B (TANPA DUMMY) ===\n")
print(df_audit[, c("Komoditas", "Skenario", "Varian", "Adj_R2", "p_F_Simultan", "Max_VIF_Eq", "Lolos_4_Asumsi", "Lolos_5_Asumsi", "Catatan_Gagal")], row.names = FALSE)

cat("\n=== 2. POST-HOC TUKEY LANGSUNG DARI SKENARIO A (LEVEL t) ===\n")
print(subset(df_ph_A, Varian == "Level_t")[, c("Komoditas", "Kontras_Fase", "Selisih_Est", "t_hitung", "p_Tukey", "p_Bonferroni", "Sig_Tukey")], row.names = FALSE)

cat("\n=== 3. ANOVA FASE TURUNAN SKENARIO B (LEVEL MT) ===\n")
print(subset(df_anova_B, Skala == "Level_MT")[, c("Komoditas", "Mean_F1", "Mean_F2", "Mean_F3", "Shapiro_p", "Bartlett_p", "Lolos_Prasyarat", "ANOVA_F", "ANOVA_p", "Kruskal_p")], row.names = FALSE)

cat("\n=== 4. FALLBACK SKENARIO C (TWO-WAY ANOVA: KOMODITAS x FASE) ===\n")
print(df_scenC, row.names = FALSE)
