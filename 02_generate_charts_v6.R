# Pure Base R Publication Chart Generator (Zero external DLL dependencies)
base_dir  <- "D:/IPB/KULIAH/S1/ANSTAT/info_v6/analysis_v6"
chart_dir <- file.path(base_dir, "charts")
dir.create(chart_dir, showWarnings = FALSE, recursive = TRUE)

df <- read.csv(file.path(base_dir, "master_panel_v6_3kom_5var.csv"), stringsAsFactors = FALSE)
df$date <- as.Date(df$date)

tuk_b <- read.csv(file.path(base_dir, "05_posthoc_tukey_skenario_B.csv"), stringsAsFactors = FALSE)
tuk_a <- read.csv(file.path(base_dir, "03_posthoc_tukey_skenario_A_dummy.csv"), stringsAsFactors = FALSE)

fmt_id <- function(x, digits = 0) {
  formatC(round(x, digits), format = "f", digits = digits, big.mark = ".", decimal.mark = ",")
}

col_navy  <- "#0F2942"
col_f1    <- "#1D4E89"
col_f2    <- "#D97706"
col_f3    <- "#C0392B"
col_teal  <- "#0E7C66"
col_slate <- "#64748B"
col_grid  <- "#E2E8F0"

fase_col_vec <- function(f) {
  ifelse(f == "F1_PraTarif", col_f1, ifelse(f == "F2_TarifResip", col_f2, col_f3))
}

# ==============================================================================
# FIG 1: Tren Volume Ekspor 3 Komoditas per Fase + Garis Rata-Rata Fase
# ==============================================================================
png(file.path(chart_dir, "fig1_tren_3komoditas_fase.png"), width = 3100, height = 1020, res = 260, bg = "white")
par(mfrow = c(1, 3), mar = c(3.5, 5.4, 3.6, 1.1), oma = c(2.4, 0.8, 2.8, 0.4), family = "sans")

kom_order <- c("Karet Alam (4001.22)", "Kelapa Sawit (1511.90)", "Kakao (1804.00)")
kom_sub   <- c(
  "LOLOS 5/5 Asumsi & F Simultan -> Lanjut ANOVA",
  "Gagal RESET & DW -> Disajikan Deskriptif",
  "F Simultan Tidak Sig. -> Disajikan Deskriptif"
)
kom_badge_col <- c("#0E7C66", "#B45309", "#64748B")

for (i in seq_along(kom_order)) {
  sub <- df[df$kom_label == kom_order[i], ]
  sub <- sub[order(sub$date), ]
  yl  <- range(sub$qty_mt, na.rm = TRUE)
  ypad <- diff(yl) * 0.14
  ylim_use <- c(max(0, yl[1] - ypad * 0.4), yl[2] + ypad)

  plot(sub$date, sub$qty_mt, type = "n", ylim = ylim_use,
       xlab = "", ylab = "", axes = FALSE, main = "")
  if (i == 1) mtext("Volume Ekspor (MT)", side = 2, line = 4.1, cex = 0.88, font = 2, col = "#1E293B")

  # Shaded phase backgrounds
  usr <- par("usr")
  rect(as.Date("2025-03-16"), usr[3], as.Date("2026-01-16"), usr[4], col = "#FEF3C7", border = NA)
  rect(as.Date("2026-01-16"), usr[3], as.Date("2026-09-25"), usr[4], col = "#FEE2E2", border = NA)

  # Horizontal grid
  yticks <- pretty(ylim_use, n = 5)
  abline(h = yticks, col = col_grid, lty = 1, lwd = 0.7)
  abline(v = as.Date("2025-03-16"), col = "#B45309", lty = 2, lwd = 1.0)
  abline(v = as.Date("2026-01-16"), col = "#B91C1C", lty = 2, lwd = 1.0)

  # Line & points
  lines(sub$date, sub$qty_mt, col = col_navy, lwd = 1.6)
  points(sub$date, sub$qty_mt, pch = 19, cex = 0.72, col = fase_col_vec(sub$fase_short))

  # Phase mean segments
  for (fn in c("F1_PraTarif", "F2_TarifResip", "F3_ART")) {
    sf <- sub[sub$fase_short == fn, ]
    ym_val <- mean(sf$qty_mt, na.rm = TRUE)
    segments(min(sf$date), ym_val, max(sf$date), ym_val,
             col = fase_col_vec(fn), lwd = 2.6)
  }

  # Axes
  axis(2, at = yticks, labels = fmt_id(yticks, 0), las = 1, cex.axis = 0.85, col = "#94A3B8", col.axis = "#334155")
  xticks <- as.Date(c("2022-01-01", "2023-01-01", "2024-01-01", "2025-01-01", "2026-01-01"))
  axis(1, at = xticks, labels = format(xticks, "%Y"), cex.axis = 0.85, col = "#94A3B8", col.axis = "#334155")
  box(col = "#CBD5E1")

  mtext(kom_order[i], side = 3, line = 1.7, font = 2, cex = 0.98, col = col_navy)
  mtext(kom_sub[i],   side = 3, line = 0.45, font = 2, cex = 0.76, col = kom_badge_col[i])
}

mtext("Dinamika Volume Ekspor Bulanan ke AS per Komoditas (Jan 2022 – Sep 2026, N = 57/Komoditas)",
      outer = TRUE, side = 3, line = 1.1, font = 2, cex = 1.15, col = col_navy)
mtext("Garis tebal horizontal = rata-rata tiap fase  |  Latar kuning = F2 Tarif Resiprokal (Apr 25–Jan 26)  |  Latar merah muda = F3 ART (Feb–Sep 26)",
      outer = TRUE, side = 3, line = -0.1, font = 1, cex = 0.82, col = "#475569")

par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)
plot(0, 0, type = "n", bty = "n", xaxt = "n", yaxt = "n")
legend("bottom", horiz = TRUE, bty = "n", cex = 0.92,
       legend = c("F1 Pra-Tarif (n=39)", "F2 Tarif Resiprokal (n=10)", "F3 ART (n=8)"),
       col = c(col_f1, col_f2, col_f3), pch = 19, lwd = 2.5, inset = c(0, 0.01))
dev.off()

# ==============================================================================
# FIG 2: Karet Alam — Driver Utama Kurs IDR/USD & Indeks ONI (Diwarnai per Fase)
# ==============================================================================
karet <- df[df$kom_label == "Karet Alam (4001.22)", ]

png(file.path(chart_dir, "fig2_karet_driver_kurs_oni.png"), width = 2500, height = 1120, res = 260, bg = "white")
par(mfrow = c(1, 2), mar = c(4.3, 5.5, 3.6, 1.6), oma = c(2.0, 0.3, 1.4, 0.3), family = "sans")

# Panel A: Kurs
plot(karet$kurs_idr_usd, karet$qty_mt, type = "n", axes = FALSE,
     xlab = "Kurs Rupiah (IDR / USD)", ylab = "")
mtext("Volume Ekspor Karet (MT)", side = 2, line = 4.1, cex = 0.88, font = 2, col = "#1E293B")
yticks <- pretty(karet$qty_mt, n = 5)
xticks <- pretty(karet$kurs_idr_usd, n = 5)
abline(h = yticks, col = col_grid, lwd = 0.7)
abline(v = xticks, col = col_grid, lwd = 0.7)

m_k <- lm(qty_mt ~ kurs_idr_usd, data = karet)
xg  <- seq(min(karet$kurs_idr_usd), max(karet$kurs_idr_usd), length.out = 80)
pr  <- predict(m_k, newdata = data.frame(kurs_idr_usd = xg), interval = "confidence")
polygon(c(xg, rev(xg)), c(pr[, "lwr"], rev(pr[, "upr"])), col = adjustcolor("#94A3B8", 0.25), border = NA)
lines(xg, pr[, "fit"], col = col_navy, lwd = 2.2)
points(karet$kurs_idr_usd, karet$qty_mt, pch = 19, cex = 1.05, col = fase_col_vec(karet$fase_short))

axis(1, at = xticks, labels = fmt_id(xticks, 0), cex.axis = 0.85, col = "#94A3B8", col.axis = "#334155")
axis(2, at = yticks, labels = fmt_id(yticks, 0), las = 1, cex.axis = 0.85, col = "#94A3B8", col.axis = "#334155")
box(col = "#CBD5E1")
mtext("A. Kurs IDR/USD vs Volume Karet", side = 3, line = 1.6, font = 2, cex = 1.0, col = col_navy)
mtext("b = -5,38 MT/Rp (p = 0,0047**)  |  F2 & F3 di kurs lemah",
      side = 3, line = 0.4, cex = 0.75, col = "#475569")

# Panel B: ONI
plot(karet$oni_index, karet$qty_mt, type = "n", axes = FALSE,
     xlab = "Oceanic Nino Index (ONI, °C)", ylab = "")
xticks2 <- pretty(karet$oni_index, n = 5)
abline(h = yticks, col = col_grid, lwd = 0.7)
abline(v = xticks2, col = col_grid, lwd = 0.7)
abline(v = 0, col = "#94A3B8", lty = 3, lwd = 1.0)

m_o <- lm(qty_mt ~ oni_index, data = karet)
xg2 <- seq(min(karet$oni_index), max(karet$oni_index), length.out = 80)
pr2 <- predict(m_o, newdata = data.frame(oni_index = xg2), interval = "confidence")
polygon(c(xg2, rev(xg2)), c(pr2[, "lwr"], rev(pr2[, "upr"])), col = adjustcolor(col_teal, 0.18), border = NA)
lines(xg2, pr2[, "fit"], col = col_teal, lwd = 2.2)
points(karet$oni_index, karet$qty_mt, pch = 19, cex = 1.05, col = fase_col_vec(karet$fase_short))

axis(1, at = xticks2, labels = fmt_id(xticks2, 1), cex.axis = 0.85, col = "#94A3B8", col.axis = "#334155")
axis(2, at = yticks, labels = fmt_id(yticks, 0), las = 1, cex.axis = 0.85, col = "#94A3B8", col.axis = "#334155")
box(col = "#CBD5E1")
mtext("B. Indeks Iklim ONI vs Volume Karet", side = 3, line = 1.6, font = 2, cex = 1.0, col = col_navy)
mtext("b = -2.602,5 MT/°C (p = 0,052)  |  El Nino tekan pasokan",
      side = 3, line = 0.4, cex = 0.75, col = "#475569")

mtext("Driver Utama Regresi Karet Alam (Skenario B: Adj R² = 41,87%, F = 9,07, p = 3,24e-6)",
      outer = TRUE, side = 3, line = 0.1, font = 2, cex = 1.05, col = col_navy)

par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)
plot(0, 0, type = "n", bty = "n", xaxt = "n", yaxt = "n")
legend("bottom", horiz = TRUE, bty = "n", cex = 0.9,
       legend = c("F1 Pra-Tarif", "F2 Tarif Resiprokal", "F3 ART"),
       col = c(col_f1, col_f2, col_f3), pch = 19, inset = c(0, 0.01))
dev.off()

# ==============================================================================
# FIG 3: Karet Alam — ANOVA 1-Arah (Skenario B) + CI Tukey B vs A (Robustness)
# ==============================================================================
png(file.path(chart_dir, "fig3_karet_anova_tukey_ci.png"), width = 2800, height = 1180, res = 260, bg = "white")
layout(matrix(c(1, 2), nrow = 1), widths = c(1.0, 1.22))
par(mar = c(4.3, 5.6, 3.8, 1.2), oma = c(1.8, 0.2, 0.6, 0.2), family = "sans")

# Panel A: Boxplot + Jitter + Mean
karet$f_ord <- factor(karet$fase_short, levels = c("F1_PraTarif", "F2_TarifResip", "F3_ART"))
yl3 <- c(5000, 63000)
plot(c(0.5, 3.5), yl3, type = "n", axes = FALSE, xlab = "", ylab = "")
mtext("Volume Ekspor Karet (MT)", side = 2, line = 4.1, cex = 0.88, font = 2, col = "#1E293B")
yt3 <- seq(10000, 55000, by = 10000)
abline(h = yt3, col = col_grid, lwd = 0.7)

boxplot(qty_mt ~ f_ord, data = karet, add = TRUE, axes = FALSE, outline = FALSE,
        boxwex = 0.48, col = adjustcolor(c(col_f1, col_f2, col_f3), 0.22),
        border = c(col_f1, col_f2, col_f3), lwd = 1.4)
set.seed(42)
for (idx in 1:3) {
  lv <- levels(karet$f_ord)[idx]
  yy <- karet$qty_mt[karet$f_ord == lv]
  xx <- jitter(rep(idx, length(yy)), amount = 0.14)
  points(xx, yy, pch = 19, cex = 0.85, col = adjustcolor(c(col_f1, col_f2, col_f3)[idx], 0.85))
  mm <- mean(yy)
  points(idx, mm, pch = 18, cex = 1.8, col = col_navy)
  text(idx, max(yy) + 4600, paste0("Mean:\n", fmt_id(mm, 0), " MT"),
       cex = 0.76, font = 2, col = col_navy)
}
axis(1, at = 1:3, labels = c("F1 Pra-Tarif\n(n=39)", "F2 Tarif Resip.\n(n=10)", "F3 ART\n(n=8)"),
     cex.axis = 0.85, col = "#94A3B8", col.axis = "#1E293B", tick = FALSE, line = 0.2)
axis(2, at = yt3, labels = fmt_id(yt3, 0), las = 1, cex.axis = 0.85, col = "#94A3B8", col.axis = "#334155")
box(col = "#CBD5E1")
mtext("A. ANOVA 1-Arah Karet (Skenario B)", side = 3, line = 1.7, font = 2, cex = 1.0, col = col_navy)
mtext("F(2,54) = 9,57 (p = 0,00028***)  |  Shapiro p = 0,84; Bartlett p = 0,21",
      side = 3, line = 0.45, cex = 0.77, col = "#475569")

# Panel B: 95% CI Forest Plot Skenario B vs Skenario A
par(mar = c(4.3, 6.2, 3.8, 1.4))
kb <- tuk_b[tuk_b$Komoditas == "Karet Alam (4001.22)" & tuk_b$Skala == "Level_MT", ]
ka <- tuk_a[tuk_a$Komoditas == "Karet Alam (4001.22)" & tuk_a$Varian == "Level_t", ]

ord_k <- c("F3 - F2", "F2 - F1", "F3 - F1")
get_row <- function(d, col_name, pat) {
  d[grepl(pat, d[[col_name]]), ][1, ]
}

rows_b <- list(
  get_row(kb, "Kontras_Fase", "F3.*F2"),
  get_row(kb, "Kontras_Fase", "F2.*F1"),
  get_row(kb, "Kontras_Fase", "F3.*F1")
)
rows_a <- list(
  get_row(ka, "Kontras_Fase", "F3.*F2"),
  get_row(ka, "Kontras_Fase", "F2.*F1"),
  get_row(ka, "Kontras_Fase", "F3.*F1")
)

xlim_ci <- c(-25000, 17500)
plot(xlim_ci, c(0.5, 3.65), type = "n", axes = FALSE,
     xlab = "Selisih Rata-Rata Volume (MT, 95% CI Tukey)", ylab = "")
xt_ci <- seq(-25000, 15000, by = 5000)
abline(v = xt_ci, col = col_grid, lwd = 0.7)
abline(v = 0, col = "#DC2626", lty = 2, lwd = 1.4)

for (j in 1:3) {
  # Skenario B (upper offset +0.16)
  rb <- rows_b[[j]]
  yb <- j + 0.16
  segments(rb$CI95_Tukey_Lo, yb, rb$CI95_Tukey_Hi, yb, col = col_teal, lwd = 2.6)
  segments(rb$CI95_Tukey_Lo, yb - 0.06, rb$CI95_Tukey_Lo, yb + 0.06, col = col_teal, lwd = 2.0)
  segments(rb$CI95_Tukey_Hi, yb - 0.06, rb$CI95_Tukey_Hi, yb + 0.06, col = col_teal, lwd = 2.0)
  points(rb$Selisih_Mean, yb, pch = 19, cex = 1.35, col = col_teal)
  lbl_b <- if (rb$p_Tukey < 0.001) {
    paste0(fmt_id(rb$Selisih_Mean, 0), " MT (p=0,0008***)")
  } else if (rb$p_Tukey < 0.05) {
    paste0(fmt_id(rb$Selisih_Mean, 0), " MT (p=", fmt_id(rb$p_Tukey, 4), "*)")
  } else {
    paste0(fmt_id(rb$Selisih_Mean, 0), " MT (p=", fmt_id(rb$p_Tukey, 2), " NS)")
  }
  text(rb$Selisih_Mean, yb + 0.17, lbl_b, cex = 0.74, font = 2, col = col_teal)

  # Skenario A (lower offset -0.16)
  ra <- rows_a[[j]]
  ya <- j - 0.16
  segments(ra$CI95_Tukey_Lo, ya, ra$CI95_Tukey_Hi, ya, col = col_slate, lwd = 2.1, lty = 1)
  segments(ra$CI95_Tukey_Lo, ya - 0.05, ra$CI95_Tukey_Lo, ya + 0.05, col = col_slate, lwd = 1.6)
  segments(ra$CI95_Tukey_Hi, ya - 0.05, ra$CI95_Tukey_Hi, ya + 0.05, col = col_slate, lwd = 1.6)
  points(ra$Selisih_Est, ya, pch = 17, cex = 1.15, col = col_slate)
  lbl_a <- paste0(fmt_id(ra$Selisih_Est, 0), " MT (p=", fmt_id(ra$p_Tukey, 2), " NS)")
  text(ra$Selisih_Est, ya - 0.17, lbl_a, cex = 0.71, font = 1, col = "#475569")
}

axis(1, at = xt_ci, labels = fmt_id(xt_ci, 0), cex.axis = 0.82, col = "#94A3B8", col.axis = "#334155")
axis(2, at = 1:3, labels = c("F3 - F2\n(ART vs Tarif)", "F2 - F1\n(Tarif vs Pra)", "F3 - F1\n(ART vs Pra)"),
     las = 1, cex.axis = 0.84, col = "#94A3B8", col.axis = "#1E293B", tick = FALSE)
box(col = "#CBD5E1")
mtext("B. 95% CI Tukey: Skenario B vs Skenario A", side = 3, line = 1.7, font = 2, cex = 1.0, col = col_navy)
mtext("Hijau = nyata sebelum kontrol kurs  |  Abu-abu = hilang saat kurs & ONI dikontrol",
      side = 3, line = 0.45, cex = 0.77, col = "#475569")

par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)
plot(0, 0, type = "n", bty = "n", xaxt = "n", yaxt = "n")
legend("bottom", horiz = TRUE, bty = "n", cex = 0.86,
       legend = c("Skenario B: ANOVA Fase (Utama)", "Skenario A: Dummy Regresi + Kontrol Kurs & ONI (Robustness)"),
       col = c(col_teal, col_slate), pch = c(19, 17), lwd = c(2.6, 2.1), inset = c(0, 0.01))
dev.off()

# ==============================================================================
# FIG 4: Profil Deskriptif Sawit & Kakao (Berhenti di Gerbang Parametrik)
# ==============================================================================
png(file.path(chart_dir, "fig4_deskriptif_sawit_kakao.png"), width = 2400, height = 1020, res = 260, bg = "white")
par(mfrow = c(1, 2), mar = c(3.8, 5.8, 3.6, 1.2), oma = c(0.4, 0.4, 1.6, 0.2), family = "sans")

sk_list <- c("Kelapa Sawit (1511.90)", "Kakao (1804.00)")
sk_sub  <- c(
  "Gagal RESET/DW & Normalitas -> Kruskal p = 0,0456*",
  "F Simultan & Bartlett Gagal -> ANOVA p = 0,921 (Stabil)"
)

for (i in 1:2) {
  sub <- df[df$kom_label == sk_list[i], ]
  sub$f_ord <- factor(sub$fase_short, levels = c("F1_PraTarif", "F2_TarifResip", "F3_ART"))
  yl  <- range(sub$qty_mt, na.rm = TRUE)
  ypad <- diff(yl) * 0.22
  ylim_use <- c(max(0, yl[1] - ypad * 0.25), yl[2] + ypad)

  plot(c(0.5, 3.5), ylim_use, type = "n", axes = FALSE,
       xlab = "", ylab = "")
  if (i == 1) mtext("Volume Ekspor (MT)", side = 2, line = 4.4, cex = 0.88, font = 2, col = "#1E293B")
  yt <- pretty(ylim_use, n = 5)
  abline(h = yt, col = col_grid, lwd = 0.7)

  boxplot(qty_mt ~ f_ord, data = sub, add = TRUE, axes = FALSE, outline = FALSE,
          boxwex = 0.46, col = adjustcolor(c(col_f1, col_f2, col_f3), 0.20),
          border = c(col_f1, col_f2, col_f3), lwd = 1.3)
  set.seed(10 + i)
  for (idx in 1:3) {
    lv <- levels(sub$f_ord)[idx]
    yy <- sub$qty_mt[sub$f_ord == lv]
    points(jitter(rep(idx, length(yy)), amount = 0.13), yy, pch = 19, cex = 0.8,
           col = adjustcolor(c(col_f1, col_f2, col_f3)[idx], 0.82))
    mm <- mean(yy)
    points(idx, mm, pch = 18, cex = 1.65, col = col_navy)
    text(idx, max(yy) + diff(yl) * 0.08, paste0(fmt_id(mm, 0), " MT"),
         cex = 0.78, font = 2, col = col_navy)
  }

  axis(1, at = 1:3, labels = c("F1 Pra-Tarif", "F2 Tarif Resip.", "F3 ART"),
       cex.axis = 0.86, col = "#94A3B8", col.axis = "#1E293B", tick = FALSE, line = 0.1)
  axis(2, at = yt, labels = fmt_id(yt, 0), las = 1, cex.axis = 0.84, col = "#94A3B8", col.axis = "#334155")
  box(col = "#CBD5E1")
  mtext(sk_list[i], side = 3, line = 1.6, font = 2, cex = 0.98, col = col_navy)
  mtext(sk_sub[i],  side = 3, line = 0.4, cex = 0.77, col = "#475569")
}

mtext("Profil Deskriptif Komoditas yang Berhenti di Gerbang Parametrik (Pembanding Karet Alam)",
      outer = TRUE, side = 3, line = 0.2, font = 2, cex = 1.02, col = col_navy)
dev.off()

cat("SUCCESS: 4 Base-R charts created in", chart_dir, "\n")
