# PRD — Redesign Analisis & Infografis ANSTAT v6 (Koherensi Regresi, Dummy Fase, & ANOVA)

**Lokasi Workspace:** `D:\IPB\KULIAH\S1\ANSTAT\info_v6`  
**Tanggal:** 28 November 2026  
**Sumber Konteks:** 4 Rekaman Suara Diskusi Tim (`WhatsApp Ptt 2026-11-28` pukul `11.56`, `11.57`, `14.02`, `14.25`) + Masukan Evaluasi Pak Farit  
**Data Utama:** `master_panel_2022_202609.csv` (285 baris: 5 komoditas HS-6 $\times$ 57 bulan, Jan 2022–Sep 2026; dapat difilter ke 3 komoditas inti `151190`, `400122`, `180400`)

---

## 1. Latar Belakang & Akar Masalah

Pak Farit menyoroti satu kelemahan utama pada draf infografis sebelumnya:
- Plot **ANOVA dan selang kepercayaan Karet** muncul di bagian bawah tanpa hubungan yang jelas dengan bagian **Regresi**.
- Akibatnya, alur logika analisis terlihat terpisah (*kurang koheren*).

**Solusi Strategis Tim (Hasil Diskusi 4 Voice Note):**
Tim menyepakati **alur keputusan berjenjang 3 skenario** agar hubungan antara Regresi, ANOVA, Uji Lanjut (*Post-Hoc* Tukey), dan Statistika Deskriptif tersambung tegas dan dapat dipertanggungjawabkan secara statistika.

---

## 2. Ringkasan Konteks Terekstrak dari 4 Rekaman Suara

| No | File Audio | Pembicara | Poin Inti yang Disampaikan |
| :---: | :--- | :--- | :--- |
| **1** | `11.56.01.ogg` | Rekan Tim (Abang) | Rancang 2 skenario regresi: **(A) Regresi dengan Dummy Fase** dan **(B) Regresi Tanpa Dummy Fase**. Kedua model wajib lolos uji asumsi klasik. Jika keduanya gagal asumsi, beralih langsung ke **ANOVA** (`volume ekspor ~ komoditas + fase`) dan **statistika deskriptif**. |
| **2** | `11.57.11.ogg` | Rekan Tim (Abang) | Menjelaskan alasan perubahan: **Pak Farit** mempertanyakan asal-usul ANOVA/plot selang kepercayaan Karet yang tidak koheren dengan regresi. Pada **Skenario A**, jika regresi dummy lolos asumsi & signifikan simultan $\rightarrow$ **langsung *post-hoc* Tukey** antar-fase (tanpa ANOVA terpisah). Pada **Skenario B**, ANOVA hanya dibuat untuk model/variabel yang terbukti signifikan simultan. |
| **3** | `14.02.45.ogg` | Emanuel | Konfirmasi alur: masukkan dummy fase agar ada jembatan langsung; jika regresi dummy signifikan simultan $\rightarrow$ lanjut perbandingan antar-waktu (Tukey); jika gagal/tidak signifikan $\rightarrow$ pakai ANOVA biasa + deskriptif. |
| **4** | `14.25.52.ogg` | Rekan Tim (Abang) | Mengonfirmasi alur tersebut 100% tepat. Menegaskan *fail-safe*: jika setelah penyesuaian/transformasi kedua model regresi (dummy dan non-dummy) tetap gagal asumsi, gunakan **ANOVA + Deskriptif** saja (seperti pendekatan Wira). |

---

## 3. Kerangka GIPO (*Goals $\rightarrow$ Input $\rightarrow$ Process $\rightarrow$ Output*)

- **Goals (G):** Menghasilkan analisis statistika dan rancangan infografis v6 yang **100% koheren** dari Regresi hingga Uji Lanjut antar-fase, serta lolos seluruh uji asumsi sesuai kaidah kuliah STA2511.
- **Input (I):**
  - Dataset: `master_panel_2022_202609.csv` ($N = 57$ bulan/komoditas: Jan 2022–Sep 2026).
  - Respon: `qty_mt` (volume ekspor/impor AS dalam Metrik Ton/bulan).
  - Prediktor numerik: `tau_pct` (tarif efektif %), `kurs_idr_usd`, `brent_usd_bbl` (dan opsional `oni_index` / `indpro` jika diaktifkan).
  - Faktor kategorik: `regime` (3 fase: *Pra-Tarif*, *Tarif Resiprokal*, *ART*) dan `hs6` / `commodity_short`.
- **Process (P):** Jalankan pohon keputusan 3 skenario (**Skenario A $\rightarrow$ Skenario B $\rightarrow$ Skenario C**) dengan gerbang uji asumsi formal dan uji signifikansi simultan pada setiap tahap.
- **Output (O):**
  1. Skrip R terpadu (`01_run_decision_tree_v6.R`) yang mengeksekusi Skenario A, B, dan C secara objektif dan mencetak keputusan jalur terbaik per komoditas.
  2. Tabel hasil audit asumsi, koefisien regresi, uji lanjut Tukey/EMMeans, dan ringkasan deskriptif (`.csv` & `.xlsx`).
  3. Laporan teknis singkat & blueprint infografis v6 yang menonjolkan koherensi alur analisis.

---

## 4. Arsitektur Alur Keputusan Metodologi (3 Skenario)

```mermaid
flowchart TD
    START["Data Panel Bulanan (Jan 2022 – Sep 2026)<br/>Respon: Volume Ekspor (MT/bln)"] --> SA

    SA["<b>Skenario A: Regresi + Dummy Fase</b><br/>Volume ~ Prediktor Makro + Dummy(Fase)"] --> GA{"Lolos Asumsi Klasik<br/>(Normal, Homosked, Linear, VIF ≤ 5)<br/>& Uji F Simultan p < 0,05?"}

    GA -->|Ya| A_OK["<b>Jalur A Terpilih (Koheren Langsung)</b><br/>Langsung Uji Lanjut Post-Hoc Tukey antar-fase<br/>via Marginal Means (emmeans / glht)<br/>Tanpa ANOVA terpisah"]

    GA -->|Tidak — coba transformasi ln/lag dulu| SB["<b>Skenario B: Regresi Tanpa Dummy Fase</b><br/>Volume ~ Prediktor Makro"]
    SB --> GB{"Lolos Asumsi Klasik<br/>& Uji F Simultan p < 0,05?"}

    GB -->|Ya| B_OK["<b>Jalur B Terpilih (Koheren Bertahap)</b><br/>Hanya komoditas yang signifikan simultan<br/>diturunkan ke ANOVA Fase (cek Shapiro & Bartlett)<br/>lalu Post-Hoc Tukey / Bonferroni"]

    GB -->|Tidak — gagal setelah penyesuaian| SC["<b>Skenario C: Fallback Bersih (Ala Wira)</b><br/>ANOVA: Volume (atau ln Volume) ~ Komoditas + Fase<br/>+ Uji Lanjut Tukey<br/>+ Statistika Deskriptif Lengkap"]
```

---

## 5. Spesifikasi Teknis & Guardrail Statistik (*Deep Locus*)

### 5.1 Skenario A — Regresi Linear Berganda dengan Dummy Fase (ANCOVA)
- **Persamaan:**
  $$Y_t = \beta_0 + \beta_1 \text{Tarif}_t + \beta_2 \text{Kurs}_t + \beta_3 \text{Brent}_t + \gamma_1 D_{\text{TarifResip},t} + \gamma_2 D_{\text{ART},t} + \varepsilon_t$$
  dengan *baseline* = **Fase 1 (Pra-Tarif)**.
- **Pemeriksaan Asumsi Wajib:**
  1. Normalitas sisaan: `shapiro.test(resid(m))` ($p \ge 0{,}05$).
  2. Homoskedastisitas: `lmtest::bptest(m)` ($p \ge 0{,}05$).
  3. Linearitas: `lmtest::resettest(m)` ($p \ge 0{,}05$).
  4. Multikolinearitas: `car::vif(m)` (GVIF disesuaikan $\le 5$).
  5. Autokorelasi: `lmtest::dwtest(m)` / `lmtest::bgtest(m)` (dilaporkan terbuka; gunakan HAC jika diperlukan).
- **Guardrail Kritis Skenario A:**
  - **Risiko Multikolinearitas:** Variabel `tau_pct` aktif kuat di Fase 2. Jika `tau_pct` dan `D_Fase2` menimbulkan $\text{VIF} > 5$, catat sebagai temuan diagnostik lalu evaluasi varian transformasi atau lanjut ke Skenario B.
  - **Cara Uji Post-Hoc Tukey yang Sah:** Jangan gunakan `TukeyHSD(aov(Y ~ Fase))` untuk hasil Skenario A, karena itu mengabaikan prediktor makro. Gunakan **`emmeans::emmeans(m, pairwise ~ regime, adjust = "tukey")`** atau **`multcomp::glht(m, linfct = mcp(regime = "Tukey"))`** agar perbandingan fase benar-benar berasal dari model regresi dummy!

### 5.2 Skenario B — Regresi Linear Berganda Tanpa Dummy Fase
- **Persamaan:**
  $$Y_t = \beta_0 + \beta_1 \text{Tarif}_t + \beta_2 \text{Kurs}_t + \beta_3 \text{Brent}_t + \varepsilon_t$$
- **Jembatan Koherensi ke ANOVA:**
  - ANOVA 3 Fase (`aov(qty_mt ~ regime)`) **hanya dijalankan** untuk komoditas yang **lolos asumsi regresi DAN signifikan simultan (Uji $F$, $p < 0{,}05$)**.
  - Di infografis, tampilkan panah eksplisit dari kotak Regresi ke kotak ANOVA beserta kalimat penghubung (misal: *"Karena Karet signifikan simultan di regresi ($p < 0{,}001$), pengujian dilanjutkan untuk melihat perbedaan rata-rata antar-fase kebijakan"*).

### 5.3 Skenario C — Fallback ANOVA + Statistika Deskriptif
- **Kondisi Pemicu:** Skenario A dan B sama-sama gagal memenuhi syarat asumsi klasik meski sudah diuji dengan transformasi (`ln`) atau penyesuaian lag.
- **Spesifikasi:**
  - Model ANOVA: `qty_mt ~ commodity_short + regime` (dan cek interaksi `commodity_short * regime`).
  - **Guardrail Skala Antar-Komoditas:** Karena volume Sawit ($\sim 120.000$ MT) jauh lebih besar daripada Kakao ($\sim 3.000$ MT), ragam lintas komoditas pada skala asli pasti heterogen. Uji juga skala **`ln(qty_mt)`** agar asumsi kehomogenan ragam (Bartlett/Levene) terpenuhi secara adil.
  - **Statistika Deskriptif Wajib:** Rata-rata, median, simpangan baku (SD), CV (%), tren bulanan, dan distribusi volume per komoditas dan per fase.

---

## 6. Rencana Eksekusi & Evaluasi (Fail Faster Loop)

| Tahap | Aksi Konkret | Kriteria Lolos (*Acceptance Criteria*) |
| :--- | :--- | :--- |
| **Tahap 1: Eksperimen Cepat R** | Jalankan skrip pembanding Skenario A (Level & `ln`), Skenario B (Level & `ln`), dan Skenario C pada `master_panel_2022_202609.csv`. | Seluruh metrik asumsi (`Shapiro`, `BP`, `RESET`, `VIF`, `DW`), Uji $F$, dan `Tukey/emmeans` terekam dalam 1 tabel audit CSV/XLSX. |
| **Tahap 2: Pemilihan Jalur Final** | Pilih 1 jalur paling koheren & lolos asumsi penuh per komoditas (prioritas: A $\rightarrow$ B $\rightarrow$ C). | Tidak ada langkah uji yang melompati prasyarat; alasan pemilihan jalur terdokumentasi jelas. |
| **Tahap 3: Audit Koherensi Narasi** | Cek ulang pertanyaan Pak Farit: *"Dari mana datangnya plot ANOVA / Tukey?"* | Setiap grafik dan angka di bagian bawah infografis memiliki panah asal-usul yang jelas dari hasil tahap sebelumnya. |
| **Tahap 4: Produksi Infografis v6** | Susun ulang tata letak infografis dengan alur visual atas-ke-bawah yang koheren + 1 blok deskriptif ringkas. | Infografis terbaca dalam < 60 detik, bebas konflik angka, dan seluruh sumber data & keterbatasan tercantum. |

---

## 7. Keputusan Terkonfirmasi untuk Eksekusi v6

1. **Cakupan Komoditas (3 Komoditas Inti):** Kelapa Sawit (`151190`), Karet Alam (`400122`), dan Kakao (`180400`).
2. **Prediktor Regresi (5 Variabel):** `kurs_idr_usd`, `tau_pct`, `brent_usd_bbl`, `oni_index`, dan `indpro`.
3. **Batas 3 Fase (Sesuai CSV):**
   - **Fase 1 (Pra-Tarif):** `Jan 2022 – Mar 2025` ($n = 39$ bulan)
   - **Fase 2 (Tarif Resiprokal):** `Apr 2025 – Jan 2026` ($n = 10$ bulan)
   - **Fase 3 (ART):** `Feb 2026 – Sep 2026` ($n = 8$ bulan)
