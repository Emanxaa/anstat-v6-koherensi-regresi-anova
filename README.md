# ANSTAT v6 — Koherensi Regresi Linear Berganda & Uji Lanjut Antar Fase

Repositori ini berisi hasil lengkap analisis ekspor 3 komoditas perkebunan utama Indonesia ke Amerika Serikat (**Januari 2022 – September 2026**, `N = 57/komoditas`, `171 observasi panel`). Analisis ini dirancang untuk menjawab evaluasi koherensi antara **Regresi Linear Berganda (5 prediktor)** dan **Uji Lanjut Antar Fase (ANOVA & Post-Hoc Tukey)**.

---

## Unduh Cepat (Untuk Tim)

| Berkas | Deskripsi | Akses Langsung |
| :--- | :--- | :--- |
| **Infografis A3 (PNG)** | Poster 1 lembar resolusi tinggi (2800 × 3960 px) | [Infografis_ANSTAT_v6_A3.png](./Infografis_ANSTAT_v6_A3.png) |
| **Laporan Teknis (PDF)** | Laporan lengkap 6 halaman A4 berstandar GIPO & ASD-STE100 | [Laporan_ANSTAT_v6.pdf](./Laporan_ANSTAT_v6.pdf) |
| **Workbook Excel (7 Sheet)** | Seluruh tabel audit asumsi, koefisien, ANOVA, Tukey, & deskriptif | [Hasil_Decision_Tree_ANSTAT_v6.xlsx](./Hasil_Decision_Tree_ANSTAT_v6.xlsx) |
| **PRD Koherensi v6** | Dokumen spesifikasi pohon keputusan Skenario A, B, dan C | [PRD_ANSTAT_V6_KOHERENSI_REGRESI_ANOVA.md](./PRD_ANSTAT_V6_KOHERENSI_REGRESI_ANOVA.md) |
| **Sumber HTML Editable** | Kode HTML infografis & laporan | [Infografis](./Infografis_ANSTAT_v6.html) · [Laporan](./Laporan_ANSTAT_v6.html) |

---

## Pratinjau Infografis A3

![Infografis ANSTAT v6](./Infografis_ANSTAT_v6_A3.png)

---

## Ringkasan Hasil Utama (Jalur Terpilih: Skenario B + Robustness A)

- **Ruang Lingkup:** 3 komoditas HS-6 (`151190` Kelapa Sawit, `400122` Karet Alam, `180400` Kakao), 5 prediktor (`kurs_idr_usd`, `tau_pct`, `brent_usd_bbl`, `oni_index`, `indpro`), dan 3 fase CSV (`F1_PraTarif` Jan 2022–Mar 2025, `n=39`; `F2_TarifResip` Apr 2025–Jan 2026, `n=10`; `F3_ART` Feb–Sep 2026, `n=8`).
- **Gerbang Seleksi (Skenario B):** Hanya **Karet Alam (`4001.22`)** yang lolos **5/5 asumsi klasik** dan uji $F$ simultan ($\text{Adj } R^2 = 41{,}87\%$; $F = 9{,}07$; $p = 3{,}24\times 10^{-6}$). Oleh karena itu, hanya Karet yang sah diturunkan ke ANOVA 1-Arah ($F_{(2,54)} = 9{,}57$; $p = 0{,}00028^{***}$) dan Post-Hoc Tukey (`F2 - F1 = -8.853 MT*`; `F3 - F1 = -14.235 MT***`).
- **Uji Ketahanan (Skenario A):** Saat dummy fase dimasukkan ke regresi bersama 5 prediktor, Max VIF naik menjadi `4,57` dan seluruh efek dummy fase lenyap ($p = 0{,}9026$). Penurunan ekspor Karet pada era tarif didorong oleh transmisi pelemahan kurs dan indeks ONI.
- **Sawit & Kakao:** Berhenti di gerbang parametrik (Sawit gagal tipis RESET/DW; Kakao gagal $F$ simultan) sehingga disajikan secara deskriptif (beserta catatan Kruskal-Wallis Sawit $p = 0{,}0456^*$).
- **Skenario C (Two-Way ANOVA Gabungan):** Gugur total pada normalitas ($p = 1{,}14\times 10^{-11}$) dan homogenitas ragam ($p = 1{,}77\times 10^{-13}$).

---

## Struktur File & Reproduksi

- `01_run_decision_tree_v6.R` — Skrip R utama untuk audit Skenario A, B, dan C (menghasilkan `01_*.csv` sampai `07_*.csv` serta `.xlsx`).
- `02_generate_charts_v6.R` — Skrip Pure Base-R untuk menghasilkan 4 grafik di folder `charts/`.
- `master_panel_v6_3kom_5var.csv` — Dataset panel bersih 171 observasi.
- `01_*.csv` – `07_*.csv` — Tabel audit lengkap per tahap.
- `charts/` — 4 grafik publikasi (PNG, 260 DPI).
