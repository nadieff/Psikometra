# ============================================================
#  app.R — Psikometra (v5)
#  Modular Psychometric Portfolio Application
#  Features:
#  - 4 UI Themes (Purple Light, Minimal White + Purple,
#    Purple Dark, Minimal Black + Purple) + 2 Plot Palettes
#  - Plus Jakarta Sans typography & MathJax/LaTeX rendering
#  - On-demand Package Engine Manager (mirt, psych, ltm, TAM, eRm, lavaan)
#    with activate/deactivate controls & memory unloading
#  - Bilingual interface (English default + Bahasa Indonesia)
#  - Smart model-based control locking, Concise vs. Descriptive
#    label mode, and literature-cited hover tooltips
# ============================================================
options(shiny.maxRequestSize = 80 * 1024^2)

## ---------------- 1. CORE LIGHTWEIGHT PACKAGES ----------------
## Heavy psychometric packages (mirt, psych, ltm, TAM, eRm, lavaan)
## and export packages (officer, flextable, openxlsx) are NOT loaded
## at startup; they are activated/deactivated on demand.
library(shiny)
library(bslib)
library(shinycssloaders)
library(DT)
library(ggplot2)
library(plotly)
library(callr)

## ---------------- 2. CONSTANTS, PALETTES & TRANSLATIONS ----------------
APP_NAME <- "Psikometra"

PALETTE_PURPLE <- c(
  "#6E78E8", "#9AA4F8", "#4F56B8", "#B892FF", "#7C3AED",
  "#A78BFA", "#5B21B6", "#818CF8", "#C084FC", "#4338CA"
)

PALETTE_DEFAULT <- c(
  "#6E78E8", "#E69F00", "#009E73", "#D55E00", "#56B4E9",
  "#CC79A7", "#4F56B8", "#0072B2", "#8C564B", "#64748B"
)

PKG_REGISTRY <- list(
  mirt = list(
    pkg = "mirt", label = "mirt", default_on = TRUE,
    role_en = "Core IRT calibration (1PL-4PL, GRM, GPCM), M2/C2, S_X2, Q3 & LRT DIF",
    role_id = "Kalibrasi IRT utama (1PL-4PL, GRM, GPCM), M2/C2, S_X2, Q3 & DIF LRT"
  ),
  psych = list(
    pkg = "psych", label = "psych", default_on = TRUE,
    role_en = "CTT reliability (Alpha, McDonald's Omega), polychoric scree & parallel analysis",
    role_id = "Reliabilitas CTT (Alpha, McDonald's Omega), scree polikorik & analisis paralel"
  ),
  ltm = list(
    pkg = "ltm", label = "ltm", default_on = FALSE,
    role_en = "Alternative marginal likelihood estimation (Rasch, 2PL, 3PL, GRM) & cross-check",
    role_id = "Estimasi marginal likelihood alternatif (Rasch, 2PL, 3PL, GRM) & perbandingan"
  ),
  TAM = list(
    pkg = "TAM", label = "TAM", default_on = FALSE,
    role_en = "MML/JML IRT estimation, WLE person scores & Thurstonian/Infit-Outfit MNSQ",
    role_id = "Estimasi IRT MML/JML, skor WLE peserta & statistik Infit/Outfit MNSQ"
  ),
  eRm = list(
    pkg = "eRm", label = "eRm", default_on = FALSE,
    role_en = "Conditional Maximum Likelihood (CML) Rasch/RSM/PCM & Andersen's LR test",
    role_id = "Conditional Maximum Likelihood (CML) Rasch/RSM/PCM & uji LR Andersen"
  ),
  lavaan = list(
    pkg = "lavaan", label = "lavaan", default_on = FALSE,
    role_en = "1-factor Confirmatory Factor Analysis (WLSMV) for unidimensionality testing",
    role_id = "Confirmatory Factor Analysis 1-faktor (WLSMV) untuk uji unidimensionalitas"
  )
)

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L || all(is.na(a))) b else a

fmt3 <- function(x, digits = 3) {
  if (is.null(x) || length(x) == 0L || all(is.na(x))) return("-")
  formatC(x, format = "f", digits = digits)
}

## Bilingual dictionary (EN default, ID optional)
TR <- list(
  en = list(
    tab_calib      = "Item Calibration & CTT",
    tab_dif        = "Assumptions & DIF",
    tab_score      = "Theta Scoring",
    tab_engines    = "Package & Method Hub",
    ctrl_panel     = "Control Panel",
    data_src       = "Data Source",
    src_upload     = "Upload CSV File",
    src_sim        = "Simulated Data",
    upload_csv     = "Upload response data (CSV)",
    load_sample1   = "Load Sample Data (with DIF)",
    meta_cols      = "Non-response columns",
    meta_ph        = "Auto-detected",
    sim_n          = "Sample size (N)",
    sim_k          = "Number of items (k)",
    sim_ngrp       = "Number of groups (for DIF)",
    sim_dist       = "Theta distribution",
    model_irt      = "IRT Model",
    sim_ncat       = "Response categories (polytomous)",
    run_calib      = "Run Calibration",
    card_preview   = "Response Data Preview",
    card_params    = "Calibrated Item Parameters (with SE)",
    card_gfit      = "Global Model Fit",
    card_wright    = "Wright Separation Indices",
    card_ifit      = "Item Fit Statistics",
    card_ctt       = "Classical Test Theory (CTT)",
    card_icc       = "Characteristic Curves (ICC / CCC)",
    card_iif       = "Information Functions (IIF / TIF) & SE",
    card_wmap      = "Wright Map (Person-Item Distribution)",
    card_multi_eng = "Active Multi-Package Comparison (ltm / TAM / eRm)",
    select_items   = "Select items",
    dl_csv         = "Download Parameters (.csv)",
    dl_docx        = "Download APA-7 Report (.docx)",
    vb_n           = "Examinees (N)",
    vb_k           = "Items (k)",
    vb_alpha       = "Cronbach's Alpha",
    vb_omega       = "McDonald's Omega",
    vb_marg        = "Marginal IRT Rel.",
    dif_note       = "Uses the calibrated dataset and model from Tab 1.",
    dif_group      = "Demographic group column",
    dif_alpha      = "Significance level (alpha)",
    run_dif        = "Run Assumptions & DIF",
    card_scree     = "Dimensionality: Scree & Parallel Analysis",
    card_cfa       = "Unidimensionality CFA (lavaan WLSMV)",
    card_q3        = "Local Independence (Yen's Q3)",
    card_dif_tbl   = "DIF Results per Item (BH-Adjusted)",
    card_dif_sum   = "DIF Diagnostic Summary",
    score_src      = "Parameter & Response Source",
    score_up       = "Upload CSV files",
    score_t1       = "Use Tab 1 Calibration",
    param_csv      = "1) Item parameters (CSV: item, a, b/b1..bk [, c, d])",
    resp_csv       = "2) New examinee responses (CSV)",
    load_sample3   = "Load Sample Scoring Data",
    score_method   = "Theta estimation method",
    run_score      = "Compute Theta Scores",
    dl_xlsx        = "Download Scoring Workbook (.xlsx)",
    card_ref_par   = "Reference Item Parameters",
    card_scores    = "Estimated Theta Scores",
    card_sc_plot   = "Theta Distribution & 95% Confidence Intervals",
    theme_lbl      = "Theme",
    palette_lbl    = "Plot Palette",
    pal_purple     = "Purple Palette",
    pal_default    = "Default Palette",
    detail_concise = "Concise",
    detail_desc    = "Descriptive",
    pkg_hub_title  = "On-Demand Psychometric Engine Manager",
    pkg_hub_sub    = "Activate only the R packages needed for your current workflow. Deactivating unused packages unloads their namespaces to keep memory usage low.",
    pkg_on_all     = "Activate All Installed",
    pkg_min_mode   = "Minimal Mode (mirt + psych)",
    pkg_off_all    = "Deactivate All Engines",
    lock_msg_1pl   = "Locked in 1PL (Rasch): a = 1, c = 0, d = 1.",
    lock_msg_2pl   = "Locked in 2PL: c = 0 and d = 1.",
    lock_msg_3pl   = "Locked in 3PL: d = 1 (upper asymptote fixed).",
    lock_msg_4pl   = "All 4 parameters (a, b, c, d) active.",
    lock_msg_poly  = "Locked in Polytomous model: c and d are not used."
  ),
  id = list(
    tab_calib      = "Kalibrasi Butir & CTT",
    tab_dif        = "Uji Asumsi & DIF",
    tab_score      = "Penyekoran Theta",
    tab_engines    = "Manajer Paket & Metode",
    ctrl_panel     = "Panel Kontrol",
    data_src       = "Sumber Data",
    src_upload     = "Unggah File CSV",
    src_sim        = "Data Simulasi",
    upload_csv     = "Unggah data respon (CSV)",
    load_sample1   = "Muat Data Contoh (dengan DIF)",
    meta_cols      = "Kolom non-respon",
    meta_ph        = "Deteksi otomatis",
    sim_n          = "Jumlah peserta (N)",
    sim_k          = "Jumlah butir (k)",
    sim_ngrp       = "Jumlah grup (untuk DIF)",
    sim_dist       = "Distribusi theta",
    model_irt      = "Model IRT",
    sim_ncat       = "Jumlah kategori respons (politomus)",
    run_calib      = "Jalankan Kalibrasi",
    card_preview   = "Pratinjau Data Respon",
    card_params    = "Parameter Butir Terkalibrasi (beserta SE)",
    card_gfit      = "Kecocokan Model Global",
    card_wright    = "Indeks Separasi Wright",
    card_ifit      = "Statistik Kecocokan Butir (Item Fit)",
    card_ctt       = "Teori Tes Klasik (CTT)",
    card_icc       = "Kurva Karakteristik (ICC / CCC)",
    card_iif       = "Fungsi Informasi (IIF / TIF) & SE",
    card_wmap      = "Wright Map (Sebaran Peserta-Butir)",
    card_multi_eng = "Perbandingan Lintas Paket Aktif (ltm / TAM / eRm)",
    select_items   = "Pilih butir",
    dl_csv         = "Unduh Parameter (.csv)",
    dl_docx        = "Unduh Laporan APA-7 (.docx)",
    vb_n           = "Responden (N)",
    vb_k           = "Butir (k)",
    vb_alpha       = "Alpha Cronbach",
    vb_omega       = "McDonald's Omega",
    vb_marg        = "Rel. Marginal IRT",
    dif_note       = "Menggunakan data dan model terkalibrasi dari Tab 1.",
    dif_group      = "Kolom kelompok demografis",
    dif_alpha      = "Taraf signifikansi (alpha)",
    run_dif        = "Jalankan Uji Asumsi & DIF",
    card_scree     = "Dimensionalitas: Scree & Analisis Paralel",
    card_cfa       = "CFA Unidimensionalitas (lavaan WLSMV)",
    card_q3        = "Dependensi Lokal (Yen's Q3)",
    card_dif_tbl   = "Hasil DIF per Butir (Koreksi BH)",
    card_dif_sum   = "Ringkasan Diagnostik DIF",
    score_src      = "Sumber Parameter & Respon",
    score_up       = "Unggah file CSV",
    score_t1       = "Gunakan Kalibrasi Tab 1",
    param_csv      = "1) Parameter butir (CSV: item, a, b/b1..bk [, c, d])",
    resp_csv       = "2) Respon peserta baru (CSV)",
    load_sample3   = "Muat Data Contoh Penyekoran",
    score_method   = "Metode estimasi theta",
    run_score      = "Hitung Skor Theta",
    dl_xlsx        = "Unduh Workbook Penyekoran (.xlsx)",
    card_ref_par   = "Parameter Butir Acuan",
    card_scores    = "Hasil Estimasi Skor Theta",
    card_sc_plot   = "Sebaran Theta & Interval Kepercayaan 95%",
    theme_lbl      = "Tema",
    palette_lbl    = "Palet Plot",
    pal_purple     = "Palet Ungu",
    pal_default    = "Palet Default",
    detail_concise = "Ringkas",
    detail_desc    = "Keterangan",
    pkg_hub_title  = "Manajer Paket Psikometri On-Demand",
    pkg_hub_sub    = "Aktifkan hanya paket R yang dibutuhkan. Mematikan paket yang tidak dipakai akan melepas namespace dari memori agar aplikasi tetap ringan.",
    pkg_on_all     = "Aktifkan Semua Terpasang",
    pkg_min_mode   = "Mode Minimal (mirt + psych)",
    pkg_off_all    = "Matikan Semua Mesin",
    lock_msg_1pl   = "Terkunci pada 1PL (Rasch): a = 1, c = 0, d = 1.",
    lock_msg_2pl   = "Terkunci pada 2PL: c = 0 dan d = 1.",
    lock_msg_3pl   = "Terkunci pada 3PL: d = 1 (asimtot atas dikunci).",
    lock_msg_4pl   = "Keempat parameter (a, b, c, d) aktif.",
    lock_msg_poly  = "Terkunci pada model Politomus: c dan d tidak digunakan."
  )
)

tr <- function(lang, key) {
  l <- if (identical(lang, "id")) "id" else "en"
  TR[[l]][[key]] %||% TR[["en"]][[key]] %||% key
}

## Dynamic labels for Concise vs. Descriptive mode
param_label <- function(param, lang = "en", mode = "concise") {
  is_id <- identical(lang, "id")
  is_desc <- identical(mode, "descriptive")
  if (!is_desc) {
    return(switch(
      param,
      "a" = if (is_id) "Rentang parameter a" else "Range of parameter a",
      "b" = if (is_id) "Rentang parameter b" else "Range of parameter b",
      "c" = if (is_id) "Rentang parameter c" else "Range of parameter c",
      "d" = if (is_id) "Rentang parameter d" else "Range of parameter d",
      param
    ))
  }
  switch(
    param,
    "a" = if (is_id) "a - Daya Beda / Kemiringan (Discrimination)" else "a - Item Discrimination / Slope",
    "b" = if (is_id) "b - Tingkat Kesulitan / Lokasi (Difficulty)" else "b - Item Difficulty / Threshold Location",
    "c" = if (is_id) "c - Asimtot Bawah / Tebakan Semu (Guessing)" else "c - Lower Asymptote / Pseudo-Guessing",
    "d" = if (is_id) "d - Asimtot Atas / Kecerobohan (Upper Asymptote)" else "d - Upper Asymptote / Slipping Bound",
    param
  )
}

## Literature-backed tooltip builder
tip_icon <- function(title_txt, body_txt) {
  bslib::tooltip(
    tags$span(
      class = "ms-1 psycho-tip-badge",
      icon("circle-info")
    ),
    tags$div(
      style = "text-align:left; font-size:0.78rem; line-height:1.4;",
      tags$strong(title_txt),
      tags$br(),
      tags$span(body_txt)
    ),
    placement = "top"
  )
}

literature_tip <- function(topic, lang = "en") {
  is_id <- identical(lang, "id")
  switch(
    topic,
    "a" = tip_icon(
      if (is_id) "Standar Parameter a (Baker & Kim, 2017)" else "Discrimination Standard (Baker & Kim, 2017)",
      if (is_id) "< 0.35 sangat rendah; 0.35-0.64 rendah; 0.65-1.34 sedang; 1.35-1.69 tinggi; >= 1.70 sangat tinggi."
      else "< 0.35 very low; 0.35-0.64 low; 0.65-1.34 moderate; 1.35-1.69 high; >= 1.70 very high."
    ),
    "b" = tip_icon(
      if (is_id) "Standar Parameter b (De Ayala, 2022)" else "Difficulty Standard (De Ayala, 2022)",
      if (is_id) "Rentang umum [-3.0, +3.0] logit. < -2.0 sangat mudah; -0.5 s.d. +0.5 sedang; > +2.0 sangat sukar."
      else "Typical logit range [-3.0, +3.0]. < -2.0 very easy; -0.5 to +0.5 moderate; > +2.0 very difficult."
    ),
    "c" = tip_icon(
      if (is_id) "Standar Tebakan Semu c (Lord, 1980)" else "Pseudo-Guessing Standard (Lord, 1980)",
      if (is_id) "Nilai acuan sekitar 1/m (m = jumlah opsi). Nilai > 0.35 menandakan distraktor kurang berfungsi."
      else "Expected around 1/m (m = response options). Values > 0.35 indicate weak distractors."
    ),
    "d" = tip_icon(
      if (is_id) "Standar Asimtot Atas d (Barton & Lord, 1981)" else "Upper Asymptote Standard (Barton & Lord, 1981)",
      if (is_id) "Nilai ideal mendekati 1.00. Nilai < 0.90 mengindikasikan kecerobohan (slipping) pada peserta berkemampuan tinggi."
      else "Ideal value near 1.00. Values < 0.90 indicate careless slipping among high-ability examinees."
    ),
    "item_fit" = tip_icon(
      if (is_id) "Standar Kecocokan Butir (Wright & Linacre, 1994; Orlando & Thissen, 2000)"
      else "Item Fit Standards (Wright & Linacre, 1994; Orlando & Thissen, 2000)",
      if (is_id) "Rasch Infit/Outfit MNSQ produktif: 0.60-1.40 (ketat/klinis: 0.70-1.30). Untuk S_X2, p > 0.05 menunjukkan kecocokan butir yang baik."
      else "Productive Rasch Infit/Outfit MNSQ: 0.60-1.40 (strict/clinical: 0.70-1.30). For S_X2, p > 0.05 indicates acceptable item fit."
    ),
    "global_fit" = tip_icon(
      if (is_id) "Standar Kecocokan Global (Maydeu-Olivares & Joe, 2006; Hu & Bentler, 1999)"
      else "Global Fit Benchmarks (Maydeu-Olivares & Joe, 2006; Hu & Bentler, 1999)",
      if (is_id) "Model fit baik jika RMSEA <= 0.06, SRMSR <= 0.08, serta CFI dan TLI >= 0.95."
      else "Good model-data fit: RMSEA <= 0.06, SRMSR <= 0.08, and CFI / TLI >= 0.95."
    ),
    "ctt" = tip_icon(
      if (is_id) "Standar Reliabilitas & Daya Beda Klasik (Nunnally & Bernstein, 1994; McDonald, 1999)"
      else "CTT Reliability & Item-Total Benchmarks (Nunnally & Bernstein, 1994; McDonald, 1999)",
      if (is_id) "Alpha / Omega >= 0.70 memadai untuk riset, >= 0.80 baik, >= 0.90 keputusan individu. Korelasi r_it >= 0.30 disarankan."
      else "Alpha / Omega >= 0.70 acceptable for research, >= 0.80 good, >= 0.90 high-stakes. Corrected r_it >= 0.30 recommended."
    ),
    "wright" = tip_icon(
      if (is_id) "Standar Separasi Wright (Wright & Masters, 1982; Linacre, 2022)"
      else "Wright Separation Benchmarks (Wright & Masters, 1982; Linacre, 2022)",
      if (is_id) "Person Separation > 2.0 (Reliabilitas > 0.80) membedakan >= 3 strata kemampuan. Item Separation > 3.0 (Reliabilitas > 0.90) mengonfirmasi hierarki butir."
      else "Person Separation > 2.0 (Reliability > 0.80) distinguishes >= 3 ability strata. Item Separation > 3.0 (Reliability > 0.90) confirms item hierarchy."
    ),
    "q3" = tip_icon(
      if (is_id) "Standar Dependensi Lokal Yen's Q3 (Yen, 1993; Christensen et al., 2017)"
      else "Local Dependence Benchmark: Yen's Q3 (Yen, 1993; Christensen et al., 2017)",
      if (is_id) "Nilai |Q3| > 0.20 (atau Q3 - rata-rata Q3 > 0.20) menandakan potensi dependensi lokal antarbutir."
      else "|Q3| > 0.20 (or Q3 - mean Q3 > 0.20) flags potential local dependence between item pairs."
    ),
    NULL
  )
}

## ---------------- 3. DYNAMIC THEME CSS & GGPLOT THEME ----------------
app_css <- "
  @import url('https://fonts.googleapis.com/css2?family=Plus+Jakarta+Sans:wght@400;500;600;700;800&display=swap');

  :root, [data-psycho-theme='purple_light'] {
    --bg-main: #F4F6FF;
    --bg-card: #FFFFFF;
    --bg-sidebar: #FFFFFF;
    --bg-card-hdr: rgba(110, 120, 232, 0.08);
    --bg-subtle: #EEF1FF;
    --text-main: #1E2240;
    --text-muted: #5A6282;
    --border-col: #DCE1FA;
    --accent: #6E78E8;
    --accent-hover: #5862D4;
    --accent-soft: #9AA4F8;
    --navbar-bg: linear-gradient(95deg, #5660C8 0%, #6E78E8 55%, #939DF6 100%);
    --navbar-fg: #FFFFFF;
    --shadow-card: 0 4px 14px rgba(86, 96, 200, 0.06);
  }

  [data-psycho-theme='white_minimal'] {
    --bg-main: #FFFFFF;
    --bg-card: #FFFFFF;
    --bg-sidebar: #FAFAFC;
    --bg-card-hdr: #F8F9FC;
    --bg-subtle: #F4F5FA;
    --text-main: #181A2A;
    --text-muted: #646A82;
    --border-col: #E6E8F0;
    --accent: #6E78E8;
    --accent-hover: #5862D4;
    --accent-soft: #A5AEFA;
    --navbar-bg: #FFFFFF;
    --navbar-fg: #181A2A;
    --shadow-card: 0 2px 8px rgba(15, 23, 42, 0.04);
  }

  [data-psycho-theme='purple_dark'] {
    --bg-main: #11132A;
    --bg-card: #191D3D;
    --bg-sidebar: #161936;
    --bg-card-hdr: rgba(129, 140, 248, 0.14);
    --bg-subtle: #21264F;
    --text-main: #E8ECFF;
    --text-muted: #A3ACDB;
    --border-col: #2E356B;
    --accent: #818CF8;
    --accent-hover: #6366F1;
    --accent-soft: #A5B4FC;
    --navbar-bg: linear-gradient(95deg, #1E234E 0%, #3E469E 60%, #6366F1 100%);
    --navbar-fg: #FFFFFF;
    --shadow-card: 0 4px 16px rgba(5, 7, 20, 0.35);
  }

  [data-psycho-theme='black_minimal'] {
    --bg-main: #09090B;
    --bg-card: #121216;
    --bg-sidebar: #0F0F13;
    --bg-card-hdr: #18181F;
    --bg-subtle: #1C1C24;
    --text-main: #F4F4F6;
    --text-muted: #9CA3AF;
    --border-col: #262630;
    --accent: #8B5CF6;
    --accent-hover: #7C3AED;
    --accent-soft: #A78BFA;
    --navbar-bg: #0D0D11;
    --navbar-fg: #F4F4F6;
    --shadow-card: 0 4px 16px rgba(0, 0, 0, 0.55);
  }

  body, .bslib-page-navbar, input, button, select, textarea, .dataTables_wrapper {
    font-family: 'Plus Jakarta Sans', -apple-system, BlinkMacSystemFont, 'Segoe UI', sans-serif !important;
    background-color: var(--bg-main) !important;
    color: var(--text-main) !important;
  }

  .navbar {
    background: var(--navbar-bg) !important;
    border-bottom: 1px solid var(--border-col);
    box-shadow: 0 2px 10px rgba(0, 0, 0, 0.08);
    padding-top: 0.55rem;
    padding-bottom: 0.55rem;
  }

  .navbar .navbar-brand, .navbar .nav-link, .navbar .navbar-text {
    color: var(--navbar-fg) !important;
  }

  [data-psycho-theme='white_minimal'] .navbar .navbar-brand {
    color: #5660C8 !important;
  }
  [data-psycho-theme='black_minimal'] .navbar .navbar-brand {
    color: #A78BFA !important;
  }

  .navbar .nav-link {
    font-weight: 500;
    border-radius: 8px;
    padding: 0.42rem 0.85rem !important;
    transition: all 0.18s ease;
  }

  .navbar .nav-link.active {
    font-weight: 700;
    background-color: rgba(110, 120, 232, 0.18);
    border-bottom: 2px solid var(--accent);
  }

  .card {
    background-color: var(--bg-card) !important;
    border: 1px solid var(--border-col) !important;
    border-radius: 14px !important;
    box-shadow: var(--shadow-card) !important;
    margin-bottom: 14px;
  }

  .card-header {
    background-color: var(--bg-card-hdr) !important;
    color: var(--text-main) !important;
    font-weight: 700;
    font-size: 0.92rem;
    border-bottom: 1px solid var(--border-col) !important;
    padding: 0.72rem 1rem;
    display: flex;
    align-items: center;
    justify-content: space-between;
  }

  .sidebar {
    background-color: var(--bg-sidebar) !important;
    border-right: 1px solid var(--border-col) !important;
  }

  .btn-primary {
    background-color: var(--accent) !important;
    border-color: var(--accent) !important;
    color: #FFFFFF !important;
    font-weight: 600;
    border-radius: 10px;
  }
  .btn-primary:hover, .btn-primary:focus {
    background-color: var(--accent-hover) !important;
    border-color: var(--accent-hover) !important;
  }

  .btn-secondary, .btn-outline-secondary {
    border-radius: 10px;
    font-weight: 600;
  }

  .form-control, .form-select, .selectize-input {
    background-color: var(--bg-card) !important;
    color: var(--text-main) !important;
    border: 1px solid var(--border-col) !important;
    border-radius: 9px !important;
  }

  .psycho-locked {
    opacity: 0.42 !important;
    pointer-events: none !important;
    filter: grayscale(70%);
    transition: opacity 0.2s ease;
  }

  .psycho-tip-badge {
    color: var(--accent);
    cursor: help;
    font-size: 0.88rem;
  }

  .nav-ctrl-wrap {
    display: flex;
    align-items: center;
    gap: 8px;
  }
  .nav-ctrl-wrap .form-group {
    margin-bottom: 0 !important;
  }
  .nav-ctrl-wrap select {
    font-size: 0.78rem !important;
    padding: 0.25rem 0.55rem !important;
    height: auto !important;
    border-radius: 8px !important;
  }

  .pkg-tile {
    border: 1px solid var(--border-col);
    background-color: var(--bg-subtle);
    border-radius: 12px;
    padding: 12px 14px;
    transition: border-color 0.2s ease;
  }
  .pkg-tile.active {
    border-color: var(--accent);
  }

  .value-box {
    border-radius: 14px !important;
    border: 1px solid var(--border-col) !important;
  }
  .value-box .value-box-title {
    text-transform: uppercase;
    letter-spacing: 0.04em;
    font-size: 0.70rem;
    font-weight: 700;
  }
  .value-box .value-box-value {
    font-size: 1.42rem;
    font-weight: 800;
  }

  table.dataTable {
    color: var(--text-main) !important;
  }
  .dataTables_wrapper .dataTables_length,
  .dataTables_wrapper .dataTables_filter,
  .dataTables_wrapper .dataTables_info,
  .dataTables_wrapper .dataTables_paginate {
    color: var(--text-muted) !important;
    font-size: 0.82rem;
  }
"

theme_js <- "
Shiny.addCustomMessageHandler('set_psycho_theme', function(msg) {
  document.documentElement.setAttribute('data-psycho-theme', msg.theme);
  document.documentElement.setAttribute('data-bs-theme', msg.bs_mode);
});

Shiny.addCustomMessageHandler('toggle_control_lock', function(msg) {
  var el = document.getElementById(msg.id);
  if (!el) return;
  var wrap = el.closest('.shiny-input-container');
  if (wrap) {
    if (msg.locked) wrap.classList.add('psycho-locked');
    else wrap.classList.remove('psycho-locked');
  }
  el.disabled = !!msg.locked;
});
"

get_plot_palette <- function(pal_choice = "purple") {
  if (identical(pal_choice, "default")) PALETTE_DEFAULT else PALETTE_PURPLE
}

theme_psycho <- function(base_size = 11.5, ui_theme = "purple_light") {
  is_dark <- ui_theme %in% c("purple_dark", "black_minimal")
  bg_col  <- switch(ui_theme,
                    "purple_dark"   = "#191D3D",
                    "black_minimal" = "#121216",
                    "#FFFFFF")
  fg_col  <- if (is_dark) "#E8ECFF" else "#1E2240"
  sub_col <- if (is_dark) "#A3ACDB" else "#5A6282"
  ax_col  <- if (is_dark) "#3A4278" else "#CBD2F6"

  ggplot2::theme_classic(base_size = base_size) +
    ggplot2::theme(
      plot.background  = ggplot2::element_rect(fill = bg_col, colour = NA),
      panel.background = ggplot2::element_rect(fill = bg_col, colour = NA),
      legend.background = ggplot2::element_rect(fill = bg_col, colour = NA),
      legend.key       = ggplot2::element_rect(fill = bg_col, colour = NA),
      plot.title       = ggplot2::element_text(face = "bold", size = base_size + 1, colour = fg_col),
      plot.subtitle    = ggplot2::element_text(size = base_size - 1, colour = sub_col),
      axis.title       = ggplot2::element_text(colour = fg_col, face = "bold"),
      axis.text        = ggplot2::element_text(colour = sub_col),
      axis.line        = ggplot2::element_line(colour = ax_col),
      legend.text      = ggplot2::element_text(colour = fg_col),
      legend.position  = "bottom",
      legend.title     = ggplot2::element_blank(),
      plot.margin      = ggplot2::margin(8, 12, 8, 8)
    )
}

empty_dt <- function(msg = "No data available.") {
  DT::datatable(
    data.frame(Status = msg, check.names = FALSE),
    rownames = FALSE,
    options = list(dom = "t", ordering = FALSE, pageLength = 5,
                   columnDefs = list(list(className = "dt-center", targets = "_all")))
  )
}

plotly_blank <- function() {
  plotly::plot_ly(x = numeric(0), y = numeric(0), type = "scatter", mode = "markers")
}

safe_ggplotly <- function(p, ...) {
  if (is.null(p)) return(plotly_blank())
  out <- tryCatch(
    suppressWarnings(suppressMessages(plotly::ggplotly(p, ...))),
    error = function(e) NULL
  )
  if (is.null(out)) plotly_blank() else out
}

itemtype_from_code <- function(code) switch(
  code,
  "1PL"  = "Rasch",
  "2PL"  = "2PL",
  "3PL"  = "3PL",
  "4PL"  = "4PL",
  "GRM"  = "graded",
  "GPCM" = "gpcm",
  "2PL"
)

is_poly_code <- function(code) code %in% c("GRM", "GPCM")

sample_size_warning <- function(n, model_code, lang = "en") {
  if (is.na(n)) return("")
  is_id <- identical(lang, "id")
  if (model_code %in% c("3PL", "4PL") && n < 500L) {
    return(if (is_id)
      sprintf("Peringatan ukuran sampel: Model %s dengan N = %d (< 500) berisiko menghasilkan estimasi asimtot (c/d) yang tidak stabil.", model_code, n)
      else sprintf("Sample size notice: Model %s with N = %d (< 500) may yield unstable asymptote (c/d) estimates.", model_code, n))
  }
  if (model_code %in% c("2PL", "GRM", "GPCM") && n < 200L) {
    return(if (is_id)
      sprintf("Peringatan ukuran sampel: Model %s dengan N = %d (< 200) memiliki SE parameter yang relatif lebar.", model_code, n)
      else sprintf("Sample size notice: Model %s with N = %d (< 200) yields wider parameter standard errors.", model_code, n))
  }
  if (model_code == "1PL" && n < 100L) {
    return(if (is_id)
      sprintf("Peringatan ukuran sampel: Model Rasch (1PL) dengan N = %d (< 100) perlu diinterpretasikan secara hati-hati.", model_code, n)
      else sprintf("Sample size notice: Rasch (1PL) model with N = %d (< 100) requires cautious interpretation.", model_code, n))
  }
  ""
}

## ---------------- 4. IRT PROBABILITY & INFORMATION ----------------
grm_probs <- function(theta, a, b) {
  n <- length(theta); K <- length(b) + 1L
  if (K == 1L) return(matrix(1, nrow = n, ncol = 1L))
  cum <- vapply(b, function(bk) 1 / (1 + exp(-a * (theta - bk))), numeric(n))
  if (is.null(dim(cum))) cum <- matrix(cum, ncol = length(b))
  P <- matrix(0, nrow = n, ncol = K)
  P[, 1] <- 1 - cum[, 1]
  if (K > 2L) for (kk in 2:(K - 1L)) P[, kk] <- cum[, kk - 1L] - cum[, kk]
  P[, K] <- cum[, K - 1L]
  pmax(P, 0)
}

gpcm_probs <- function(theta, a, b) {
  n <- length(theta); K <- length(b) + 1L
  z <- matrix(0, nrow = n, ncol = K)
  if (K > 1L) for (kk in seq_len(K - 1L)) z[, kk + 1L] <- z[, kk] + a * (theta - b[kk])
  z <- z - apply(z, 1, max)
  e <- exp(z); e / rowSums(e)
}

make_prob_fun <- function(par_row, model_code) {
  if (!is_poly_code(model_code)) {
    a  <- as.numeric(par_row$a); b <- as.numeric(par_row$b)
    cc <- if ("c" %in% names(par_row)) as.numeric(par_row$c) else 0
    dd <- if ("d" %in% names(par_row)) as.numeric(par_row$d) else 1
    if (is.na(cc)) cc <- 0; if (is.na(dd)) dd <- 1
    function(theta) {
      p1 <- cc + (dd - cc) / (1 + exp(-a * (theta - b)))
      cbind(1 - p1, p1)
    }
  } else {
    a <- as.numeric(par_row$a)
    bcols <- grep("^b[0-9]+$", names(par_row), value = TRUE)
    bcols <- bcols[order(as.integer(sub("b", "", bcols)))]
    b <- unlist(par_row[bcols], use.names = FALSE)
    if (model_code == "GRM") function(theta) grm_probs(theta, a, b)
    else                    function(theta) gpcm_probs(theta, a, b)
  }
}

item_info_fun <- function(pf, theta, h = 1e-4) {
  P  <- pf(theta)
  dP <- (pf(theta + h) - pf(theta - h)) / (2 * h)
  rowSums((dP^2) / pmax(P, 1e-12))
}

## ---------------- 5. SIMULATION ----------------
simulate_irt_data <- function(n, k, theta_dist = "normal",
                              a_rng = c(0.8, 1.8), b_rng = c(-2, 2),
                              c_rng = c(0, 0.15), d_rng = c(0.92, 1),
                              model = "2PL", ncat = 4, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)

  theta <- switch(
    theta_dist,
    "normal"  = rnorm(n, 0, 1),
    "uniform" = runif(n, -3, 3),
    "bimodal" = { g <- sample(c(-1.5, 1.5), n, replace = TRUE); g + rnorm(n, 0, 0.65) },
    rnorm(n, 0, 1)
  )

  if (!is_poly_code(model)) {
    a  <- if (model == "1PL") rep(1, k) else runif(k, a_rng[1], a_rng[2])
    b  <- runif(k, b_rng[1], b_rng[2])
    cc <- if (model %in% c("3PL", "4PL")) runif(k, c_rng[1], c_rng[2]) else rep(0, k)
    dd <- if (model == "4PL") runif(k, d_rng[1], d_rng[2]) else rep(1, k)
    P <- vapply(seq_len(k), function(j)
      cc[j] + (dd[j] - cc[j]) / (1 + exp(-a[j] * (theta - b[j]))), numeric(n))
    X <- matrix(rbinom(n * k, 1, as.vector(P)), nrow = n, ncol = k)
    colnames(X) <- sprintf("B%02d", seq_len(k))
    return(list(data = as.data.frame(X), theta = theta,
                params = data.frame(item = colnames(X), a = a, b = b,
                                    c = cc, d = dd, stringsAsFactors = FALSE)))
  }

  a  <- runif(k, a_rng[1], a_rng[2])
  th <- lapply(seq_len(k), function(j) sort(runif(ncat - 1L, b_rng[1], b_rng[2])))
  X  <- matrix(NA_integer_, nrow = n, ncol = k)
  for (j in seq_len(k)) {
    P <- if (model == "GRM") grm_probs(theta, a[j], th[[j]]) else gpcm_probs(theta, a[j], th[[j]])
    X[, j] <- apply(P, 1, function(p) sample.int(ncat, 1, prob = p)) - 1L
  }
  colnames(X) <- sprintf("B%02d", seq_len(k))
  params <- data.frame(item = colnames(X), a = a, stringsAsFactors = FALSE)
  for (jj in seq_len(ncat - 1L))
    params[[paste0("b", jj)]] <- vapply(th, function(x) x[jj], numeric(1))
  list(data = as.data.frame(X), theta = theta, params = params)
}

## ---------------- 6. CTT & MCDONALD'S OMEGA (PSYCH-AWARE) ----------------
compute_omega_total <- function(resp, use_psych = TRUE) {
  if (!isTRUE(use_psych) || !requireNamespace("psych", quietly = TRUE)) return(NA_real_)
  om <- tryCatch({
    res <- suppressWarnings(suppressMessages(
      psych::omega(as.data.frame(resp), nfactors = 1, plot = FALSE)
    ))
    as.numeric(res$omega.tot)
  }, error = function(e) NA_real_)
  if (is.finite(om) && om > 0 && om <= 1) return(om)

  tryCatch({
    R <- suppressWarnings(cor(resp, use = "pairwise.complete.obs"))
    R[is.na(R)] <- 0; diag(R) <- 1
    fa1 <- suppressWarnings(psych::fa(R, nfactors = 1, fm = "minres", warnings = FALSE))
    lam <- as.numeric(fa1$loadings[, 1])
    u2  <- as.numeric(fa1$uniquenesses)
    val <- (sum(lam)^2) / (sum(lam)^2 + sum(u2))
    if (is.finite(val) && val > 0 && val <= 1) val else NA_real_
  }, error = function(e) NA_real_)
}

compute_ctt <- function(resp, use_psych = TRUE) {
  resp <- as.data.frame(resp, check.names = FALSE)
  k <- ncol(resp); total <- rowSums(resp, na.rm = TRUE)
  item_stats <- data.frame(
    Item = names(resp),
    N    = vapply(resp, function(x) sum(!is.na(x)), numeric(1)),
    Mean = vapply(resp, function(x) mean(x, na.rm = TRUE), numeric(1)),
    SD   = vapply(resp, function(x) stats::sd(x, na.rm = TRUE), numeric(1)),
    stringsAsFactors = FALSE
  )
  mx <- vapply(resp, function(x) suppressWarnings(max(x, na.rm = TRUE)), numeric(1))
  mn <- vapply(resp, function(x) suppressWarnings(min(x, na.rm = TRUE)), numeric(1))
  rng <- mx - mn
  rng[!is.finite(rng) | rng <= 0] <- 1
  item_stats$p <- (item_stats$Mean - mn) / rng

  al <- if (isTRUE(use_psych) && requireNamespace("psych", quietly = TRUE)) {
    tryCatch(suppressWarnings(psych::alpha(resp, check.keys = FALSE)), error = function(e) NULL)
  } else NULL

  ra <- NA_real_; sa <- NA_real_
  if (!is.null(al)) {
    ra <- as.numeric(al$total$raw_alpha)
    sa <- as.numeric(al$total$std.alpha)
    item_stats$r_it_corr <- if (!is.null(al$item.stats) && "r.drop" %in% names(al$item.stats)) {
      as.numeric(al$item.stats$r.drop)
    } else {
      vapply(seq_len(k), function(j) {
        x <- resp[[j]]
        suppressWarnings(cor(x, total - ifelse(is.na(x), 0, x), use = "pairwise.complete.obs"))
      }, numeric(1))
    }
    item_stats$Alpha_Drop <- if (!is.null(al$alpha.drop) && "raw_alpha" %in% names(al$alpha.drop)) {
      as.numeric(al$alpha.drop$raw_alpha)
    } else rep(NA_real_, k)
  } else {
    item_stats$r_it_corr <- vapply(seq_len(k), function(j) {
      x <- resp[[j]]
      suppressWarnings(cor(x, total - ifelse(is.na(x), 0, x), use = "pairwise.complete.obs"))
    }, numeric(1))
    item_stats$Alpha_Drop <- vapply(seq_len(k), function(j) {
      sub_df <- resp[, -j, drop = FALSE]
      S <- stats::cov(sub_df, use = "pairwise.complete.obs")
      kk <- ncol(sub_df)
      if (kk < 2L || sum(S, na.rm = TRUE) <= 0) return(NA_real_)
      (kk / (kk - 1)) * (1 - sum(diag(S), na.rm = TRUE) / sum(S, na.rm = TRUE))
    }, numeric(1))
    S_all <- stats::cov(resp, use = "pairwise.complete.obs")
    if (sum(S_all, na.rm = TRUE) > 0) {
      ra <- (k / (k - 1)) * (1 - sum(diag(S_all), na.rm = TRUE) / sum(S_all, na.rm = TRUE))
    }
    R <- suppressWarnings(cor(resp, use = "pairwise.complete.obs"))
    off <- R[upper.tri(R)]; rbar <- mean(off, na.rm = TRUE)
    if (is.finite(rbar)) sa <- k * rbar / (1 + (k - 1) * rbar)
  }

  omega_tot <- compute_omega_total(resp, use_psych = use_psych)
  list(item_stats = item_stats, raw_alpha = ra, std_alpha = sa,
       omega_tot = omega_tot, mean_p = mean(item_stats$p, na.rm = TRUE), k = k,
       engine = if (!is.null(al)) "psych::alpha & psych::omega" else "Base R Covariance (psych OFF)")
}

## ---------------- 7. MIRT GLOBAL FIT (M2) & ITEM FIT (S_X2 / INFIT) ----------------
extract_irt_se <- function(fit, item_names) {
  co_se <- tryCatch(mirt::coef(fit, IRTpars = TRUE, printSE = TRUE),
                    error = function(e) NULL)
  if (is.null(co_se) || !is.list(co_se)) return(NULL)

  rows <- lapply(item_names, function(it) {
    mat <- co_se[[it]]
    if (is.matrix(mat) && nrow(mat) >= 2L && "SE" %in% rownames(mat)) {
      as.data.frame(as.list(mat["SE", ]), stringsAsFactors = FALSE, check.names = FALSE)
    } else {
      NULL
    }
  })
  if (all(vapply(rows, is.null, logical(1)))) return(NULL)
  all_cols <- unique(unlist(lapply(rows, names)))
  out <- do.call(rbind, lapply(seq_along(item_names), function(i) {
    r <- rows[[i]]
    vals <- stats::setNames(rep(NA_real_, length(all_cols)), all_cols)
    if (!is.null(r)) {
      for (cn in names(r)) vals[cn] <- suppressWarnings(as.numeric(r[[cn]]))
    }
    df1 <- as.data.frame(as.list(vals), stringsAsFactors = FALSE, check.names = FALSE)
    df1$item <- item_names[i]
    df1
  }))
  if ("g" %in% names(out)) names(out)[names(out) == "g"] <- "c"
  if ("u" %in% names(out)) names(out)[names(out) == "u"] <- "d"
  out
}

compute_global_fit <- function(fit, resp) {
  has_na <- any(is.na(resp))
  res <- tryCatch(
    suppressWarnings(mirt::M2(fit, na.rm = has_na)),
    error = function(e) NULL
  )
  if (is.null(res)) {
    res <- tryCatch(
      suppressWarnings(mirt::M2(fit, type = "C2", na.rm = has_na)),
      error = function(e) NULL
    )
  }
  if (is.null(res) || !nrow(res)) {
    return(list(ok = FALSE,
                msg = "M2/C2 cannot be computed (insufficient df or sparse missing pattern)."))
  }
  df <- as.data.frame(res, stringsAsFactors = FALSE)
  list(ok = TRUE, table = df, method = if ("C2" %in% names(df)) "C2" else "M2")
}

compute_item_fit <- function(fit, model_code, resp) {
  has_na <- any(is.na(resp))
  stats_req <- if (model_code == "1PL") c("S_X2", "infit") else "S_X2"
  res <- tryCatch(
    suppressWarnings(mirt::itemfit(fit, fit_stats = stats_req, na.rm = has_na)),
    error = function(e) {
      tryCatch(
        suppressWarnings(mirt::itemfit(fit, fit_stats = "S_X2", na.rm = has_na)),
        error = function(e2) NULL
      )
    }
  )
  if (is.null(res) || !nrow(res)) {
    return(list(ok = FALSE,
                msg = "Item fit statistics cannot be computed for this configuration."))
  }
  df <- as.data.frame(res, stringsAsFactors = FALSE)
  if ("item" %in% names(df)) names(df)[names(df) == "item"] <- "Item"
  if ("p.S_X2" %in% names(df)) {
    df$Status <- ifelse(is.na(df$p.S_X2), "NA",
                        ifelse(df$p.S_X2 < 0.05, "Review", "Fit"))
  }
  list(ok = TRUE, table = df)
}

## ---------------- 8. OPTIONAL MULTI-PACKAGE WORKERS (ltm, TAM, eRm, lavaan) ----------------
run_optional_engines <- function(resp, model_code, active_pkgs) {
  results <- list()
  resp_df <- as.data.frame(resp)

  ## A. ltm engine
  if (isTRUE(active_pkgs$ltm) && requireNamespace("ltm", quietly = TRUE)) {
    results$ltm <- tryCatch({
      if (!is_poly_code(model_code)) {
        fit_ltm <- switch(
          model_code,
          "1PL" = ltm::rasch(resp_df),
          "2PL" = ltm::ltm(resp_df ~ z1),
          "3PL" = ltm::tpm(resp_df),
          ltm::ltm(resp_df ~ z1)
        )
        co <- stats::coef(fit_ltm)
        df_co <- as.data.frame(co)
        df_co$Item <- rownames(df_co)
        rownames(df_co) <- NULL
        list(
          ok = TRUE,
          summary = data.frame(
            Engine = paste0("ltm (", model_code, ")"),
            logLik = round(as.numeric(logLik(fit_ltm)), 2),
            AIC    = round(stats::AIC(fit_ltm), 2),
            BIC    = round(stats::BIC(fit_ltm), 2),
            stringsAsFactors = FALSE
          ),
          params = df_co
        )
      } else {
        fit_grm <- ltm::grm(resp_df)
        co <- stats::coef(fit_grm)
        df_co <- as.data.frame(co)
        df_co$Item <- rownames(df_co)
        rownames(df_co) <- NULL
        list(
          ok = TRUE,
          summary = data.frame(
            Engine = "ltm::grm",
            logLik = round(as.numeric(logLik(fit_grm)), 2),
            AIC    = round(stats::AIC(fit_grm), 2),
            BIC    = round(stats::BIC(fit_grm), 2),
            stringsAsFactors = FALSE
          ),
          params = df_co
        )
      }
    }, error = function(e) list(ok = FALSE, msg = conditionMessage(e)))
  }

  ## B. TAM engine
  if (isTRUE(active_pkgs$TAM) && requireNamespace("TAM", quietly = TRUE)) {
    results$TAM <- tryCatch({
      tam_mod <- if (model_code == "2PL") {
        TAM::tam.mml.2pl(resp = resp_df, verbose = FALSE)
      } else {
        TAM::tam.mml(resp = resp_df, verbose = FALSE)
      }
      tfit <- TAM::tam.fit(tam_mod, progress = FALSE)$itemfit
      wle  <- TAM::tam.wle(tam_mod, progress = FALSE)
      list(
        ok = TRUE,
        summary = data.frame(
          Engine  = if (model_code == "2PL") "TAM::tam.mml.2pl" else "TAM::tam.mml",
          logLik  = round(as.numeric(tam_mod$ic$loglike), 2),
          AIC     = round(as.numeric(tam_mod$ic$AIC), 2),
          BIC     = round(as.numeric(tam_mod$ic$BIC), 2),
          WLE_Rel = round(as.numeric(wle$WLE.rel[1]), 3),
          stringsAsFactors = FALSE
        ),
        itemfit = as.data.frame(tfit)
      )
    }, error = function(e) list(ok = FALSE, msg = conditionMessage(e)))
  }

  ## C. eRm engine (CML estimation)
  if (isTRUE(active_pkgs$eRm) && requireNamespace("eRm", quietly = TRUE)) {
    results$eRm <- tryCatch({
      resp_complete <- resp_df[stats::complete.cases(resp_df), , drop = FALSE]
      erm_mod <- if (!is_poly_code(model_code)) {
        eRm::RM(resp_complete)
      } else if (model_code == "GPCM") {
        eRm::PCM(resp_complete)
      } else {
        eRm::RSM(resp_complete)
      }
      pp <- eRm::person.parameter(erm_mod)
      ifit <- eRm::itemfit(pp)
      lr <- tryCatch(eRm::LRtest(erm_mod), error = function(e) NULL)
      df_fit <- data.frame(
        Item        = names(ifit$i.outfitMSQ),
        Outfit_MNSQ = round(as.numeric(ifit$i.outfitMSQ), 3),
        Infit_MNSQ  = round(as.numeric(ifit$i.infitMSQ), 3),
        stringsAsFactors = FALSE
      )
      df_fit$Rasch_Status <- ifelse(
        df_fit$Infit_MNSQ >= 0.60 & df_fit$Infit_MNSQ <= 1.40 &
          df_fit$Outfit_MNSQ >= 0.60 & df_fit$Outfit_MNSQ <= 1.40,
        "Productive (0.60-1.40)", "Review"
      )
      list(
        ok = TRUE,
        summary = data.frame(
          Engine    = if (!is_poly_code(model_code)) "eRm::RM (CML)" else "eRm::PCM/RSM (CML)",
          CML_logLik = round(as.numeric(erm_mod$loglik), 2),
          LR_X2     = if (!is.null(lr)) round(as.numeric(lr$LR), 3) else NA_real_,
          LR_df     = if (!is.null(lr)) as.integer(lr$df) else NA_integer_,
          LR_p      = if (!is.null(lr)) round(as.numeric(lr$pvalue), 4) else NA_real_,
          stringsAsFactors = FALSE
        ),
        itemfit = df_fit
      )
    }, error = function(e) list(ok = FALSE, msg = conditionMessage(e)))
  }

  results
}

run_lavaan_cfa <- function(resp) {
  if (!requireNamespace("lavaan", quietly = TRUE)) {
    return(list(ok = FALSE, msg = "Package lavaan is not installed."))
  }
  tryCatch({
    resp_df <- as.data.frame(resp)
    items <- names(resp_df)
    mod_syn <- paste0("F1 =~ ", paste(items, collapse = " + "))
    fit_cfa <- lavaan::cfa(mod_syn, data = resp_df, ordered = items, estimator = "WLSMV")
    fm <- lavaan::fitMeasures(fit_cfa, c("chisq.scaled", "df.scaled", "pvalue.scaled",
                                         "cfi.scaled", "tli.scaled",
                                         "rmsea.scaled", "srmr"))
    pe <- lavaan::standardizedSolution(fit_cfa)
    loads <- pe[pe$op == "=~", c("rhs", "est.std", "se", "pvalue"), drop = FALSE]
    names(loads) <- c("Item", "Std_Loading", "SE", "p_value")
    list(
      ok = TRUE,
      fit_df = data.frame(
        Chisq  = round(as.numeric(fm["chisq.scaled"]), 2),
        df     = as.integer(fm["df.scaled"]),
        p      = round(as.numeric(fm["pvalue.scaled"]), 4),
        CFI    = round(as.numeric(fm["cfi.scaled"]), 3),
        TLI    = round(as.numeric(fm["tli.scaled"]), 3),
        RMSEA  = round(as.numeric(fm["rmsea.scaled"]), 3),
        SRMR   = round(as.numeric(fm["srmr"]), 3),
        stringsAsFactors = FALSE
      ),
      loadings = loads
    )
  }, error = function(e) list(ok = FALSE, msg = conditionMessage(e)))
}

## ---------------- 9. DATA UTILITIES ----------------
detect_meta <- function(df) {
  nm <- names(df)
  is_meta <- vapply(nm, function(n) {
    x <- df[[n]]
    if (!is.numeric(x)) return(TRUE)
    ux <- unique(x[!is.na(x)])
    if (length(ux) > 10L) return(TRUE)
    grepl("^(id|no|nomor|grup|group|kelas|class|sex|gender|jk|sekolah|school|jurusan|kategori|status|nama|name|kode|code)",
          tolower(n), perl = TRUE)
  }, logical(1))
  nm[is_meta]
}

prepare_items <- function(df, meta) {
  meta <- intersect(meta, names(df))
  cand <- setdiff(names(df), meta)
  msgs <- character(0)
  if (!length(cand)) return(list(ok = FALSE, msg = "No item columns detected."))
  num_cols <- cand[vapply(df[cand], is.numeric, logical(1))]
  nonnum <- setdiff(cand, num_cols)
  if (length(nonnum))
    msgs <- c(msgs, paste0("Non-numeric columns ignored: ", paste(nonnum, collapse = ", "), "."))
  if (!length(num_cols))
    return(list(ok = FALSE, msg = c(msgs, "All candidate item columns are non-numeric.")))
  resp <- as.data.frame(df[num_cols], check.names = FALSE)
  vars <- vapply(resp, function(x) suppressWarnings(stats::var(x, na.rm = TRUE)), numeric(1))
  zero <- names(vars)[!is.finite(vars) | vars <= 0]
  if (length(zero))
    return(list(ok = FALSE, resp = resp, items = num_cols,
                msg = c(msgs, paste0("Zero-variance items: ", paste(zero, collapse = ", "), "."))))
  if (ncol(resp) < 3L)
    return(list(ok = FALSE, msg = c(msgs, "At least 3 items are required.")))
  all_na <- names(resp)[vapply(resp, function(x) all(is.na(x)), logical(1))]
  if (length(all_na))
    return(list(ok = FALSE, msg = c(msgs, paste0("Empty items: ", paste(all_na, collapse = ", ")))))
  list(ok = TRUE, msg = msgs, resp = resp, items = num_cols)
}

validate_params_df <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
  has_b <- "b" %in% names(df)
  bcols <- grep("^b[0-9]+$", names(df), value = TRUE)
  if (!all(c("item", "a") %in% names(df)) || (!has_b && !length(bcols)))
    return(list(ok = FALSE, msg = "Required columns: item, a, and (b or b1, b2, ...)"))
  df$item <- as.character(df$item)
  df$a <- suppressWarnings(as.numeric(df$a))
  if (any(is.na(df$a) | df$a <= 0)) return(list(ok = FALSE, msg = "Parameter a must be > 0."))
  if (has_b) {
    df$b <- suppressWarnings(as.numeric(df$b))
    if (any(is.na(df$b))) return(list(ok = FALSE, msg = "Column b must be numeric."))
    if (!"c" %in% names(df)) df$c <- 0
    if (!"d" %in% names(df)) df$d <- 1
    df$c[is.na(df$c)] <- 0; df$d[is.na(df$d)] <- 1
    if (any(df$d <= df$c)) return(list(ok = FALSE, msg = "Parameter d must be > c."))
  } else {
    for (col in bcols) df[[col]] <- suppressWarnings(as.numeric(df[[col]]))
    if (any(is.na(as.matrix(df[, bcols, drop = FALSE]))))
      return(list(ok = FALSE, msg = "Threshold columns b1..bk must be numeric."))
  }
  list(ok = TRUE, params = df)
}

## ---------------- 10. VISUALIZATION ----------------
build_icc_plot <- function(params, model_code, sel, theta_grid,
                           ui_theme = "purple_light", pal_choice = "purple", lang = "en") {
  pal <- get_plot_palette(pal_choice)
  sel <- intersect(sel, as.character(params$item))
  if (!length(sel)) sel <- as.character(params$item)[1]
  is_id <- identical(lang, "id")

  if (!is_poly_code(model_code)) {
    dfs <- lapply(sel, function(it) {
      row <- params[params$item == it, , drop = FALSE]
      P   <- make_prob_fun(row, model_code)(theta_grid)
      data.frame(theta = theta_grid, P = P[, ncol(P)], Item = it, stringsAsFactors = FALSE)
    })
    df <- do.call(rbind, dfs)
    ggplot(df, aes(x = theta, y = P, colour = Item)) +
      geom_line(linewidth = 0.95) +
      scale_colour_manual(values = rep(pal, length.out = length(sel))) +
      labs(x = "\u03B8 (Latent Trait)", y = "P(X = 1 | \u03B8)",
           title = if (is_id) "Kurva Karakteristik Butir (ICC)" else "Item Characteristic Curves (ICC)") +
      theme_psycho(ui_theme = ui_theme)
  } else {
    dfs <- lapply(sel, function(it) {
      row <- params[params$item == it, , drop = FALSE]
      P   <- make_prob_fun(row, model_code)(theta_grid)
      K   <- ncol(P)
      data.frame(theta = rep(theta_grid, times = K), P = as.vector(P),
                 Category = factor(rep(seq_len(K) - 1L, each = length(theta_grid))),
                 Item = it, stringsAsFactors = FALSE)
    })
    df <- do.call(rbind, dfs)
    ggplot(df, aes(x = theta, y = P, colour = Category)) +
      geom_line(linewidth = 0.85) +
      facet_wrap(~ Item, scales = "free_y") +
      scale_colour_manual(values = rep(pal, length.out = nlevels(df$Category))) +
      labs(x = "\u03B8 (Latent Trait)",
           y = if (is_id) "Probabilitas kategori" else "Category probability",
           title = if (is_id) "Kurva Karakteristik Kategori (CCC)" else "Category Characteristic Curves (CCC)") +
      theme_psycho(ui_theme = ui_theme)
  }
}

build_info_plots <- function(params, model_code, sel, theta_grid,
                             ui_theme = "purple_light", pal_choice = "purple", lang = "en") {
  pal <- get_plot_palette(pal_choice)
  is_dark <- ui_theme %in% c("purple_dark", "black_minimal")
  tif_col <- if (is_dark) "#F4F4F6" else "#1E2240"
  se_col  <- pal[1]
  is_id   <- identical(lang, "id")

  items <- as.character(params$item)
  info_mat <- vapply(items, function(it) {
    row <- params[params$item == it, , drop = FALSE]
    item_info_fun(make_prob_fun(row, model_code), theta_grid)
  }, numeric(length(theta_grid)))
  if (is.null(dim(info_mat))) info_mat <- matrix(info_mat, ncol = length(items))
  colnames(info_mat) <- items

  tif <- rowSums(info_mat); se <- 1 / sqrt(pmax(tif, 1e-9))
  sel <- intersect(sel, items); if (!length(sel)) sel <- items[1]

  df_iif <- data.frame(theta = rep(theta_grid, length(sel)),
                       info  = as.vector(info_mat[, sel, drop = FALSE]),
                       Item  = rep(sel, each = length(theta_grid)), stringsAsFactors = FALSE)
  df_tif <- data.frame(theta = theta_grid, info = tif)
  df_se  <- data.frame(theta = theta_grid, se   = se)

  p_iif <- ggplot() +
    geom_line(data = df_iif, aes(x = theta, y = info, colour = Item),
              linewidth = 0.65, alpha = 0.78) +
    geom_line(data = df_tif, aes(x = theta, y = info), colour = tif_col, linewidth = 1.25) +
    scale_colour_manual(values = rep(pal, length.out = length(sel))) +
    labs(x = "\u03B8 (Latent Trait)",
         y = if (is_id) "Informasi I(\u03B8)" else "Information I(\u03B8)",
         title = if (is_id) "Fungsi Informasi Butir (IIF) & Tes (TIF)" else "Item & Test Information Functions",
         subtitle = if (is_id) "Garis tebal = TIF total" else "Bold curve = Total Test Information (TIF)") +
    theme_psycho(ui_theme = ui_theme)

  p_se <- ggplot(df_se, aes(x = theta, y = se)) +
    geom_line(colour = se_col, linewidth = 1.1) +
    labs(x = "\u03B8 (Latent Trait)", y = "SE(\u03B8)",
         title = if (is_id) "Kesalahan Baku Pengukuran SE(\u03B8)" else "Standard Error of Measurement SE(\u03B8)") +
    theme_psycho(ui_theme = ui_theme)

  list(iif = p_iif, se = p_se, info_mat = info_mat, tif = tif, se_vals = se)
}

build_wright_plot <- function(theta, params, model_code,
                              ui_theme = "purple_light", pal_choice = "purple", lang = "en") {
  theta <- theta[is.finite(theta)]
  if (!length(theta)) return(NULL)
  pal <- get_plot_palette(pal_choice)
  is_dark <- ui_theme %in% c("purple_dark", "black_minimal")
  txt_col <- if (is_dark) "#E8ECFF" else "#1E2240"
  is_id <- identical(lang, "id")

  if (!is_poly_code(model_code)) {
    dfb <- data.frame(Item = as.character(params$item),
                      b = as.numeric(params$b), stringsAsFactors = FALSE)
  } else {
    bcols <- grep("^b[0-9]+$", names(params), value = TRUE)
    dfb <- do.call(rbind, lapply(seq_len(nrow(params)), function(i)
      data.frame(Item = paste0(params$item[i], ".", seq_along(bcols)),
                 b = as.numeric(params[i, bcols]), stringsAsFactors = FALSE)))
  }
  lo <- min(c(theta, dfb$b), na.rm = TRUE) - 0.5
  hi <- max(c(theta, dfb$b), na.rm = TRUE) + 0.5
  h  <- graphics::hist(theta, breaks = 30, plot = FALSE)
  dfh <- data.frame(ymin = h$breaks[-length(h$breaks)],
                    ymax = h$breaks[-1L],
                    dens = h$counts / max(h$counts), stringsAsFactors = FALSE)

  ggplot() +
    geom_vline(xintercept = 0, colour = pal[2], linewidth = 0.6) +
    geom_rect(data = dfh, aes(xmin = 0, xmax = dens, ymin = ymin, ymax = ymax),
              fill = pal[1], colour = if (is_dark) "#191D3D" else "white",
              linewidth = 0.2, alpha = 0.88) +
    geom_point(data = dfb, aes(x = -0.08, y = b), colour = pal[3 %||% 1],
               size = 2.3, alpha = 0.92) +
    geom_text(data = dfb, aes(x = -0.12, y = b, label = Item),
              hjust = 0, size = 2.6, colour = txt_col) +
    scale_x_reverse(limits = c(1.05, -0.45), expand = expansion(mult = c(0, 0))) +
    coord_cartesian(ylim = c(lo, hi)) +
    labs(x = if (is_id) "Proporsi peserta  <-  |  ->  butir" else "Examinee density  <-  |  ->  items",
         y = "Logit (\u03B8 / b)",
         title = "Wright Map (Person-Item Map)") +
    theme_psycho(ui_theme = ui_theme) +
    theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
}

build_scree_plot <- function(resp, use_psych = TRUE,
                             ui_theme = "purple_light", pal_choice = "purple", lang = "en") {
  pal <- get_plot_palette(pal_choice)
  is_id <- identical(lang, "id")
  R <- if (isTRUE(use_psych) && requireNamespace("psych", quietly = TRUE)) {
    tryCatch({
      pol <- suppressWarnings(psych::polychoric(as.data.frame(resp)))
      rho <- pol$rho; rho[is.na(rho)] <- 0; diag(rho) <- 1; rho
    }, error = function(e) NULL)
  } else NULL

  if (is.null(R) || any(!is.finite(R))) {
    R <- suppressWarnings(cor(resp, use = "pairwise.complete.obs"))
    R[is.na(R)] <- 0; diag(R) <- 1
  }
  ev <- pmax(eigen(R, symmetric = TRUE, only.values = TRUE)$values, 0)
  df <- data.frame(Component = seq_along(ev), Variance = 100 * ev / sum(ev))
  df$Cumulative <- cumsum(df$Variance)
  p <- ggplot(df, aes(x = Component, y = Variance)) +
    geom_col(fill = pal[2], width = 0.7, alpha = 0.9) +
    geom_line(aes(y = Cumulative), colour = pal[1], linewidth = 1.05) +
    geom_point(aes(y = Cumulative), colour = pal[1], size = 2) +
    labs(x = if (is_id) "Komponen" else "Component",
         y = if (is_id) "Persentase varians (%)" else "Variance explained (%)",
         title = if (is_id) "Scree Plot: Proporsi Varians" else "Scree Plot: Explained Variance",
         subtitle = if (is_id) "Batang = varians per komponen; garis = kumulatif"
         else "Bars = component variance; line = cumulative variance") +
    theme_psycho(ui_theme = ui_theme)
  list(plot = p, prop1 = df$Variance[1], ncomp = sum(ev > 1), eigen = ev)
}

build_q3_table <- function(fit) {
  q3res <- tryCatch({
    r <- NULL
    utils::capture.output({ r <- mirt::residuals(fit, type = "Q3") })
    r
  }, error = function(e) NULL)
  if (is.null(q3res)) return(NULL)

  Q <- NULL
  if (is.matrix(q3res)) {
    Q <- q3res
  } else if (is.data.frame(q3res) && nrow(q3res) == ncol(q3res)) {
    Q <- as.matrix(q3res)
  } else if (is.list(q3res)) {
    if (!is.null(q3res$Q3) && is.matrix(q3res$Q3)) {
      Q <- q3res$Q3
    } else {
      mats <- Filter(function(x) is.matrix(x) && nrow(x) == ncol(x), q3res)
      if (length(mats)) Q <- mats[[1]]
    }
  }
  if (is.null(Q) || !nrow(Q)) return(NULL)

  idx <- which(upper.tri(Q), arr.ind = TRUE)
  if (!nrow(idx)) return(NULL)
  df <- data.frame(
    Item_1 = rownames(Q)[idx[, 1]],
    Item_2 = colnames(Q)[idx[, 2]],
    Q3     = as.numeric(Q[idx]),
    stringsAsFactors = FALSE
  )
  df[order(-abs(df$Q3)), , drop = FALSE]
}

## ---------------- 11. SCORING (DICHOTOMOUS & POLYTOMOUS) ----------------
estimate_theta_binary <- function(X, params, method = "EAP", grid = seq(-6, 6, by = 0.05)) {
  X <- as.matrix(X); k <- ncol(X)
  a  <- as.numeric(params$a); b <- as.numeric(params$b)
  cc <- if ("c" %in% names(params)) as.numeric(params$c) else rep(0, k)
  dd <- if ("d" %in% names(params)) as.numeric(params$d) else rep(1, k)
  cc[is.na(cc)] <- 0; dd[is.na(dd)] <- 1

  ng <- length(grid)
  P <- vapply(seq_len(k), function(j)
    cc[j] + (dd[j] - cc[j]) / (1 + exp(-a[j] * (grid - b[j]))), numeric(ng))
  if (is.null(dim(P))) P <- matrix(P, ncol = k)

  n <- nrow(X); theta <- rep(NA_real_, n); se <- rep(NA_real_, n); note <- rep("", n)
  for (i in seq_len(n)) {
    x  <- X[i, ]; ok <- !is.na(x)
    if (!any(ok)) { note[i] <- "No responses"; next }
    logL <- numeric(ng)
    for (j in which(ok))
      logL <- logL + if (x[j] == 1) log(pmax(P[, j], 1e-12)) else log(pmax(1 - P[, j], 1e-12))
    lp <- logL + stats::dnorm(grid, 0, 1, log = TRUE)
    if (method == "EAP") {
      w <- exp(lp - max(lp)); w <- w / sum(w)
      theta[i] <- sum(grid * w); se[i] <- sqrt(sum((grid - theta[i])^2 * w))
    } else {
      idx <- which.max(if (method == "MAP") lp else logL)
      theta[i] <- grid[idx]
      info <- 0
      for (j in which(ok)) {
        p <- P[idx, j]; den <- (dd[j] - cc[j])^2
        if (den > 1e-12 && p > 1e-12 && p < 1 - 1e-12)
          info <- info + a[j]^2 * (p - cc[j])^2 * (dd[j] - p)^2 / (den * p * (1 - p))
      }
      prec <- if (method == "MAP") info + 1 else info
      se[i] <- if (is.finite(prec) && prec > 0) 1 / sqrt(prec) else NA_real_
      if (idx == 1L || idx == ng) note[i] <- "Grid boundary"
      else if (all(x[ok] == 1) || all(x[ok] == 0)) note[i] <- "Extreme raw score"
    }
  }
  list(theta = theta, se = se, note = note)
}

estimate_theta_poly <- function(X, params, method = "EAP", model = "GRM",
                                grid = seq(-6, 6, by = 0.05), min_cat = 0L) {
  X <- as.matrix(X); k <- ncol(X); ng <- length(grid)
  bcols <- grep("^b[0-9]+$", names(params), value = TRUE)
  bcols <- bcols[order(as.integer(sub("b", "", bcols)))]

  prob_funs <- lapply(seq_len(k), function(j) {
    b <- as.numeric(params[j, bcols]); a <- as.numeric(params$a[j])
    if (model == "GRM") function(th) grm_probs(th, a, b)
    else                function(th) gpcm_probs(th, a, b)
  })
  Ps <- lapply(prob_funs, function(pf) pf(grid))

  n <- nrow(X); theta <- rep(NA_real_, n); se <- rep(NA_real_, n); note <- rep("", n)
  for (i in seq_len(n)) {
    x <- X[i, ]; ok <- !is.na(x)
    if (!any(ok)) { note[i] <- "No responses"; next }
    logL <- numeric(ng)
    for (j in which(ok)) {
      P <- Ps[[j]]
      ci <- as.integer(round(x[j] - min_cat)) + 1L
      if (is.na(ci) || ci < 1L || ci > ncol(P)) next
      logL <- logL + log(pmax(P[, ci], 1e-12))
    }
    lp <- logL + stats::dnorm(grid, 0, 1, log = TRUE)
    if (method == "EAP") {
      w <- exp(lp - max(lp)); w <- w / sum(w)
      theta[i] <- sum(grid * w); se[i] <- sqrt(sum((grid - theta[i])^2 * w))
    } else {
      idx <- which.max(if (method == "MAP") lp else logL)
      th_hat <- grid[idx]
      theta[i] <- th_hat
      info <- sum(vapply(which(ok), function(j) item_info_fun(prob_funs[[j]], th_hat), numeric(1)))
      prec <- if (method == "MAP") info + 1 else info
      se[i] <- if (is.finite(prec) && prec > 0) 1 / sqrt(prec) else NA_real_
      if (idx == 1L || idx == ng) note[i] <- "Grid boundary"
    }
  }
  list(theta = theta, se = se, note = note)
}

scoring_core <- function(params_df, resp_df, method, model_hint = NULL) {
  params_df <- as.data.frame(params_df, stringsAsFactors = FALSE, check.names = FALSE)
  has_b <- "b" %in% names(params_df)
  bcols <- grep("^b[0-9]+$", names(params_df), value = TRUE)
  if (!all(c("item", "a") %in% names(params_df)) || (!has_b && !length(bcols)))
    return(list(ok = FALSE, msg = "Required columns (item, a, b or b1..bk) are incomplete."))
  params_df$item <- as.character(params_df$item)
  params_df$a    <- suppressWarnings(as.numeric(params_df$a))

  model_type <- if (has_b) "dich" else "poly"
  if (has_b) {
    if (!"c" %in% names(params_df)) params_df$c <- 0
    if (!"d" %in% names(params_df)) params_df$d <- 1
    params_df$c[is.na(params_df$c)] <- 0
    params_df$d[is.na(params_df$d)] <- 1
  }

  items <- params_df$item
  resp_df <- as.data.frame(resp_df, check.names = FALSE)

  if (all(items %in% names(resp_df))) {
    X <- resp_df[, items, drop = FALSE]
    msg_align <- "Items matched by column name."
  } else {
    num_cols <- names(resp_df)[vapply(resp_df, is.numeric, logical(1))]
    if (length(num_cols) < length(items))
      return(list(ok = FALSE, msg = "Fewer numeric response columns than calibrated items."))
    X <- resp_df[, num_cols[seq_along(items)], drop = FALSE]
    names(X) <- items
    msg_align <- "Items aligned by numeric column order."
  }

  vals <- suppressWarnings(as.numeric(unlist(X, use.names = FALSE)))
  vals <- vals[!is.na(vals)]
  if (!length(vals)) return(list(ok = FALSE, msg = "All responses are missing."))
  if (model_type == "dich" && (max(vals) > 1 || min(vals) < 0))
    return(list(ok = FALSE, msg = "Dichotomous parameters require 0/1 responses."))

  min_cat <- 0L
  if (model_type == "poly") {
    K <- length(bcols) + 1L
    min_obs <- min(vals); max_obs <- max(vals)
    if ((max_obs - min_obs + 1) > K) {
      return(list(ok = FALSE,
                  msg = sprintf("Observed category span (%g..%g) exceeds model categories (%d).",
                                min_obs, max_obs, K)))
    }
    min_cat <- as.integer(min_obs)
    if (min_cat != 0L) {
      msg_align <- paste0(msg_align,
                          sprintf(" Observed scale starting at %d mapped to 0..%d.",
                                  min_cat, K - 1L))
    }
  }

  id <- if ("ID" %in% names(resp_df)) as.character(resp_df$ID)
  else if (toupper(names(resp_df)[1]) %in% c("ID", "NO", "NOMOR")) as.character(resp_df[[1]])
  else sprintf("P%03d", seq_len(nrow(resp_df)))

  est <- if (model_type == "dich") {
    estimate_theta_binary(X, params_df, method)
  } else {
    mc <- model_hint %||% "GRM"
    if (!mc %in% c("GRM", "GPCM")) mc <- "GRM"
    estimate_theta_poly(X, params_df, method, mc, min_cat = min_cat)
  }

  raw <- rowSums(X, na.rm = TRUE)
  th_ok <- est$theta[!is.na(est$theta)]
  pct <- rep(NA_real_, length(est$theta))
  if (length(th_ok) > 1L) {
    f <- stats::ecdf(th_ok)
    pct[!is.na(est$theta)] <- f(est$theta[!is.na(est$theta)]) * 100
  }
  kategori <- rep(NA_character_, length(pct))
  if (any(!is.na(pct)))
    kategori[!is.na(pct)] <- as.character(cut(
      pct[!is.na(pct)], breaks = c(-Inf, 10, 25, 75, 90, Inf), right = FALSE,
      labels = c("Very Low", "Low", "Average", "High", "Very High")))

  out <- data.frame(
    ID = id, Raw_Score = raw,
    Theta = round(est$theta, 4), SE_Theta = round(est$se, 4),
    Percentile = round(pct, 1),
    Band = kategori, Note = est$note,
    check.names = FALSE, stringsAsFactors = FALSE
  )

  list(ok = TRUE, scores = out, params = params_df, msg = msg_align,
       method = method, model_type = model_type)
}

## ---------------- 12. DIF WORKER (ISOLATED CALLR) ----------------
dif_worker <- function(resp_df, grp, itemtype) {
  suppressPackageStartupMessages(library(mirt))

  df_items <- as.data.frame(resp_df, check.names = FALSE)
  k        <- ncol(df_items)
  items    <- names(df_items)
  grp_char <- as.character(grp)
  if (length(unique(grp_char)) < 2L)
    return(list(ok = FALSE, msg = "Fewer than 2 groups."))

  extract_tab <- function(obj) {
    if (is.null(obj)) return(NULL)
    if (is.data.frame(obj)) return(obj)
    if (is.matrix(obj)) return(as.data.frame(obj))
    if (is.list(obj)) {
      dfs <- Filter(is.data.frame, obj)
      if (length(dfs)) return(as.data.frame(dfs[[1]]))
    }
    NULL
  }

  mg_base <- tryCatch(
    mirt::multipleGroup(
      data       = df_items,
      model      = 1,
      group      = grp_char,
      itemtype   = itemtype,
      invariance = c(items, "free_means", "free_var"),
      verbose    = FALSE
    ),
    error = function(e) NULL
  )

  if (!is.null(mg_base)) {
    mv <- tryCatch(mirt::mod2values(mg_base), error = function(e) NULL)
    par_names <- if (!is.null(mv)) unique(mv$name[mv$item == items[1] & mv$est]) else character(0)
    d_pars <- grep("^d[0-9]*$", par_names, value = TRUE)
    a_pars <- intersect("a1", par_names)

    candidates <- if (itemtype == "Rasch") {
      list("d")
    } else if (length(a_pars) && length(d_pars)) {
      list(c(a_pars, d_pars), d_pars, a_pars)
    } else if (length(d_pars)) {
      list(d_pars)
    } else {
      list(c("a1", "d"), "d")
    }

    for (wp in candidates) {
      tab <- tryCatch({
        out <- mirt::DIF(mg_base, which.par = wp, scheme = "add",
                         items2test = seq_len(k), verbose = FALSE)
        extract_tab(out)
      }, error = function(e) NULL)
      if (!is.null(tab) && nrow(tab) > 0) {
        return(list(ok = TRUE, table = tab, method = "mirt::DIF (LRT add)",
                    which.par = paste(wp, collapse = "+")))
      }
    }
  }

  if (is.null(mg_base))
    return(list(ok = FALSE, msg = "multipleGroup estimation failed; check per-group sample size."))

  rows <- vector("list", k)
  for (j in seq_len(k)) {
    inv <- c(setdiff(items, items[j]), "free_means", "free_var")
    mj <- tryCatch(
      mirt::multipleGroup(df_items, 1, group = grp_char, itemtype = itemtype,
                          invariance = inv, verbose = FALSE),
      error = function(e) NULL
    )
    if (is.null(mj)) next
    a <- tryCatch(stats::anova(mg_base, mj), error = function(e) NULL)
    if (is.null(a) || nrow(a) < 2L) next
    nm   <- names(a)
    x2   <- if ("X2" %in% nm) a$X2[2] else NA_real_
    dfa  <- if ("df" %in% nm) a$df[2] else NA_real_
    pcol <- nm[tolower(nm) %in% c("p", "pr(>x2)", "pr(>chisq)")]
    pv   <- if (length(pcol)) a[[pcol[1]]][2] else NA_real_
    rows[[j]] <- data.frame(item = items[j], X2 = x2, df = dfa, p = pv,
                            stringsAsFactors = FALSE)
  }
  tab <- do.call(rbind, rows)
  if (is.null(tab) || !nrow(tab))
    return(list(ok = FALSE, msg = "All LRT DIF iterations failed."))
  list(ok = TRUE, table = tab, method = "Manual LRT")
}

call_dif_safe <- function(resp_df, grp, itemtype, timeout = 900) {
  if (!requireNamespace("callr", quietly = TRUE))
    return(list(ok = FALSE, msg = "Package callr is not installed."))
  tryCatch({
    out <- callr::r(
      func    = dif_worker,
      args    = list(resp_df = as.data.frame(resp_df),
                     grp = as.character(grp),
                     itemtype = itemtype),
      timeout = timeout, spinner = FALSE, show = FALSE
    )
    if (is.null(out)) list(ok = FALSE, msg = "DIF worker returned NULL.")
    else out
  }, error = function(e) list(ok = FALSE, msg = conditionMessage(e)))
}

normalize_dif <- function(x, items = NULL) {
  if (is.null(x)) return(NULL)
  df <- NULL
  if (is.data.frame(x)) df <- x
  else if (is.matrix(x)) df <- as.data.frame(x)
  if (is.null(df)) return(NULL)
  if (!any(tolower(names(df)) == "item")) {
    rn <- rownames(df)
    labs <- if (!is.null(items) && length(items) == nrow(df)) items
    else if (!is.null(rn) && length(rn) == nrow(df)) rn
    else seq_len(nrow(df))
    df <- cbind(data.frame(item = labs, stringsAsFactors = FALSE), df)
  }
  rownames(df) <- NULL
  df
}

## ---------------- 13. SAMPLE DATASETS ----------------
make_sample_data <- function(n_groups = 2) {
  set.seed(2024)
  k <- 15; n_per <- ceiling(250 / n_groups)
  a  <- round(stats::runif(k, 0.70, 2.00), 2)
  b1 <- round(stats::runif(k, -2.0, 2.0), 2)
  theta  <- stats::rnorm(n_per * n_groups)
  groups <- rep(paste("Group", LETTERS[seq_len(n_groups)]), each = n_per)
  X <- matrix(NA_integer_, nrow = n_per * n_groups, ncol = k)
  for (g in seq_len(n_groups)) {
    ix <- which(groups == paste("Group", LETTERS[g]))
    bg <- b1
    if (g > 1) bg[c(3, 7)] <- bg[c(3, 7)] - 0.9 * (g - 1)
    for (j in seq_len(k)) {
      p <- 1 / (1 + exp(-a[j] * (theta[ix] - bg[j])))
      X[ix, j] <- stats::rbinom(length(ix), 1, p)
    }
  }
  colnames(X) <- sprintf("B%02d", seq_len(k))
  data.frame(ID = sprintf("S%03d", seq_len(nrow(X))),
             Group = groups, X, check.names = FALSE)
}

make_sample_scoring <- function() {
  set.seed(99); k <- 15
  a  <- round(stats::runif(k, 0.70, 2.00), 2)
  b  <- round(stats::runif(k, -2.0, 2.0), 2)
  cc <- round(stats::runif(k, 0.00, 0.25), 2)
  dd <- rep(1, k)
  params <- data.frame(item = sprintf("B%02d", seq_len(k)),
                       a = a, b = b, c = cc, d = dd, stringsAsFactors = FALSE)
  th <- stats::rnorm(40)
  X  <- vapply(seq_len(k), function(j)
    stats::rbinom(40, 1, cc[j] + (dd[j] - cc[j]) / (1 + exp(-a[j] * (th - b[j])))),
    numeric(40))
  colnames(X) <- params$item
  resp <- data.frame(ID = sprintf("P%02d", seq_len(40)), X, check.names = FALSE)
  list(params = params, resp = resp)
}

## ---------------- 14. APA-7 DOCX EXPORT (LAZY) ----------------
apa_border <- function(width = 1L, color = "black") {
  getter <- function(pkg, name)
    tryCatch(get(name, envir = asNamespace(pkg), inherits = FALSE),
             error = function(e) NULL)
  f <- getter("officer", "fp_border") %||%
    getter("flextable", "fp_border") %||%
    getter("flextable", "fp_border_default")
  if (is.null(f)) return(NULL)
  tryCatch(f(color = color, width = width), error = function(e) NULL)
}

add_apa_table <- function(doc, df, caption = NULL) {
  df <- tryCatch(as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE),
                 error = function(e) NULL)
  if (is.null(df) || !nrow(df)) return(doc)
  for (n in names(df)[vapply(df, is.numeric, logical(1))])
    df[[n]] <- round(df[[n]], 3)

  if (!is.null(caption))
    doc <- tryCatch(officer::body_add_par(doc, caption, style = "Normal"),
                    error = function(e) doc)

  ft <- if (requireNamespace("flextable", quietly = TRUE)) {
    tryCatch({
      x  <- flextable::flextable(df)
      x  <- flextable::fontsize(x, size = 9, part = "all")
      x  <- flextable::font(x, fontname = "Times New Roman", part = "all")
      x  <- flextable::border_remove(x)
      b1 <- apa_border(1.5)
      b2 <- apa_border(1)
      if (!is.null(b1)) x <- flextable::hline_top(x, part = "header", border = b1)
      if (!is.null(b2)) x <- flextable::hline_bottom(x, part = "header", border = b2)
      if (!is.null(b1)) x <- flextable::hline_bottom(x, part = "body", border = b1)
      flextable::set_table_properties(x, layout = "autofit")
    }, error = function(e) NULL)
  } else NULL

  if (!is.null(ft)) {
    doc <- tryCatch(officer::body_add_flextable(doc, ft), error = function(e) doc)
  } else {
    doc <- tryCatch(officer::body_add_table(doc, df), error = function(e) doc)
  }
  tryCatch(officer::body_add_par(doc, ""), error = function(e) doc)
}

add_plot_docx <- function(doc, plot, caption = NULL, width = 6.5, height = 4.5) {
  if (is.null(plot)) return(doc)
  tf <- tempfile(fileext = ".png")
  on.exit(unlink(tf), add = TRUE)
  ok <- tryCatch({
    ggplot2::ggsave(filename = tf, plot = plot, device = "png",
                    dpi = 300, width = width, height = height, limitsize = FALSE)
    file.exists(tf) && file.info(tf)$size > 0
  }, error = function(e) FALSE)
  if (ok)
    doc <- tryCatch(officer::body_add_img(doc, src = tf, width = width, height = height),
                    error = function(e) doc)
  if (!is.null(caption))
    doc <- tryCatch(officer::body_add_par(doc, caption), error = function(e) doc)
  doc
}

## ---------------- 15. UI ----------------
ui <- bslib::page_navbar(
  title = tags$span(
    class = "d-inline-flex align-items-center gap-2",
    icon("chart-area"),
    tags$strong(APP_NAME, style = "letter-spacing:-0.02em; font-size:1.18rem;")
  ),
  id = "main_nav",
  header = tagList(
    shiny::withMathJax(),
    tags$head(
      tags$script(HTML("
        window.MathJax = {
          tex: { inlineMath: [['$', '$'], ['\\\\(', '\\\\)']] },
          svg: { fontCache: 'global' }
        };
      ")),
      tags$style(HTML(app_css)),
      tags$script(HTML(theme_js))
    )
  ),
  theme = bslib::bs_theme(
    version = 5,
    primary = "#6E78E8",
    secondary = "#9AA4F8",
    bg = "#F4F6FF",
    fg = "#1E2240",
    "enable-shadows" = TRUE,
    "card-border-radius" = "14px",
    "font-size-base" = "0.93rem"
  ),
  fillable = FALSE,

  ## ---- TAB 1: CALIBRATION & CTT ----
  bslib::nav_panel(
    title = uiOutput("lbl_tab_calib", inline = TRUE),
    value = "tab1",
    div(class = "p-2",
        uiOutput("vb_tab1"),
        bslib::layout_sidebar(
          fillable = FALSE,
          sidebar = bslib::sidebar(
            width = 360, open = "open",
            title = uiOutput("lbl_ctrl_panel", inline = TRUE),
            uiOutput("sidebar_tab1_ui")
          ),
          bslib::card(
            bslib::card_header(uiOutput("lbl_card_preview", inline = TRUE)),
            withSpinner(DTOutput("tbl_preview"), type = 8, color = "#6E78E8")
          ),
          uiOutput("calib_status_ui"),
          bslib::card(
            bslib::card_header(
              uiOutput("lbl_card_params", inline = TRUE),
              uiOutput("tip_params_hdr", inline = TRUE)
            ),
            uiOutput("formula_banner_ui"),
            withSpinner(DTOutput("tbl_params"), type = 8, color = "#6E78E8")
          ),
          uiOutput("multi_engine_card_ui"),
          bslib::layout_column_wrap(
            width = 1/2, gap = "14px",
            bslib::card(
              bslib::card_header(
                uiOutput("lbl_card_gfit", inline = TRUE),
                uiOutput("tip_gfit_hdr", inline = TRUE)
              ),
              withSpinner(DTOutput("tbl_global_fit"), type = 8, color = "#6E78E8")
            ),
            bslib::card(
              bslib::card_header(
                uiOutput("lbl_card_wright", inline = TRUE),
                uiOutput("tip_wright_hdr", inline = TRUE)
              ),
              withSpinner(DTOutput("tbl_wright"), type = 8, color = "#6E78E8")
            )
          ),
          bslib::layout_column_wrap(
            width = 1/2, gap = "14px",
            bslib::card(
              bslib::card_header(
                uiOutput("lbl_card_ifit", inline = TRUE),
                uiOutput("tip_ifit_hdr", inline = TRUE)
              ),
              withSpinner(DTOutput("tbl_item_fit"), type = 8, color = "#6E78E8")
            ),
            bslib::card(
              bslib::card_header(
                uiOutput("lbl_card_ctt", inline = TRUE),
                uiOutput("tip_ctt_hdr", inline = TRUE)
              ),
              withSpinner(DTOutput("tbl_ctt"), type = 8, color = "#6E78E8"),
              uiOutput("ctt_note")
            )
          ),
          bslib::layout_column_wrap(
            width = 1/2, gap = "14px",
            bslib::card(
              bslib::card_header(uiOutput("lbl_card_icc", inline = TRUE)),
              uiOutput("icc_picker_ui"),
              withSpinner(plotlyOutput("plot_icc", height = "420px"),
                          type = 8, color = "#6E78E8")
            ),
            bslib::card(
              bslib::card_header(uiOutput("lbl_card_iif", inline = TRUE)),
              withSpinner(plotlyOutput("plot_iif", height = "420px"),
                          type = 8, color = "#6E78E8")
            )
          ),
          bslib::card(
            bslib::card_header(uiOutput("lbl_card_wmap", inline = TRUE)),
            withSpinner(plotlyOutput("plot_wright", height = "470px"),
                        type = 8, color = "#6E78E8")
          ),
          div(class = "d-flex flex-wrap gap-2 mt-2 mb-3",
              downloadButton("dl_params_csv", "Download Parameters (.csv)",
                             class = "btn-primary"),
              downloadButton("dl_report", "Download APA-7 Report (.docx)",
                             class = "btn-secondary"))
        )
    )
  ),

  ## ---- TAB 2: ASSUMPTIONS & DIF ----
  bslib::nav_panel(
    title = uiOutput("lbl_tab_dif", inline = TRUE),
    value = "tab2",
    div(class = "p-2",
        uiOutput("vb_tab2"),
        bslib::layout_sidebar(
          fillable = FALSE,
          sidebar = bslib::sidebar(
            width = 360, open = "open",
            title = uiOutput("lbl_ctrl_panel2", inline = TRUE),
            uiOutput("sidebar_tab2_ui")
          ),
          uiOutput("dif_status_ui"),
          bslib::layout_column_wrap(
            width = 1/2, gap = "14px",
            bslib::card(
              bslib::card_header(uiOutput("lbl_card_scree", inline = TRUE)),
              withSpinner(plotlyOutput("plot_scree", height = "400px"),
                          type = 8, color = "#6E78E8"),
              uiOutput("scree_note")
            ),
            bslib::card(
              bslib::card_header(
                uiOutput("lbl_card_q3", inline = TRUE),
                uiOutput("tip_q3_hdr", inline = TRUE)
              ),
              withSpinner(DTOutput("tbl_q3"), type = 8, color = "#6E78E8")
            )
          ),
          uiOutput("lavaan_cfa_card_ui"),
          bslib::card(
            bslib::card_header(uiOutput("lbl_card_dif_tbl", inline = TRUE)),
            withSpinner(DTOutput("tbl_dif"), type = 8, color = "#6E78E8")
          ),
          bslib::card(
            bslib::card_header(uiOutput("lbl_card_dif_sum", inline = TRUE)),
            withSpinner(verbatimTextOutput("txt_dif"), type = 8, color = "#6E78E8")
          )
        )
    )
  ),

  ## ---- TAB 3: INDEPENDENT THETA SCORING ----
  bslib::nav_panel(
    title = uiOutput("lbl_tab_score", inline = TRUE),
    value = "tab3",
    div(class = "p-2",
        bslib::layout_sidebar(
          fillable = FALSE,
          sidebar = bslib::sidebar(
            width = 360, open = "open",
            title = uiOutput("lbl_ctrl_panel3", inline = TRUE),
            uiOutput("sidebar_tab3_ui")
          ),
          uiOutput("score_status_ui"),
          bslib::card(
            bslib::card_header(uiOutput("lbl_card_ref_par", inline = TRUE)),
            withSpinner(DTOutput("tbl_ref_params"), type = 8, color = "#6E78E8")
          ),
          bslib::card(
            bslib::card_header(uiOutput("lbl_card_scores", inline = TRUE)),
            withSpinner(DTOutput("tbl_scores"), type = 8, color = "#6E78E8")
          ),
          bslib::card(
            bslib::card_header(uiOutput("lbl_card_sc_plot", inline = TRUE)),
            withSpinner(plotlyOutput("plot_scores", height = "420px"),
                        type = 8, color = "#6E78E8")
          )
        )
    )
  ),

  ## ---- TAB 4: ON-DEMAND PACKAGE & METHOD HUB ----
  bslib::nav_panel(
    title = uiOutput("lbl_tab_engines", inline = TRUE),
    value = "tab4",
    div(class = "p-3",
        uiOutput("pkg_hub_ui"))
  ),

  ## ---- NAVBAR RIGHT CONTROLS: LANGUAGE, LABEL MODE, PLOT PALETTE, 4 THEMES ----
  bslib::nav_spacer(),
  bslib::nav_item(
    div(
      class = "nav-ctrl-wrap",
      selectInput(
        "ui_lang", label = NULL,
        choices = c("EN" = "en", "ID" = "id"),
        selected = "en", width = "72px"
      ),
      selectInput(
        "label_mode", label = NULL,
        choices = c("Concise" = "concise", "Descriptive" = "descriptive"),
        selected = "concise", width = "122px"
      ),
      selectInput(
        "plot_palette", label = NULL,
        choices = c("Purple Plot" = "purple", "Default Plot" = "default"),
        selected = "purple", width = "125px"
      ),
      selectInput(
        "ui_theme", label = NULL,
        choices = c(
          "Purple Light" = "purple_light",
          "White Minimal" = "white_minimal",
          "Purple Dark"  = "purple_dark",
          "Black Minimal" = "black_minimal"
        ),
        selected = "purple_light", width = "142px"
      )
    )
  ),

  footer = div(
    class = "text-center small text-muted py-2",
    uiOutput("footer_txt", inline = TRUE)
  )
)

## ---------------- 16. SERVER ----------------
server <- function(input, output, session) {

  ## Check installed status of all 6 psychometric packages once (lightweight)
  installed_status <- vapply(names(PKG_REGISTRY), function(p) {
    requireNamespace(p, quietly = TRUE)
  }, logical(1))

  rv <- reactiveValues(
    raw = NULL, source = NULL, last_meta = NULL,
    fit = NULL, params = NULL, params_display = NULL, params_se = NULL,
    global_fit = NULL, item_fit = NULL, extra_engines = NULL,
    theta = NULL, theta_se = NULL, ctt = NULL, wright = NULL,
    alpha = NA_real_, omega = NA_real_, marg_rel = NA_real_,
    n = NA_integer_, k = NA_integer_,
    converged = NA, fit_msg = "", sample_warn = "", fit_stats = NULL,
    model_code = NULL, resp_used = NULL, data_used = NULL, meta_used = NULL,
    scree = NULL, cfa = NULL, q3 = NULL, dif = NULL,
    ref_params = NULL, new_resp = NULL, scores = NULL,
    score_method = NULL, score_msg = "",
    pkg_active = list(
      mirt   = installed_status[["mirt"]],
      psych  = installed_status[["psych"]],
      ltm    = FALSE,
      TAM    = FALSE,
      eRm    = FALSE,
      lavaan = FALSE
    )
  )

  ## ---------- Theme & Navbar Label Sync ----------
  observeEvent(input$ui_theme, {
    th <- input$ui_theme %||% "purple_light"
    bs_mode <- if (th %in% c("purple_dark", "black_minimal")) "dark" else "light"
    session$sendCustomMessage("set_psycho_theme", list(theme = th, bs_mode = bs_mode))
  }, ignoreNULL = TRUE)

  observeEvent(input$ui_lang, {
    l <- input$ui_lang %||% "en"
    updateSelectInput(session, "label_mode",
                      choices = stats::setNames(c("concise", "descriptive"),
                                                c(tr(l, "detail_concise"), tr(l, "detail_desc"))),
                      selected = input$label_mode %||% "concise")
    updateSelectInput(session, "plot_palette",
                      choices = stats::setNames(c("purple", "default"),
                                                c(tr(l, "pal_purple"), tr(l, "pal_default"))),
                      selected = input$plot_palette %||% "purple")
  }, ignoreNULL = TRUE)

  ## Dynamic UI Headings
  output$lbl_tab_calib   <- renderText(tr(input$ui_lang, "tab_calib"))
  output$lbl_tab_dif     <- renderText(tr(input$ui_lang, "tab_dif"))
  output$lbl_tab_score   <- renderText(tr(input$ui_lang, "tab_score"))
  output$lbl_tab_engines <- renderText(tr(input$ui_lang, "tab_engines"))
  output$lbl_ctrl_panel  <- renderText(tr(input$ui_lang, "ctrl_panel"))
  output$lbl_ctrl_panel2 <- renderText(tr(input$ui_lang, "ctrl_panel"))
  output$lbl_ctrl_panel3 <- renderText(tr(input$ui_lang, "ctrl_panel"))
  output$lbl_card_preview <- renderText(tr(input$ui_lang, "card_preview"))
  output$lbl_card_params  <- renderText(tr(input$ui_lang, "card_params"))
  output$lbl_card_gfit    <- renderText(tr(input$ui_lang, "card_gfit"))
  output$lbl_card_wright  <- renderText(tr(input$ui_lang, "card_wright"))
  output$lbl_card_ifit    <- renderText(tr(input$ui_lang, "card_ifit"))
  output$lbl_card_ctt     <- renderText(tr(input$ui_lang, "card_ctt"))
  output$lbl_card_icc     <- renderText(tr(input$ui_lang, "card_icc"))
  output$lbl_card_iif     <- renderText(tr(input$ui_lang, "card_iif"))
  output$lbl_card_wmap    <- renderText(tr(input$ui_lang, "card_wmap"))
  output$lbl_card_scree   <- renderText(tr(input$ui_lang, "card_scree"))
  output$lbl_card_q3      <- renderText(tr(input$ui_lang, "card_q3"))
  output$lbl_card_dif_tbl <- renderText(tr(input$ui_lang, "card_dif_tbl"))
  output$lbl_card_dif_sum <- renderText(tr(input$ui_lang, "card_dif_sum"))
  output$lbl_card_ref_par <- renderText(tr(input$ui_lang, "card_ref_par"))
  output$lbl_card_scores  <- renderText(tr(input$ui_lang, "card_scores"))
  output$lbl_card_sc_plot <- renderText(tr(input$ui_lang, "card_sc_plot"))

  ## Header Literature Tooltips
  output$tip_params_hdr <- renderUI(tagList(
    literature_tip("a", input$ui_lang),
    literature_tip("b", input$ui_lang)
  ))
  output$tip_gfit_hdr   <- renderUI(literature_tip("global_fit", input$ui_lang))
  output$tip_wright_hdr <- renderUI(literature_tip("wright", input$ui_lang))
  output$tip_ifit_hdr   <- renderUI(literature_tip("item_fit", input$ui_lang))
  output$tip_ctt_hdr    <- renderUI(literature_tip("ctt", input$ui_lang))
  output$tip_q3_hdr     <- renderUI(literature_tip("q3", input$ui_lang))

  output$footer_txt <- renderText({
    act <- names(rv$pkg_active)[unlist(rv$pkg_active)]
    pkg_str <- if (length(act)) paste(act, collapse = " \u2022 ") else "Core UI"
    paste0(APP_NAME, " \u2022 Active Engines: ", pkg_str)
  })

  ## ---------- Package Activation / Deactivation Logic ----------
  toggle_package <- function(pkg_name, enable) {
    if (!installed_status[[pkg_name]] && isTRUE(enable)) {
      showNotification(
        sprintf("Package '%s' is not installed in this R environment. Install via install.packages('%s').",
                pkg_name, pkg_name),
        type = "warning", duration = 6
      )
      rv$pkg_active[[pkg_name]] <- FALSE
      return(invisible(NULL))
    }
    rv$pkg_active[[pkg_name]] <- isTRUE(enable)
    if (!isTRUE(enable) && isNamespaceLoaded(pkg_name)) {
      try(unloadNamespace(pkg_name), silent = TRUE)
      gc(verbose = FALSE)
    }
  }

  lapply(names(PKG_REGISTRY), function(pkg_name) {
    observeEvent(input[[paste0("sw_pkg_", pkg_name)]], {
      val <- isTRUE(input[[paste0("sw_pkg_", pkg_name)]])
      if (!identical(rv$pkg_active[[pkg_name]], val)) {
        toggle_package(pkg_name, val)
      }
    }, ignoreInit = TRUE)
  })

  observeEvent(input$btn_pkg_all, {
    for (p in names(PKG_REGISTRY)) {
      if (installed_status[[p]]) toggle_package(p, TRUE)
    }
    showNotification("Activated all installed psychometric engines.", type = "message", duration = 3)
  })

  observeEvent(input$btn_pkg_min, {
    for (p in names(PKG_REGISTRY)) {
      toggle_package(p, p %in% c("mirt", "psych") && installed_status[[p]])
    }
    showNotification("Switched to Minimal Mode (mirt + psych). Extra namespaces unloaded.",
                     type = "message", duration = 3)
  })

  observeEvent(input$btn_pkg_off, {
    for (p in names(PKG_REGISTRY)) toggle_package(p, FALSE)
    showNotification("All psychometric engines deactivated and unloaded from memory.",
                     type = "message", duration = 3)
  })

  output$pkg_hub_ui <- renderUI({
    l <- input$ui_lang %||% "en"
    tiles <- lapply(names(PKG_REGISTRY), function(p) {
      info <- PKG_REGISTRY[[p]]
      inst <- installed_status[[p]]
      act  <- isTRUE(rv$pkg_active[[p]])
      desc <- if (identical(l, "id")) info$role_id else info$role_en
      badge_cls <- if (!inst) "badge bg-secondary" else if (act) "badge bg-success" else "badge bg-warning text-dark"
      badge_txt <- if (!inst) "Not Installed" else if (act) "ACTIVE" else "STANDBY (OFF)"

      div(
        class = paste("pkg-tile", if (act) "active" else ""),
        div(
          class = "d-flex justify-content-between align-items-center mb-1",
          div(
            tags$strong(info$label, style = "font-size:1.05rem;"),
            tags$span(class = paste("ms-2", badge_cls), badge_txt)
          ),
          bslib::input_switch(
            id = paste0("sw_pkg_", p),
            label = NULL,
            value = act
          )
        ),
        tags$p(class = "small text-muted mb-0", desc)
      )
    })

    bslib::card(
      bslib::card_header(tr(l, "pkg_hub_title")),
      tags$p(class = "text-muted small", tr(l, "pkg_hub_sub")),
      div(
        class = "d-flex flex-wrap gap-2 mb-3",
        actionButton("btn_pkg_all", tr(l, "pkg_on_all"), icon = icon("bolt"), class = "btn-primary btn-sm"),
        actionButton("btn_pkg_min", tr(l, "pkg_min_mode"), icon = icon("feather"), class = "btn-outline-secondary btn-sm"),
        actionButton("btn_pkg_off", tr(l, "pkg_off_all"), icon = icon("power-off"), class = "btn-outline-danger btn-sm")
      ),
      bslib::layout_column_wrap(width = 1/2, gap = "12px", !!!tiles)
    )
  })

  ## ---------- Dynamic Sidebars (Bilingual + Concise/Descriptive + Tooltips) ----------
  output$sidebar_tab1_ui <- renderUI({
    l <- input$ui_lang %||% "en"
    m <- input$label_mode %||% "concise"
    act_list <- names(rv$pkg_active)[unlist(rv$pkg_active)]
    act_badge <- if (length(act_list)) paste(act_list, collapse = ", ") else "None"

    tagList(
      div(
        class = "d-flex justify-content-between align-items-center mb-2 p-2 rounded",
        style = "background-color: var(--bg-subtle); font-size:0.78rem;",
        tags$span(tags$strong("Engines: "), act_badge),
        actionLink("jump_pkg_hub", "Configure", icon = icon("sliders"))
      ),
      radioButtons(
        "data_source", tr(l, "data_src"),
        choices = stats::setNames(c("upload", "sim"), c(tr(l, "src_upload"), tr(l, "src_sim"))),
        selected = isolate(input$data_source) %||% "sim"
      ),
      conditionalPanel(
        "input.data_source == 'upload'",
        fileInput("file1", tr(l, "upload_csv"), accept = c(".csv", ".txt")),
        actionButton("load_sample1", tr(l, "load_sample1"),
                     icon = icon("database"),
                     class = "btn-outline-secondary btn-sm w-100 mb-2"),
        selectizeInput("meta_cols", tr(l, "meta_cols"), choices = NULL, multiple = TRUE,
                       options = list(placeholder = tr(l, "meta_ph")))
      ),
      conditionalPanel(
        "input.data_source == 'sim'",
        numericInput("sim_n", tr(l, "sim_n"), isolate(input$sim_n) %||% 500, min = 50, max = 10000, step = 50),
        numericInput("sim_k", tr(l, "sim_k"), isolate(input$sim_k) %||% 20, min = 4, max = 100, step = 1),
        numericInput("sim_n_groups", tr(l, "sim_ngrp"), isolate(input$sim_n_groups) %||% 2, min = 2, max = 6, step = 1),
        selectInput("sim_dist", tr(l, "sim_dist"),
                    c("Normal(0,1)" = "normal", "Uniform(-3,3)" = "uniform", "Bimodal" = "bimodal"),
                    selected = isolate(input$sim_dist) %||% "normal"),
        sliderInput("sim_a", tagList(param_label("a", l, m), literature_tip("a", l)),
                    0.20, 2.50, isolate(input$sim_a) %||% c(0.80, 1.80), step = 0.05),
        sliderInput("sim_b", tagList(param_label("b", l, m), literature_tip("b", l)),
                    -3, 3, isolate(input$sim_b) %||% c(-2, 2), step = 0.05),
        sliderInput("sim_c", tagList(param_label("c", l, m), literature_tip("c", l)),
                    0, 0.35, isolate(input$sim_c) %||% c(0, 0.15), step = 0.01),
        sliderInput("sim_d", tagList(param_label("d", l, m), literature_tip("d", l)),
                    0.75, 1, isolate(input$sim_d) %||% c(0.92, 1), step = 0.01),
        numericInput("sim_seed", "Seed", isolate(input$sim_seed) %||% 2024, min = 1, step = 1)
      ),
      selectInput(
        "model_irt", tr(l, "model_irt"),
        c("Rasch (1PL)" = "1PL", "2PL" = "2PL", "3PL" = "3PL",
          "4PL" = "4PL", "GRM (Polytomous)" = "GRM", "GPCM (Polytomous)" = "GPCM"),
        selected = isolate(input$model_irt) %||% "2PL"
      ),
      uiOutput("model_lock_hint"),
      conditionalPanel(
        "input.model_irt == 'GRM' || input.model_irt == 'GPCM'",
        numericInput("sim_ncat", tr(l, "sim_ncat"), isolate(input$sim_ncat) %||% 4, min = 2, max = 10, step = 1)
      ),
      actionButton("run_calibration", tr(l, "run_calib"),
                   icon = icon("play"), class = "btn-primary w-100 mt-1")
    )
  })

  observeEvent(input$jump_pkg_hub, {
    bslib::nav_select("main_nav", selected = "tab4")
  })

  ## Smart Control Locking based on selected IRT Model
  observe({
    mod <- input$model_irt %||% "2PL"
    lock_a <- identical(mod, "1PL")
    lock_c <- mod %in% c("1PL", "2PL", "GRM", "GPCM")
    lock_d <- mod %in% c("1PL", "2PL", "3PL", "GRM", "GPCM")

    session$sendCustomMessage("toggle_control_lock", list(id = "sim_a", locked = lock_a))
    session$sendCustomMessage("toggle_control_lock", list(id = "sim_c", locked = lock_c))
    session$sendCustomMessage("toggle_control_lock", list(id = "sim_d", locked = lock_d))
  })

  output$model_lock_hint <- renderUI({
    l <- input$ui_lang %||% "en"
    mod <- input$model_irt %||% "2PL"
    msg <- switch(
      mod,
      "1PL"  = tr(l, "lock_msg_1pl"),
      "2PL"  = tr(l, "lock_msg_2pl"),
      "3PL"  = tr(l, "lock_msg_3pl"),
      "4PL"  = tr(l, "lock_msg_4pl"),
      "GRM"  = tr(l, "lock_msg_poly"),
      "GPCM" = tr(l, "lock_msg_poly"),
      ""
    )
    div(class = "small text-muted mb-2", icon("lock"), " ", msg)
  })

  output$formula_banner_ui <- renderUI({
    m <- input$label_mode %||% "concise"
    if (!identical(m, "descriptive")) return(NULL)
    mod <- rv$model_code %||% input$model_irt %||% "2PL"
    eq <- switch(
      mod,
      "1PL"  = "$$P(X_{ij} = 1 \\mid \\theta_i) = \\frac{1}{1 + \\exp[-(\\theta_i - b_j)]}$$",
      "2PL"  = "$$P(X_{ij} = 1 \\mid \\theta_i) = \\frac{1}{1 + \\exp[-a_j(\\theta_i - b_j)]}$$",
      "3PL"  = "$$P(X_{ij} = 1 \\mid \\theta_i) = c_j + \\frac{1 - c_j}{1 + \\exp[-a_j(\\theta_i - b_j)]}$$",
      "4PL"  = "$$P(X_{ij} = 1 \\mid \\theta_i) = c_j + \\frac{d_j - c_j}{1 + \\exp[-a_j(\\theta_i - b_j)]}$$",
      "GRM"  = "$$P^*(X_{ij} \\ge k \\mid \\theta_i) = \\frac{1}{1 + \\exp[-a_j(\\theta_i - b_{jk})]}$$",
      "GPCM" = "$$P(X_{ij} = k \\mid \\theta_i) = \\frac{\\exp\\sum_{v=0}^k a_j(\\theta_i - b_{jv})}{\\sum_{h=0}^{K-1}\\exp\\sum_{v=0}^h a_j(\\theta_i - b_{jv})}$$",
      ""
    )
    withMathJax(div(class = "px-3 pt-2 pb-1 small", eq))
  })

  output$sidebar_tab2_ui <- renderUI({
    l <- input$ui_lang %||% "en"
    cd <- current_data_safe()
    meta <- if (is.null(cd)) character(0) else intersect(cd$meta, names(cd$data))
    pref <- if ("Group" %in% meta) "Group" else if ("Grup" %in% meta) "Grup" else if (length(meta)) meta[1] else character(0)

    tagList(
      p(class = "text-muted small", tr(l, "dif_note")),
      selectInput("dif_group", tr(l, "dif_group"), choices = meta, selected = pref),
      numericInput("dif_alpha", tr(l, "dif_alpha"), isolate(input$dif_alpha) %||% 0.05,
                   min = 0.001, max = 0.5, step = 0.001),
      actionButton("run_dif", tr(l, "run_dif"),
                   icon = icon("play"), class = "btn-primary w-100")
    )
  })

  output$sidebar_tab3_ui <- renderUI({
    l <- input$ui_lang %||% "en"
    tagList(
      radioButtons(
        "score_source_mode", tr(l, "score_src"),
        choices = stats::setNames(c("upload", "tab1"), c(tr(l, "score_up"), tr(l, "score_t1"))),
        selected = isolate(input$score_source_mode) %||% "upload"
      ),
      conditionalPanel(
        "input.score_source_mode == 'upload'",
        fileInput("param_file", tr(l, "param_csv"), accept = ".csv"),
        fileInput("resp_file", tr(l, "resp_csv"), accept = ".csv"),
        actionButton("load_sample3", tr(l, "load_sample3"),
                     icon = icon("database"),
                     class = "btn-outline-secondary btn-sm w-100 mb-2")
      ),
      conditionalPanel("input.score_source_mode == 'tab1'", uiOutput("tab1_status")),
      selectInput("score_method", tr(l, "score_method"),
                  c("EAP (Expected A Posteriori)" = "EAP",
                    "MAP (Maximum A Posteriori)" = "MAP",
                    "ML (Maximum Likelihood)" = "ML"),
                  selected = isolate(input$score_method) %||% "EAP"),
      actionButton("run_scoring", tr(l, "run_score"),
                   icon = icon("calculator"), class = "btn-primary w-100"),
      downloadButton("dl_excel", tr(l, "dl_xlsx"),
                     class = "btn-secondary w-100 mt-2")
    )
  })

  reset_results <- function() {
    rv$fit <- rv$params <- rv$params_display <- rv$params_se <- NULL
    rv$global_fit <- rv$item_fit <- rv$extra_engines <- NULL
    rv$theta <- rv$theta_se <- rv$ctt <- rv$wright <- NULL
    rv$scree <- rv$cfa <- rv$q3 <- rv$dif <- NULL
    rv$alpha <- rv$omega <- rv$marg_rel <- NA_real_
    rv$converged <- NA; rv$fit_stats <- NULL; rv$sample_warn <- ""
  }

  ## ---------- Reactive Data ----------
  sim_data <- reactive({
    req(input$sim_n, input$sim_k)
    seed <- input$sim_seed
    n_groups <- max(2L, as.integer(input$sim_n_groups %||% 2))
    ncat <- max(2L, as.integer(input$sim_ncat %||% 4))

    sim <- simulate_irt_data(
      n = input$sim_n, k = input$sim_k, theta_dist = input$sim_dist %||% "normal",
      a_rng = input$sim_a %||% c(0.8, 1.8),
      b_rng = input$sim_b %||% c(-2, 2),
      c_rng = input$sim_c %||% c(0, 0.15),
      d_rng = input$sim_d %||% c(0.92, 1),
      model = input$model_irt %||% "2PL", ncat = ncat,
      seed = if (is.null(seed) || is.na(seed)) NULL else seed
    )

    d <- sim$data
    gl <- paste("Group", LETTERS[seq_len(n_groups)])
    if (!is.null(seed) && !is.na(seed)) set.seed(seed + 1L)
    gvec <- sample(rep(gl, length.out = nrow(d)))

    d <- cbind(
      data.frame(ID = sprintf("S%03d", seq_len(nrow(d))), stringsAsFactors = FALSE),
      data.frame(Group = gvec, stringsAsFactors = FALSE),
      d
    )
    list(data = d, meta = c("ID", "Group"), sim = sim)
  })

  current_data <- reactive({
    if (identical(input$data_source %||% "sim", "sim")) {
      s <- sim_data()
      list(data = s$data, meta = s$meta, source = "sim", sim = s$sim)
    } else {
      req(rv$raw)
      meta <- input$meta_cols %||% character(0)
      list(data = rv$raw, meta = meta, source = rv$source %||% "upload", sim = NULL)
    }
  })
  current_data_safe <- reactive(tryCatch(current_data(), error = function(e) NULL))

  observeEvent(input$file1, {
    req(input$file1)
    df <- tryCatch(utils::read.csv(input$file1$datapath, stringsAsFactors = FALSE,
                                   check.names = FALSE), error = function(e) NULL)
    if (is.null(df)) { showNotification("Failed to read CSV.", type = "error"); return() }
    rv$raw <- df; rv$source <- "upload"
    meta_auto <- detect_meta(df)
    updateSelectizeInput(session, "meta_cols", choices = names(df), selected = meta_auto)
    items <- setdiff(names(df), meta_auto)
    items <- items[vapply(df[items], is.numeric, logical(1))]
    rv$n <- nrow(df); rv$k <- length(items)
    rv$alpha <- rv$omega <- rv$marg_rel <- NA_real_
  })

  observeEvent(input$load_sample1, {
    n_groups <- max(2L, as.integer(input$sim_n_groups %||% 2))
    df <- make_sample_data(n_groups)
    rv$raw <- df; rv$source <- "sample"
    updateRadioButtons(session, "data_source", selected = "upload")
    updateSelectizeInput(session, "meta_cols", choices = names(df),
                         selected = c("ID", "Group"))
    rv$n <- nrow(df); rv$k <- ncol(df) - 2L
    rv$alpha <- rv$omega <- rv$marg_rel <- NA_real_
    showNotification(sprintf("Loaded sample data %d x %d (%d groups, DIF on B03 & B07).",
                             rv$n, rv$k, n_groups), type = "message", duration = 5)
  })

  output$tbl_preview <- renderDT({
    cd <- current_data_safe()
    if (is.null(cd)) return(empty_dt("No data loaded. Upload a CSV or use simulated data."))
    DT::datatable(utils::head(cd$data, 100), rownames = FALSE,
                  options = list(scrollX = TRUE, pageLength = 7, dom = "ltip"))
  })

  make_vb <- function() {
    l <- input$ui_lang %||% "en"
    bslib::layout_column_wrap(
      width = 1/5, gap = "12px", fill = FALSE,
      bslib::value_box(tr(l, "vb_n"),
                       if (is.na(rv$n)) "-" else format(rv$n, big.mark = ","),
                       showcase = icon("users"), theme = "primary"),
      bslib::value_box(tr(l, "vb_k"), if (is.na(rv$k)) "-" else rv$k,
                       showcase = icon("list-check"), theme = "secondary"),
      bslib::value_box(tr(l, "vb_alpha"), fmt3(rv$alpha),
                       showcase = icon("chart-line"), theme = "primary"),
      bslib::value_box(tr(l, "vb_omega"), fmt3(rv$omega),
                       showcase = icon("layer-group"), theme = "secondary"),
      bslib::value_box(tr(l, "vb_marg"), fmt3(rv$marg_rel),
                       showcase = icon("bullseye"), theme = "primary")
    )
  }
  output$vb_tab1 <- renderUI(make_vb())
  output$vb_tab2 <- renderUI(make_vb())

  output$icc_picker_ui <- renderUI({
    l <- input$ui_lang %||% "en"
    its <- if (!is.null(rv$params)) as.character(rv$params$item) else character(0)
    selectizeInput("icc_items", tr(l, "select_items"), choices = its,
                   selected = its[seq_len(min(8, length(its)))],
                   multiple = TRUE, width = "100%")
  })

  ## ---------- RUN CALIBRATION ----------
  observeEvent(input$run_calibration, {
    l <- input$ui_lang %||% "en"
    if (!isTRUE(rv$pkg_active$mirt) || !requireNamespace("mirt", quietly = TRUE)) {
      showNotification(
        "Engine 'mirt' is currently OFF or not installed. Activate 'mirt' in Package & Method Hub.",
        type = "error", duration = 8
      )
      return()
    }

    cd <- tryCatch(current_data(), error = function(e) NULL)
    if (is.null(cd)) { showNotification("No dataset available.", type = "error"); return() }

    meta <- intersect(cd$meta, names(cd$data))
    prep <- prepare_items(cd$data, meta)
    reset_results()
    if (!isTRUE(prep$ok)) {
      rv$fit_msg <- paste(prep$msg, collapse = " ")
      showNotification(rv$fit_msg, type = "error", duration = 10)
      return()
    }

    resp <- prep$resp
    model_code <- input$model_irt %||% "2PL"
    mx <- suppressWarnings(max(resp, na.rm = TRUE))
    mn <- suppressWarnings(min(resp, na.rm = TRUE))

    if (!is_poly_code(model_code) && mx > 1) {
      rv$fit_msg <- "Polytomous responses detected. Select GRM or GPCM."
      showNotification(rv$fit_msg, type = "error"); return()
    }
    if (is_poly_code(model_code) && (mx - mn) <= 1) {
      rv$fit_msg <- "Dichotomous responses detected. Select 1PL, 2PL, 3PL, or 4PL."
      showNotification(rv$fit_msg, type = "error"); return()
    }
    if (is.finite(mn) && mn < 0) {
      rv$fit_msg <- "Negative response values are invalid."
      showNotification(rv$fit_msg, type = "error"); return()
    }

    res <- withProgress({
      incProgress(0.15, detail = "Estimating IRT parameters (mirt)...")
      out <- tryCatch({
        fit <- mirt::mirt(as.data.frame(resp), 1,
                          itemtype = itemtype_from_code(model_code),
                          SE = TRUE, verbose = FALSE)
        list(ok = TRUE, fit = fit, se_ok = TRUE)
      }, error = function(e) {
        tryCatch({
          fit <- mirt::mirt(as.data.frame(resp), 1,
                            itemtype = itemtype_from_code(model_code),
                            SE = FALSE, verbose = FALSE)
          list(ok = TRUE, fit = fit, se_ok = FALSE)
        }, error = function(e2) list(ok = FALSE, msg = conditionMessage(e2)))
      })
      incProgress(0.45, detail = "Computing M2, S_X2, CTT & active extensions...")
      out
    }, message = "Psikometra Calibration", value = 0)

    if (!isTRUE(res$ok)) {
      rv$fit_msg <- paste("Calibration failed:", res$msg)
      showNotification(rv$fit_msg, type = "error", duration = 10); return()
    }

    fit  <- res$fit
    conv <- tryCatch(mirt::extract.mirt(fit, "converged"), error = function(e) NA)
    ll   <- tryCatch(as.numeric(mirt::extract.mirt(fit, "logLik")), error = function(e) NA_real_)
    aic  <- tryCatch(as.numeric(mirt::extract.mirt(fit, "AIC")),    error = function(e) NA_real_)
    bic  <- tryCatch(as.numeric(mirt::extract.mirt(fit, "BIC")),    error = function(e) NA_real_)

    co <- tryCatch(mirt::coef(fit, IRTpars = TRUE, simplify = TRUE), error = function(e) NULL)
    if (is.null(co) || is.null(co$items)) {
      rv$fit_msg <- "Failed to extract item parameters."
      showNotification(rv$fit_msg, type = "error"); return()
    }

    items_df <- as.data.frame(co$items, stringsAsFactors = FALSE)
    items_df$item <- rownames(items_df)
    rownames(items_df) <- NULL
    if ("g" %in% names(items_df)) names(items_df)[names(items_df) == "g"] <- "c"
    if ("u" %in% names(items_df)) names(items_df)[names(items_df) == "u"] <- "d"

    if (!is_poly_code(model_code)) {
      if (!"c" %in% names(items_df)) items_df$c <- 0
      if (!"d" %in% names(items_df)) items_df$d <- 1
    }
    ord <- c("item", "a", "b", "c", "d")
    items_df <- items_df[, unique(c(ord[ord %in% names(items_df)],
                                    setdiff(names(items_df), ord))), drop = FALSE]

    se_df <- extract_irt_se(fit, items_df$item)
    params_disp <- items_df
    if (!is.null(se_df)) {
      se_cols <- setdiff(names(se_df), "item")
      se_add <- se_df[, se_cols, drop = FALSE]
      names(se_add) <- paste0("SE_", se_cols)
      params_disp <- cbind(items_df, se_add)
    }

    th <- tryCatch(mirt::fscores(fit, method = "EAP", full.scores = TRUE,
                                 full.scores.SE = TRUE), error = function(e) NULL)
    if (is.null(th)) {
      rv$fit_msg <- "Failed to estimate person theta scores."
      showNotification(rv$fit_msg, type = "error"); return()
    }
    theta_v <- as.numeric(th[, 1]); se_v <- as.numeric(th[, 2])
    marg <- tryCatch(as.numeric(mirt::marginal_rxx(fit)), error = function(e) NA_real_)

    var_pers <- stats::var(theta_v, na.rm = TRUE)
    mean_se2 <- mean(se_v^2, na.rm = TRUE)
    psi <- if (is.finite(mean_se2) && mean_se2 > 0)
      sqrt(max(0, (var_pers - mean_se2) / mean_se2)) else NA_real_
    p_rel <- if (is.finite(psi)) psi^2 / (1 + psi^2) else NA_real_

    if (!is_poly_code(model_code)) {
      b_vec <- as.numeric(items_df$b)
      se_b  <- if (!is.null(se_df) && "b" %in% names(se_df)) as.numeric(se_df$b)
      else rep(NA_real_, length(b_vec))
    } else {
      bcols <- grep("^b[0-9]+$", names(items_df), value = TRUE)
      b_vec <- rowMeans(as.matrix(items_df[, bcols, drop = FALSE]), na.rm = TRUE)
      se_b  <- if (!is.null(se_df) && any(bcols %in% names(se_df))) {
        use_b <- intersect(bcols, names(se_df))
        rowMeans(as.matrix(se_df[, use_b, drop = FALSE]), na.rm = TRUE)
      } else rep(NA_real_, length(b_vec))
    }
    var_items <- stats::var(b_vec, na.rm = TRUE)
    mean_se2_items <- mean(se_b^2, na.rm = TRUE)
    isi <- if (is.finite(mean_se2_items) && mean_se2_items > 0)
      sqrt(max(0, (var_items - mean_se2_items) / mean_se2_items)) else NA_real_
    i_rel <- if (is.finite(isi)) isi^2 / (1 + isi^2) else NA_real_

    rv$wright <- data.frame(
      Index = c("Person Theta Variance", "Mean SE^2 (Theta)",
                "Person Separation Index (PSI)", "Person Reliability",
                "Item Difficulty Variance", "Mean SE_b^2",
                "Item Separation Index (ISI)", "Item Reliability"),
      Value = c(var_pers, mean_se2, psi, p_rel,
                var_items, mean_se2_items, isi, i_rel),
      stringsAsFactors = FALSE
    )

    rv$global_fit <- compute_global_fit(fit, resp)
    rv$item_fit   <- compute_item_fit(fit, model_code, resp)
    rv$ctt        <- compute_ctt(resp, use_psych = isTRUE(rv$pkg_active$psych))
    rv$alpha      <- rv$ctt$raw_alpha
    rv$omega      <- rv$ctt$omega_tot

    ## Run active optional engines (ltm, TAM, eRm)
    rv$extra_engines <- run_optional_engines(resp, model_code, rv$pkg_active)

    rv$fit <- fit
    rv$params <- items_df
    rv$params_display <- params_disp
    rv$params_se <- se_df
    rv$theta <- theta_v; rv$theta_se <- se_v
    rv$marg_rel <- marg; rv$n <- nrow(resp); rv$k <- ncol(resp)
    rv$converged <- conv
    rv$fit_stats <- list(logLik = ll, AIC = aic, BIC = bic)
    rv$model_code <- model_code
    rv$resp_used <- as.data.frame(resp)
    rv$data_used <- cd$data
    rv$meta_used <- meta
    rv$sample_warn <- sample_size_warning(nrow(resp), model_code, l)

    msgs <- character(0)
    if (!isTRUE(conv)) msgs <- c(msgs, "Model did not fully converge; interpret with caution.")
    if (!isTRUE(res$se_ok)) msgs <- c(msgs, "Information matrix unstable; SE could not be estimated.")
    rv$fit_msg <- paste(msgs, collapse = " ")

    showNotification(
      if (isTRUE(conv)) "Calibration completed (converged)." else "Calibration completed (non-convergent).",
      type = if (isTRUE(conv)) "message" else "warning", duration = 4
    )
  })

  output$calib_status_ui <- renderUI({
    if (is.null(rv$fit)) {
      if (nzchar(rv$fit_msg)) return(div(class = "alert alert-danger", rv$fit_msg))
      return(NULL)
    }
    cls <- if (isTRUE(rv$converged)) "alert alert-success" else "alert alert-warning"
    txt <- sprintf("Model: %s | Converged: %s | logLik: %s | AIC: %s | BIC: %s",
                   rv$model_code,
                   if (isTRUE(rv$converged)) "Yes" else "No",
                   fmt3(rv$fit_stats$logLik, 2), fmt3(rv$fit_stats$AIC, 2),
                   fmt3(rv$fit_stats$BIC, 2))
    tagList(
      div(class = cls, style = "padding:.6rem 1rem;", txt),
      if (nzchar(rv$sample_warn))
        div(class = "alert alert-warning", style = "padding:.6rem 1rem;", rv$sample_warn),
      if (nzchar(rv$fit_msg))
        div(class = "alert alert-warning", style = "padding:.6rem 1rem;", rv$fit_msg)
    )
  })

  output$tbl_params <- renderDT({
    if (is.null(rv$params_display)) return(empty_dt("No calibrated parameters yet."))
    df <- rv$params_display
    num <- names(df)[vapply(df, is.numeric, logical(1))]
    dt <- DT::datatable(df, rownames = FALSE,
                        options = list(scrollX = TRUE, pageLength = 12, dom = "ltip"))
    if (length(num)) dt <- DT::formatRound(dt, num, digits = 3)
    dt
  })

  ## Multi-engine comparison card (ltm, TAM, eRm)
  output$multi_engine_card_ui <- renderUI({
    if (is.null(rv$extra_engines) || !length(rv$extra_engines)) return(NULL)
    l <- input$ui_lang %||% "en"
    sum_rows <- list()
    sub_cards <- list()

    for (eng in names(rv$extra_engines)) {
      res <- rv$extra_engines[[eng]]
      if (isTRUE(res$ok) && !is.null(res$summary)) {
        sum_rows[[eng]] <- res$summary
      }
      if (eng == "eRm" && isTRUE(res$ok) && !is.null(res$itemfit)) {
        sub_cards[[eng]] <- bslib::card(
          bslib::card_header("eRm (CML) Infit & Outfit MNSQ (Standard: 0.60 - 1.40)"),
          DT::renderDT({
            DT::datatable(res$itemfit, rownames = FALSE,
                          options = list(scrollX = TRUE, pageLength = 8, dom = "ltip"))
          })
        )
      }
      if (eng == "TAM" && isTRUE(res$ok) && !is.null(res$itemfit)) {
        sub_cards[[eng]] <- bslib::card(
          bslib::card_header("TAM Item Fit (Outfit & Infit MNSQ)"),
          DT::renderDT({
            df_t <- res$itemfit
            num <- names(df_t)[vapply(df_t, is.numeric, logical(1))]
            dt <- DT::datatable(df_t, rownames = FALSE,
                                options = list(scrollX = TRUE, pageLength = 8, dom = "ltip"))
            if (length(num)) dt <- DT::formatRound(dt, num, digits = 3)
            dt
          })
        )
      }
      if (!isTRUE(res$ok)) {
        sub_cards[[eng]] <- div(class = "alert alert-warning small",
                                sprintf("%s notice: %s", eng, res$msg))
      }
    }

    bslib::card(
      bslib::card_header(tr(l, "card_multi_eng")),
      if (length(sum_rows)) {
        tagList(
          lapply(sum_rows, function(sr) {
            DT::renderDT({
              DT::datatable(sr, rownames = FALSE, options = list(dom = "t", ordering = FALSE))
            })
          })
        )
      },
      if (length(sub_cards)) tagList(sub_cards)
    )
  })

  output$tbl_global_fit <- renderDT({
    if (is.null(rv$global_fit)) return(empty_dt("No global fit results yet."))
    if (!isTRUE(rv$global_fit$ok)) return(empty_dt(rv$global_fit$msg))
    df <- rv$global_fit$table
    names(df) <- gsub("^M2$", "M<sub>2</sub>", names(df))
    names(df) <- gsub("^C2$", "C<sub>2</sub>", names(df))
    num <- names(df)[vapply(df, is.numeric, logical(1))]
    dt <- DT::datatable(df, rownames = FALSE, escape = FALSE,
                        options = list(scrollX = TRUE, dom = "t", ordering = FALSE))
    if (length(num)) dt <- DT::formatRound(dt, num, digits = 3)
    dt
  })

  output$tbl_item_fit <- renderDT({
    if (is.null(rv$item_fit)) return(empty_dt("No item fit results yet."))
    if (!isTRUE(rv$item_fit$ok)) return(empty_dt(rv$item_fit$msg))
    df <- rv$item_fit$table
    names(df) <- gsub("S_X2", "S<sub>X<sup>2</sup></sub>", names(df))
    num <- names(df)[vapply(df, is.numeric, logical(1))]
    dt <- DT::datatable(df, rownames = FALSE, escape = FALSE,
                        options = list(scrollX = TRUE, pageLength = 10, dom = "ltip"))
    if (length(num)) dt <- DT::formatRound(dt, num, digits = 3)
    dt
  })

  output$tbl_ctt <- renderDT({
    if (is.null(rv$ctt)) return(empty_dt("No CTT statistics yet."))
    df <- rv$ctt$item_stats
    names(df)[names(df) == "r_it_corr"] <- "r<sub>it</sub> (drop)"
    names(df)[names(df) == "Alpha_Drop"] <- "&alpha; if dropped"
    num <- names(df)[vapply(df, is.numeric, logical(1))]
    num <- setdiff(num, "N")
    dt <- DT::datatable(df, rownames = FALSE, escape = FALSE,
                        options = list(scrollX = TRUE, pageLength = 10, dom = "ltip"))
    if (length(num)) dt <- DT::formatRound(dt, num, digits = 3)
    dt
  })

  output$ctt_note <- renderUI({
    if (is.null(rv$ctt)) return(NULL)
    div(class = "text-muted small mt-2",
        sprintf("Engine: %s | Raw Alpha = %s | Std. Alpha = %s | Omega = %s | Mean p = %s",
                rv$ctt$engine, fmt3(rv$ctt$raw_alpha), fmt3(rv$ctt$std_alpha),
                fmt3(rv$ctt$omega_tot), fmt3(rv$ctt$mean_p)))
  })

  output$tbl_wright <- renderDT({
    if (is.null(rv$wright)) return(empty_dt("No separation indices yet."))
    df <- rv$wright
    df$Index <- gsub("SE\\^2", "SE<sup>2</sup>", df$Index)
    df$Index <- gsub("SE_b\\^2", "SE<sub>b</sub><sup>2</sup>", df$Index)
    DT::formatRound(
      DT::datatable(df, rownames = FALSE, escape = FALSE,
                    options = list(dom = "t", ordering = FALSE, pageLength = 10)),
      "Value", digits = 3
    )
  })

  output$plot_icc <- renderPlotly({
    if (is.null(rv$params)) return(plotly_blank())
    sel <- input$icc_items
    if (is.null(sel) || !length(sel)) sel <- as.character(rv$params$item)[1]
    safe_ggplotly(build_icc_plot(
      rv$params, rv$model_code, sel, seq(-6, 6, by = 0.05),
      ui_theme = input$ui_theme %||% "purple_light",
      pal_choice = input$plot_palette %||% "purple",
      lang = input$ui_lang %||% "en"
    ))
  })

  output$plot_iif <- renderPlotly({
    if (is.null(rv$params)) return(plotly_blank())
    its <- as.character(rv$params$item)
    sel <- intersect(input$icc_items %||% its, its)
    info <- build_info_plots(
      rv$params, rv$model_code, sel, seq(-6, 6, by = 0.05),
      ui_theme = input$ui_theme %||% "purple_light",
      pal_choice = input$plot_palette %||% "purple",
      lang = input$ui_lang %||% "en"
    )
    p1 <- safe_ggplotly(info$iif); p2 <- safe_ggplotly(info$se)
    tryCatch(plotly::subplot(p1, p2, nrows = 2, shareX = TRUE,
                             heights = c(0.64, 0.36), margin = 0.08),
             error = function(e) p1)
  })

  output$plot_wright <- renderPlotly({
    if (is.null(rv$params) || is.null(rv$theta)) return(plotly_blank())
    safe_ggplotly(build_wright_plot(
      rv$theta, rv$params, rv$model_code,
      ui_theme = input$ui_theme %||% "purple_light",
      pal_choice = input$plot_palette %||% "purple",
      lang = input$ui_lang %||% "en"
    ))
  })

  ## ---------- DOWNLOAD CSV (TAB 1) ----------
  output$dl_params_csv <- downloadHandler(
    filename = function() paste0("Psikometra_Params_", rv$model_code %||% "model", "_",
                                 format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) {
      if (is.null(rv$params)) {
        utils::write.csv(data.frame(Info = "No calibrated parameters available."),
                         file, row.names = FALSE)
      } else {
        utils::write.csv(rv$params, file, row.names = FALSE)
      }
    }
  )

  ## ---------- TAB 2: ASSUMPTIONS & DIF ----------
  output$dif_status_ui <- renderUI({
    if (is.null(rv$dif))
      return(div(class = "alert alert-info",
                 "Click 'Run Assumptions & DIF' to evaluate dimensionality, Q3, and DIF."))
    if (!isTRUE(rv$dif$ok)) return(div(class = "alert alert-warning", rv$dif$msg))
    div(class = "alert alert-success",
        sprintf("DIF Method: %s | Tested Parameters: %s | Group: %s (%d levels)",
                rv$dif$method %||% "?", rv$dif$which_par %||% "all",
                rv$dif$group, rv$dif$n_groups))
  })

  observeEvent(input$run_dif, {
    if (is.null(rv$fit)) {
      showNotification("Run calibration in Tab 1 first.", type = "error"); return()
    }
    grp_col <- input$dif_group
    if (is.null(grp_col) || !nzchar(grp_col) || !(grp_col %in% names(rv$data_used))) {
      showNotification("Select a valid demographic group column.", type = "error"); return()
    }
    grp  <- as.character(rv$data_used[[grp_col]])
    keep <- !is.na(grp)
    if (sum(keep) < 20) { showNotification("Too few valid examinees.", type = "error"); return() }
    tab_grp <- table(grp[keep])
    if (length(tab_grp) < 2) { showNotification("At least 2 group levels required.", type = "error"); return() }
    if (any(tab_grp < 5)) { showNotification("Each group requires at least 5 examinees.", type = "error"); return() }

    withProgress({
      incProgress(0.15, detail = "Computing Scree & Yen's Q3...")
      rv$scree <- tryCatch(build_scree_plot(
        rv$resp_used,
        use_psych  = isTRUE(rv$pkg_active$psych),
        ui_theme   = input$ui_theme %||% "purple_light",
        pal_choice = input$plot_palette %||% "purple",
        lang       = input$ui_lang %||% "en"
      ), error = function(e) NULL)

      rv$q3 <- tryCatch(build_q3_table(rv$fit), error = function(e) NULL)

      if (isTRUE(rv$pkg_active$lavaan)) {
        incProgress(0.25, detail = "Running 1-factor CFA (lavaan WLSMV)...")
        rv$cfa <- run_lavaan_cfa(rv$resp_used)
      } else {
        rv$cfa <- NULL
      }

      incProgress(0.30, detail = "Running isolated LRT DIF worker...")
      itemtype <- itemtype_from_code(rv$model_code %||% "2PL")
      out <- call_dif_safe(rv$resp_used[keep, , drop = FALSE], grp[keep],
                           itemtype, timeout = 900)

      if (!isTRUE(out$ok)) {
        rv$dif <- list(ok = FALSE,
                       msg = paste("DIF failed:", out$msg %||% "unknown error"))
      } else {
        df <- normalize_dif(out$table, items = as.character(rv$params$item))
        if (is.null(df) || !nrow(df)) {
          rv$dif <- list(ok = FALSE, msg = "DIF returned an empty table.")
        } else {
          nm <- tolower(names(df))
          if (any(nm == "item")) names(df)[nm == "item"] <- "Item"
          nm <- tolower(names(df))
          if (any(nm == "stat")) names(df)[nm == "stat"] <- "X2"
          pcol <- which(tolower(names(df)) %in% c("p", "p.value", "pvalue", "p-value"))
          if (length(pcol)) names(df)[pcol[1]] <- "p"
          if ("p" %in% names(df)) {
            df$p_adj_BH <- stats::p.adjust(df$p, method = "BH")
            df$Sig_Raw  <- ifelse(df$p < input$dif_alpha, "Yes", "No")
            df$Sig_BH   <- ifelse(df$p_adj_BH < input$dif_alpha, "Yes", "No")
          }
          rv$dif <- list(ok = TRUE, table = df, group = grp_col,
                         n_groups = length(tab_grp), alpha = input$dif_alpha,
                         method = out$method %||% "mirt",
                         which_par = out$which.par %||% "auto")
        }
      }
      incProgress(0.30)
    }, message = "Assumptions & DIF", value = 0)
  })

  output$plot_scree <- renderPlotly({
    if (is.null(rv$scree)) return(plotly_blank())
    safe_ggplotly(rv$scree$plot)
  })
  output$scree_note <- renderUI({
    if (is.null(rv$scree)) return(NULL)
    div(class = "text-muted small mt-2",
        sprintf("Component 1 variance = %.2f%% | Eigenvalues > 1: %d",
                rv$scree$prop1, rv$scree$ncomp))
  })

  output$lavaan_cfa_card_ui <- renderUI({
    if (is.null(rv$cfa)) return(NULL)
    l <- input$ui_lang %||% "en"
    if (!isTRUE(rv$cfa$ok)) {
      return(div(class = "alert alert-warning", paste("lavaan CFA:", rv$cfa$msg)))
    }
    bslib::card(
      bslib::card_header(tr(l, "card_cfa")),
      DT::renderDT({
        df <- rv$cfa$fit_df
        names(df)[names(df) == "Chisq"] <- "&chi;<sup>2</sup>"
        DT::datatable(df, rownames = FALSE, escape = FALSE,
                      options = list(dom = "t", ordering = FALSE))
      }),
      DT::renderDT({
        df <- rv$cfa$loadings
        num <- c("Std_Loading", "SE", "p_value")
        dt <- DT::datatable(df, rownames = FALSE,
                            options = list(scrollX = TRUE, pageLength = 8, dom = "ltip"))
        DT::formatRound(dt, num, digits = 3)
      })
    )
  })

  output$tbl_q3 <- renderDT({
    if (is.null(rv$q3)) return(empty_dt("No Q3 residual results yet."))
    df <- rv$q3[abs(rv$q3$Q3) > 0.20, , drop = FALSE]
    if (!nrow(df)) return(empty_dt("No item pairs exceed |Q3| > 0.20."))
    names(df)[names(df) == "Q3"] <- "Q<sub>3</sub>"
    dt <- DT::datatable(df, rownames = FALSE, escape = FALSE,
                        options = list(scrollX = TRUE, pageLength = 10, dom = "ltip"))
    DT::formatRound(dt, "Q<sub>3</sub>", digits = 3)
  })

  output$tbl_dif <- renderDT({
    if (is.null(rv$dif)) return(empty_dt("No DIF results yet."))
    if (!isTRUE(rv$dif$ok)) return(empty_dt(rv$dif$msg))
    df <- rv$dif$table
    names(df)[names(df) == "X2"] <- "&chi;<sup>2</sup>"
    names(df)[names(df) == "p_adj_BH"] <- "p<sub>BH</sub>"
    num <- names(df)[vapply(df, is.numeric, logical(1))]
    dt <- DT::datatable(df, rownames = FALSE, escape = FALSE,
                        options = list(scrollX = TRUE, pageLength = 12, dom = "ltip"))
    if (length(num)) dt <- DT::formatRound(dt, num, digits = 3)
    dt
  })

  output$txt_dif <- renderPrint({
    if (is.null(rv$dif)) { cat("No DIF results available."); return() }
    if (!isTRUE(rv$dif$ok)) { cat(rv$dif$msg); return() }
    df <- rv$dif$table
    cat("Group Column      :", rv$dif$group, "\n")
    cat("Group Categories  :", rv$dif$n_groups, "\n")
    cat("Method            :", rv$dif$method, "\n")
    cat("Tested Parameters :", rv$dif$which_par, "\n")
    cat("Alpha Level       :", rv$dif$alpha, "\n")
    if ("p" %in% names(df)) {
      sig_raw <- sum(df$p < rv$dif$alpha, na.rm = TRUE)
      sig_bh  <- if ("p_adj_BH" %in% names(df)) sum(df$p_adj_BH < rv$dif$alpha, na.rm = TRUE) else NA_integer_
      cat("Significant (raw) :", sig_raw, "of", nrow(df), "items\n")
      if (!is.na(sig_bh))
        cat("Significant (BH)  :", sig_bh, "of", nrow(df), "items\n")
      if (sig_raw > 0 && "Item" %in% names(df))
        cat("Flagged DIF (raw) :", paste(df$Item[df$p < rv$dif$alpha], collapse = ", "), "\n")
      if (!is.na(sig_bh) && sig_bh > 0 && "Item" %in% names(df))
        cat("Flagged DIF (BH)  :", paste(df$Item[df$p_adj_BH < rv$dif$alpha], collapse = ", "), "\n")
    }
  })

  ## ---------- TAB 3: SCORING ----------
  observeEvent(input$param_file, {
    req(input$param_file)
    df <- tryCatch(utils::read.csv(input$param_file$datapath, stringsAsFactors = FALSE,
                                   check.names = FALSE), error = function(e) NULL)
    if (is.null(df)) { showNotification("Failed to read parameter CSV.", type = "error"); return() }
    chk <- validate_params_df(df)
    if (!isTRUE(chk$ok)) { showNotification(chk$msg, type = "error"); return() }
    rv$ref_params <- chk$params
    showNotification(sprintf("Loaded reference parameters: %d items.", nrow(chk$params)),
                     type = "message", duration = 4)
  })

  observeEvent(input$resp_file, {
    req(input$resp_file)
    df <- tryCatch(utils::read.csv(input$resp_file$datapath, stringsAsFactors = FALSE,
                                   check.names = FALSE), error = function(e) NULL)
    if (is.null(df)) { showNotification("Failed to read response CSV.", type = "error"); return() }
    rv$new_resp <- df
    showNotification(sprintf("Loaded response rows: %d.", nrow(df)),
                     type = "message", duration = 4)
  })

  observeEvent(input$load_sample3, {
    s <- make_sample_scoring()
    rv$ref_params <- s$params
    rv$new_resp   <- s$resp
    updateSelectInput(session, "score_method", selected = "EAP")
    res <- scoring_core(s$params, s$resp, "EAP")
    if (isTRUE(res$ok)) {
      rv$scores <- res$scores
      rv$score_method <- "EAP"
      rv$score_msg <- res$msg
      showNotification("Sample scoring data loaded and scored (EAP).", type = "message", duration = 4)
    } else {
      showNotification(res$msg, type = "error")
    }
  })

  output$tab1_status <- renderUI({
    if (is.null(rv$params))
      return(div(class = "alert alert-warning small",
                 "No calibration found in Tab 1. Run calibration first."))
    div(class = "alert alert-success small",
        sprintf("Model: %s | Items: %d | Examinees: %d",
                rv$model_code, nrow(rv$params), nrow(rv$resp_used)))
  })

  output$score_status_ui <- renderUI({
    if (!nzchar(rv$score_msg)) return(NULL)
    div(class = "alert alert-info small", style = "padding:.55rem 1rem;", rv$score_msg)
  })

  observeEvent(input$run_scoring, {
    if (identical(input$score_source_mode, "tab1")) {
      if (is.null(rv$params) || is.null(rv$resp_used)) {
        showNotification("Run Tab 1 calibration first.", type = "error"); return()
      }
      params <- rv$params
      resp <- as.data.frame(rv$resp_used, check.names = FALSE)
      if (!is.null(rv$data_used) && "ID" %in% names(rv$data_used))
        resp <- cbind(ID = rv$data_used$ID, resp)
      hint <- rv$model_code
    } else {
      if (is.null(rv$ref_params) || is.null(rv$new_resp)) {
        showNotification("Upload both CSVs or load sample scoring data.",
                         type = "error", duration = 6); return()
      }
      params <- rv$ref_params; resp <- rv$new_resp; hint <- NULL
    }
    res <- scoring_core(params, resp, input$score_method %||% "EAP", hint)
    if (!isTRUE(res$ok)) { showNotification(res$msg, type = "error"); return() }
    rv$scores <- res$scores
    rv$ref_params <- res$params
    rv$score_method <- input$score_method %||% "EAP"
    rv$score_msg <- res$msg
    showNotification(sprintf("Theta scores computed for %d examinees.", nrow(res$scores)),
                     type = "message", duration = 4)
  })

  output$tbl_ref_params <- renderDT({
    if (is.null(rv$ref_params)) return(empty_dt("No reference parameters."))
    df <- rv$ref_params
    num <- names(df)[vapply(df, is.numeric, logical(1))]
    dt <- DT::datatable(df, rownames = FALSE,
                        options = list(scrollX = TRUE, pageLength = 10, dom = "ltip"))
    if (length(num)) dt <- DT::formatRound(dt, num, digits = 3)
    dt
  })

  output$tbl_scores <- renderDT({
    if (is.null(rv$scores)) return(empty_dt("No theta scores computed yet."))
    df <- rv$scores
    names(df)[names(df) == "Theta"] <- "&theta;"
    names(df)[names(df) == "SE_Theta"] <- "SE(&theta;)"
    num <- setdiff(names(df)[vapply(df, is.numeric, logical(1))], "Raw_Score")
    dt <- DT::datatable(df, rownames = FALSE, escape = FALSE,
                        options = list(scrollX = TRUE, pageLength = 12, dom = "ltip"))
    if (length(num)) dt <- DT::formatRound(dt, num, digits = 3)
    dt
  })

  output$plot_scores <- renderPlotly({
    if (is.null(rv$scores)) return(plotly_blank())
    df <- rv$scores[!is.na(rv$scores$Theta), , drop = FALSE]
    if (!nrow(df)) return(plotly_blank())
    pal <- get_plot_palette(input$plot_palette %||% "purple")
    is_id <- identical(input$ui_lang %||% "en", "id")
    df$lo <- df$Theta - 1.96 * df$SE_Theta
    df$hi <- df$Theta + 1.96 * df$SE_Theta
    p <- ggplot(df, aes(x = Raw_Score, y = Theta)) +
      geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.15,
                    colour = pal[2], alpha = 0.78) +
      geom_point(colour = pal[1], size = 2.2, alpha = 0.92) +
      geom_hline(yintercept = 0, linetype = "dashed", colour = "#8B95B8") +
      labs(x = if (is_id) "Skor mentah" else "Raw score",
           y = "\u03B8 (Latent Trait)",
           title = if (is_id) "Estimasi Theta & IK 95%" else "Theta Estimates & 95% Confidence Intervals") +
      theme_psycho(ui_theme = input$ui_theme %||% "purple_light")
    safe_ggplotly(p)
  })

  ## ---------- DOWNLOAD EXCEL (LAZY openxlsx) ----------
  output$dl_excel <- downloadHandler(
    filename = function() paste0("Psikometra_Scores_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
    content = function(file) {
      if (!requireNamespace("openxlsx", quietly = TRUE))
        stop("Package openxlsx is not installed.")
      wb <- openxlsx::createWorkbook()
      hdr <- openxlsx::createStyle(fgFill = "#4F56B8", fontColour = "white",
                                   textDecoration = "bold", halign = "center")
      if (is.null(rv$scores)) {
        openxlsx::addWorksheet(wb, "Info")
        openxlsx::writeData(wb, "Info", data.frame(Info = "No scoring results."))
        openxlsx::saveWorkbook(wb, file, overwrite = TRUE); return(invisible(NULL))
      }
      openxlsx::addWorksheet(wb, "Examinee_Scores")
      openxlsx::writeData(wb, "Examinee_Scores", rv$scores, headerStyle = hdr)
      openxlsx::freezePane(wb, "Examinee_Scores", firstRow = TRUE)
      openxlsx::setColWidths(wb, "Examinee_Scores", cols = seq_along(rv$scores),
                             widths = pmax(12, nchar(names(rv$scores)) + 2))
      if (!is.null(rv$ref_params)) {
        openxlsx::addWorksheet(wb, "Reference_Parameters")
        openxlsx::writeData(wb, "Reference_Parameters", rv$ref_params, headerStyle = hdr)
        openxlsx::freezePane(wb, "Reference_Parameters", firstRow = TRUE)
      }
      openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    }
  )

  ## ---------- DOWNLOAD WORD APA-7 (LAZY officer + flextable) ----------
  build_report_docx <- function() {
    if (!requireNamespace("officer", quietly = TRUE))
      stop("Package officer is not installed.")
    doc <- officer::read_docx()
    doc <- officer::body_add_par(doc, paste("Psychometric Analysis Report -", APP_NAME),
                                 style = "heading 1")
    doc <- officer::body_add_par(doc, paste("Date:", format(Sys.Date(), "%d %B %Y")))
    doc <- officer::body_add_par(doc, "")

    if (is.null(rv$params)) {
      doc <- officer::body_add_par(
        doc, "No calibrated model found. Run calibration in Tab 1 first.",
        style = "Normal")
      return(doc)
    }

    doc <- officer::body_add_par(doc, "1. Summary Statistics", style = "heading 2")
    psi <- tryCatch(rv$wright$Value[grepl("Person Separation", rv$wright$Index)][1],
                    error = function(e) NA_real_)
    isi <- tryCatch(rv$wright$Value[grepl("Item Separation", rv$wright$Index)][1],
                    error = function(e) NA_real_)
    ring <- data.frame(
      Indicator = c("IRT Model", "Sample Size (N)", "Number of Items (k)",
                    "Convergence", "Cronbach's Alpha (raw)", "Cronbach's Alpha (std)",
                    "McDonald's Omega (total)", "Marginal IRT Reliability",
                    "Person Separation Index", "Item Separation Index"),
      Value = c(rv$model_code, as.character(rv$n), as.character(rv$k),
                if (isTRUE(rv$converged)) "Converged" else "Non-convergent",
                fmt3(rv$alpha), fmt3(rv$ctt$std_alpha), fmt3(rv$omega),
                fmt3(rv$marg_rel), fmt3(psi), fmt3(isi)),
      stringsAsFactors = FALSE
    )
    doc <- add_apa_table(doc, ring, caption = "Table 1. Psychometric Summary")

    if (!is.null(rv$global_fit) && isTRUE(rv$global_fit$ok)) {
      doc <- officer::body_add_par(doc, "2. Global Model Fit (M2 / C2)", style = "heading 2")
      doc <- add_apa_table(doc, rv$global_fit$table,
                           caption = "Table 2. Global Goodness-of-Fit Indices")
    }

    doc <- officer::body_add_par(doc, "3. Item Parameters & Item Fit", style = "heading 2")
    doc <- add_apa_table(doc, rv$params_display,
                         caption = "Table 3. Calibrated Item Parameters and Standard Errors")
    if (!is.null(rv$item_fit) && isTRUE(rv$item_fit$ok)) {
      doc <- add_apa_table(doc, rv$item_fit$table,
                           caption = "Table 4. Item Fit Statistics (S_X2 / Infit-Outfit)")
    }

    doc <- officer::body_add_par(doc, "4. Classical Test Theory (CTT)", style = "heading 2")
    doc <- add_apa_table(doc, rv$ctt$item_stats,
                         caption = "Table 5. CTT Item Statistics")

    doc <- officer::body_add_par(doc, "5. Diagnostic Plots", style = "heading 2")
    sel <- input$icc_items
    if (is.null(sel) || !length(sel)) sel <- as.character(rv$params$item)
    pal_c <- input$plot_palette %||% "purple"

    doc <- add_plot_docx(doc,
                         build_icc_plot(rv$params, rv$model_code, sel, seq(-6, 6, by = 0.05),
                                        ui_theme = "purple_light", pal_choice = pal_c),
                         caption = "Figure 1. Item / Category Characteristic Curves")

    info <- build_info_plots(rv$params, rv$model_code, sel, seq(-6, 6, by = 0.05),
                             ui_theme = "purple_light", pal_choice = pal_c)
    doc <- add_plot_docx(doc, info$iif, caption = "Figure 2. Item & Test Information Functions")
    doc <- add_plot_docx(doc, info$se,  caption = "Figure 3. Standard Error of Measurement")
    doc <- add_plot_docx(doc, build_wright_plot(rv$theta, rv$params, rv$model_code,
                                                ui_theme = "purple_light", pal_choice = pal_c),
                         caption = "Figure 4. Wright Map")
    doc
  }

  output$dl_report <- downloadHandler(
    filename = function()
      paste0("Psikometra_Report_", format(Sys.Date(), "%Y%m%d_%H%M"), ".docx"),
    content = function(file) {
      doc <- tryCatch(build_report_docx(), error = function(e) {
        d <- officer::read_docx()
        officer::body_add_par(d, paste("Report error:", conditionMessage(e)))
      })
      print(doc, target = file)
    }
  )

  outputOptions(output, "dl_params_csv", suspendWhenHidden = FALSE)
  outputOptions(output, "dl_report",     suspendWhenHidden = FALSE)
  outputOptions(output, "dl_excel",      suspendWhenHidden = FALSE)
}

shinyApp(ui, server)
