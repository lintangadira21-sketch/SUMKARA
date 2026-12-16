# ============================================================
# SUMKARA | South Sumatra Karhutla Risk Analytics
# Kerentanan Sosial dan Karhutla Provinsi Sumatera Selatan
# Periode 2021–2026 (menyesuaikan ketersediaan tiap indikator)
#
# Paket yang dibutuhkan (sekali saja):
#   install.packages(c("shiny", "bslib", "bsicons", "dplyr", "tidyr", "readr",
#                      "stringr", "sf", "leaflet", "plotly", "DT"))
#
# Cara menjalankan (dari folder proyek DASHBOARD BI):
#   shiny::runApp()   # atau klik "Run App" di RStudio
# Peta memakai data/final/peta_kerentanan_spasial.rds. Bila file itu tidak ada,
# jalankan source("siapkan_peta.R") untuk membuat peta cadangan dari GeoJSON BIG.
#
# Memperbarui data: jalankan ulang pipeline cleaning sampai
# data/final/master_dashboard_final.csv diperbarui, lalu buka ulang aplikasi.
# Semua KPI, klasifikasi, dan prioritas dihitung ulang otomatis.
# ============================================================

# ------------------------------------------------------------
# 1. LIBRARY
# ------------------------------------------------------------
library(shiny)
library(bslib)
library(bsicons)
library(dplyr)
library(tidyr)
library(readr)
library(stringr)
library(sf)
library(leaflet)
library(plotly)
library(DT)

# ------------------------------------------------------------
# 2. PENGATURAN
# ------------------------------------------------------------
# Tahun yang datanya belum final / belum satu tahun penuh.
# Ubah bila data tahun tersebut sudah final.
TAHUN_SEMENTARA <- 2026

SUMBER_SOSIAL    <- "BPS Provinsi Sumatera Selatan"
SUMBER_KARHUTLA  <- "SiPongi+ KLHK (luas kebakaran indikatif dan hotspot satelit NASA MODIS/VIIRS)"
SUMBER_SPASIAL   <- "Badan Informasi Geospasial (BIG), layanan BATAS_KABKOTA_AR"

f <- list(
  master       = "data/final/master_dashboard_final.csv",
  klasifikasi  = "data/final/kerentanan_ganda_2025.csv",
  peta         = "data/final/peta_kerentanan_spasial.rds",
  peta_cadangan = "data/final/batas_kabkota_sumsel.rds",
  miskin_prov  = "data/processed/bps/kemiskinan_provinsi_2021_2025.csv",
  demo_prov    = "data/processed/bps/demografi_provinsi_2021_2026.csv",
  hs_bulanan   = "data/processed/hotspot_monthly.csv",
  hs_titik     = "data/processed/hotspot_detail_clean.csv"
)

wajib <- f[!names(f) %in% c("peta", "peta_cadangan")]
hilang <- names(wajib)[!file.exists(unlist(wajib))]
if (length(hilang) > 0) {
  stop("File data tidak ditemukan: ", paste(unlist(wajib[hilang]), collapse = ", "),
       "\nPastikan working directory adalah folder proyek DASHBOARD BI.")
}

# ------------------------------------------------------------
# 3. MEMBACA DATA
# ------------------------------------------------------------
master <- read_csv(f$master, show_col_types = FALSE) %>%
  mutate(tahun = as.integer(tahun), kode_wilayah = as.character(kode_wilayah))

klasifikasi_final <- read_csv(f$klasifikasi, show_col_types = FALSE) %>%
  mutate(kode_wilayah = as.character(kode_wilayah))

miskin_prov <- read_csv(f$miskin_prov, show_col_types = FALSE) %>%
  mutate(tahun = as.integer(tahun))

demo_prov <- read_csv(f$demo_prov, show_col_types = FALSE) %>%
  mutate(tahun = as.integer(tahun))

hs_bulanan <- read_csv(f$hs_bulanan, show_col_types = FALSE) %>%
  mutate(tahun = as.integer(tahun), bulan = as.integer(bulan))

hs_titik <- read_csv(
  f$hs_titik, show_col_types = FALSE,
  col_select = c(wilayah_std, kecamatan, desa, tanggal, tahun, satelit,
                 confidence, latitude, longitude)
) %>%
  filter(satelit == "NASA-MODIS") %>%
  mutate(tahun = as.integer(tahun))

# Peta: utamakan data/final/peta_kerentanan_spasial.rds (hasil integrasi spasial
# BIG, dicocokkan lewat nama wilayah). Hanya geometri + kode_wilayah yang dipakai;
# kategori kerentanan dihitung ulang di aplikasi untuk setiap tahun.
# Cadangan: data/final/batas_kabkota_sumsel.rds dari siapkan_peta.R.
peta_batas <- NULL
if (file.exists(f$peta)) {
  peta_batas <- readRDS(f$peta)
} else if (file.exists(f$peta_cadangan)) {
  peta_batas <- readRDS(f$peta_cadangan)
}
if (!is.null(peta_batas)) {
  peta_batas <- peta_batas %>%
    mutate(kode_wilayah = as.character(kode_wilayah)) %>%
    select(kode_wilayah, geometry = attr(peta_batas, "sf_column")) %>%
    st_make_valid() %>%
    st_transform(4326) %>%
    left_join(distinct(master, kode_wilayah, wilayah_std), by = "kode_wilayah")
  stopifnot("Peta harus berisi 17 kab/kota yang cocok dengan master" =
              nrow(peta_batas) == 17 && !anyNA(peta_batas$wilayah_std))
}

# ------------------------------------------------------------
# 4. VALIDASI DATA SAAT APLIKASI DIBUKA
# ------------------------------------------------------------
kolom_wajib <- c(
  "kode_wilayah", "wilayah_std", "tahun", "jumlah_penduduk_jiwa",
  "luas_wilayah_km2", "kepadatan_terstandar_jiwa_km2", "garis_kemiskinan_maret",
  "jumlah_miskin_maret_ribu", "persentase_miskin_maret", "luas_kebakaran_ha",
  "jumlah_deteksi_total", "jumlah_hotspot_high", "jumlah_hotspot_medium",
  "jumlah_hotspot_low", "persentase_luas_kebakaran", "hotspot_per_1000_km2"
)

n_wilayah <- n_distinct(master$kode_wilayah)
tahun_semua <- sort(unique(master$tahun))

stopifnot(
  "Kolom master tidak lengkap" = all(kolom_wajib %in% names(master)),
  "Jumlah kab/kota harus 17" = n_wilayah == 17,
  "Ada duplikat wilayah-tahun" =
    nrow(count(master, kode_wilayah, tahun) %>% filter(n > 1)) == 0,
  "Setiap tahun harus berisi 17 wilayah" =
    all(count(master, tahun)$n == 17),
  "Penduduk tidak boleh kosong" = !anyNA(master$jumlah_penduduk_jiwa),
  "Luas kebakaran tidak boleh kosong" = !anyNA(master$luas_kebakaran_ha),
  "% luas terbakar tidak konsisten dengan rumus" =
    isTRUE(all.equal(
      master$persentase_luas_kebakaran,
      master$luas_kebakaran_ha / (master$luas_wilayah_km2 * 100) * 100,
      tolerance = 1e-6
    ))
)

# Hotspot di master = MODIS saja; harus sama dengan data bulanan MODIS
cek_hotspot <- hs_bulanan %>%
  filter(satelit == "NASA-MODIS") %>%
  group_by(tahun) %>%
  summarise(bulanan = sum(jumlah_hotspot), .groups = "drop") %>%
  full_join(
    master %>% group_by(tahun) %>%
      summarise(master = sum(jumlah_deteksi_total), .groups = "drop"),
    by = "tahun"
  ) %>%
  mutate(across(c(bulanan, master), ~ replace_na(.x, 0)))

stopifnot("Total hotspot MODIS master != data bulanan" =
            all(cek_hotspot$bulanan == cek_hotspot$master))

# Tahun yang memiliki data kemiskinan lengkap 17 wilayah
tahun_miskin <- master %>%
  group_by(tahun) %>%
  summarise(lengkap = sum(!is.na(persentase_miskin_maret)) == 17, .groups = "drop") %>%
  filter(lengkap) %>%
  pull(tahun)
tahun_miskin_akhir <- max(tahun_miskin)

# ------------------------------------------------------------
# 5. KLASIFIKASI KERENTANAN GANDA (semua tahun data kemiskinan)
#    Aturan sama dengan "ANALISIS KERENTANAN GANDA ... 2025.R":
#    tinggi bila nilai >= median 17 kab/kota pada tahun tersebut.
# ------------------------------------------------------------
# Nama kategori di dashboard (kiri) dan padanannya di kerentanan_ganda_2025.csv (kanan)
nama_kategori <- c(
  "Rentan Ganda"    = "Kerentanan ganda tinggi",   # kemiskinan tinggi + karhutla tinggi
  "Rentan Sosial"   = "Kerentanan sosial dominan", # kemiskinan tinggi + karhutla rendah
  "Rentan Karhutla" = "Tekanan karhutla dominan",  # kemiskinan rendah + karhutla tinggi
  "Relatif Rendah"  = "Relatif rendah"             # kemiskinan rendah + karhutla rendah
)
level_kerentanan <- names(nama_kategori)

warna_kerentanan <- c(
  "Rentan Ganda"    = "#C8312F",
  "Rentan Sosial"   = "#257DE0",
  "Rentan Karhutla" = "#F2A600",
  "Relatif Rendah"  = "#C4C9CE"
)

kerentanan <- master %>%
  filter(tahun %in% tahun_miskin) %>%
  group_by(tahun) %>%
  mutate(
    median_miskin    = median(persentase_miskin_maret),
    median_kebakaran = median(persentase_luas_kebakaran),
    kategori_kemiskinan = if_else(persentase_miskin_maret >= median_miskin,
                                  "Kemiskinan tinggi", "Kemiskinan rendah"),
    kategori_kebakaran  = if_else(persentase_luas_kebakaran >= median_kebakaran,
                                  "Karhutla tinggi", "Karhutla rendah"),
    kategori_kerentanan = case_when(
      kategori_kemiskinan == "Kemiskinan tinggi" & kategori_kebakaran == "Karhutla tinggi" ~ level_kerentanan[1],
      kategori_kemiskinan == "Kemiskinan tinggi" ~ level_kerentanan[2],
      kategori_kebakaran  == "Karhutla tinggi"   ~ level_kerentanan[3],
      TRUE ~ level_kerentanan[4]
    )
  ) %>%
  ungroup() %>%
  left_join(miskin_prov %>% select(tahun, persen_miskin_prov = persentase_miskin_maret),
            by = "tahun") %>%
  mutate(
    kategori_kerentanan = factor(kategori_kerentanan, levels = level_kerentanan),
    # "tinggi" menurut median tetapi masih di bawah angka provinsi
    catatan_ambang = kategori_kemiskinan == "Kemiskinan tinggi" &
      persentase_miskin_maret < persen_miskin_prov
  )

# Hasil 2025 harus sama dengan file hasil analisis (data/final)
cek_klas <- kerentanan %>%
  filter(tahun == 2025) %>%
  select(kode_wilayah, kat_app = kategori_kerentanan) %>%
  inner_join(klasifikasi_final %>% select(kode_wilayah, kat_file = kategori_kerentanan),
             by = "kode_wilayah")
stopifnot("Klasifikasi 2025 berbeda dengan kerentanan_ganda_2025.csv" =
            nrow(cek_klas) == 17 &&
            all(unname(nama_kategori[as.character(cek_klas$kat_app)]) == cek_klas$kat_file))

n_tahun_klas  <- length(tahun_miskin)
ambang_konsisten <- ceiling(n_tahun_klas / 2)

konsistensi <- kerentanan %>%
  group_by(kode_wilayah, wilayah_std) %>%
  summarise(
    tahun_ganda = sum(kategori_kerentanan == level_kerentanan[1]),
    .groups = "drop"
  )

# ------------------------------------------------------------
# 6. FUNGSI BANTU
# ------------------------------------------------------------
bulan_id <- c("Jan", "Feb", "Mar", "Apr", "Mei", "Jun",
              "Jul", "Agu", "Sep", "Okt", "Nov", "Des")
bulan_panjang <- c("Januari", "Februari", "Maret", "April", "Mei", "Juni", "Juli",
                   "Agustus", "September", "Oktober", "November", "Desember")

angka <- function(x, d = 0) {
  ifelse(is.na(x), "–",
         formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ","))
}
persen <- function(x, d = 2) ifelse(is.na(x), "–", paste0(angka(x, d), "%"))
label_tahun <- function(t) as.character(t)

delta_teks <- function(baru, lama, satuan_tahun) {
  if (is.na(lama) || is.na(baru)) return("Tidak ada pembanding tahun sebelumnya")
  if (lama == 0) return(paste0("Tahun ", satuan_tahun, ": 0"))
  d <- (baru - lama) / lama * 100
  arah <- if (d > 0) "naik" else if (d < 0) "turun" else "tetap"
  paste0(arah, " ", angka(abs(d), 1), "% dari ", satuan_tahun)
}

# Gaya plotly seragam
gaya <- function(p, xjudul = "", yjudul = "", legend = TRUE, ...) {
  p %>%
    layout(
      font = list(family = "Inter, system-ui, Segoe UI, sans-serif", size = 12, color = "#333"),
      separators = ",.",
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      xaxis = list(title = xjudul, gridcolor = "#ECEEF0", zerolinecolor = "#C2C2C2"),
      yaxis = list(title = yjudul, gridcolor = "#ECEEF0", zerolinecolor = "#C2C2C2"),
      showlegend = legend,
      legend = list(orientation = "h", x = 0, y = 1.12),
      hoverlabel = list(bgcolor = "white", font = list(color = "#191919")),
      margin = list(l = 10, r = 10, t = 30, b = 10),
      ...
    ) %>%
    config(displayModeBar = FALSE, responsive = TRUE, locale = "id")
}

catatan <- function(...) div(class = "catatan", ...)

kepala_section <- function(judul, tujuan, periode) {
  div(
    class = "kepala-section",
    div(
      h2(judul),
      p(class = "tujuan", tujuan),
      span(class = "badge-periode", bs_icon("calendar3"), " ", periode)
    )
  )
}

kotak_kpi <- function(id, judul, ikon, tema) {
  value_box(
    title = judul,
    value = textOutput(paste0(id, "_nilai"), inline = TRUE),
    showcase = bs_icon(ikon),
    theme = tema,
    class = "kpi"
  )
}

kartu <- function(judul, ..., sub = NULL, tinggi = NULL) {
  card(
    full_screen = TRUE,
    height = tinggi,
    card_header(div(class = "judul-kartu", judul), if (!is.null(sub)) div(class = "sub-kartu", sub)),
    card_body(...)
  )
}

# Bulan puncak & jendela 3 bulan berturut-turut dengan deteksi terbanyak
musim_hotspot <- function(df) {
  per_bulan <- df %>%
    group_by(bulan) %>%
    summarise(n = sum(jumlah_hotspot), .groups = "drop") %>%
    right_join(tibble(bulan = 1:12), by = "bulan") %>%
    mutate(n = replace_na(n, 0)) %>%
    arrange(bulan)
  if (sum(per_bulan$n) == 0) return(NULL)
  jendela <- sapply(1:10, function(i) sum(per_bulan$n[i:(i + 2)]))
  mulai <- which.max(jendela)
  list(
    puncak = bulan_panjang[which.max(per_bulan$n)],
    jendela = paste0(bulan_panjang[mulai], "–", bulan_panjang[mulai + 2]),
    porsi = sum(per_bulan$n[mulai:(mulai + 2)]) / sum(per_bulan$n) * 100
  )
}

arah_kebijakan <- list(
  "Rentan Ganda" = c(
    "Integrasikan program penanggulangan kemiskinan dengan pencegahan karhutla berbasis desa (mis. Masyarakat Peduli Api, insentif pembukaan lahan tanpa bakar).",
    "Dorong alternatif mata pencaharian bagi rumah tangga miskin di sekitar area rawan terbakar.",
    "Prioritaskan patroli, kesiapsiagaan, dan sosialisasi sebelum musim puncak hotspot."
  ),
  "Rentan Sosial" = c(
    "Fokus pada perlindungan sosial dan pemberdayaan ekonomi rumah tangga miskin.",
    "Tetap pantau hotspot setiap musim kemarau karena tekanan karhutla dapat berubah antar tahun."
  ),
  "Rentan Karhutla" = c(
    "Perkuat pencegahan dan deteksi dini: patroli terpadu, sekat bakar, dan kesiapan sarana pemadaman.",
    "Libatkan pemegang izin lahan dan masyarakat dalam pengawasan area yang sering terbakar."
  ),
  "Relatif Rendah" = c(
    "Pertahankan pemantauan rutin indikator sosial dan hotspot.",
    "Dokumentasikan praktik baik yang dapat direplikasi ke wilayah lain."
  )
)

pilihan_tahun <- setNames(tahun_semua,
                          ifelse(tahun_semua == TAHUN_SEMENTARA,
                                 paste0(tahun_semua, " (sementara)"), tahun_semua))
pilihan_wilayah <- c("Seluruh Sumatera Selatan" = "SEMUA",
                     setNames(sort(unique(master$wilayah_std)), sort(unique(master$wilayah_std))))

# ------------------------------------------------------------
# 7. TEMA & CSS
# ------------------------------------------------------------
tema <- bs_theme(
  version = 5,
  primary = "#1F4E6B",
  secondary = "#6C8797",
  success = "#2E8B6F",
  danger = "#C8312F",
  warning = "#E08A1E",
  info = "#257DE0",
  bg = "#FFFFFF",
  fg = "#1D2731",
  base_font = font_collection(font_google("Inter", local = FALSE), "system-ui", "Segoe UI", "sans-serif"),
  heading_font = font_collection(font_google("Inter", local = FALSE), "system-ui", "sans-serif"),
  "navbar-bg" = "#16384D"
)

css <- "
body { background:#F3F6F8; }
.bslib-page-navbar > .navbar { box-shadow:0 2px 8px rgba(0,0,0,.12); padding-top:.7rem; padding-bottom:.7rem; }
.navbar-brand { font-weight:800; letter-spacing:.5px; font-size:1.6rem; }
.brand-sub { font-weight:400; opacity:.8; font-size:.95rem; margin-left:.6rem; }
.bslib-page-navbar .navbar-nav .nav-link { font-size:1.05rem; font-weight:500; }
.kepala-section { display:flex; gap:1rem; align-items:flex-start; background:linear-gradient(120deg,#16384D,#1F4E6B 60%,#2B6A8C);
  color:#fff; border-radius:14px; padding:1.1rem 1.4rem; margin-bottom:1rem; }
.kepala-section h2 { font-size:1.35rem; font-weight:700; margin:0 0 .25rem 0; color:#fff; }
.kepala-section .tujuan { margin:0 0 .5rem 0; opacity:.9; max-width:980px; }
.nomor-section { font-size:1.6rem; font-weight:800; background:rgba(255,255,255,.14); border-radius:10px;
  padding:.35rem .7rem; line-height:1.2; }
.badge-periode { background:rgba(255,255,255,.18); border-radius:20px; padding:.2rem .7rem; font-size:.8rem; }
.card { border:none; border-radius:12px; box-shadow:0 1px 3px rgba(16,24,40,.08); }
.card-header { background:#fff; border-bottom:1px solid #EEF1F3; }
.judul-kartu { font-weight:600; font-size:.98rem; }
.sub-kartu { font-size:.8rem; color:#666; }
.kpi .value-box-title { font-size:.85rem; font-weight:600; }
.kpi .value-box-value { font-size:1.7rem; font-weight:800; }
.kpi p { font-size:.78rem; opacity:.9; margin:0; }
.catatan { font-size:.78rem; color:#5F6B76; background:#fff; border-left:3px solid #9FB3C2;
  padding:.5rem .8rem; border-radius:6px; margin:.25rem 0 1rem 0; }
.peringatan { font-size:.85rem; background:#FFF6E5; border-left:4px solid #E08A1E; padding:.6rem .9rem;
  border-radius:8px; margin-bottom:1rem; }
.sorotan { font-size:.92rem; line-height:1.55; }
.sorotan b { color:#16384D; }
.chip { display:inline-block; padding:.15rem .6rem; border-radius:20px; font-size:.78rem; font-weight:600; color:#fff; }
.profil-angka { font-size:1.35rem; font-weight:700; color:#16384D; }
.profil-label { font-size:.75rem; color:#666; text-transform:uppercase; letter-spacing:.4px; }
.profil-rank { font-size:.75rem; color:#5F6B76; }
.legenda-kat span { display:inline-flex; align-items:center; margin-right:1rem; font-size:.8rem; }
.legenda-kat i { width:12px; height:12px; border-radius:3px; display:inline-block; margin-right:.35rem; }
table.dataTable tbody td { font-size:.84rem; }
.nav-underline .nav-link { font-weight:600; }
"

# ------------------------------------------------------------
# 8. USER INTERFACE
# ------------------------------------------------------------
sidebar_filter <- sidebar(
  width = 270,
  title = "Filter",
  selectInput("tahun", "Tahun analisis", choices = pilihan_tahun,
              selected = tahun_miskin_akhir),
  selectInput("wilayah", "Kabupaten/Kota", choices = pilihan_wilayah, selected = "SEMUA"),
  hr(),
  div(class = "small text-muted",
      p(strong("Sumber:")),
      p(SUMBER_SOSIAL), p(SUMBER_KARHUTLA))
)

# ---- Section 01 ----
ui_s1 <- nav_panel(
  "Overview",
  icon = bs_icon("speedometer2"),
  kepala_section(
    "Overview",
    "Ringkasan kondisi karhutla dan sosial-ekonomi Sumatera Selatan serta perbandingan antarwilayah",
    paste0(min(tahun_semua), "–", max(tahun_semua))
  ),
  layout_columns(
    col_widths = c(3, 3, 3, 3), fill = FALSE,
    kotak_kpi("s1_luas", "Luas Kebakaran", "fire", "danger"),
    kotak_kpi("s1_hotspot", "Deteksi Hotspot", "crosshair", "warning"),
    kotak_kpi("s1_miskin", "Penduduk Miskin", "people", "primary"),
    kotak_kpi("s1_penduduk", "Jumlah Penduduk", "person-badge", "success")
  ),
  layout_columns(
    col_widths = c(7, 5),
    kartu("Peta Administratif Kabupaten/Kota",
          leafletOutput("s1_peta", height = 430)),
    kartu("Tren Luas Kebakaran Tahunan",
          plotlyOutput("s1_tren_luas", height = 430))
  ),
  kartu("Regional Overview",
        DTOutput("s1_tabel"))
)

# ---- Section 02 ----
ui_s2 <- nav_panel(
  "Social Profile",
  icon = bs_icon("people-fill"),
  kepala_section(
    "Social Profile",
    "Mengukur ketimpangan kondisi sosial-ekonomi antarkabupaten/kota",
    paste0(min(tahun_miskin), "–", tahun_miskin_akhir, " (data BPS)")
  ),
  layout_columns(
    col_widths = c(3, 3, 3, 3), fill = FALSE,
    kotak_kpi("s2_persen", "Persentase penduduk miskin", "percent", "primary"),
    kotak_kpi("s2_jumlah", "Jumlah penduduk miskin", "people", "info"),
    kotak_kpi("s2_gk", "Garis kemiskinan", "cash-coin", "secondary"),
    kotak_kpi("s2_padat", "Kepadatan penduduk", "buildings", "success")
  ),
  layout_columns(
    col_widths = c(5, 7),
    kartu("Peta persebaran persentase penduduk miskin", leafletOutput("s2_peta", height = 420)),
    kartu("Perbandingan antarkabupaten/kota",
          plotlyOutput("s2_ranking", height = 420))
  ),
  kartu("Perkembangan persentase penduduk miskin",
        plotlyOutput("s2_tren_persen", height = 330))
)

# ---- Section 03 ----
ui_s3a <- nav_panel(
  "A · Pemantauan Kebakaran",
  br(),
  layout_columns(
    col_widths = c(4, 4, 4), fill = FALSE,
    kotak_kpi("s3_persen_luas", "Luas terbakar terhadap luas wilayah", "pie-chart", "danger"),
    kotak_kpi("s3_high", "Hotspot confidence tinggi", "exclamation-triangle", "warning"),
    kotak_kpi("s3_puncak", "Bulan puncak hotspot", "calendar-event", "secondary")
  ),
  layout_columns(
    col_widths = c(7, 5),
    kartu("Peta persebaran kebakaran",
          sub = "Warna = % luas wilayah terbakar; titik = hotspot tahun terpilih",
          checkboxGroupInput("s3_conf", NULL, choices = c("High", "Medium", "Low"),
                             selected = c("High", "Medium"), inline = TRUE),
          leafletOutput("s3_peta", height = 420)),
    kartu("Ranking luas kebakaran",
          radioButtons("s3_satuan", NULL, inline = TRUE,
                       choices = c("Hektare" = "ha", "% luas wilayah" = "persen")),
          plotlyOutput("s3_ranking", height = 420))
  )
)

ui_s3b <- nav_panel(
  "B · Kerentanan Ganda",
  br(),
  layout_columns(
    col_widths = c(7, 5),
    kartu("Kuadran Kemiskinan dan Karhutla",
          sub = "Garis = median 17 kab/kota (ambang klasifikasi)",
          plotlyOutput("s3b_kuadran", height = 440)),
    kartu("Peta kategori kerentanan", leafletOutput("s3b_peta", height = 440))
  ),
  layout_columns(
    col_widths = c(7, 5),
    kartu("Konsistensi kategori antar tahun",
          sub = "Kategori setiap wilayah per tahun dengan metode yang sama",
          plotlyOutput("s3b_konsistensi", height = 430)),
    kartu("Catatan pembacaan", uiOutput("s3b_catatan"))
  )
)

ui_s3c <- nav_panel(
  "C · Wilayah Prioritas",
  br(),
  layout_columns(
    col_widths = c(6, 6),
    kartu("Daftar wilayah prioritas", uiOutput("s3c_dasar"), DTOutput("s3c_tabel")),
    kartu("Profil wilayah",
          selectInput("s3c_wilayah", NULL, choices = sort(unique(master$wilayah_std)), width = "100%"),
          uiOutput("s3c_profil"))
  )
)

ui_s3 <- nav_panel(
  "Karhutla Intelligence",
  icon = bs_icon("fire"),
  kepala_section(
    "Karhutla Intelligence",
    "Memantau perkembangan karhutla, memadukannya dengan kemiskinan untuk memetakan kerentanan ganda, dan menentukan wilayah yang perlu perhatian lebih.",
    paste0("Karhutla ", min(tahun_semua), "–", max(tahun_semua), " · Kerentanan ganda ", min(tahun_miskin), "–", tahun_miskin_akhir)
  ),
  navset_underline(ui_s3a, ui_s3b, ui_s3c)
)

ui <- page_navbar(
  title = tags$span("SUMKARA", tags$span(class = "brand-sub", "South Sumatra Karhutla Risk Analytics")),
  theme = tema,
  fillable = FALSE,
  header = tags$head(tags$style(HTML(css))),
  sidebar = sidebar_filter,
  ui_s1, ui_s2, ui_s3
)

# ------------------------------------------------------------
# 9. SERVER
# ------------------------------------------------------------
server <- function(input, output, session) {
  
  # ---- Reaktif dasar ----
  th <- reactive(as.integer(input$tahun))
  th_miskin <- reactive(min(th(), tahun_miskin_akhir))
  semua <- reactive(input$wilayah == "SEMUA")
  nama_wil <- reactive(if (semua()) "Sumatera Selatan" else input$wilayah)
  
  data_th <- reactive(master %>% filter(tahun == th()))
  data_thm <- reactive(master %>% filter(tahun == th_miskin()))
  klas_th <- reactive(kerentanan %>% filter(tahun == th_miskin()))
  
  # Klik peta -> pilih wilayah
  pilih_dari_peta <- function(id) {
    observeEvent(input[[paste0(id, "_shape_click")]], {
      klik <- input[[paste0(id, "_shape_click")]]$id
      if (!is.null(klik)) {
        updateSelectInput(session, "wilayah", selected = klik)
        updateSelectInput(session, "s3c_wilayah", selected = klik)
      }
    })
  }
  lapply(c("s1_peta", "s2_peta", "s3_peta", "s3b_peta"), pilih_dari_peta)
  
  observeEvent(input$wilayah, {
    if (!semua()) updateSelectInput(session, "s3c_wilayah", selected = input$wilayah)
  })
  
  # Peta dasar
  peta_dasar <- function() {
    leaflet(options = leafletOptions(preferCanvas = TRUE)) %>%
      addProviderTiles(providers$OpenStreetMap.Mapnik) %>%
      fitBounds(lng1 = 102.05, lat1 = -4.95, lng2 = 106.25, lat2 = -1.60)
  }
  peta_kosong <- function() {
    peta_dasar() %>%
      addControl(HTML("<b>Batas wilayah belum tersedia.</b><br>Pastikan data/final/peta_kerentanan_spasial.rds ada,<br>atau jalankan source('siapkan_peta.R')."),
                 position = "topright")
  }
  garis_terpilih <- function(map, data) {
    if (!semua() && !is.null(data)) {
      pilih <- data %>% filter(wilayah_std == input$wilayah)
      if (nrow(pilih) > 0) {
        map <- map %>% addPolylines(data = pilih, color = "#111", weight = 3.5, opacity = 1, group = "pilih")
      }
    }
    map
  }
  
  # ==========================================================
  # SECTION 01
  # ==========================================================
  
  ringkas_s1 <- reactive({
    d <- data_th()
    d_lalu <- master %>% filter(tahun == th() - 1)
    if (!semua()) {
      d <- d %>% filter(wilayah_std == input$wilayah)
      d_lalu <- d_lalu %>% filter(wilayah_std == input$wilayah)
    }
    pm <- if (semua()) {
      miskin_prov %>% filter(tahun == th_miskin())
    } else {
      data_thm() %>% filter(wilayah_std == input$wilayah)
    }
    pend <- if (semua()) demo_prov %>% filter(tahun == th()) %>% pull(jumlah_penduduk_jiwa) else d$jumlah_penduduk_jiwa
    list(
      luas = sum(d$luas_kebakaran_ha), luas_lalu = if (nrow(d_lalu)) sum(d_lalu$luas_kebakaran_ha) else NA,
      hs = sum(d$jumlah_deteksi_total), hs_lalu = if (nrow(d_lalu)) sum(d_lalu$jumlah_deteksi_total) else NA,
      hs_high = sum(d$jumlah_hotspot_high),
      persen_miskin = pm$persentase_miskin_maret, jumlah_miskin = pm$jumlah_miskin_maret_ribu,
      penduduk = pend
    )
  })
  
  output$s1_luas_nilai <- renderText(paste(angka(ringkas_s1()$luas, 0), "ha"))
  output$s1_hotspot_nilai <- renderText(paste(angka(ringkas_s1()$hs), "titik"))
  output$s1_miskin_nilai <- renderText(persen(ringkas_s1()$persen_miskin))
  output$s1_penduduk_nilai <- renderText(paste(angka(ringkas_s1()$penduduk / 1e6, 2), "juta"))
  output$s1_peta <- renderLeaflet({
    if (is.null(peta_batas)) return(peta_kosong())
    d <- peta_batas %>%
      left_join(data_th() %>% select(kode_wilayah, jumlah_penduduk_jiwa, luas_kebakaran_ha, jumlah_deteksi_total,
                                     luas_wilayah_km2), by = "kode_wilayah") %>%
      left_join(data_thm() %>% select(kode_wilayah, persentase_miskin_maret), by = "kode_wilayah") %>%
      left_join(klas_th() %>% select(kode_wilayah, kategori_kerentanan), by = "kode_wilayah")
    label <- sprintf(
      "<b>%s</b><br>Penduduk: %s jiwa<br>Luas wilayah: %s km²<br>Penduduk miskin (%s): %s<br>Luas kebakaran: %s ha<br>Hotspot: %s<br>Kategori: %s",
      d$wilayah_std, angka(d$jumlah_penduduk_jiwa), angka(d$luas_wilayah_km2, 0), th_miskin(),
      persen(d$persentase_miskin_maret), angka(d$luas_kebakaran_ha), angka(d$jumlah_deteksi_total),
      as.character(d$kategori_kerentanan)
    ) %>% lapply(HTML)
    peta_dasar() %>%
      addPolygons(data = d, layerId = ~wilayah_std, fillColor = "#1F4E6B", fillOpacity = 0.55,
                  color = "#FFFFFF", weight = 1.2, label = label,
                  highlightOptions = highlightOptions(weight = 3, color = "#111", fillOpacity = 0.75, bringToFront = TRUE)) %>%
      garis_terpilih(peta_batas)
  })
  
  output$s1_tren_luas <- renderPlotly({
    d <- master
    if (!semua()) d <- d %>% filter(wilayah_std == input$wilayah)
    d <- d %>% group_by(tahun) %>% summarise(luas = sum(luas_kebakaran_ha), .groups = "drop") %>%
      mutate(sementara = tahun == TAHUN_SEMENTARA,
             warna = ifelse(tahun == th(), "#C8312F", "#E79A86"))
    plot_ly(d, x = ~label_tahun(tahun), y = ~luas, type = "bar",
            marker = list(color = ~warna, pattern = list(shape = ifelse(d$sementara, "/", ""), fgcolor = "#fff")),
            customdata = ~ifelse(sementara, " (sementara)", ""),
            hovertemplate = "%{x}%{customdata}<br>%{y:,.0f} ha<extra></extra>") %>%
      gaya(yjudul = "ha", legend = FALSE) %>%
      layout(xaxis = list(type = "category"))
  })
  
  output$s1_tabel <- renderDT(server = FALSE, {
    d <- data_th() %>%
      select(kode_wilayah, wilayah_std, jumlah_penduduk_jiwa, luas_kebakaran_ha, persentase_luas_kebakaran,
             jumlah_deteksi_total) %>%
      left_join(data_thm() %>% select(kode_wilayah, persentase_miskin_maret), by = "kode_wilayah") %>%
      left_join(klas_th() %>% select(kode_wilayah, kategori_kerentanan), by = "kode_wilayah") %>%
      arrange(desc(luas_kebakaran_ha)) %>%
      transmute(
        `Kabupaten/Kota` = wilayah_std,
        `Penduduk (jiwa)` = jumlah_penduduk_jiwa,
        `% miskin` = persentase_miskin_maret,
        `Luas kebakaran (ha)` = luas_kebakaran_ha,
        `% luas terbakar` = persentase_luas_kebakaran,
        `Hotspot` = jumlah_deteksi_total,
        `Kategori` = as.character(kategori_kerentanan)
      )
    kol_kat <- ncol(d)
    datatable(d, rownames = FALSE, selection = "none",
              options = list(pageLength = 17, dom = "t", scrollX = TRUE,
                             language = list(search = "Cari:"))) %>%
      formatRound(2, digits = 0, mark = ".", dec.mark = ",") %>%
      formatRound(c(3), digits = 2, mark = ".", dec.mark = ",") %>%
      formatRound(4, digits = 0, mark = ".", dec.mark = ",") %>%
      formatRound(5, digits = 3, mark = ".", dec.mark = ",") %>%
      formatRound(6, digits = 0, mark = ".", dec.mark = ",") %>%
      formatStyle(4, background = styleColorBar(range(c(0, d[[4]])), "#F6C9BC"),
                  backgroundSize = "95% 70%", backgroundRepeat = "no-repeat", backgroundPosition = "center") %>%
      formatStyle(3, background = styleColorBar(range(c(0, d[[3]])), "#C7DDF5"),
                  backgroundSize = "95% 70%", backgroundRepeat = "no-repeat", backgroundPosition = "center") %>%
      formatStyle(kol_kat, color = styleEqual(level_kerentanan, unname(c("#A52825", "#1B64BE", "#9A6A00", "#5F6B76"))),
                  fontWeight = "600")
  })
  
  # ==========================================================
  # SECTION 02
  # ==========================================================
  
  s2_ringkas <- reactive({
    if (semua()) {
      pm <- miskin_prov %>% filter(tahun == th_miskin())
      dp <- demo_prov %>% filter(tahun == th_miskin())
      pm0 <- miskin_prov %>% filter(tahun == min(tahun_miskin))
      list(persen = pm$persentase_miskin_maret, jumlah = pm$jumlah_miskin_maret_ribu,
           gk = pm$garis_kemiskinan_maret, padat = dp$kepadatan_terstandar_jiwa_km2,
           persen0 = pm0$persentase_miskin_maret, gk0 = pm0$garis_kemiskinan_maret, rank = NULL)
    } else {
      d <- data_thm()
      r <- d %>% filter(wilayah_std == input$wilayah)
      r0 <- master %>% filter(tahun == min(tahun_miskin), wilayah_std == input$wilayah)
      list(persen = r$persentase_miskin_maret, jumlah = r$jumlah_miskin_maret_ribu,
           gk = r$garis_kemiskinan_maret, padat = r$kepadatan_terstandar_jiwa_km2,
           persen0 = r0$persentase_miskin_maret, gk0 = r0$garis_kemiskinan_maret,
           rank = rank(-d$persentase_miskin_maret, ties.method = "min")[d$wilayah_std == input$wilayah],
           rank_padat = rank(-d$kepadatan_terstandar_jiwa_km2, ties.method = "min")[d$wilayah_std == input$wilayah])
    }
  })
  
  output$s2_persen_nilai <- renderText(persen(s2_ringkas()$persen))
  output$s2_jumlah_nilai <- renderText(paste(angka(s2_ringkas()$jumlah, 2), "rb"))
  output$s2_gk_nilai <- renderText(paste0("Rp", angka(s2_ringkas()$gk)))
  output$s2_padat_nilai <- renderText(paste(angka(s2_ringkas()$padat, 0), "jiwa/km²"))
  output$s2_peta <- renderLeaflet({
    if (is.null(peta_batas)) return(peta_kosong())
    d <- peta_batas %>% left_join(data_thm() %>% select(kode_wilayah, persentase_miskin_maret, jumlah_miskin_maret_ribu),
                                  by = "kode_wilayah")
    pal <- colorNumeric(c("#DCEBFB", "#84B9F3", "#257DE0", "#1757AC", "#0E3D7E"),
                        domain = kerentanan$persentase_miskin_maret)
    peta_dasar() %>%
      addPolygons(data = d, layerId = ~wilayah_std, fillColor = ~pal(persentase_miskin_maret), fillOpacity = 0.85,
                  color = "#fff", weight = 1.2,
                  label = sprintf("<b>%s</b><br>Penduduk miskin: %s<br>%s ribu jiwa (Maret %s)", d$wilayah_std,
                                  persen(d$persentase_miskin_maret), angka(d$jumlah_miskin_maret_ribu, 2), th_miskin()) %>% lapply(HTML),
                  highlightOptions = highlightOptions(weight = 3, color = "#111", bringToFront = TRUE)) %>%
      addLegend("bottomright", pal = pal, values = kerentanan$persentase_miskin_maret,
                title = "% penduduk<br>miskin", labFormat = labelFormat(suffix = "%"), opacity = 0.9) %>%
      garis_terpilih(peta_batas)
  })
  
  output$s2_ranking <- renderPlotly({
    d <- data_thm() %>% arrange(persentase_miskin_maret) %>%
      mutate(wilayah_std = factor(wilayah_std, levels = wilayah_std),
             warna = ifelse(!semua() & wilayah_std == input$wilayah, "#C8312F", "#257DE0"))
    prov <- miskin_prov %>% filter(tahun == th_miskin()) %>% pull(persentase_miskin_maret)
    med <- median(d$persentase_miskin_maret)
    plot_ly(d, x = ~persentase_miskin_maret, y = ~wilayah_std, type = "bar", orientation = "h",
            marker = list(color = ~warna),
            text = ~paste0("<b>", wilayah_std, "</b>",
                           "<br>", persen(persentase_miskin_maret), " penduduk miskin",
                           "<br>", angka(jumlah_miskin_maret_ribu, 2), " ribu jiwa",
                           "<br>Garis kemiskinan: Rp", angka(garis_kemiskinan_maret), "/kapita/bulan",
                           "<br>Kepadatan: ", angka(kepadatan_terstandar_jiwa_km2), " jiwa/km²"),
            textposition = "none",
            hovertemplate = "%{text}<extra></extra>") %>%
      gaya(xjudul = "% penduduk miskin", legend = FALSE) %>%
      layout(bargap = 0.35,
             shapes = list(
               list(type = "line", x0 = prov, x1 = prov, y0 = -0.5, y1 = 16.5, line = list(dash = "dash", color = "#16384D", width = 1.5), layer = "above"),
               list(type = "line", x0 = med, x1 = med, y0 = -0.5, y1 = 16.5, line = list(dash = "dot", color = "#888", width = 1.5), layer = "above")
             ),
             annotations = list(
               list(x = prov, y = 16.9, text = paste0("Provinsi ", angka(prov, 2), "%"), showarrow = FALSE,
                    xanchor = "left", font = list(size = 10, color = "#16384D")),
               list(x = med, y = -1.1, text = paste0("Median ", angka(med, 2), "%"), showarrow = FALSE,
                    xanchor = "left", font = list(size = 10, color = "#666"))
             ),
             yaxis = list(title = "", automargin = TRUE)
      )
  })
  
  output$s2_tren_persen <- renderPlotly({
    d <- kerentanan
    prov <- miskin_prov
    p <- plot_ly()
    for (w in unique(d$wilayah_std)) {
      dw <- d %>% filter(wilayah_std == w)
      p <- p %>% add_lines(data = dw, x = ~tahun, y = ~persentase_miskin_maret, name = w,
                           line = list(color = "#D5DADF", width = 1), showlegend = FALSE,
                           customdata = ~jumlah_miskin_maret_ribu,
                           hovertemplate = paste0(w, "<br>%{x}: %{y:.2f}% (%{customdata:,.2f} ribu jiwa)<extra></extra>"))
    }
    p <- p %>% add_trace(data = prov, x = ~tahun, y = ~persentase_miskin_maret, name = "Sumatera Selatan",
                         type = "scatter", mode = "lines+markers",
                         line = list(color = "#16384D", width = 3), marker = list(size = 8, color = "#16384D"),
                         customdata = ~jumlah_miskin_maret_ribu,
                         hovertemplate = "Sumatera Selatan<br>%{x}: %{y:.2f}% (%{customdata:,.2f} ribu jiwa)<extra></extra>")
    if (!semua()) {
      dw <- d %>% filter(wilayah_std == input$wilayah)
      p <- p %>% add_trace(data = dw, x = ~tahun, y = ~persentase_miskin_maret, name = input$wilayah,
                           type = "scatter", mode = "lines+markers",
                           line = list(color = "#257DE0", width = 3), marker = list(size = 8, color = "#257DE0"),
                           customdata = ~jumlah_miskin_maret_ribu,
                           hovertemplate = paste0(input$wilayah, "<br>%{x}: %{y:.2f}% (%{customdata:,.2f} ribu jiwa)<extra></extra>"))
    }
    p %>% gaya(yjudul = "% penduduk miskin") %>% layout(xaxis = list(dtick = 1))
  })
  
  # ==========================================================
  # SECTION 03-A
  # ==========================================================
  bulanan_modis <- reactive({
    d <- hs_bulanan %>% filter(satelit == "NASA-MODIS")
    if (!semua()) d <- d %>% filter(wilayah_std == input$wilayah)
    d
  })
  
  s3_ringkas <- reactive({
    d <- data_th()
    if (!semua()) d <- d %>% filter(wilayah_std == input$wilayah)
    luas_wil <- sum(d$luas_wilayah_km2)
    list(persen_luas = sum(d$luas_kebakaran_ha) / (luas_wil * 100) * 100,
         hs = sum(d$jumlah_deteksi_total), high = sum(d$jumlah_hotspot_high))
  })
  
  output$s3_persen_luas_nilai <- renderText(persen(s3_ringkas()$persen_luas, 3))
  output$s3_high_nilai <- renderText(angka(s3_ringkas()$high))
  output$s3_puncak_nilai <- renderText({
    d <- bulanan_modis() %>% filter(tahun == th())
    m <- musim_hotspot(d)
    if (is.null(m)) "–" else m$puncak
  })
  output$s3_peta <- renderLeaflet({
    m <- peta_dasar()
    if (!is.null(peta_batas)) {
      d <- peta_batas %>% left_join(data_th() %>% select(kode_wilayah, luas_kebakaran_ha, persentase_luas_kebakaran,
                                                         jumlah_deteksi_total), by = "kode_wilayah")
      pal <- colorNumeric(c("#FFF1E6", "#F8C29C", "#F47230", "#C2410C", "#7C2D12"),
                          domain = d$persentase_luas_kebakaran)
      m <- m %>%
        addPolygons(data = d, layerId = ~wilayah_std, fillColor = ~pal(persentase_luas_kebakaran), fillOpacity = 0.8,
                    color = "#fff", weight = 1.2,
                    label = sprintf("<b>%s</b><br>Luas kebakaran: %s ha<br>%% luas wilayah: %s<br>Hotspot: %s",
                                    d$wilayah_std, angka(d$luas_kebakaran_ha), persen(d$persentase_luas_kebakaran, 3),
                                    angka(d$jumlah_deteksi_total)) %>% lapply(HTML),
                    highlightOptions = highlightOptions(weight = 3, color = "#111", bringToFront = FALSE)) %>%
        addLegend("bottomright", pal = pal, values = d$persentase_luas_kebakaran,
                  title = "% luas<br>terbakar", labFormat = labelFormat(suffix = "%", digits = 3), opacity = 0.9) %>%
        garis_terpilih(peta_batas)
    } else {
      m <- m %>% addControl(HTML("Batas wilayah belum tersedia: hanya titik hotspot yang ditampilkan."), position = "topright")
    }
    titik <- hs_titik %>% filter(tahun == th(), confidence %in% input$s3_conf)
    if (!semua()) titik <- titik %>% filter(wilayah_std == input$wilayah)
    if (nrow(titik) > 0) {
      warna_conf <- colorFactor(c("#7C2D12", "#E0662A", "#F6B48F"), levels = c("High", "Medium", "Low"))
      m <- m %>%
        addCircleMarkers(data = titik, lng = ~longitude, lat = ~latitude, radius = 3, stroke = TRUE, weight = 0.6,
                         color = "#fff", fillColor = ~warna_conf(confidence), fillOpacity = 0.9,
                         label = ~paste0(tanggal, " · ", confidence, " · ", desa, ", ", kecamatan)) %>%
        addLegend("bottomleft", pal = warna_conf, values = factor(titik$confidence, levels = c("High", "Medium", "Low")),
                  title = paste0("Hotspot", th(), "<br>(", angka(nrow(titik)), " titik)"), opacity = 1)
    }
    m
  })
  
  output$s3_ranking <- renderPlotly({
    kol <- if (input$s3_satuan == "ha") "luas_kebakaran_ha" else "persentase_luas_kebakaran"
    d <- data_th() %>% mutate(nilai = .data[[kol]]) %>% arrange(nilai) %>%
      mutate(wilayah_std = factor(wilayah_std, levels = wilayah_std),
             warna = ifelse(!semua() & wilayah_std == input$wilayah, "#16384D", "#E0662A"))
    fmt <- if (kol == "luas_kebakaran_ha") "%{x:,.0f} ha" else "%{x:.3f}% luas wilayah"
    plot_ly(d, x = ~nilai, y = ~wilayah_std, type = "bar", orientation = "h", marker = list(color = ~warna),
            hovertemplate = paste0("<b>%{y}</b><br>", fmt, "<extra></extra>")) %>%
      gaya(xjudul = if (kol == "luas_kebakaran_ha") "Luas kebakaran (ha)" else "% luas wilayah terbakar", legend = FALSE) %>%
      layout(bargap = 0.35, yaxis = list(title = "", automargin = TRUE))
  })
  
  # ==========================================================
  # SECTION 03-B
  # ==========================================================
  output$s3b_kuadran <- renderPlotly({
    d <- klas_th()
    mx <- unique(d$median_miskin); my <- unique(d$median_kebakaran)
    prov <- unique(d$persen_miskin_prov)
    p <- plot_ly()
    for (k in level_kerentanan) {
      dk <- d %>% filter(kategori_kerentanan == k)
      if (nrow(dk) == 0) next
      p <- p %>% add_trace(
        data = dk, x = ~persentase_miskin_maret, y = ~persentase_luas_kebakaran, type = "scatter",
        mode = if (k == level_kerentanan[1]) "markers+text" else "markers",
        name = paste0(k, " (", nrow(dk), ")"), text = ~wilayah_std, textposition = "top center",
        textfont = if (k == level_kerentanan[1]) list(size = 10, color = "#333") else NULL,
        marker = list(color = warna_kerentanan[[k]], size = ifelse(!semua() & dk$wilayah_std == input$wilayah, 18, 12),
                      line = list(color = ifelse(!semua() & dk$wilayah_std == input$wilayah, "#111", "#fff"), width = 2)),
        customdata = ~luas_kebakaran_ha,
        hovertemplate = "<b>%{text}</b><br>Miskin: %{x:.2f}%<br>Luas terbakar: %{y:.3f}% (%{customdata:,.0f} ha)<extra></extra>"
      )
    }
    p %>% gaya(xjudul = paste0("% penduduk miskin (Maret ", th_miskin(), ")"),
               yjudul = "% luas wilayah terbakar") %>%
      layout(
        shapes = list(
          list(type = "line", x0 = mx, x1 = mx, yref = "paper", y0 = 0, y1 = 1, line = list(color = "#555", dash = "dot")),
          list(type = "line", y0 = my, y1 = my, xref = "paper", x0 = 0, x1 = 1, line = list(color = "#555", dash = "dot")),
          list(type = "line", x0 = prov, x1 = prov, yref = "paper", y0 = 0, y1 = 1, line = list(color = "#16384D", dash = "dash", width = 1))
        ),
        annotations = list(
          list(x = mx, y = 1.02, yref = "paper", text = paste0("Median ", angka(mx, 2), "%"), showarrow = FALSE,
               xanchor = "right", font = list(size = 10, color = "#555")),
          list(x = prov, y = 1.02, yref = "paper", text = paste0("Provinsi ", angka(prov, 2), "%"), showarrow = FALSE,
               xanchor = "left", font = list(size = 10, color = "#16384D")),
          list(x = 1, xref = "paper", y = my, text = paste0("Median ", angka(my, 3), "%"), showarrow = FALSE,
               xanchor = "right", yanchor = "bottom", font = list(size = 10, color = "#555"))
        )
      )
  })
  
  output$s3b_peta <- renderLeaflet({
    if (is.null(peta_batas)) return(peta_kosong())
    d <- peta_batas %>% left_join(klas_th() %>% select(kode_wilayah, kategori_kerentanan, persentase_miskin_maret,
                                                       persentase_luas_kebakaran), by = "kode_wilayah")
    pal <- colorFactor(unname(warna_kerentanan), levels = level_kerentanan)
    peta_dasar() %>%
      addPolygons(data = d, layerId = ~wilayah_std, fillColor = ~pal(kategori_kerentanan), fillOpacity = 0.85,
                  color = "#fff", weight = 1.5,
                  label = sprintf("<b>%s</b><br>%s<br>Miskin: %s · Luas terbakar: %s", d$wilayah_std,
                                  as.character(d$kategori_kerentanan), persen(d$persentase_miskin_maret),
                                  persen(d$persentase_luas_kebakaran, 3)) %>% lapply(HTML),
                  highlightOptions = highlightOptions(weight = 3, color = "#111", bringToFront = TRUE)) %>%
      addLegend("bottomright", colors = unname(warna_kerentanan),
                labels = paste0(level_kerentanan, " (", sapply(level_kerentanan, function(k) sum(d$kategori_kerentanan == k)), ")"),
                title = paste0("Kategori ", th_miskin()), opacity = 0.9) %>%
      garis_terpilih(peta_batas)
  })
  
  output$s3b_konsistensi <- renderPlotly({
    urut <- konsistensi %>%
      left_join(klas_th() %>% select(kode_wilayah, kategori_kerentanan), by = "kode_wilayah") %>%
      arrange(tahun_ganda, desc(as.integer(kategori_kerentanan))) %>% pull(wilayah_std)
    d <- kerentanan %>% select(wilayah_std, tahun, kategori_kerentanan) %>%
      mutate(z = as.integer(kategori_kerentanan))
    z <- d %>% select(-kategori_kerentanan) %>% pivot_wider(names_from = tahun, values_from = z) %>%
      mutate(wilayah_std = factor(wilayah_std, levels = urut)) %>% arrange(wilayah_std)
    teks <- d %>% mutate(kategori_kerentanan = as.character(kategori_kerentanan)) %>% select(-z) %>%
      pivot_wider(names_from = tahun, values_from = kategori_kerentanan) %>%
      mutate(wilayah_std = factor(wilayah_std, levels = urut)) %>% arrange(wilayah_std)
    n_g <- konsistensi$tahun_ganda[match(as.character(z$wilayah_std), konsistensi$wilayah_std)]
    w <- unname(warna_kerentanan)
    skala <- list(c(0, w[1]), c(0.25, w[1]), c(0.25, w[2]), c(0.5, w[2]), c(0.5, w[3]), c(0.75, w[3]), c(0.75, w[4]), c(1, w[4]))
    plot_ly(x = colnames(z)[-1], y = paste0(z$wilayah_std, "  (", n_g, "×)"), z = as.matrix(z[, -1]),
            text = as.matrix(teks[, -1]), type = "heatmap", zmin = 0.5, zmax = 4.5, colorscale = skala,
            showscale = FALSE, xgap = 3, ygap = 3,
            hovertemplate = "<b>%{y}</b><br>%{x}: %{text}<extra></extra>") %>%
      gaya(legend = FALSE) %>%
      layout(xaxis = list(type = "category", side = "top"), yaxis = list(automargin = TRUE),
             annotations = list(list(x = 0, y = -0.06, xref = "paper", yref = "paper", xanchor = "left", showarrow = FALSE,
                                     text = "(n×) = berapa tahun berstatus Rentan Ganda", font = list(size = 10, color = "#666"))))
  })
  
  output$s3b_catatan <- renderUI({
    d <- klas_th()
    ambang <- d %>% filter(catatan_ambang)
    batas <- d %>% filter(persentase_miskin_maret == median_miskin | persentase_luas_kebakaran == median_kebakaran)
    stabil <- konsistensi %>% filter(tahun_ganda >= ambang_konsisten) %>% arrange(desc(tahun_ganda))
    tagList(
      div(class = "legenda-kat", lapply(level_kerentanan, function(k) span(tags$i(style = paste0("background:", warna_kerentanan[[k]])), k))),
      hr(),
      p(strong("Ambang tahun ", th_miskin(), ": "), "kemiskinan ≥ ", persen(unique(d$median_miskin)),
        "; luas terbakar ≥ ", persen(unique(d$median_kebakaran), 3), " dari luas wilayah."),
      if (nrow(ambang) > 0) p(bs_icon("exclamation-circle"), strong(" Perlu dibaca hati-hati: "),
                              paste(ambang$wilayah_std, collapse = ", "),
                              " berlabel kemiskinan tinggi (≥ median) tetapi masih di bawah angka provinsi (",
                              persen(unique(d$persen_miskin_prov)), ")."),
      if (nrow(batas) > 0) p(bs_icon("dash-circle"), strong(" Tepat di ambang median: "),
                             paste(batas$wilayah_std, collapse = ", "), ". Perubahan kecil dapat memindahkan kategorinya."),
      p(bs_icon("check2-circle"), strong(paste0(" Konsisten Rentan Ganda (≥", ambang_konsisten, " dari ", n_tahun_klas, " tahun): ")),
        if (nrow(stabil) > 0) paste0(stabil$wilayah_std, " (", stabil$tahun_ganda, "×)", collapse = ", ") else "tidak ada")
    )
  })
  
  # ==========================================================
  # SECTION 03-C
  # ==========================================================
  
  prioritas <- reactive({
    klas_th() %>%
      left_join(konsistensi %>% select(kode_wilayah, tahun_ganda), by = "kode_wilayah") %>%
      mutate(
        tingkat = case_when(
          kategori_kerentanan == level_kerentanan[1] & tahun_ganda >= ambang_konsisten ~ "Prioritas 1",
          kategori_kerentanan == level_kerentanan[1] ~ "Prioritas 2",
          tahun_ganda >= ambang_konsisten ~ "Perlu dipantau",
          TRUE ~ NA_character_
        )
      ) %>%
      filter(!is.na(tingkat)) %>%
      mutate(tingkat = factor(tingkat, levels = c("Prioritas 1", "Prioritas 2", "Perlu dipantau"))) %>%
      arrange(tingkat, desc(tahun_ganda), desc(persentase_miskin_maret))
  })
  
  observe({
    p <- prioritas()
    if (semua() && nrow(p) > 0 && is.null(isolate(input$s3c_klik_awal))) {
      updateSelectInput(session, "s3c_wilayah", selected = p$wilayah_std[1])
    }
  })
  
  output$s3c_dasar <- renderUI(div(
    class = "small",
    p(strong("Dasar penentuan:")),
    tags$ul(
      tags$li(strong("Prioritas 1: "), "Rentan Ganda pada ", th_miskin(), " dan konsisten ≥", ambang_konsisten,
              " dari ", n_tahun_klas, " tahun (", min(tahun_miskin), "–", tahun_miskin_akhir, ")."),
      tags$li(strong("Prioritas 2: "), "Rentan Ganda pada ", th_miskin(), ", belum konsisten."),
      tags$li(strong("Perlu dipantau: "), "bukan Rentan Ganda pada ", th_miskin(), " tetapi sering (≥", ambang_konsisten, " tahun) berstatus Rentan Ganda.")
    ),
  ))
  
  output$s3c_tabel <- renderDT(server = FALSE, {
    d <- prioritas() %>%
      transmute(Tingkat = as.character(tingkat), `Kabupaten/Kota` = wilayah_std,
                `% miskin` = persentase_miskin_maret, `% luas terbakar` = persentase_luas_kebakaran,
                `Hotspot per 1.000 km2` = hotspot_per_1000_km2,
                `Tahun Rentan Ganda` = paste0(tahun_ganda, "/", n_tahun_klas))
    datatable(d, rownames = FALSE, selection = "single", options = list(dom = "t", pageLength = 17, scrollX = TRUE)) %>%
      formatRound(3, 2, mark = ".", dec.mark = ",") %>%
      formatRound(4, 3, mark = ".", dec.mark = ",") %>%
      formatRound(5, 1, mark = ".", dec.mark = ",") %>%
      formatStyle(1, fontWeight = "700",
                  color = styleEqual(c("Prioritas 1", "Prioritas 2", "Perlu dipantau"), c("#A52825", "#C2410C", "#5F6B76")))
  })
  
  observeEvent(input$s3c_tabel_rows_selected, {
    p <- prioritas()
    i <- input$s3c_tabel_rows_selected
    if (length(i)) updateSelectInput(session, "s3c_wilayah", selected = p$wilayah_std[i])
  })
  
  sparkline <- function(d, y, warna, fmt) {
    plot_ly(d, x = ~tahun, y = d[[y]], type = "scatter", mode = "lines+markers",
            line = list(color = warna, width = 2), marker = list(color = warna, size = 6),
            hovertemplate = paste0("%{x}: ", fmt, "<extra></extra>"), height = 120) %>%
      gaya(legend = FALSE) %>%
      layout(margin = list(l = 30, r = 5, t = 5, b = 20), xaxis = list(dtick = 1, tickfont = list(size = 9)),
             yaxis = list(tickfont = list(size = 9)))
  }
  
  output$s3c_profil <- renderUI({
    req(input$s3c_wilayah)
    w <- input$s3c_wilayah
    k <- klas_th() %>% filter(wilayah_std == w)
    d_th <- data_thm()
    rk <- function(kol) rank(-d_th[[kol]], ties.method = "min")[d_th$wilayah_std == w]
    kons <- konsistensi %>% filter(wilayah_std == w)
    musim <- musim_hotspot(hs_bulanan %>% filter(satelit == "NASA-MODIS", wilayah_std == w))
    pr <- prioritas() %>% filter(wilayah_std == w)
    kat <- as.character(k$kategori_kerentanan)
    blok <- function(label, nilai, rank_teks) div(class = "col-6 col-md-3 mb-2",
                                                  div(class = "profil-label", label), div(class = "profil-angka", nilai),
                                                  div(class = "profil-rank", rank_teks))
    tagList(
      div(class = "d-flex flex-wrap gap-2 align-items-center mb-2",
          span(class = "chip", style = paste0("background:", warna_kerentanan[[kat]], ";",
                                              if (kat == level_kerentanan[3]) "color:#0B0B0B;" else if (kat == level_kerentanan[4]) "color:#1D2731;" else ""), kat),
          if (nrow(pr)) span(class = "chip", style = "background:#16384D", as.character(pr$tingkat)),
          span(class = "small text-muted", paste0("Rentan Ganda ", kons$tahun_ganda, " dari ", n_tahun_klas, " tahun"))),
      div(class = "row",
          blok("Penduduk miskin", persen(k$persentase_miskin_maret), paste0("Peringkat ", rk("persentase_miskin_maret"), "/17 · ", th_miskin())),
          blok("Luas terbakar", paste(angka(k$luas_kebakaran_ha), "ha"), paste0(persen(k$persentase_luas_kebakaran, 3), " · peringkat ", rk("luas_kebakaran_ha"), "/17")),
          blok("Hotspot MODIS", angka(k$jumlah_deteksi_total), paste0(angka(k$hotspot_per_1000_km2, 1), " /1.000 km² · peringkat ", rk("hotspot_per_1000_km2"), "/17")),
          blok("Penduduk", angka(k$jumlah_penduduk_jiwa), paste0(angka(k$kepadatan_terstandar_jiwa_km2, 0), " jiwa/km²"))),
      layout_columns(
        col_widths = c(4, 4, 4),
        div(div(class = "profil-label", "% miskin"), renderPlotly(sparkline(kerentanan %>% filter(wilayah_std == w), "persentase_miskin_maret", "#257DE0", "%{y:.2f}%"))),
        div(div(class = "profil-label", "Luas kebakaran (ha)"), renderPlotly(sparkline(master %>% filter(wilayah_std == w), "luas_kebakaran_ha", "#E0662A", "%{y:,.0f} ha"))),
        div(div(class = "profil-label", "Hotspot MODIS"), renderPlotly(sparkline(master %>% filter(wilayah_std == w), "jumlah_deteksi_total", "#7C2D12", "%{y:,} titik")))
      )
    )
  })
  
}

# ------------------------------------------------------------
# 10. MENJALANKAN DASHBOARD
# ------------------------------------------------------------
shinyApp(ui = ui, server = server)
