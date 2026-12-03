# =============================================================================
# Jabar Development Atlas — 01_clean.R
# Membaca semua tabel mentah BPS (data/raw) -> panel rapi + validasi
#
# Output (data/processed/):
#   panel_long.rds     : semua indikator, format long (kode, nama, tahun, var, value, basis)
#   panel_wide.rds     : panel utama 27 kab/kota x tahun (basis SP2020 untuk IPM)
#   ipm_bridge.rds     : IPM & komponen SP2010 vs SP2020 pada tahun overlap
#   ntp_monthly.rds    : tsibble bulanan NTP 8 seri (2018=100)
#   ntp_tp_detail.rds  : tsibble bulanan It/Ib subsektor Tanaman Pangan
#   jabar_adm2.rds     : peta 27 kab/kota (sf, sudah disederhanakan)
# Output (output/tables/):
#   validation_report.csv
#
# Jalankan dari root project (folder jabar-development-atlas / file .Rproj).
# =============================================================================

suppressPackageStartupMessages({
  library(readxl)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(stringr)
  library(tibble)
  library(sf)
  library(tsibble)
})

stopifnot("Jalankan dari root project (folder data/raw tidak ditemukan)" = dir.exists("data/raw"))

RAW <- "data/raw"
OUT <- "data/processed"
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
dir.create("output/tables", showWarnings = FALSE, recursive = TRUE)

# -----------------------------------------------------------------------------
# 0. Referensi wilayah (kode BPS) & helper
# -----------------------------------------------------------------------------
wilayah <- tribble(
  ~kode,  ~nama,
  "3201", "Bogor",          "3202", "Sukabumi",        "3203", "Cianjur",
  "3204", "Bandung",        "3205", "Garut",           "3206", "Tasikmalaya",
  "3207", "Ciamis",         "3208", "Kuningan",        "3209", "Cirebon",
  "3210", "Majalengka",     "3211", "Sumedang",        "3212", "Indramayu",
  "3213", "Subang",         "3214", "Purwakarta",      "3215", "Karawang",
  "3216", "Bekasi",         "3217", "Bandung Barat",   "3218", "Pangandaran",
  "3271", "Kota Bogor",     "3272", "Kota Sukabumi",   "3273", "Kota Bandung",
  "3274", "Kota Cirebon",   "3275", "Kota Bekasi",     "3276", "Kota Depok",
  "3277", "Kota Cimahi",    "3278", "Kota Tasikmalaya","3279", "Kota Banjar"
) |>
  mutate(jenis = if_else(str_starts(nama, "Kota "), "Kota", "Kabupaten"))

PROV <- tibble(kode = "3200", nama = "Jawa Barat", jenis = "Provinsi")
wilayah_all <- bind_rows(wilayah, PROV)

# "7,44" / "12.5*" / "..." / "-" / "NA" -> numeric
to_num <- function(x) {
  x <- str_trim(str_replace_all(as.character(x), " ", " "))
  x <- str_remove_all(x, "[*\\s]")
  x[x %in% c("", "-", "...", "…", "NA", "na", "NaN")] <- NA
  x <- str_replace(x, ",", ".")
  suppressWarnings(as.numeric(x))
}

# "Kabupaten Bogor" / "Bogor" -> "Bogor"; "Provinsi Jawa Barat" -> "Jawa Barat"
norm_nama <- function(x) {
  x <- str_squish(str_replace_all(as.character(x), " ", " "))
  x <- str_remove(x, "^(Kabupaten|Kab\\.)\\s*")
  # hanya baris provinsi yang persis; header seperti "Wilayah Jawa Barat" TIDAK ikut
  x <- if_else(x %in% c("Provinsi Jawa Barat", "Jawa Barat"), "Jawa Barat", x)
  x
}

read_raw <- function(path) {
  d <- suppressMessages(read_excel(path, col_names = FALSE, col_types = "text",
                                   .name_repair = "minimal"))
  names(d) <- paste0("V", seq_along(d))
  d
}

year_from_file <- function(path) as.integer(str_match(basename(path), ",\\s*(\\d{4})")[, 2])

list_x <- function(folder, pattern = ".") {
  f <- list.files(file.path(RAW, folder), pattern = "\\.xlsx$", full.names = TRUE)
  f[str_detect(basename(f), pattern)]
}

# Hanya baris wilayah (27 + provinsi) yang dipertahankan -> baris catatan/metadata otomatis terbuang
keep_regions <- function(df) {
  df |>
    mutate(nama = norm_nama(nama)) |>
    filter(nama %in% wilayah_all$nama) |>
    left_join(wilayah_all, by = "nama")
}

# -----------------------------------------------------------------------------
# 1. Pembaca per format tabel
# -----------------------------------------------------------------------------

# (a) Tabel 2 kolom: [label] / [judul] / [tahun] / Provinsi / 27 wilayah
read_2col <- function(path, var, basis = NA_character_) {
  d  <- read_raw(path)
  yr <- as.integer(str_extract(d$V2[3], "\\d{4}"))
  if (is.na(yr)) yr <- year_from_file(path)
  d |>
    transmute(nama = V1, value = to_num(V2)) |>
    keep_regions() |>
    mutate(tahun = yr, var = var, basis = basis, file = basename(path))
}

# (b) Komponen IPM: header berisi 4 komponen, baris setelahnya = tahun
read_komponen <- function(path, basis) {
  d   <- read_raw(path)
  hr  <- which(apply(d, 1, function(r) any(r %in% "Harapan Lama Sekolah")))[1]
  hdr <- unlist(d[hr, ])
  yr  <- as.integer(str_extract(unlist(d[hr + 1, ]), "\\d{4}"))
  # cocokkan awalan header (mis. "Pengeluaran Per Kapita (Ribu Rupiah/Orang/Tahun)")
  key <- c("^Umur Harapan Hidup" = "uhh", "^Harapan Lama Sekolah" = "hls",
           "^Rata-Rata Lama Sekolah" = "rls", "^Pengeluaran Per Kapita" = "pengeluaran")
  map_dfr(names(key), function(pat) {
    j <- which(str_detect(hdr, regex(pat, ignore_case = TRUE)))
    if (length(j) != 1) stop("Komponen '", key[[pat]], "' tidak ditemukan di ", basename(path))
    tibble(nama = d$V1, value = to_num(d[[j]])) |>
      keep_regions() |>
      mutate(tahun = yr[j], var = key[[pat]], basis = basis, file = basename(path))
  })
}

# (c) Tabel lebar dengan header baris 1 (TPT+TPAK, Penduduk)
read_wide <- function(path, key) {
  d   <- read_raw(path)
  hdr <- unlist(d[1, ])
  yr  <- year_from_file(path)
  map_dfr(names(key), function(pat) {
    j <- which(str_detect(hdr, regex(pat, ignore_case = TRUE)))
    if (length(j) != 1) stop("Kolom '", pat, "' tidak unik/tidak ada di ", basename(path))
    tibble(nama = d$V1[-1], value = to_num(d[[j]][-1])) |>
      keep_regions() |>
      mutate(tahun = yr, var = key[[pat]], file = basename(path))
  })
}

# (d) Tabel bulanan NTP: baris header berisi "Januari"
BULAN <- c("Januari","Februari","Maret","April","Mei","Juni","Juli",
           "Agustus","September","Oktober","November","Desember")

read_monthly <- function(path, key) {
  d   <- read_raw(path)
  hr  <- which(d$V2 %in% "Januari")[1]
  yr  <- as.integer(str_extract(d$V2[hr - 1], "\\d{4}"))
  if (is.na(yr)) yr <- year_from_file(path)
  hdr <- unlist(d[hr, ])
  body <- d[(hr + 1):nrow(d), ]
  body$label <- str_squish(body$V1)
  body <- body |> filter(label %in% names(key))
  map_dfr(seq_along(BULAN), function(m) {
    j <- which(hdr == BULAN[m])
    tibble(series = unname(key[body$label]), bulan = m, value = to_num(body[[j]]))
  }) |>
    mutate(tahun = yr, file = basename(path))
}

# -----------------------------------------------------------------------------
# 2. Baca semua sumber
# -----------------------------------------------------------------------------
message("Membaca tabel ...")

ipm_files  <- list_x("ipm", "^Indeks Pembangunan Manusia")
komp_files <- list_x("ipm", "Komponen IPM")
basis_of   <- function(f) if_else(str_detect(basename(f), "SP2020"), "SP2020", "SP2010")

ipm  <- map_dfr(ipm_files,  ~ read_2col(.x, "ipm", basis_of(.x)))
komp <- map_dfr(komp_files, ~ read_komponen(.x, basis_of(.x)))

p0   <- map_dfr(list_x("kemiskinan"), ~ read_2col(.x, "p0"))
pdrb <- map_dfr(list_x("pdrb"),       ~ read_2col(.x, "pdrb_kapita"))   # ribu Rp, ADHK 2010
gini <- map_dfr(list_x("gini ratio"), ~ read_2col(.x, "gini"))

# TPT: dua sumber
tpt_a <- map_dfr(list_x("tpt", "^Tingkat Pengangguran Terbuka Kabupaten"),
                 ~ read_2col(.x, "tpt"))
tpak_files <- list_x("tpt", "TPAK")
dup <- tpak_files[str_detect(basename(tpak_files), "\\(1\\)")]
if (length(dup)) message("  [abaikan] duplikat salah label: ", paste(basename(dup), collapse = "; "))
tpak_files <- setdiff(tpak_files, dup)
tpt_b <- map_dfr(tpak_files, ~ read_wide(.x, c(
  "Pengangguran.*Agu"  = "tpt_agustus",
  "Pengangguran.*Feb"  = "tpt_februari",
  "Partisipasi.*Agu"   = "tpak",
  "Partisipasi.*Feb"   = "tpak_februari"
)))

pend <- map_dfr(list_x("penduduk"), ~ read_wide(.x, c(
  "Jumlah Penduduk"  = "penduduk_ribu",
  "Laju Pertumbuhan" = "lpp",
  "Persentase"       = "persen_penduduk",
  "Kepadatan"        = "kepadatan",
  "Rasio Jenis"      = "rasio_jk"
))) |>
  # proyeksi 2018-2019 masih berbasis SP2010; 2020+ berbasis SP2020
  mutate(basis = if_else(tahun < 2020, "SP2010", "SP2020"))

# NTP 8 seri (2018=100)
ntp_key <- c(
  "1. Tanaman Pangan"              = "tanaman_pangan",
  "2. Holtikultura"                = "hortikultura",
  "2. Hortikultura"                = "hortikultura",
  "3. Tanaman Perkebunan Rakyat"   = "perkebunan_rakyat",
  "4. Peternakan"                  = "peternakan",
  "5. Perikanan"                   = "perikanan",
  "5.a. Perikanan Tangkap"         = "perikanan_tangkap",
  "5.b. Perikanan Budidaya"        = "perikanan_budidaya",
  "6. Gabungan"                    = "gabungan"
)
ntp_raw <- map_dfr(list_x("ntp", "^Nilai Tukar Petani \\(NTP\\)"), ~ read_monthly(.x, ntp_key)) |>
  # Perikanan Tangkap & Budidaya baru dirilis terpisah sejak Jun 2020; sebelumnya ditulis 0
  mutate(value = if_else(value == 0, NA_real_, value))

tp_key <- c(
  "1. Indeks Harga yang Diterima"           = "it",
  "1.1 Padi"                                = "it_padi",
  "1.2 Palawija"                            = "it_palawija",
  "2. Indeks Harga yang Dibayar"            = "ib",
  "2.1 Konsumsi Rumah Tangga"               = "ib_konsumsi",
  "2.2 Biaya Produksi dan Penambahan Modal" = "ib_bppbm",
  "2.2.1 Bibit"                             = "ib_bibit",
  "2.2.2 Pupuk, Obat-obatan, dan Pakan"     = "ib_pupuk",
  "2.2.6 Upah Buruh"                        = "ib_upah",
  "3. Nilai Tukar Petani"                   = "ntp",
  "4. Nilai Tukar Usaha Pertanian"          = "ntup"
)
tp_raw <- map_dfr(list_x("ntp", "^Indeks Harga yang Diterima"), ~ read_monthly(.x, tp_key))

# -----------------------------------------------------------------------------
# 3. Susun panel
# -----------------------------------------------------------------------------
tpt_final <- bind_rows(
  tpt_a,
  # 2017 hanya ada di tabel TPT+TPAK (Agustus)
  tpt_b |> filter(var == "tpt_agustus", !tahun %in% tpt_a$tahun) |> mutate(var = "tpt")
)

panel_long <- bind_rows(
  ipm, komp, p0, pdrb, gini, tpt_final,
  tpt_b |> filter(var == "tpak"),
  pend
) |>
  select(kode, nama, jenis, tahun, var, value, basis, file) |>
  arrange(var, basis, tahun, kode)

# Pengaman: satu nilai per kode x tahun x var x basis
dups <- panel_long |> count(kode, tahun, var, basis) |> filter(n > 1)
if (nrow(dups)) {
  print(panel_long |> semi_join(dups, by = c("kode", "tahun", "var", "basis")), n = 30)
  stop("Ada ", nrow(dups), " duplikat kode-tahun-var-basis (lihat tabel di atas).")
}

# Panel utama: IPM & komponen pakai SP2020 (2020+). Tahun < 2020 hanya ada SP2010 -> tidak dicampur.
panel_wide <- panel_long |>
  filter(is.na(basis) | basis == "SP2020" | (var %in% c("penduduk_ribu","lpp","persen_penduduk",
                                                         "kepadatan","rasio_jk"))) |>
  select(kode, nama, jenis, tahun, var, value) |>
  pivot_wider(names_from = var, values_from = value) |>
  arrange(tahun, kode)

ipm_bridge <- bind_rows(ipm, komp) |>
  filter(tahun %in% intersect(tahun[basis == "SP2010"], tahun[basis == "SP2020"])) |>
  select(kode, nama, tahun, var, basis, value) |>
  pivot_wider(names_from = basis, values_from = value) |>
  mutate(selisih = SP2020 - SP2010)

ntp_monthly <- ntp_raw |>
  filter(!is.na(value)) |>
  mutate(bulan = yearmonth(sprintf("%d-%02d", tahun, bulan))) |>
  select(bulan, series, value) |>
  as_tsibble(key = series, index = bulan)

tp_detail <- tp_raw |>
  filter(!is.na(value)) |>
  mutate(bulan = yearmonth(sprintf("%d-%02d", tahun, bulan))) |>
  select(bulan, series, value) |>
  as_tsibble(key = series, index = bulan)

# -----------------------------------------------------------------------------
# 4. Validasi
# -----------------------------------------------------------------------------
message("Validasi ...")
checks <- list()
add_check <- function(name, ok, detail = "") {
  checks[[length(checks) + 1]] <<- tibble(cek = name, lulus = ok, detail = detail)
  cat(sprintf("  [%s] %s %s\n", if (isTRUE(ok)) "OK  " else "CEK!", name, detail))
}

# 4.1 Kelengkapan: tiap var x tahun x basis = 27 kab/kota, tanpa NA
cover <- panel_long |>
  filter(kode != "3200") |>
  group_by(var, basis, tahun) |>
  summarise(n = n_distinct(kode), n_na = sum(is.na(value)), .groups = "drop")
bad <- cover |> filter(n != 27 | n_na > 0)
add_check("27 kab/kota lengkap per var-tahun", nrow(bad) == 0,
          if (nrow(bad)) paste(sprintf("%s-%s(%s): n=%d na=%d", bad$var, bad$tahun, bad$basis,
                                       bad$n, bad$n_na), collapse = "; ") else "")
write.csv(cover, "output/tables/coverage.csv", row.names = FALSE)

# 4.2 Rentang nilai masuk akal
rng <- tribble(
  ~var,            ~lo,   ~hi,
  "ipm",           50,    90,
  "uhh",           60,    80,
  "hls",           10,    17,
  "rls",           5,     13,
  "pengeluaran",   6000,  25000,
  "p0",            0,     20,
  "gini",          0.2,   0.6,
  "tpt",           1,     15,
  "tpak",          50,    85,   # Pangandaran ~80 (wilayah agraris, wajar)
  "pdrb_kapita",   5000,  200000,
  "rasio_jk",      95,    110
)
out_rng <- panel_long |> inner_join(rng, by = "var") |> filter(value < lo | value > hi)
add_check("Nilai dalam rentang wajar", nrow(out_rng) == 0,
          if (nrow(out_rng)) paste(sprintf("%s %s %d = %s", out_rng$var, out_rng$nama,
                                           out_rng$tahun, out_rng$value), collapse = "; ") else "")

# 4.3 Hitung ulang IPM dari komponen (metode baru BPS)
ipm_re <- komp |>
  select(kode, tahun, basis, var, value) |>
  pivot_wider(names_from = var, values_from = value) |>
  mutate(
    i_kes  = (uhh - 20) / (85 - 20),
    i_pend = (hls / 18 + rls / 15) / 2,
    i_pgl  = (log(pengeluaran) - log(1007.436)) / (log(26572.352) - log(1007.436)),
    ipm_hitung = 100 * (i_kes * i_pend * i_pgl)^(1/3)
  ) |>
  inner_join(ipm |> select(kode, tahun, basis, ipm = value), by = c("kode", "tahun", "basis")) |>
  mutate(diff = ipm_hitung - ipm)
add_check("IPM hitung ulang = IPM rilis (|selisih| <= 0.01)",
          max(abs(ipm_re$diff), na.rm = TRUE) <= 0.01,
          sprintf("max|selisih| = %.4f (n=%d)", max(abs(ipm_re$diff), na.rm = TRUE), nrow(ipm_re)))

# 4.4 SP2010 vs SP2020: hanya UHH (dan IPM) yang boleh beda
br_sum <- ipm_bridge |>
  group_by(var) |>
  summarise(mean_selisih = mean(selisih, na.rm = TRUE),
            max_abs = max(abs(selisih), na.rm = TRUE), .groups = "drop")
print(br_sum)
same_other <- br_sum |> filter(var %in% c("hls", "rls", "pengeluaran"))
add_check("HLS/RLS/pengeluaran identik SP2010 vs SP2020",
          all(same_other$max_abs < 1e-9),
          paste(sprintf("%s max|d|=%.3f", same_other$var, same_other$max_abs), collapse = "; "))
write.csv(br_sum, "output/tables/ipm_bridge_summary.csv", row.names = FALSE)

# 4.5 Dua sumber TPT harus sama
tpt_cmp <- tpt_a |> select(kode, tahun, a = value) |>
  inner_join(tpt_b |> filter(var == "tpt_agustus") |> select(kode, tahun, b = value),
             by = c("kode", "tahun"))
add_check("TPT tabel kab/kota = TPT Agustus tabel TPT+TPAK",
          max(abs(tpt_cmp$a - tpt_cmp$b), na.rm = TRUE) <= 0.011,  # beda pembulatan 2 desimal
          sprintf("tahun: %s; max|d|=%.3f", paste(sort(unique(tpt_cmp$tahun)), collapse = ","),
                  max(abs(tpt_cmp$a - tpt_cmp$b), na.rm = TRUE)))

# 4.6 Jumlah penduduk 27 kab/kota = provinsi
pop_chk <- pend |> filter(var == "penduduk_ribu") |>
  group_by(tahun) |>
  summarise(sum_kab = sum(value[kode != "3200"]), prov = sum(value[kode == "3200"]),
            .groups = "drop") |>
  mutate(rel = abs(sum_kab - prov) / prov)
add_check("Sum penduduk kab/kota = provinsi (<0.5%)", all(pop_chk$rel < 0.005, na.rm = TRUE),
          sprintf("max rel diff = %.4f", max(pop_chk$rel, na.rm = TRUE)))

# 4.7 NTP = It/Ib x 100 (Tanaman Pangan) & cocok dengan tabel subsektor
tp_w <- tp_detail |> as_tibble() |> pivot_wider(names_from = series, values_from = value) |>
  mutate(ntp_hitung = it / ib * 100)
add_check("NTP Tanaman Pangan = It/Ib x 100", max(abs(tp_w$ntp_hitung - tp_w$ntp), na.rm = TRUE) < 0.05,
          sprintf("max|d|=%.3f", max(abs(tp_w$ntp_hitung - tp_w$ntp), na.rm = TRUE)))
tp_vs <- tp_w |> select(bulan, ntp) |>
  inner_join(ntp_monthly |> as_tibble() |> filter(series == "tanaman_pangan") |>
               select(bulan, sub = value), by = "bulan")
add_check("NTP Tanaman Pangan: tabel It/Ib = tabel subsektor",
          max(abs(tp_vs$ntp - tp_vs$sub), na.rm = TRUE) < 0.005,
          sprintf("n=%d, max|d|=%.3f", nrow(tp_vs), max(abs(tp_vs$ntp - tp_vs$sub), na.rm = TRUE)))

# 4.8 Rentang & kelengkapan seri NTP
ntp_out <- ntp_monthly |> as_tibble() |> filter(value < 50 | value > 200)
add_check("NTP dalam rentang 50-200", nrow(ntp_out) == 0,
          if (nrow(ntp_out)) paste(unique(ntp_out$series), collapse = ", ") else "")
ntp_cov <- ntp_monthly |> as_tibble() |> group_by(series) |>
  summarise(dari = min(bulan), sampai = max(bulan), n = n(), .groups = "drop")
print(ntp_cov)
add_check("NTP: 8 seri, tanpa bulan bolong",
          n_distinct(ntp_cov$series) == 8 && !any(has_gaps(ntp_monthly)$.gaps),
          sprintf("%s s.d. %s", format(min(ntp_cov$dari)), format(max(ntp_cov$sampai))))

# -----------------------------------------------------------------------------
# 5. Peta: geoBoundaries ADM2 -> 27 kab/kota Jabar
# -----------------------------------------------------------------------------
message("Memproses peta ...")
sf_use_s2(FALSE)
geo <- st_read(file.path(RAW, "peta", "geoBoundaries-IDN-ADM2.geojson"), quiet = TRUE) |>
  filter(shapeName %in% wilayah$nama)
cent <- suppressWarnings(st_coordinates(st_point_on_surface(geo)))
# filter nama + bounding box Jabar (jaga-jaga nama kembar di provinsi lain)
jabar_map <- geo |>
  mutate(lon = cent[, 1], lat = cent[, 2]) |>
  filter(between(lon, 106.3, 109.0), between(lat, -8.0, -5.8)) |>
  left_join(wilayah, by = c("shapeName" = "nama")) |>
  rename(nama = shapeName) |>
  select(kode, nama, jenis) |>
  st_make_valid() |>
  st_transform(32748) |>                         # UTM 48S (meter) untuk simplifikasi
  st_simplify(preserveTopology = TRUE, dTolerance = 150) |>
  st_transform(4326) |>
  arrange(kode)
add_check("Peta: 27 poligon kab/kota", nrow(jabar_map) == 27 && setequal(jabar_map$kode, wilayah$kode),
          sprintf("n=%d (Waduk Cirata sengaja tidak dimasukkan)", nrow(jabar_map)))
cat(sprintf("  ukuran objek peta: %.1f MB\n", as.numeric(object.size(jabar_map)) / 1e6))

# -----------------------------------------------------------------------------
# 6. Simpan
# -----------------------------------------------------------------------------
saveRDS(panel_long,  file.path(OUT, "panel_long.rds"))
saveRDS(panel_wide,  file.path(OUT, "panel_wide.rds"))
saveRDS(ipm_bridge,  file.path(OUT, "ipm_bridge.rds"))
saveRDS(ntp_monthly, file.path(OUT, "ntp_monthly.rds"))
saveRDS(tp_detail,   file.path(OUT, "ntp_tp_detail.rds"))
saveRDS(jabar_map,   file.path(OUT, "jabar_adm2.rds"))

report <- bind_rows(checks)
write.csv(report, "output/tables/validation_report.csv", row.names = FALSE)

cat("\n================ RINGKASAN ================\n")
cat(sprintf("Validasi lulus: %d / %d\n", sum(report$lulus), nrow(report)))
cat("Ketersediaan tahun per variabel (27 kab/kota):\n")
panel_long |> filter(kode != "3200", !is.na(value)) |>
  group_by(var, basis) |>
  summarise(n_tahun = n_distinct(tahun), tahun = paste0(min(tahun), "-", max(tahun)),
            .groups = "drop") |>
  print(n = Inf)
cat(sprintf("panel_wide: %d baris x %d kolom\n", nrow(panel_wide), ncol(panel_wide)))
