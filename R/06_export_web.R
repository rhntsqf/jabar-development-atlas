# =============================================================================
# Jabar Development Atlas — 06_export_web.R
# Mengekspor semua hasil 01-04 ke docs/data/atlas.js untuk dashboard HTML statis
# (docs/index.html; bisa dibuka langsung di browser atau di-host di GitHub Pages).
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(sf)
  library(tsibble)
  library(jsonlite)
})

dir.create("docs/data", recursive = TRUE, showWarnings = FALSE)

panel    <- readRDS("data/processed/panel_wide.rds")
clusters <- readRDS("data/processed/clusters.rds") |> arrange(kode)
cm       <- readRDS("data/processed/cluster_models.rds")
sp       <- readRDS("data/processed/spatial.rds")
fc       <- readRDS("data/processed/ntp_forecast.rds")
ntp      <- readRDS("data/processed/ntp_monthly.rds")
stopifnot("Jalankan ulang 04_forecast.R (versi dengan interval konformal)" =
            "conf_lo80" %in% names(fc$forecast))

r4 <- function(x, d = 4) ifelse(is.na(x), NA, round(x, d))
ym_chr <- function(x) format(as.Date(x), "%Y-%m")

# --- Wilayah & tipologi --------------------------------------------------------
nama_lintasan <- c(`1` = "Perbaikan bertahap", `2` = "Pemulihan kerja cepat", `3` = "Kemiskinan turun cepat")
nama_skater   <- c(`1` = "Hinterland Jawa Barat", `2` = "Metro Bekasi–Depok", `3` = "Bandung Raya")
cek <- with(clusters, cluster_lintasan[nama == "Garut"] == 1 && cluster_lintasan[nama == "Kuningan"] == 3 &&
              region_skater[nama == "Kota Depok"] == 2 && region_skater[nama == "Kota Bandung"] == 3)
if (!cek) warning("Komposisi lintasan/SKATER berubah: periksa nama_lintasan & nama_skater!")

regions <- clusters |>
  transmute(kode, nama, jenis, tipologi, tipologi_nama,
            lintasan = paste0("T", cluster_lintasan), lintasan_nama = unname(nama_lintasan[as.character(cluster_lintasan)]),
            skater = paste0("R", region_skater), skater_nama = unname(nama_skater[as.character(region_skater)]),
            pc1 = round(PC1, 3), pc2 = round(PC2, 3))

indicators <- tibble::tribble(
  ~var,          ~label,                         ~unit,           ~good, ~log,  ~digits,
  "p0",          "Penduduk miskin",              "%",             FALSE, FALSE, 2,
  "ipm",         "Indeks Pembangunan Manusia",   "",              TRUE,  FALSE, 2,
  "uhh",         "Umur harapan hidup",           "tahun",         TRUE,  FALSE, 2,
  "hls",         "Harapan lama sekolah",         "tahun",         TRUE,  FALSE, 2,
  "rls",         "Rata-rata lama sekolah",       "tahun",         TRUE,  FALSE, 2,
  "pengeluaran", "Pengeluaran per kapita",       "ribu Rp/tahun", TRUE,  FALSE, 0,
  "pdrb_kapita", "PDRB per kapita (ADHK 2010)",  "ribu Rp",       TRUE,  TRUE,  0,
  "gini",        "Rasio Gini",                   "",              FALSE, FALSE, 3,
  "tpt",         "Pengangguran terbuka",         "%",             FALSE, FALSE, 2,
  "tpak",        "Partisipasi angkatan kerja",   "%",             TRUE,  FALSE, 2,
  "kepadatan",   "Kepadatan penduduk",           "jiwa/km²",      NA,    TRUE,  0
)

# panel: {kode: {var: {tahun: nilai}}}
pvars <- c(indicators$var, "penduduk_ribu")
panel_list <- panel |>
  select(kode, tahun, any_of(pvars)) |>
  pivot_longer(-c(kode, tahun), names_to = "var", values_to = "val") |>
  filter(!is.na(val)) |>
  mutate(val = round(val, 4)) |>
  split(~ kode) |>
  map(~ .x |> split(~ var) |> map(function(d) as.list(setNames(d$val, d$tahun))))

# z-profil per pengelompokan (rata-rata 2023-2025, log utk variabel menceng)
vars <- cm$vars
X <- panel |>
  filter(kode != "3200", tahun %in% cm$years) |>
  group_by(kode) |>
  summarise(across(all_of(vars), ~ mean(.x, na.rm = TRUE)), .groups = "drop") |>
  mutate(across(c(pengeluaran, pdrb_kapita, kepadatan), log),
         across(all_of(vars), ~ as.numeric(scale(.x)))) |>
  left_join(regions |> select(kode, tipologi, lintasan, skater), by = "kode")
zprof <- map(set_names(c("tipologi", "lintasan", "skater")), function(g) {
  X |>
    pivot_longer(all_of(vars), names_to = "var", values_to = "z") |>
    group_by(grp = .data[[g]], var) |>
    summarise(z = round(mean(z), 3), n = n(), .groups = "drop") |>
    arrange(grp, match(var, vars))
})

# --- Spasial -------------------------------------------------------------------
moran <- sp$moran_global |>
  transmute(var, label, tahun, I = r4(I), p = r4(p), I_knn4 = r4(I_knn4), p_knn4 = r4(p_knn4))
kode_kelas <- c("HH (hot spot)" = "HH", "LL (cold spot)" = "LL", "HL (outlier)" = "HL",
                "LH (outlier)" = "LH", "Tidak signifikan" = "ns")
lisa <- sp$lisa |>
  mutate(key = paste(var, periode, sep = "|"),
         rec = pmap(list(kelas, Ii, p, p_fdr, delta), function(k, i, p, q, d)
           list(unname(kode_kelas[k]), round(i, 3), round(p, 4), round(q, 4), if (is.na(d)) NA else round(d, 3)))) |>
  select(key, kode, rec) |>
  split(~ key) |>
  map(~ setNames(.x$rec, .x$kode))
persist <- sp$persistence |> transmute(kode, nama, hh = tahun_HH, ll = tahun_LL)
beta <- sp$beta |>
  transmute(indikator, periode, model, beta = r4(beta, 5), se = r4(se, 5), p = r4(p, 5),
            spasial = r4(spasial), AIC = r4(AIC, 2), half_life = r4(half_life, 1))
sigma <- sp$sigma |> transmute(ind, tahun, cv = r4(cv))
conv_pts <- function(v, y0, y1) {
  panel |>
    filter(kode != "3200", tahun %in% c(y0, y1)) |>
    select(kode, tahun, val = all_of(v)) |>
    pivot_wider(names_from = tahun, values_from = val, names_prefix = "y") |>
    transmute(indikator = v, kode,
              l0 = round(log(.data[[paste0("y", y0)]]), 4),
              g = round((log(.data[[paste0("y", y1)]]) - log(.data[[paste0("y", y0)]])) / (y1 - y0), 5))
}
conv <- bind_rows(conv_pts("p0", 2015, 2025), conv_pts("ipm", 2020, 2025))

# --- NTP -------------------------------------------------------------------------
lab_seri <- c(gabungan = "NTP Gabungan", tanaman_pangan = "Tanaman Pangan", hortikultura = "Hortikultura",
              perkebunan_rakyat = "Perkebunan Rakyat", peternakan = "Peternakan", perikanan = "Perikanan",
              perikanan_tangkap = "Perikanan Tangkap", perikanan_budidaya = "Perikanan Budidaya")
hist <- ntp |>
  as_tibble() |>
  arrange(series, bulan) |>
  mutate(d = ym_chr(bulan)) |>
  split(~ series) |>
  map(~ map2(.x$d, round(.x$value, 2), list))
fcl <- fc$forecast |>
  arrange(series, model, bulan) |>
  mutate(d = ym_chr(bulan),
         rec = pmap(list(d, mean, lo80, hi80, lo95, hi95, conf_lo80, conf_hi80, conf_lo95, conf_hi95),
                    function(d, ...) c(list(d), as.list(round(c(...), 2))))) |>
  split(~ series) |>
  map(~ .x |> split(~ model) |> map("rec"))
acc <- fc$accuracy |>
  split(~ series) |>
  map(~ setNames(pmap(list(.x$MASE, .x$RMSE, .x$MAPE), function(a, b, c)
    list(MASE = round(a, 3), RMSE = round(b, 2), MAPE = round(c, 2))), .x$.model))
feat <- fc$features |>
  split(~ series) |>
  map(~ list(trend = .x$trend_strength, musim = .x$seasonal_strength_year, puncak = .x$puncak, lembah = .x$lembah))
tp <- fc$tp_decomp |>
  transmute(d = ym_chr(bulan), d_ntp = round(d_ntp, 3), c_it = round(c_it, 3), c_ib = round(c_ib, 3)) |>
  pmap(function(d, d_ntp, c_it, c_ib) list(d, d_ntp, c_it, c_ib))
ntp_out <- list(
  series = map2(names(lab_seri), unname(lab_seri), ~ list(id = .x, label = .y)),
  hist = hist, fc = fcl,
  best = as.list(setNames(fc$best$best_model, fc$best$series)),
  skill = as.list(setNames(fc$best$skill_vs_snaive, fc$best$series)),
  acc = acc,
  cov = fc$conformal_coverage |> transmute(model = .model, param80, konformal80, param95, konformal95),
  feat = feat, tp = tp
)

# --- Geometri: 27 kab/kota + badan air (Waduk Cirata) ----------------------------
sf_use_s2(FALSE)
wil_names <- regions$nama
geo <- st_read("data/raw/peta/geoBoundaries-IDN-ADM2.geojson", quiet = TRUE) |>
  filter(shapeName %in% wil_names | grepl("^Waduk", shapeName))
cxy <- suppressWarnings(st_coordinates(st_point_on_surface(st_geometry(geo))))
geo <- geo[between(cxy[, 1], 106.3, 109.0) & between(cxy[, 2], -8.0, -5.8), ] |>
  left_join(regions |> select(kode, nama), by = c("shapeName" = "nama")) |>
  transmute(kode = coalesce(kode, "air"), nama = shapeName) |>
  st_make_valid() |>
  st_transform(32748) |>
  st_simplify(preserveTopology = TRUE, dTolerance = 120) |>
  st_transform(4326) |>
  st_collection_extract("POLYGON") |>   # buang sisa garis dari st_make_valid (mis. Pangandaran)
  group_by(kode, nama) |>
  summarise(.groups = "drop") |>
  st_cast("MULTIPOLYGON")
stopifnot(sum(geo$kode != "air") == 27)
tmp <- tempfile(fileext = ".geojson")
st_write(geo, tmp, driver = "GeoJSON", quiet = TRUE,
         layer_options = c("COORDINATE_PRECISION=4", "RFC7946=YES"))
geo_json <- paste(readLines(tmp, warn = FALSE), collapse = "")

# --- Tulis atlas.js ----------------------------------------------------------------
atlas <- list(
  meta = list(dibuat = format(Sys.Date()), preview = FALSE),
  regions = regions, indicators = indicators, panel = panel_list, zprof = zprof,
  moran = moran, lisa = lisa, persist = persist, beta = beta, sigma = sigma, conv = conv,
  ntp = ntp_out
)
json <- toJSON(atlas, auto_unbox = TRUE, na = "null", null = "null", digits = NA, dataframe = "rows")
js <- paste0("window.ATLAS = ", json, ";\nwindow.ATLAS.geo = ", geo_json, ";\n")
writeLines(js, "docs/data/atlas.js", useBytes = TRUE)
cat(sprintf("docs/data/atlas.js tersimpan (%.0f kB). Buka docs/index.html di browser.\n",
            file.size("docs/data/atlas.js") / 1e3))
