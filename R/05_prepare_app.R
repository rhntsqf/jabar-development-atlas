# =============================================================================
# Jabar Development Atlas — 05_prepare_app.R
# Mengemas semua hasil 01-04 menjadi satu file ringan untuk Shiny: app/data/atlas.rds
# (folder app/ harus mandiri agar bisa di-deploy ke shinyapps.io)
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(sf)
  library(tsibble)
})

dir.create("app/data", recursive = TRUE, showWarnings = FALSE)

panel    <- readRDS("data/processed/panel_wide.rds")
peta     <- readRDS("data/processed/jabar_adm2.rds") |> arrange(kode)
clusters <- readRDS("data/processed/clusters.rds") |> arrange(kode)
cm       <- readRDS("data/processed/cluster_models.rds")
sp       <- readRDS("data/processed/spatial.rds")
fc       <- readRDS("data/processed/ntp_forecast.rds")
ntp      <- readRDS("data/processed/ntp_monthly.rds")

stopifnot("Jalankan ulang 04_forecast.R (versi dengan interval konformal)" =
            "conf_lo80" %in% names(fc$forecast))

# --- Nama tipologi lintasan & region SKATER (dicek terhadap anggota kunci) -----
nama_lintasan <- c(`1` = "Perbaikan bertahap", `2` = "Pemulihan kerja cepat",
                   `3` = "Kemiskinan turun cepat")
nama_skater   <- c(`1` = "Hinterland Jawa Barat", `2` = "Metro Bekasi–Depok",
                   `3` = "Bandung Raya")
get_cl <- function(col, nm) clusters[[col]][clusters$nama == nm]
ok_lint <- get_cl("cluster_lintasan", "Garut") == 1 && get_cl("cluster_lintasan", "Cianjur") == 2 &&
  get_cl("cluster_lintasan", "Kuningan") == 3
ok_sk <- max(clusters$region_skater) == 3 && get_cl("region_skater", "Kota Depok") == 2 &&
  get_cl("region_skater", "Kota Bandung") == 3
if (!ok_lint) { warning("Komposisi lintasan berubah: nama generik dipakai"); nama_lintasan[] <- paste("Lintasan", 1:3) }
if (!ok_sk)   { warning("Komposisi SKATER berubah: nama generik dipakai")
  nama_skater <- setNames(paste("Region", sort(unique(clusters$region_skater))), sort(unique(clusters$region_skater))) }

clusters <- clusters |>
  mutate(lintasan = paste0("T", cluster_lintasan, " · ", nama_lintasan[as.character(cluster_lintasan)]),
         skater   = paste0("R", region_skater, " · ", nama_skater[as.character(region_skater)]),
         tipologi = paste0(tipologi, " · ", tipologi_nama))

# --- Profil z-score untuk tiap pengelompokan ------------------------------------
vars <- cm$vars
X_raw <- panel |>
  filter(kode != "3200", tahun %in% cm$years) |>
  group_by(kode) |>
  summarise(across(all_of(vars), ~ mean(.x, na.rm = TRUE)), .groups = "drop") |>
  arrange(kode)
Z <- X_raw |>
  mutate(across(c(pengeluaran, pdrb_kapita, kepadatan), log)) |>
  mutate(across(all_of(vars), ~ as.numeric(scale(.x))))
zprof <- bind_rows(lapply(c("tipologi", "lintasan", "skater"), function(g) {
  Z |>
    left_join(clusters |> select(kode, grp = all_of(g)), by = "kode") |>
    pivot_longer(all_of(vars), names_to = "var", values_to = "z") |>
    group_by(grp, var) |>
    summarise(z = mean(z), n = n_distinct(kode), .groups = "drop") |>
    mutate(grouping = g)
}))
raw_prof <- X_raw |>
  left_join(clusters |> select(kode, nama, tipologi, lintasan, skater), by = "kode")

# --- Data konvergensi ----------------------------------------------------------
conv_pts <- function(v, y0, y1, lab) {
  w <- panel |> filter(kode != "3200", tahun %in% c(y0, y1)) |>
    select(kode, tahun, val = all_of(v)) |>
    pivot_wider(names_from = tahun, values_from = val, names_prefix = "y")
  w |> transmute(kode, l0 = log(.data[[paste0("y", y0)]]),
                 g = (log(.data[[paste0("y", y1)]]) - log(.data[[paste0("y", y0)]])) / (y1 - y0),
                 indikator = v, periode = paste0(y0, "–", y1), label = lab) |>
    left_join(clusters |> select(kode, nama, tipologi), by = "kode")
}
conv <- bind_rows(conv_pts("p0", 2015, 2025, "Kemiskinan P0"),
                  conv_pts("ipm", 2020, 2025, "IPM"))

# --- NTP: ubah yearmonth -> Date agar app tidak bergantung pada tsibble ---------
lab_seri <- c(gabungan = "NTP Gabungan", tanaman_pangan = "Tanaman Pangan",
              hortikultura = "Hortikultura", perkebunan_rakyat = "Perkebunan Rakyat",
              peternakan = "Peternakan", perikanan = "Perikanan",
              perikanan_tangkap = "Perikanan Tangkap", perikanan_budidaya = "Perikanan Budidaya")
ntp_hist <- ntp |> as_tibble() |>
  mutate(bulan = as.Date(bulan), seri = lab_seri[series]) |>
  select(series, seri, bulan, value)
ntp_fc <- fc$forecast |>
  mutate(bulan = as.Date(bulan), seri = as.character(seri))
tp_dec <- fc$tp_decomp |>
  mutate(bulan = as.Date(bulan)) |>
  select(bulan, d_ntp, c_it, c_ib)

atlas <- list(
  dibuat     = Sys.time(),
  panel      = panel,
  peta       = st_transform(peta, 4326),
  clusters   = clusters,
  zprof      = zprof,
  raw_prof   = raw_prof,
  stab       = cm$boot,
  moran      = sp$moran_global,
  lisa       = sp$lisa,
  persist    = sp$persistence,
  beta       = sp$beta,
  sigma      = sp$sigma,
  conv       = conv,
  ntp_hist   = ntp_hist,
  ntp_fc     = ntp_fc,
  ntp_best   = fc$best,
  ntp_acc    = fc$accuracy,
  ntp_cov    = fc$conformal_coverage,
  ntp_feat   = fc$features,
  tp_dec     = tp_dec,
  lab_seri   = lab_seri
)
saveRDS(atlas, "app/data/atlas.rds", compress = "xz")
cat(sprintf("app/data/atlas.rds tersimpan (%.2f MB)\n", file.size("app/data/atlas.rds") / 1e6))
print(count(clusters, tipologi)); print(count(clusters, lintasan)); print(count(clusters, skater))
