# =============================================================================
# Jabar Development Atlas — 03_spatial.R
# Struktur spasial pembangunan Jawa Barat:
#   A. Moran's I global per indikator x tahun  -> apakah pengelompokan spasial menguat?
#   B. LISA (Local Moran, permutasi 9999)       -> hot spot / cold spot per tahun & perubahan
#   C. Konvergensi kemiskinan & IPM            -> beta (OLS vs SAR/SEM) + sigma
#
# Input : data/processed/{panel_wide,jabar_adm2,clusters,cluster_models}.rds
# Output: data/processed/spatial.rds, output/figures/03_*.png, output/tables/03_*.csv
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(purrr)
  library(ggplot2)
  library(sf)
  library(spdep)
  library(spatialreg)
})

set.seed(2026)
NSIM <- 9999
FIG <- "output/figures"; TAB <- "output/tables"

panel    <- readRDS("data/processed/panel_wide.rds") |> filter(kode != "3200")
peta     <- readRDS("data/processed/jabar_adm2.rds") |> arrange(kode)
clusters <- readRDS("data/processed/clusters.rds") |> arrange(kode)
if (!"tipologi_nama" %in% names(clusters)) stop("clusters.rds versi lama: jalankan ulang R/02_cluster.R dulu")
nb       <- readRDS("data/processed/cluster_models.rds")$nb   # queen, snap 500 m (dari 02)

lw <- nb2listw(nb, style = "W", zero.policy = TRUE)
# Matriks pembanding untuk uji robust: 4 tetangga terdekat
xy   <- st_coordinates(suppressWarnings(st_centroid(st_transform(peta, 32748))))
lw_k <- nb2listw(knn2nb(knearneigh(xy, k = 4)), style = "W")

save_fig <- function(p, name, w = 8, h = 6) {
  ggsave(file.path(FIG, name), p, width = w, height = h, dpi = 300, bg = "white")
}

spec <- tribble(
  ~var,          ~label,
  "p0",          "Kemiskinan P0 (%)",
  "ipm",         "IPM",
  "tpt",         "Pengangguran TPT (%)",
  "gini",        "Gini ratio",
  "pdrb_kapita", "PDRB per kapita (log)"
)

# Vektor 27 kab/kota (urut kode) untuk var x tahun; NULL bila tidak lengkap
xvec <- function(v, yr) {
  d <- panel |> filter(tahun == yr) |> arrange(kode)
  x <- d[[v]]
  if (length(x) != 27 || anyNA(x)) return(NULL)
  if (v == "pdrb_kapita") log(x) else x
}

# =============================================================================
# A. Moran's I global
# =============================================================================
cat("\n=== A. Moran's I global ===\n")
gm <- crossing(var = spec$var, tahun = 2015:2026) |>
  mutate(res = map2(var, tahun, function(v, y) {
    x <- xvec(v, y)
    if (is.null(x)) return(NULL)
    m  <- moran.mc(x, lw,   nsim = NSIM, zero.policy = TRUE)
    mk <- moran.mc(x, lw_k, nsim = NSIM)
    tibble(I = unname(m$statistic), p = m$p.value,
           I_knn4 = unname(mk$statistic), p_knn4 = mk$p.value)
  })) |>
  unnest(res) |>
  left_join(spec, by = "var")

print(gm |> select(var, tahun, I, p, I_knn4, p_knn4) |>
        mutate(across(c(I, I_knn4), ~ round(.x, 3)), across(c(p, p_knn4), ~ round(.x, 4))),
      n = Inf)
write.csv(gm, file.path(TAB, "03_moran_global.csv"), row.names = FALSE)

save_fig(ggplot(gm, aes(tahun, I, colour = label)) +
           geom_hline(yintercept = -1 / 26, linetype = 2, colour = "grey60") +
           geom_line() +
           geom_point(aes(shape = p < 0.05), size = 2.3) +
           scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1), name = "p < 0,05") +
           scale_x_continuous(breaks = 2015:2026) +
           labs(title = "Pengelompokan spasial dari tahun ke tahun (Moran's I global)",
                subtitle = "Garis putus = nilai harapan tanpa autokorelasi, E[I] = -1/(n-1)",
                x = NULL, y = "Moran's I", colour = NULL) +
           theme_minimal(base_size = 10),
         "03_moran_trend.png", 9, 5)

# =============================================================================
# B. LISA
# =============================================================================
cat("\n=== B. LISA ===\n")
lisa <- function(x) {
  lm   <- localmoran_perm(x, lw, nsim = NSIM, iseed = 2026, zero.policy = TRUE)
  pcol <- grep("folded", colnames(lm), value = TRUE)
  if (!length(pcol)) pcol <- grep("Sim", colnames(lm), value = TRUE)[1]
  quad <- as.character(attr(lm, "quadr")$mean)
  tibble(kode = peta$kode, nama = peta$nama, Ii = lm[, "Ii"], p = lm[, pcol[1]], quad = quad) |>
    mutate(p_fdr = p.adjust(p, "fdr"),
           kelas = if_else(p < 0.05,
                           recode(quad, "High-High" = "HH (hot spot)", "Low-Low" = "LL (cold spot)",
                                  "High-Low" = "HL (outlier)", "Low-High" = "LH (outlier)"),
                           "Tidak signifikan"))
}

# B1. Level per tahun (untuk slider tahun di dashboard)
lisa_level <- crossing(var = spec$var, tahun = 2015:2026) |>
  mutate(res = map2(var, tahun, function(v, y) {
    x <- xvec(v, y); if (is.null(x)) NULL else lisa(x)
  })) |>
  unnest(res) |>
  mutate(periode = as.character(tahun))

# B2. Perubahan
chg <- function(v, y0, y1) {
  a <- xvec(v, y0); b <- xvec(v, y1)
  if (is.null(a) || is.null(b)) return(NULL)
  b - a
}
chg_spec <- tribble(
  ~var,  ~y0,  ~y1,
  "p0",  2015, 2025,
  "p0",  2020, 2025,
  "ipm", 2020, 2025,
  "tpt", 2020, 2025
)
lisa_change <- chg_spec |>
  mutate(res = pmap(list(var, y0, y1), function(var, y0, y1) {
    x <- chg(var, y0, y1); if (is.null(x)) NULL else lisa(x) |> mutate(delta = x)
  })) |>
  unnest(res) |>
  mutate(var = paste0("d_", var), periode = paste0(y0, "-", y1), tahun = NA_integer_) |>
  select(-y0, -y1)

lisa_df <- bind_rows(lisa_level, lisa_change)
write.csv(lisa_df, file.path(TAB, "03_lisa_all.csv"), row.names = FALSE)

# Ringkasan: kab/kota signifikan (p < 0,05) dan yang bertahan koreksi FDR
lisa_sum <- lisa_df |>
  group_by(var, periode) |>
  summarise(HH = paste(nama[kelas == "HH (hot spot)"], collapse = ", "),
            LL = paste(nama[kelas == "LL (cold spot)"], collapse = ", "),
            outlier = paste(nama[grepl("outlier", kelas)], collapse = ", "),
            n_sig = sum(p < 0.05), n_fdr = sum(p_fdr < 0.05), .groups = "drop")
cat("\nLISA tahun terakhir & perubahan:\n")
lisa_sum |>
  filter(periode %in% c("2025", "2015-2025", "2020-2025")) |>
  pwalk(function(var, periode, HH, LL, outlier, n_sig, n_fdr) {
    cat(sprintf("  %-12s %-9s sig=%d (FDR=%d)\n     HH: %s\n     LL: %s\n     outlier: %s\n",
                var, periode, n_sig, n_fdr, HH, LL, outlier))
  })
write.csv(lisa_sum, file.path(TAB, "03_lisa_summary.csv"), row.names = FALSE)

# Peta LISA 2x2
lisa_cols <- c("HH (hot spot)" = "#d7191c", "LL (cold spot)" = "#2c7bb6",
               "HL (outlier)" = "#fdae61", "LH (outlier)" = "#abd9e9",
               "Tidak signifikan" = "grey90")
panel_map <- lisa_df |>
  filter((var == "p0" & periode == "2025") | (var == "ipm" & periode == "2025") |
           (var == "d_p0" & periode == "2015-2025") | (var == "d_ipm" & periode == "2020-2025")) |>
  mutate(judul = recode(var, p0 = "Kemiskinan P0, 2025", ipm = "IPM, 2025",
                        d_p0 = "Perubahan P0, 2015–2025", d_ipm = "Perubahan IPM, 2020–2025"),
         judul = factor(judul, levels = c("Kemiskinan P0, 2025", "IPM, 2025",
                                          "Perubahan P0, 2015–2025", "Perubahan IPM, 2020–2025")))
p_lisa <- peta |>
  inner_join(panel_map |> select(kode, judul, kelas), by = "kode") |>
  ggplot() +
  geom_sf(aes(fill = kelas), colour = "white", linewidth = 0.25) +
  facet_wrap(~ judul) +
  scale_fill_manual(values = lisa_cols, name = "LISA (p < 0,05)", drop = FALSE) +
  labs(title = "Hot spot & cold spot pembangunan Jawa Barat",
       subtitle = sprintf("Local Moran's I, permutasi %d kali, bobot queen", NSIM)) +
  theme_void(base_size = 10) +
  theme(legend.position = "bottom")
save_fig(p_lisa, "03_lisa_maps.png", 10, 9)

# Hot spot kemiskinan dari tahun ke tahun (persistensi)
persist <- lisa_level |>
  filter(var == "p0") |>
  group_by(kode, nama) |>
  summarise(tahun_HH = sum(kelas == "HH (hot spot)"), tahun_LL = sum(kelas == "LL (cold spot)"),
            n_tahun = n(), .groups = "drop") |>
  filter(tahun_HH > 0 | tahun_LL > 0) |>
  arrange(desc(tahun_HH), desc(tahun_LL))
cat("\nPersistensi hot/cold spot kemiskinan 2015-2026:\n"); print(persist, n = Inf)
write.csv(persist, file.path(TAB, "03_p0_hotspot_persistence.csv"), row.names = FALSE)

# =============================================================================
# C. Konvergensi
# =============================================================================
cat("\n=== C. Konvergensi ===\n")

coef_row <- function(fit, nama_model, term = "l0") {
  aic <- AIC(fit)   # dihitung di luar tibble(): kolom 'model' di tibble menimpa nama objek
  if (inherits(fit, "lm")) {
    s  <- summary(fit)$coefficients
    sp <- NA_real_
  } else {
    s  <- summary(fit)$Coef
    sp <- unname(if (identical(fit$type, "error")) fit$lambda else fit$rho)
  }
  tibble(model = nama_model, beta = s[term, 1], se = s[term, 2], p = s[term, 4],
         spasial = sp, AIC = aic)
}
lm_tests <- function(ols) {
  f <- if (exists("lm.RStests", envir = asNamespace("spdep"))) spdep::lm.RStests else spdep::lm.LMtests
  t <- f(ols, lw, test = "all", zero.policy = TRUE)
  tibble(uji = names(t), stat = map_dbl(t, ~ unname(.x$statistic)), p = map_dbl(t, "p.value"))
}

beta_conv <- function(v, y0, y1) {
  a <- xvec(v, y0); b <- xvec(v, y1); n_th <- y1 - y0
  dat <- tibble(kode = peta$kode, nama = peta$nama,
                l0 = log(a), g = (log(b) - log(a)) / n_th) |>
    left_join(clusters |> select(kode, tipologi_nama), by = "kode")
  ols  <- lm(g ~ l0, dat)
  ols2 <- lm(g ~ l0 + tipologi_nama, dat)                      # konvergensi bersyarat
  mt   <- lm.morantest(ols, lw, zero.policy = TRUE)
  mtk  <- lm.morantest(ols, lw_k)
  sem  <- errorsarlm(g ~ l0, data = dat, listw = lw, zero.policy = TRUE)
  sar  <- lagsarlm(g ~ l0, data = dat, listw = lw, zero.policy = TRUE)
  tab  <- bind_rows(coef_row(ols, "OLS"), coef_row(ols2, "OLS + tipologi"),
                    coef_row(sem, "SEM (lambda)"), coef_row(sar, "SAR (rho)")) |>
    mutate(indikator = v, periode = paste0(y0, "-", y1),
           # kecepatan konvergensi & half-life (Barro & Sala-i-Martin)
           lambda_speed = ifelse(1 + beta * n_th > 0, -log(1 + beta * n_th) / n_th, NA),
           half_life = log(2) / lambda_speed)
  cat(sprintf("\n-- %s %d-%d --\n", v, y0, y1))
  print(tab |> mutate(across(where(is.numeric), ~ round(.x, 4))), width = Inf)
  cat(sprintf("Moran's I residual OLS: queen %.3f (p=%.4f) | kNN-4 %.3f (p=%.4f)\n",
              mt$estimate[1], mt$p.value, mtk$estimate[1], mtk$p.value))
  print(lm_tests(ols) |> mutate(across(where(is.numeric), ~ round(.x, 4))))
  list(tab = tab, data = dat, ols = ols, sem = sem, sar = sar)
}

conv_p0  <- beta_conv("p0", 2015, 2025)
conv_ipm <- beta_conv("ipm", 2020, 2025)   # IPM basis SP2020 -> mulai 2020
conv_tab <- bind_rows(conv_p0$tab, conv_ipm$tab)
write.csv(conv_tab, file.path(TAB, "03_beta_convergence.csv"), row.names = FALSE)

p_beta <- bind_rows(conv_p0$data |> mutate(ind = "Kemiskinan P0, 2015–2025"),
                    conv_ipm$data |> mutate(ind = "IPM, 2020–2025")) |>
  ggplot(aes(l0, g)) +
  geom_smooth(method = "lm", formula = y ~ x, colour = "grey30", fill = "grey85") +
  geom_point(aes(colour = tipologi_nama), size = 2.4) +
  geom_text(aes(label = sub("^Kota ", "Kt. ", nama)), size = 2.1, vjust = -0.9, colour = "grey30") +
  facet_wrap(~ ind, scales = "free") +
  scale_colour_brewer(palette = "Set2", name = "Tipologi") +
  labs(title = "Beta-konvergensi: apakah yang tertinggal mengejar lebih cepat?",
       x = "log nilai awal", y = "pertumbuhan log per tahun") +
  theme_minimal(base_size = 10) + theme(legend.position = "bottom")
save_fig(p_beta, "03_beta_convergence.png", 11, 6)

# Sigma-konvergensi: apakah disparitas antar kab/kota menyempit?
sigma <- bind_rows(
  panel |> filter(!is.na(p0)) |> group_by(tahun) |>
    summarise(sd = sd(p0), cv = sd(p0) / mean(p0), .groups = "drop") |> mutate(ind = "P0"),
  panel |> filter(!is.na(ipm), tahun >= 2020) |> group_by(tahun) |>
    summarise(sd = sd(ipm), cv = sd(ipm) / mean(ipm), .groups = "drop") |> mutate(ind = "IPM (SP2020)"),
  panel |> filter(!is.na(tpt)) |> group_by(tahun) |>
    summarise(sd = sd(tpt), cv = sd(tpt) / mean(tpt), .groups = "drop") |> mutate(ind = "TPT")
)
sig_trend <- sigma |> group_by(ind) |>
  summarise(slope_cv_per_tahun = coef(lm(cv ~ tahun))[2],
            p = summary(lm(cv ~ tahun))$coefficients[2, 4], .groups = "drop")
cat("\nSigma-konvergensi (tren koefisien variasi):\n"); print(sig_trend)
write.csv(sigma, file.path(TAB, "03_sigma_convergence.csv"), row.names = FALSE)
save_fig(ggplot(sigma, aes(tahun, cv, colour = ind)) +
           geom_line() + geom_point() +
           scale_x_continuous(breaks = 2015:2026) +
           labs(title = "Sigma-konvergensi: koefisien variasi antar 27 kab/kota",
                x = NULL, y = "CV = SD / rata-rata", colour = NULL) +
           theme_minimal(base_size = 10),
         "03_sigma_convergence.png", 9, 4.5)

# =============================================================================
# Simpan
# =============================================================================
saveRDS(list(moran_global = gm, lisa = lisa_df, lisa_summary = lisa_sum,
              persistence = persist, beta = conv_tab, sigma = sigma,
              models = list(p0 = conv_p0[c("ols", "sem", "sar")],
                            ipm = conv_ipm[c("ols", "sem", "sar")])),
        "data/processed/spatial.rds")
cat("\nSelesai. Gambar di output/figures/03_*.png, tabel di output/tables/03_*.csv\n")
