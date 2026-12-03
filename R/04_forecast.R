# =============================================================================
# Jabar Development Atlas — 04_forecast.R
# Nilai Tukar Petani (NTP) Jawa Barat, 8 seri bulanan (2018=100), Jan 2018 - Sep 2026
#   A. Karakter seri  : kekuatan tren & musiman (STL features)
#   B. Rolling-origin cross-validation: 6 model + kombinasi, horizon 1-12 bulan
#   C. Ramalan final  : model terbaik per seri (& kombinasi) s.d. Des 2027
#   D. Dekomposisi NTP Tanaman Pangan: kontribusi It (harga diterima) vs Ib (harga dibayar)
#
# Input : data/processed/ntp_monthly.rds, data/processed/ntp_tp_detail.rds
# Output: data/processed/ntp_forecast.rds, output/figures/04_*.png, output/tables/04_*.csv
# Catatan: CV memakan waktu ~3-8 menit (ARIMA otomatis x 8 seri x 16 origin).
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(purrr)
  library(ggplot2)
  library(tsibble)
  library(fable)
  library(feasts)
  library(fabletools)
})
if (requireNamespace("ggtime", quietly = TRUE)) suppressPackageStartupMessages(library(ggtime))

set.seed(2026)
FIG <- "output/figures"; TAB <- "output/tables"
save_fig <- function(p, name, w = 8, h = 6) {
  ggsave(file.path(FIG, name), p, width = w, height = h, dpi = 300, bg = "white")
}

ntp <- readRDS("data/processed/ntp_monthly.rds")     # key = series, index = bulan
tp  <- readRDS("data/processed/ntp_tp_detail.rds")

label_seri <- c(
  gabungan = "NTP Gabungan", tanaman_pangan = "Tanaman Pangan", hortikultura = "Hortikultura",
  perkebunan_rakyat = "Perkebunan Rakyat", peternakan = "Peternakan", perikanan = "Perikanan",
  perikanan_tangkap = "Perikanan Tangkap", perikanan_budidaya = "Perikanan Budidaya"
)
ntp <- ntp |> mutate(seri = factor(label_seri[series], levels = label_seri))
last_obs <- max(ntp$bulan)
cat("Awal seri:\n"); print(as_tibble(ntp) |> group_by(series) |>
  summarise(mulai = min(bulan), n = n(), .groups = "drop"))
if (any(ntp$value == 0)) stop("Masih ada nilai 0 di NTP: jalankan ulang R/01_clean.R")
cat("Data NTP:", format(min(ntp$bulan)), "s.d.", format(last_obs), "|", n_keys(ntp), "seri\n")

# =============================================================================
# A. Karakter seri
# =============================================================================
cat("\n=== A. Karakter seri (STL) ===\n")
seas_month <- ntp |>
  select(-seri) |>
  model(STL(value ~ season(window = "periodic"), robust = TRUE)) |>
  components() |>
  as_tibble() |>
  mutate(bln = as.integer(format(as.Date(bulan), "%m"))) |>
  group_by(series, bln) |>
  summarise(s = mean(season_year), .groups = "drop") |>
  group_by(series) |>
  summarise(puncak = month.abb[bln[which.max(s)]], lembah = month.abb[bln[which.min(s)]],
            amplitudo = round(max(s) - min(s), 2), .groups = "drop")
feat <- ntp |>
  features(value, feat_stl) |>
  select(series, trend_strength, seasonal_strength_year) |>
  mutate(across(where(is.double), ~ round(.x, 3))) |>
  left_join(seas_month, by = "series") |>
  arrange(desc(seasonal_strength_year))
print(feat, width = Inf)
write.csv(feat, file.path(TAB, "04_stl_features.csv"), row.names = FALSE)

save_fig(ntp |> ggplot(aes(bulan, value)) +
           geom_hline(yintercept = 100, colour = "grey60", linetype = 2) +
           geom_line(colour = "#2c7bb6") +
           facet_wrap(~ seri, ncol = 4) +
           labs(title = "NTP Jawa Barat per subsektor (2018=100)",
                subtitle = "NTP > 100: harga yang diterima petani naik lebih cepat dari harga yang dibayar",
                x = NULL, y = NULL) +
           theme_minimal(base_size = 9),
         "04_ntp_series.png", 11, 5.5)

stl_tp <- ntp |> filter(series == "tanaman_pangan") |>
  model(STL(value ~ trend(window = 13) + season(window = "periodic"), robust = TRUE)) |>
  components()
save_fig(autoplot(stl_tp) + labs(title = "Dekomposisi STL — NTP Tanaman Pangan") +
           theme_minimal(base_size = 9),
         "04_stl_tanaman_pangan.png", 9, 7)

# =============================================================================
# B. Rolling-origin cross-validation
# =============================================================================
cat("\n=== B. Rolling-origin CV ===\n")
H     <- 12
INIT  <- 60     # 5 tahun data latih pertama (Jan 2018 - Des 2022)
STEP  <- 3      # origin bergeser tiap 3 bulan

fit_models <- function(d) {
  d |>
    model(
      SNAIVE   = SNAIVE(value),
      RW_drift = RW(value ~ drift()),
      ETS      = ETS(value),
      ARIMA    = ARIMA(value),
      THETA    = THETA(value)
    ) |>
    mutate(COMBO = (ETS + ARIMA + THETA) / 3)
}

cv_data <- ntp |>
  select(-seri) |>
  stretch_tsibble(.init = INIT, .step = STEP)
cat("Jumlah origin CV:", n_distinct(cv_data$.id), "\n")

t0 <- Sys.time()
fc_cv <- cv_data |>
  fit_models() |>
  forecast(h = H) |>
  group_by(.id, series, .model) |>
  mutate(h = row_number()) |>
  ungroup() |>
  as_fable(response = "value", distribution = value)
cat(sprintf("CV selesai dalam %.1f menit\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))

actual <- ntp |> select(-seri)

# Akurasi per model x seri (rata-rata semua horizon & origin)
acc <- fc_cv |>
  accuracy(actual, by = c(".model", "series"),
           measures = list(MASE = MASE, RMSSE = RMSSE, MAPE = MAPE, RMSE = RMSE)) |>
  arrange(series, MASE)
write.csv(acc, file.path(TAB, "04_cv_accuracy.csv"), row.names = FALSE)

acc_wide <- acc |>
  select(series, .model, MASE) |>
  pivot_wider(names_from = .model, values_from = MASE) |>
  mutate(across(where(is.double), ~ round(.x, 3)))
cat("\nMASE rata-rata h=1..12 (lebih kecil lebih baik; <1 = lebih baik dari naive musiman in-sample):\n")
print(acc_wide, width = Inf)

best <- acc |>
  group_by(series) |>
  slice_min(MASE, n = 1, with_ties = FALSE) |>
  ungroup() |>
  left_join(acc |> filter(.model == "SNAIVE") |> select(series, MASE_snaive = MASE), by = "series") |>
  mutate(skill_vs_snaive = round(1 - MASE / MASE_snaive, 3)) |>
  select(series, best_model = .model, MASE, RMSE, MAPE, skill_vs_snaive)
cat("\nModel terbaik per seri:\n"); print(best, width = Inf)
write.csv(best, file.path(TAB, "04_best_model.csv"), row.names = FALSE)

# Akurasi menurut horizon (semua seri)
acc_h <- fc_cv |>
  accuracy(actual, by = c("h", ".model"), measures = list(MASE = MASE))
save_fig(ggplot(acc_h, aes(h, MASE, colour = .model)) +
           geom_line() + geom_point(size = 1.4) +
           scale_x_continuous(breaks = 1:H) +
           labs(title = "Akurasi ramalan menurut horizon (rata-rata 8 seri, rolling-origin CV)",
                x = "Horizon (bulan ke depan)", y = "MASE", colour = "Model") +
           theme_minimal(base_size = 10),
         "04_accuracy_by_horizon.png", 9, 5)

# Cakupan interval prediksi 80% & 95% (kalibrasi)
iv <- fc_cv |>
  mutate(pi80 = hilo(value, 80), pi95 = hilo(value, 95)) |>
  as_tibble() |>
  select(.id, series, .model, bulan, h, .mean, pi80, pi95) |>
  unpack_hilo(c(pi80, pi95)) |>
  rename(lo80 = pi80_lower, hi80 = pi80_upper, lo95 = pi95_lower, hi95 = pi95_upper) |>
  inner_join(as_tibble(actual) |> rename(aktual = value), by = c("series", "bulan"))
coverage <- iv |>
  group_by(.model) |>
  summarise(cover80 = mean(aktual >= lo80 & aktual <= hi80),
            cover95 = mean(aktual >= lo95 & aktual <= hi95),
            n = n(), .groups = "drop") |>
  mutate(across(starts_with("cover"), ~ round(.x, 3)))
cat("\nCakupan interval (ideal 0,80 dan 0,95):\n"); print(coverage)
write.csv(coverage, file.path(TAB, "04_interval_coverage.csv"), row.names = FALSE)

# Uji Diebold-Mariano: model terbaik vs SNAIVE, horizon 1 & 12
dm_test <- function(s, m, hh) {
  e <- fc_cv |> filter(series == s, h == hh, .model %in% c(m, "SNAIVE")) |>
    as_tibble() |> select(.id, .model, bulan, .mean) |>
    inner_join(as_tibble(actual) |> filter(series == s) |> select(bulan, aktual = value), by = "bulan") |>
    mutate(e = aktual - .mean) |>
    select(.id, .model, e) |>
    pivot_wider(names_from = .model, values_from = e) |>
    tidyr::drop_na()
  # koreksi HLN butuh n jauh > 2h; h=12 dgn ~12 origin tidak valid -> hanya h=1 & h=3
  if (m == "SNAIVE" || nrow(e) < 2 * hh + 5) return(tibble(h = hh, DM = NA_real_, p = NA_real_))
  d  <- e[[m]]^2 - e[["SNAIVE"]]^2
  # Harvey-Leybourne-Newbold: varians HAC dengan lag h-1
  n  <- length(d); dbar <- mean(d)
  gk <- map_dbl(0:min(hh - 1, n - 2), ~ sum((d[(1 + .x):n] - dbar) * (d[1:(n - .x)] - dbar)) / n)
  v  <- (gk[1] + 2 * sum(gk[-1])) / n
  if (v <= 0) return(tibble(h = hh, DM = NA_real_, p = NA_real_))
  dm <- dbar / sqrt(v) * sqrt((n + 1 - 2 * hh + hh * (hh - 1) / n) / n)
  tibble(h = hh, DM = dm, p = 2 * pt(-abs(dm), df = n - 1))
}
dm <- best |>
  select(series, best_model) |>
  mutate(res = map2(series, best_model, ~ bind_rows(dm_test(.x, .y, 1), dm_test(.x, .y, 3)))) |>
  unnest(res) |>
  mutate(across(c(DM, p), ~ round(.x, 4)))
cat("\nDiebold-Mariano (loss kuadrat) model terbaik vs SNAIVE; DM<0 = model terbaik lebih akurat:\n")
print(dm, n = Inf)
write.csv(dm, file.path(TAB, "04_diebold_mariano.csv"), row.names = FALSE)

# =============================================================================
# C. Ramalan final s.d. Desember 2027
# =============================================================================
cat("\n=== C. Ramalan final ===\n")
h_final <- as.integer(yearmonth("2027 Dec") - last_obs)
fit_full <- fit_models(actual)
fc_full  <- fit_full |> forecast(h = h_final)

fc_tbl <- fc_full |>
  mutate(pi80 = hilo(value, 80), pi95 = hilo(value, 95)) |>
  as_tibble() |>
  unpack_hilo(c(pi80, pi95)) |>
  transmute(series, model = .model, bulan, mean = .mean,
            lo80 = pi80_lower, hi80 = pi80_upper, lo95 = pi95_lower, hi95 = pi95_upper) |>
  left_join(best |> select(series, best_model), by = "series") |>
  mutate(is_best = model == best_model, seri = factor(label_seri[series], levels = label_seri))
write.csv(fc_tbl, file.path(TAB, "04_forecast_all_models.csv"), row.names = FALSE)

fc_best <- fc_tbl |> filter(is_best)
ringkas <- fc_best |>
  filter(bulan %in% yearmonth(c("2026 Dec", "2027 Jun", "2027 Dec"))) |>
  mutate(txt = sprintf("%.1f [%.1f; %.1f]", mean, lo80, hi80)) |>
  select(seri, best_model, bulan, txt) |>
  mutate(bulan = format(bulan)) |>
  pivot_wider(names_from = bulan, values_from = txt)
cat("Ramalan model terbaik: titik [PI 80%]\n"); print(ringkas, width = Inf)
write.csv(ringkas, file.path(TAB, "04_forecast_summary.csv"), row.names = FALSE)

hist_plot <- as_tibble(ntp) |> filter(bulan >= yearmonth("2022 Jan"))
p_fc <- ggplot() +
  geom_ribbon(data = fc_best, aes(bulan, ymin = lo95, ymax = hi95), fill = "#fdae61", alpha = 0.25) +
  geom_ribbon(data = fc_best, aes(bulan, ymin = lo80, ymax = hi80), fill = "#fdae61", alpha = 0.45) +
  geom_line(data = fc_best, aes(bulan, mean), colour = "#d7191c", linewidth = 0.8) +
  geom_line(data = hist_plot, aes(bulan, value), colour = "grey20") +
  geom_hline(yintercept = 100, linetype = 2, colour = "grey60") +
  geom_text(data = fc_best |> group_by(seri) |> slice(1),
            aes(x = yearmonth("2022 Mar"), y = Inf, label = best_model),
            vjust = 1.5, hjust = 0, size = 2.6, colour = "#d7191c") +
  facet_wrap(~ seri, ncol = 4, scales = "free_y") +
  labs(title = "Ramalan NTP Jawa Barat s.d. Desember 2027",
       subtitle = "Model terbaik per seri dari rolling-origin CV; pita = interval prediksi 80% & 95%",
       x = NULL, y = NULL) +
  theme_minimal(base_size = 9)
save_fig(p_fc, "04_forecast_best.png", 12, 6)

# Parameter model terbaik untuk dokumentasi
spec_best <- best |>
  select(series, .model = best_model) |>
  mutate(spesifikasi = map2_chr(series, .model, function(s, m) {
    tryCatch(paste(format(fit_full[[m]][fit_full$series == s]), collapse = " "),
             error = function(e) m)
  }))
print(spec_best)

# =============================================================================
# D. Dekomposisi NTP Tanaman Pangan: It vs Ib
# =============================================================================
cat("\n=== D. Dekomposisi It/Ib Tanaman Pangan ===\n")
# NTP = It / Ib x 100  ->  dlog NTP (yoy) = dlog It - dlog Ib (identitas eksak)
tpw <- tp |>
  as_tibble() |>
  pivot_wider(names_from = series, values_from = value) |>
  arrange(bulan) |>
  mutate(d_ntp = 100 * (log(ntp) - lag(log(ntp), 12)),
         c_it  = 100 * (log(it) - lag(log(it), 12)),
         c_ib  = -100 * (log(ib) - lag(log(ib), 12))) |>
  filter(!is.na(d_ntp))
cek <- max(abs(tpw$d_ntp - (tpw$c_it + tpw$c_ib)))
cat(sprintf("Cek identitas: max|dlogNTP - (dlogIt - dlogIb)| = %.3f poin log (kecil = pembulatan rilis)\n", cek))

dec <- tpw |>
  select(bulan, d_ntp, `Harga diterima (It)` = c_it, `Harga dibayar (Ib, tanda dibalik)` = c_ib) |>
  pivot_longer(-c(bulan, d_ntp), names_to = "komponen", values_to = "kontribusi")
p_dec <- ggplot(dec, aes(bulan)) +
  geom_col(aes(y = kontribusi, fill = komponen), width = 25) +
  geom_line(aes(y = d_ntp), linewidth = 0.8) +
  geom_hline(yintercept = 0) +
  scale_fill_manual(values = c("#1a9641", "#d7191c"), name = NULL) +
  labs(title = "Apa yang menggerakkan NTP Tanaman Pangan?",
       subtitle = "Perubahan tahunan (yoy, % log). Garis = NTP; batang = kontribusi It dan Ib",
       x = NULL, y = "% (log, yoy)") +
  theme_minimal(base_size = 10) + theme(legend.position = "bottom")
save_fig(p_dec, "04_ntp_tp_decomposition.png", 10, 5)

# Sub-komponen: padi vs palawija (It) dan konsumsi vs biaya produksi (Ib)
sub_long <- tp |>
  as_tibble() |>
  filter(series %in% c("it_padi", "it_palawija", "ib_konsumsi", "ib_bppbm", "ib_pupuk", "ib_upah")) |>
  mutate(kel = if_else(grepl("^it", series), "Harga diterima (It)", "Harga dibayar (Ib)"))
save_fig(ggplot(sub_long, aes(bulan, value, colour = series)) +
           geom_line() +
           facet_wrap(~ kel) +
           labs(title = "Sub-indeks Tanaman Pangan (2018=100)", x = NULL, y = NULL, colour = NULL) +
           theme_minimal(base_size = 10),
         "04_tp_subindex.png", 10, 4.5)

# Periode NTP turun: dominan karena It turun atau Ib naik?
tbl_driver <- tpw |>
  mutate(tahun = as.integer(format(as.Date(bulan), "%Y"))) |>
  group_by(tahun) |>
  summarise(dNTP = round(mean(d_ntp), 2), kontrib_It = round(mean(c_it), 2),
            kontrib_Ib = round(mean(c_ib), 2), .groups = "drop")
cat("Rata-rata perubahan yoy per tahun:\n"); print(tbl_driver)
write.csv(tbl_driver, file.path(TAB, "04_tp_drivers.csv"), row.names = FALSE)

# =============================================================================
# E. Interval prediksi konformal (dikalibrasi dari galat CV)
# =============================================================================
# Interval parametrik terlalu sempit (cakupan 80% hanya ~0,64-0,75). Alternatif:
# split-conformal sederhana. Skor = |galat| / sqrt(h) dikumpulkan per seri x model,
# kuantil (1-a) dengan koreksi sampel hingga -> interval = titik +/- q * sqrt(h).
cat("\n=== E. Interval konformal ===\n")
conf_q <- function(x, level) {
  x <- x[!is.na(x)]; n <- length(x)
  if (n < 5) return(NA_real_)
  sort(x)[min(n, ceiling((n + 1) * level))]
}
err_cv <- iv |>
  mutate(e = aktual - .mean, s = abs(e) / sqrt(h)) |>
  group_by(series) |>
  mutate(bagian = if_else(.id <= median(unique(.id)), "kalibrasi", "uji")) |>
  ungroup()

# Validasi jujur: kalibrasi pada origin paruh awal, uji cakupan pada paruh akhir
q_kal <- err_cv |>
  filter(bagian == "kalibrasi") |>
  group_by(series, .model) |>
  summarise(q80 = conf_q(s, 0.80), q95 = conf_q(s, 0.95), .groups = "drop")
cov_cmp <- err_cv |>
  filter(bagian == "uji") |>
  inner_join(q_kal, by = c("series", ".model")) |>
  filter(!is.na(q80)) |>
  group_by(.model) |>
  summarise(param80 = mean(aktual >= lo80 & aktual <= hi80),
            konformal80 = mean(abs(e) <= q80 * sqrt(h)),
            param95 = mean(aktual >= lo95 & aktual <= hi95),
            konformal95 = mean(abs(e) <= q95 * sqrt(h)),
            n = n(), .groups = "drop") |>
  mutate(across(where(is.double), ~ round(.x, 3)))
cat("Cakupan pada origin paruh akhir (out-of-sample), parametrik vs konformal:\n")
print(cov_cmp)
write.csv(cov_cmp, file.path(TAB, "04_conformal_coverage.csv"), row.names = FALSE)

# Kuantil final dari semua origin -> tempel ke ramalan
q_all <- err_cv |>
  group_by(series, .model) |>
  summarise(q80 = conf_q(s, 0.80), q95 = conf_q(s, 0.95), .groups = "drop")
fc_tbl <- fc_tbl |>
  mutate(h = as.integer(bulan - last_obs)) |>
  left_join(q_all, by = c("series", "model" = ".model")) |>
  mutate(conf_lo80 = mean - q80 * sqrt(h), conf_hi80 = mean + q80 * sqrt(h),
         conf_lo95 = mean - q95 * sqrt(h), conf_hi95 = mean + q95 * sqrt(h)) |>
  select(-q80, -q95)
write.csv(fc_tbl, file.path(TAB, "04_forecast_all_models.csv"), row.names = FALSE)
fc_tbl |>
  filter(is_best, bulan == max(bulan)) |>
  transmute(seri, best_model, mean = round(mean, 1),
            PI80_param = sprintf("[%.1f; %.1f]", lo80, hi80),
            PI80_konformal = sprintf("[%.1f; %.1f]", conf_lo80, conf_hi80)) |>
  print()

# =============================================================================
# Simpan
# =============================================================================
saveRDS(list(forecast = fc_tbl, best = best, accuracy = acc, accuracy_h = acc_h,
             coverage = coverage, conformal_coverage = cov_cmp, dm = dm, features = feat, spec = spec_best,
             tp_decomp = tpw, last_obs = last_obs),
        "data/processed/ntp_forecast.rds")
cat("\nSelesai. Gambar di output/figures/04_*.png, tabel di output/tables/04_*.csv\n")
