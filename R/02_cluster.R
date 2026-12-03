# =============================================================================
# Jabar Development Atlas — 02_cluster.R
# Tipologi pembangunan 27 kab/kota Jawa Barat dengan tiga sudut pandang:
#   A. Tipologi kondisi   : PCA -> Ward, pemilihan k (silhouette, CH, gap),
#                           stabilitas bootstrap (Jaccard), uji robust (PAM, k-means)
#   B. Tipologi lintasan  : longitudinal k-means atas perubahan IPM, P0, TPT 2020-2025
#   C. Regionalisasi      : SKATER (klaster yang wajib bersebelahan) + Moran's I
#
# Input : data/processed/panel_wide.rds, data/processed/jabar_adm2.rds (dari 01_clean.R)
# Output: data/processed/clusters.rds, data/processed/cluster_models.rds,
#         output/figures/02_*.png, output/tables/02_*.csv
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(purrr)
  library(ggplot2)
  library(sf)
  library(cluster)
  library(factoextra)
  library(fpc)
  library(spdep)
})

set.seed(2026)
FIG <- "output/figures"; TAB <- "output/tables"
dir.create(FIG, showWarnings = FALSE, recursive = TRUE)
dir.create(TAB, showWarnings = FALSE, recursive = TRUE)

panel <- readRDS("data/processed/panel_wide.rds") |> filter(kode != "3200")
peta  <- readRDS("data/processed/jabar_adm2.rds") |> arrange(kode)

save_fig <- function(p, name, w = 8, h = 6) {
  ggsave(file.path(FIG, name), p, width = w, height = h, dpi = 300, bg = "white")
}
pal <- "Set2"

# Peta klaster (vektor cl harus berurutan sesuai kode)
lab_pts <- peta |>
  st_geometry() |>
  st_transform(32748) |>
  st_point_on_surface() |>
  st_transform(4326)
lab_pts <- tibble(label = sub("^Kota ", "Kt. ", peta$nama),
                  X = st_coordinates(lab_pts)[, 1], Y = st_coordinates(lab_pts)[, 2])

map_cluster <- function(cl, judul, subjudul = NULL) {
  peta |>
    mutate(cluster = factor(cl)) |>
    ggplot() +
    geom_sf(aes(fill = cluster), colour = "white", linewidth = 0.3) +
    geom_text(data = lab_pts, aes(X, Y, label = label), inherit.aes = FALSE, size = 1.9, colour = "grey15") +
    scale_fill_brewer(palette = pal, name = "Klaster") +
    labs(title = judul, subtitle = subjudul, x = NULL, y = NULL) +
    theme_minimal(base_size = 10) +
    theme(axis.text = element_blank(), panel.grid = element_blank())
}

# R^2 partisi: proporsi variasi antar-klaster
r2_partition <- function(Z, cl) {
  tot <- sum(scale(Z, scale = FALSE)^2)
  w   <- sum(map_dbl(split(seq_len(nrow(Z)), cl),
                     ~ sum(scale(Z[.x, , drop = FALSE], scale = FALSE)^2)))
  1 - w / tot
}

# =============================================================================
# A. TIPOLOGI KONDISI (rata-rata 2023-2025)
# =============================================================================
cat("\n=== A. Tipologi kondisi (PCA + Ward) ===\n")

YEARS_X <- 2023:2025          # rata-rata 3 tahun -> redam noise estimasi Susenas/Sakernas
vars <- c("uhh", "hls", "rls", "pengeluaran", "p0", "pdrb_kapita",
          "gini", "tpt", "tpak", "kepadatan")
# IPM sengaja tidak dimasukkan: IPM = fungsi dari uhh/hls/rls/pengeluaran (double counting)

X_raw <- panel |>
  filter(tahun %in% YEARS_X) |>
  group_by(kode, nama, jenis) |>
  summarise(across(all_of(vars), ~ mean(.x, na.rm = TRUE)), .groups = "drop") |>
  arrange(kode)
stopifnot(nrow(X_raw) == 27, !anyNA(X_raw[vars]), identical(X_raw$kode, peta$kode))

X <- X_raw |>
  mutate(across(c(pengeluaran, pdrb_kapita, kepadatan), log)) |>  # variabel menceng kanan
  select(all_of(vars)) |>
  as.matrix() |>
  scale()
rownames(X) <- X_raw$nama

# --- PCA ---------------------------------------------------------------------
pca  <- prcomp(X, center = FALSE, scale. = FALSE)
vexp <- pca$sdev^2 / sum(pca$sdev^2)
n_pc <- which(cumsum(vexp) >= 0.80)[1]
cat(sprintf("PC dipakai: %d (kumulatif %.1f%%; eigen>1: %d PC)\n",
            n_pc, 100 * cumsum(vexp)[n_pc], sum(pca$sdev^2 > 1)))
loadings <- round(pca$rotation[, 1:n_pc], 3)
print(loadings)
write.csv(loadings, file.path(TAB, "02_pca_loadings.csv"))
scores <- pca$x[, 1:n_pc, drop = FALSE]

# --- Ward + pemilihan k ------------------------------------------------------
d  <- dist(scores)
hc <- hclust(d, method = "ward.D2")

ksel <- map_dfr(2:6, function(k) {
  cl <- cutree(hc, k)
  tibble(k = k,
         silhouette = mean(silhouette(cl, d)[, 3]),
         calinski   = calinhara(scores, cl),
         r2         = r2_partition(scores, cl),
         min_size   = min(table(cl)))
})
gap <- clusGap(scores, K.max = 6, B = 500,
               FUNcluster = function(x, k) list(cluster = cutree(hclust(dist(x), "ward.D2"), k)))
k_gap <- maxSE(gap$Tab[, "gap"], gap$Tab[, "SE.sim"], method = "firstSEmax")
ksel <- ksel |> mutate(gap = gap$Tab[k, "gap"])
print(ksel)
cat("k menurut gap statistic (firstSEmax):", k_gap, "\n")

# Aturan: silhouette tertinggi di antara k dengan klaster terkecil >= 3 anggota
K <- ksel |> filter(min_size >= 3) |> slice_max(silhouette, n = 1) |> pull(k)
cat("k terpilih:", K, "\n")
write.csv(ksel, file.path(TAB, "02_k_selection.csv"), row.names = FALSE)

# --- Stabilitas bootstrap (Hennig 2007) ---------------------------------------
cb <- clusterboot(scores, B = 500, bootmethod = "boot", clustermethod = hclustCBI,
                  method = "ward.D2", k = K, scaling = FALSE, count = FALSE, seed = 2026)
cl_ward <- cb$result$partition
stab <- tibble(cluster = seq_len(K), n = as.integer(table(cl_ward)),
               jaccard = round(cb$bootmean, 3), larut = cb$bootbrd) |>
  mutate(status = case_when(jaccard >= 0.85 ~ "sangat stabil",
                            jaccard >= 0.75 ~ "stabil",
                            jaccard >= 0.60 ~ "ada pola, keanggotaan goyah",
                            TRUE ~ "tidak stabil"))
print(stab)
write.csv(stab, file.path(TAB, "02_stability.csv"), row.names = FALSE)

# --- Robustness: metode lain pada k yang sama ----------------------------------
ari <- function(a, b) cluster.stats(d, a, alt.clustering = b)$corrected.rand
km  <- kmeans(scores, centers = K, nstart = 200, iter.max = 100)$cluster
pm  <- pam(d, K)$clustering
hc_raw <- cutree(hclust(dist(X), "ward.D2"), K)
robust <- tibble(
  pembanding = c("k-means (PC)", "PAM (PC)", "Ward tanpa PCA (10 variabel)"),
  ARI = round(c(ari(cl_ward, km), ari(cl_ward, pm), ari(cl_ward, hc_raw)), 3)
)
print(robust)
write.csv(robust, file.path(TAB, "02_robustness.csv"), row.names = FALSE)

# --- Profil klaster -----------------------------------------------------------
profile <- X_raw |>
  mutate(cluster = cl_ward) |>
  group_by(cluster) |>
  summarise(n = n(),
            across(all_of(vars), ~ round(mean(.x), 2)),
            anggota = paste(nama, collapse = ", "), .groups = "drop")
print(profile |> select(-anggota), width = Inf)
cat("\nAnggota:\n"); walk2(profile$cluster, profile$anggota, ~ cat(sprintf("  K%d: %s\n", .x, .y)))
write.csv(profile, file.path(TAB, "02_cluster_profile.csv"), row.names = FALSE)

# Siapa yang jadi klaster tunggal (outlier) saat k >= 3?
cat("\nKlaster beranggota 1 pada k >= 3:\n")
for (k in 3:6) {
  cl <- cutree(hc, k); tb <- table(cl)
  cat(sprintf("  k=%d: %s\n", k, paste(X_raw$nama[cl %in% as.integer(names(tb)[tb == 1])], collapse = ", ")))
}

# --- A2. Tipologi dua tingkat: pecah klaster terbesar ---------------------------
# k=2 memisahkan "perkotaan" vs "non-perkotaan". Diferensiasi kebijakan justru ada
# di dalam kelompok besar, jadi kelompok itu di-PCA & di-cluster ulang (z-score ulang
# di dalam kelompok supaya variasi internal terlihat).
cat("\n=== A2. Sub-tipologi di dalam klaster terbesar ===\n")
big  <- as.integer(names(which.max(table(cl_ward))))
idx1 <- which(cl_ward == big)
X1   <- scale(X[idx1, ])
pca1 <- prcomp(X1, center = FALSE, scale. = FALSE)
v1   <- pca1$sdev^2 / sum(pca1$sdev^2)
n1   <- which(cumsum(v1) >= 0.80)[1]
S1   <- pca1$x[, 1:n1, drop = FALSE]
d1   <- dist(S1)
hc1  <- hclust(d1, "ward.D2")
cat(sprintf("n = %d, PC dipakai: %d (%.1f%%)\n", length(idx1), n1, 100 * cumsum(v1)[n1]))
print(round(pca1$rotation[, 1:min(3, n1)], 3))

ksel1 <- map_dfr(2:5, function(k) {
  cl <- cutree(hc1, k)
  tibble(k = k, silhouette = mean(silhouette(cl, d1)[, 3]),
         calinski = calinhara(S1, cl), min_size = min(table(cl)))
})
print(ksel1)
K1 <- ksel1 |> filter(min_size >= 3) |> slice_max(silhouette, n = 1) |> pull(k)
cb1 <- clusterboot(S1, B = 500, bootmethod = "boot", clustermethod = hclustCBI,
                   method = "ward.D2", k = K1, scaling = FALSE, count = FALSE, seed = 2026)
sub_cl <- cb1$result$partition
cat("k sub-tipologi:", K1, " | Jaccard:", paste(round(cb1$bootmean, 3), collapse = ", "), "\n")

tipe <- paste0("K", cl_ward)
tipe[idx1] <- paste0("K", big, letters[sub_cl])
profile2 <- X_raw |>
  mutate(tipe = tipe) |>
  group_by(tipe) |>
  summarise(n = n(), across(all_of(vars), ~ round(mean(.x), 2)),
            anggota = paste(nama, collapse = ", "), .groups = "drop")
print(profile2 |> select(-anggota), width = Inf)
walk2(profile2$tipe, profile2$anggota, ~ cat(sprintf("  %s: %s\n", .x, .y)))
write.csv(profile2, file.path(TAB, "02_typology_2level.csv"), row.names = FALSE)

# Nama tipe (ditetapkan dari profil hasil run 3 Des 2026; dicek agar tidak tertukar bila data berubah)
nama_tipe <- c(K2  = "Inti metropolitan",
               K1a = "Koridor industri",
               K1b = "Perdesaan agraris",
               K1c = "Transisi semi-urban")
cek <- c("Kota Bandung" = "K2", "Karawang" = "K1a", "Garut" = "K1b", "Sumedang" = "K1c")
if (!all(tipe[match(names(cek), X_raw$nama)] == cek) || !setequal(unique(tipe), names(nama_tipe)))
  warning("Komposisi tipe berubah — periksa ulang nama_tipe sebelum dipakai di dashboard!")

zprof2 <- as_tibble(X) |>
  mutate(tipe = tipe) |>
  pivot_longer(-tipe, names_to = "var", values_to = "z") |>
  group_by(tipe, var) |>
  summarise(z = mean(z), .groups = "drop")
save_fig(ggplot(zprof2, aes(var, tipe, fill = z)) +
           geom_tile(colour = "white") +
           geom_text(aes(label = sprintf("%.1f", z)), size = 3) +
           scale_fill_gradient2(low = "#b2182b", mid = "white", high = "#2166ac") +
           labs(title = "Profil tipologi dua tingkat (z-score, 27 kab/kota)", x = NULL, y = NULL) +
           theme_minimal() + theme(axis.text.x = element_text(angle = 35, hjust = 1)),
         "02_profile_heatmap_2level.png", 9, 4.5)
save_fig(map_cluster(tipe, "Tipologi pembangunan dua tingkat", "Ward pada skor PC, rata-rata 2023–2025"),
         "02_map_typology.png", 8, 6.5)

# --- Gambar A -----------------------------------------------------------------
save_fig(fviz_eig(pca, addlabels = TRUE, ncp = 8) + labs(title = "Scree plot PCA"),
         "02_scree.png", 7, 4.5)
save_fig(fviz_pca_biplot(pca, habillage = factor(cl_ward), repel = TRUE, labelsize = 3,
                         col.var = "grey25", addEllipses = FALSE) +
           scale_colour_brewer(palette = pal) +
           labs(title = "Biplot PCA — 27 kab/kota (rata-rata 2023–2025)"),
         "02_biplot.png", 10, 8)
save_fig(fviz_dend(hc, k = K, rect = TRUE, horiz = TRUE, cex = 0.6,
                   k_colors = RColorBrewer::brewer.pal(max(3, K), pal)[1:K]) +
           labs(title = "Dendrogram Ward.D2 (skor PC)"),
         "02_dendrogram.png", 8, 8)
save_fig(fviz_silhouette(silhouette(cl_ward, d), print.summary = FALSE) +
           scale_fill_brewer(palette = pal) + scale_colour_brewer(palette = pal),
         "02_silhouette.png", 8, 4.5)

zprof <- as_tibble(X) |>
  mutate(cluster = factor(cl_ward)) |>
  pivot_longer(-cluster, names_to = "var", values_to = "z") |>
  group_by(cluster, var) |>
  summarise(z = mean(z), .groups = "drop")
save_fig(ggplot(zprof, aes(var, cluster, fill = z)) +
           geom_tile(colour = "white") +
           geom_text(aes(label = sprintf("%.1f", z)), size = 3) +
           scale_fill_gradient2(low = "#b2182b", mid = "white", high = "#2166ac") +
           labs(title = "Profil klaster (rata-rata z-score)", x = NULL, y = "Klaster") +
           theme_minimal() + theme(axis.text.x = element_text(angle = 35, hjust = 1)),
         "02_profile_heatmap.png", 9, 4)
save_fig(map_cluster(cl_ward, "Tipologi kondisi pembangunan", "PCA + Ward, rata-rata 2023–2025"),
         "02_map_ward.png", 8, 6.5)

# =============================================================================
# B. TIPOLOGI LINTASAN 2020-2025 (longitudinal k-means)
# =============================================================================
cat("\n=== B. Tipologi lintasan 2020-2025 ===\n")
TRAJ_YEARS <- 2020:2025
traj_vars  <- c("ipm", "p0", "tpt")

traj <- panel |>
  filter(tahun %in% TRAJ_YEARS) |>
  select(kode, nama, tahun, all_of(traj_vars)) |>
  pivot_longer(all_of(traj_vars), names_to = "var") |>
  group_by(kode, var) |>
  arrange(tahun, .by_group = TRUE) |>
  mutate(delta = value - first(value)) |>      # perubahan relatif terhadap 2020
  ungroup()
stopifnot(!anyNA(traj$value))

sd_delta <- traj |> filter(tahun > 2020) |> group_by(var) |> summarise(s = sd(delta))
traj <- traj |> left_join(sd_delta, by = "var") |> mutate(z = delta / s)

M <- traj |>
  filter(tahun > 2020) |>
  mutate(col = paste(var, tahun, sep = "_")) |>
  select(kode, nama, col, z) |>
  pivot_wider(names_from = col, values_from = z) |>
  arrange(kode)
Mm <- as.matrix(M[, -(1:2)]); rownames(Mm) <- M$nama
dM <- dist(Mm)

ksel_t <- map_dfr(2:5, function(k) {
  fit <- kmeans(Mm, centers = k, nstart = 200, iter.max = 100)
  tibble(k = k, silhouette = mean(silhouette(fit$cluster, dM)[, 3]),
         calinski = calinhara(Mm, fit$cluster), min_size = min(fit$size))
})
print(ksel_t)
K_t <- ksel_t |> filter(min_size >= 3) |> slice_max(silhouette, n = 1) |> pull(k)
cat("k lintasan terpilih:", K_t, "\n")
km_t <- kmeans(Mm, centers = K_t, nstart = 500, iter.max = 100)
# label deterministik: T1 = klaster terbesar
cl_traj <- match(km_t$cluster, order(-km_t$size)); names(cl_traj) <- names(km_t$cluster)
write.csv(ksel_t, file.path(TAB, "02_k_selection_traj.csv"), row.names = FALSE)

traj_prof <- traj |>
  left_join(tibble(kode = M$kode, cluster = cl_traj), by = "kode") |>
  filter(tahun == max(TRAJ_YEARS)) |>
  group_by(cluster, var) |>
  summarise(mean_delta = round(mean(delta), 2), .groups = "drop") |>
  pivot_wider(names_from = var, values_from = mean_delta, names_prefix = "d_") |>
  left_join(tibble(cluster = cl_traj, nama = M$nama) |>
              group_by(cluster) |>
              summarise(n = n(), anggota = paste(nama, collapse = ", ")), by = "cluster")
cat("Perubahan 2020->2025 per klaster lintasan:\n"); print(traj_prof |> select(-anggota))
walk2(traj_prof$cluster, traj_prof$anggota, ~ cat(sprintf("  T%d: %s\n", .x, .y)))
write.csv(traj_prof, file.path(TAB, "02_traj_profile.csv"), row.names = FALSE)

traj_plot <- traj |>
  left_join(tibble(kode = M$kode, cluster = factor(cl_traj)), by = "kode") |>
  mutate(var = recode(var, ipm = "Δ IPM (poin)", p0 = "Δ Kemiskinan P0 (poin %)",
                      tpt = "Δ Pengangguran TPT (poin %)"))
save_fig(ggplot(traj_plot, aes(tahun, delta, group = kode, colour = cluster)) +
           geom_hline(yintercept = 0, colour = "grey70") +
           geom_line(alpha = 0.35) +
           stat_summary(aes(group = cluster), fun = mean, geom = "line", linewidth = 1.4) +
           facet_wrap(~ var, scales = "free_y") +
           scale_colour_brewer(palette = pal, name = "Lintasan") +
           labs(title = "Lintasan pembangunan 2020–2025 (perubahan terhadap 2020)",
                x = NULL, y = NULL) +
           theme_minimal(base_size = 10),
         "02_trajectories.png", 11, 4.5)
save_fig(map_cluster(cl_traj, "Tipologi lintasan 2020–2025", "Longitudinal k-means: ΔIPM, ΔP0, ΔTPT"),
         "02_map_traj.png", 8, 6.5)

# Apakah lintasan terkait dengan kondisi awal? (tabulasi silang)
cat("\nTabulasi silang tipologi kondisi (baris) x lintasan (kolom):\n")
print(table(kondisi = cl_ward, lintasan = cl_traj))

# =============================================================================
# C. REGIONALISASI SKATER + AUTOKORELASI SPASIAL
# =============================================================================
cat("\n=== C. Regionalisasi spasial (SKATER) ===\n")
peta_m <- st_transform(peta, 32748)
nb <- poly2nb(peta_m, queen = TRUE, snap = 500)   # snap 500 m: tutup celah akibat simplifikasi
comp <- n.comp.nb(nb)
if (comp$nc > 1) {
  cat("Graf tetangga terpecah (", comp$nc, " komponen) -> tambahkan 1 tetangga terdekat\n")
  nb <- union.nb(nb, knn2nb(knearneigh(st_coordinates(st_centroid(peta_m)), k = 1)))
}
print(summary(card(nb)))

# Moran's I pada PC1 (apakah kondisi pembangunan mengelompok secara spasial?)
lw <- nb2listw(nb, style = "W")
mor <- moran.mc(scores[, 1], lw, nsim = 9999)
cat(sprintf("Moran's I PC1 = %.3f, p (permutasi) = %.4f\n", mor$statistic, mor$p.value))
mor2 <- if (n_pc >= 2) moran.mc(scores[, 2], lw, nsim = 9999) else NULL
if (!is.null(mor2)) cat(sprintf("Moran's I PC2 = %.3f, p = %.4f\n", mor2$statistic, mor2$p.value))

costs <- nbcosts(nb, scores)
lw_c  <- nb2listw(nb, costs, style = "B")
mst   <- mstree(lw_c)
# Jumlah region dipilih sendiri (k=2 terlalu kasar untuk regionalisasi):
# silhouette tertinggi, tiap region minimal 3 kab/kota
sk_all <- map(3:7, ~ skater(edges = mst[, 1:2], data = scores, ncuts = .x - 1, crit = 3))
ksel_sk <- map2_dfr(sk_all, 3:7, function(s, k) {
  tibble(k = k, R2 = r2_partition(scores, s$groups),
         silhouette = mean(silhouette(s$groups, d)[, 3]),
         min_size = min(table(s$groups)))
})
print(ksel_sk)
K_sk  <- ksel_sk |> slice_max(silhouette, n = 1) |> pull(k)
sk    <- sk_all[[K_sk - 2]]
cl_sk <- sk$groups
cat("Jumlah region SKATER:", K_sk, "\n")
write.csv(ksel_sk, file.path(TAB, "02_k_selection_skater.csv"), row.names = FALSE)

price <- tibble(
  partisi = c("Ward (bebas lokasi)", "SKATER (wajib bersebelahan)"),
  R2 = round(c(r2_partition(scores, cl_ward), r2_partition(scores, cl_sk)), 3),
  silhouette = round(c(mean(silhouette(cl_ward, d)[, 3]), mean(silhouette(cl_sk, d)[, 3])), 3)
)
print(price)
cat(sprintf("ARI Ward vs SKATER = %.3f\n", ari(cl_ward, cl_sk)))
write.csv(price, file.path(TAB, "02_skater_vs_ward.csv"), row.names = FALSE)

walk(sort(unique(cl_sk)), ~ cat(sprintf("  R%d: %s\n", .x, paste(X_raw$nama[cl_sk == .x], collapse = ", "))))
save_fig(map_cluster(cl_sk, "Regionalisasi SKATER", sprintf("%d wilayah bersebelahan, skor PC 2023–2025", K_sk)),
         "02_map_skater.png", 8, 6.5)

# =============================================================================
# Simpan
# =============================================================================
clusters <- X_raw |>
  select(kode, nama, jenis) |>
  mutate(cluster_kondisi = cl_ward,
         tipologi = tipe,
         tipologi_nama = unname(nama_tipe[tipe]),
         cluster_lintasan = cl_traj[match(kode, M$kode)],
         region_skater = cl_sk,
         PC1 = scores[, 1],
         PC2 = if (n_pc >= 2) scores[, 2] else NA_real_)
saveRDS(clusters, "data/processed/clusters.rds")
saveRDS(list(pca = pca, n_pc = n_pc, hc = hc, K = K, ksel = ksel, gap = gap, boot = stab,
             robust = robust, pca_sub = pca1, hc_sub = hc1, K_sub = K1,
             K_skater = K_sk, km_traj = km_t, K_traj = K_t, skater = sk, nb = nb,
             moran_pc1 = mor, vars = vars, years = YEARS_X),
        "data/processed/cluster_models.rds")
write.csv(clusters, file.path(TAB, "02_cluster_assignments.csv"), row.names = FALSE)

cat("\nSelesai. Gambar di output/figures/02_*.png, tabel di output/tables/02_*.csv\n")
