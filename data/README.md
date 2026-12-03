# Data checklist — Jabar Development Atlas

Unit: 27 kabupaten/kota Jawa Barat. Periode target: 2015–2024 (ambil sampai tahun terbaru yang ada).
Simpan file Excel/CSV **apa adanya** dari BPS ke folder yang ditunjuk. Jangan dirapikan manual —
merapikan adalah tugas `R/01_clean.R`, dan itu bagian dari portofolio.

## Wajib

| # | Data | Tabel di jabar.bps.go.id (Tabel Statistik) | Folder | Catatan |
|---|------|------------------------------------------|--------|---------|
| 1 | Komponen IPM per kab/kota: UHH, HLS, RLS, pengeluaran per kapita disesuaikan | "[Metode Baru] Komponen IPM menurut Kabupaten/Kota di Jawa Barat" | `raw/ipm/` | Satu tabel memuat keempat komponen. Unduh semua tahun sekaligus hari yang sama (BPS bisa merevisi tahun lama). |
| 2 | IPM per kab/kota | "[Metode Baru] Indeks Pembangunan Manusia menurut Kabupaten/Kota" | `raw/ipm/` | Dipakai untuk validasi: IPM dihitung ulang dari tabel #1 lalu dibandingkan. |
| 3 | Persentase penduduk miskin (P0) per kab/kota | "Persentase Penduduk Miskin menurut Kabupaten/Kota" | `raw/kemiskinan/` | Angka Maret. Kalau tersedia, ambil juga P1 (kedalaman) dan garis kemiskinan. |
| 4 | Tingkat Pengangguran Terbuka per kab/kota | "Tingkat Pengangguran Terbuka (TPT) menurut Kabupaten/Kota" | `raw/tpt/` | Hanya Sakernas **Agustus** yang sampai level kab/kota. |
| 5 | Jumlah penduduk per kab/kota | "Jumlah Penduduk menurut Kabupaten/Kota" | `raw/penduduk/` | Untuk bobot (rata-rata tertimbang provinsi, peta, dashboard). |
| 6 | NTP Jawa Barat bulanan | "Nilai Tukar Petani (NTP) Jawa Barat" (bulanan, 2018=100) | `raw/ntp/` | Ambil Jan 2020 – bulan terbaru. Kalau ada, sertakan NTP per subsektor (tanaman pangan, hortikultura, perkebunan rakyat, peternakan, perikanan). |

## Opsional (menambah kekuatan klaster)

| # | Data | Folder | Catatan |
|---|------|--------|---------|
| 7 | PDRB per kapita ADHK per kab/kota | `raw/pdrb/` | Ekonomi riil, melengkapi indikator sosial. |
| 8 | Gini ratio per kab/kota | `raw/kemiskinan/` | Kalau tidak ada di level kab/kota, lewati. |

## Peta

| # | Data | Folder | Catatan |
|---|------|--------|---------|
| 9 | Batas wilayah kab/kota | `raw/peta/` | GADM 4.1 kemungkinan belum memuat Pangandaran. Coba geoBoundaries (IDN, ADM2) dulu; atau salin `gadm41_IDN_2.json` dari project kemiskinan sebagai cadangan. |

## Jebakan yang sudah diketahui (ditangani di `01_clean.R`)

- **NTP ganti tahun dasar.** Rilis sampai 2019 memakai 2012=100, mulai 2020 memakai 2018=100. Dua seri ini tidak boleh disambung langsung — kita pakai seri 2018=100 saja.
- **NTP hanya mencakup 17 kabupaten** (wilayah pertanian), bukan kota. Jadi NTP adalah indikator provinsi, tidak dipetakan per kab/kota.
- **Pangandaran** baru ada sejak pemekaran 2012, jadi tahun-tahun awal bisa kosong.
- **Desimal koma dan tanda "-"** di Excel BPS dibaca sebagai NA dan dikonversi dengan benar.
