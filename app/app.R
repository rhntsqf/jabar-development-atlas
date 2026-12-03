# =============================================================================
# Jabar Development Atlas — Shiny app
# Data: app/data/atlas.rds (dibuat oleh R/05_prepare_app.R)
# Jalankan lokal: shiny::runApp("app")
# =============================================================================

library(shiny)
library(bslib)
library(leaflet)
library(sf)
library(dplyr)
library(tidyr)
library(ggplot2)
library(DT)
library(htmltools)

atlas <- readRDS("data/atlas.rds")
panel <- atlas$panel
peta  <- atlas$peta
kab   <- panel |> filter(kode != "3200")
prov  <- panel |> filter(kode == "3200")
cl    <- atlas$clusters

# ----------------------------------------------------------------------------
# Spesifikasi indikator
# ----------------------------------------------------------------------------
ind <- tibble::tribble(
  ~var,          ~label,                              ~unit,         ~good, ~logscale,
  "p0",          "Penduduk miskin (P0)",              "%",           FALSE, FALSE,
  "ipm",         "Indeks Pembangunan Manusia",        "",            TRUE,  FALSE,
  "uhh",         "Umur harapan hidup",                "tahun",       TRUE,  FALSE,
  "hls",         "Harapan lama sekolah",              "tahun",       TRUE,  FALSE,
  "rls",         "Rata-rata lama sekolah",            "tahun",       TRUE,  FALSE,
  "pengeluaran", "Pengeluaran per kapita",            "ribu Rp/th",  TRUE,  FALSE,
  "pdrb_kapita", "PDRB per kapita (ADHK 2010)",       "ribu Rp",     TRUE,  TRUE,
  "gini",        "Gini ratio",                        "",            FALSE, FALSE,
  "tpt",         "Pengangguran terbuka (TPT)",        "%",           FALSE, FALSE,
  "tpak",        "Partisipasi angkatan kerja (TPAK)", "%",           TRUE,  FALSE,
  "kepadatan",   "Kepadatan penduduk",                "jiwa/km²",    NA,    TRUE
)
ind_choices <- setNames(ind$var, ind$label)
ind_info <- function(v) ind[ind$var == v, ]
years_of <- function(v) sort(unique(kab$tahun[!is.na(kab[[v]])]))
fmt <- function(x, v) {
  d <- if (v %in% c("pengeluaran", "pdrb_kapita", "kepadatan")) 0 else if (v == "gini") 3 else 2
  formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ",")
}
latest <- function(v) {
  y <- max(prov$tahun[!is.na(prov[[v]])])
  list(tahun = y, nilai = prov[[v]][prov$tahun == y])
}

lisa_cols <- c("HH (hot spot)" = "#d7191c", "LL (cold spot)" = "#2c7bb6",
               "HL (outlier)" = "#fdae61", "LH (outlier)" = "#abd9e9",
               "Tidak signifikan" = "#e9e9e9")
lisa_vars <- c("Kemiskinan P0" = "p0", "IPM" = "ipm", "TPT" = "tpt", "Gini" = "gini",
               "PDRB per kapita (log)" = "pdrb_kapita", "Perubahan P0" = "d_p0",
               "Perubahan IPM" = "d_ipm", "Perubahan TPT" = "d_tpt")

typ_desc <- list(
  tipologi = HTML("<b>Tipologi kondisi</b> — PCA (3 komponen, 83% varians) atas 10 indikator rata-rata 2023–2025, lalu Ward.D2.
    Tingkat 1 memisahkan inti metropolitan (k=2; silhouette 0,51; Jaccard bootstrap ≥0,86). Tingkat 2 memecah 19 kab/kota sisanya.
    <br><br><b>K2 Inti metropolitan</b>: pendidikan & pengeluaran tertinggi, kemiskinan terendah, tetapi Gini & TPT tertinggi.
    <br><b>K1a Koridor industri</b>: PDRB per kapita melampaui kota, tetapi RLS rendah & kemiskinan 7,6% (Jaccard 0,57: pola, bukan kelompok kokoh).
    <br><b>K1b Perdesaan agraris</b>: kemiskinan & TPAK tertinggi, pengeluaran terendah.
    <br><b>K1c Transisi semi-urban</b>: pendidikan mendekati kota, pengangguran terendah."),
  lintasan = HTML("<b>Lintasan 2020–2025</b> — longitudinal k-means atas perubahan IPM, P0, dan TPT relatif terhadap 2020
    (silhouette 0,29: struktur lemah, baca sebagai kecenderungan). IPM naik ±3 poin di semua kelompok; perbedaannya ada pada
    kecepatan penurunan kemiskinan dan pemulihan pengangguran pascapandemi."),
  skater = HTML("<b>Regionalisasi SKATER</b> — klaster yang wajib bersebelahan (graf queen, minimum spanning tree).
    Hanya dua aglomerasi yang muncul sebagai region tersendiri: Bekasi–Depok dan Bandung Raya.
    Syarat bersebelahan menurunkan R² dari 0,59 (Ward) ke 0,39.")
)

theme_atlas <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 12),
        legend.position = "bottom", panel.grid.minor = element_blank())

base_map <- function() {
  leaflet(peta, options = leafletOptions(zoomSnap = 0.25)) |>
    addProviderTiles(providers$Esri.WorldGrayCanvas) |>  # basemap tanpa API key
    fitBounds(106.35, -7.85, 108.85, -5.9)
}
hover_lbl <- function(txt) lapply(txt, HTML)

# ----------------------------------------------------------------------------
# UI
# ----------------------------------------------------------------------------
vb <- function(title, v, sub, icon_txt, theme) {
  value_box(title = title, value = v, p(sub), theme = theme,
            showcase = span(icon_txt, style = "font-size:2rem"))
}
L <- list(p0 = latest("p0"), ipm = latest("ipm"), tpt = latest("tpt"))
ntp_last <- atlas$ntp_hist |> filter(series == "gabungan") |> slice_max(bulan, n = 1)

ui <- page_navbar(
  title = "Jabar Development Atlas",
  theme = bs_theme(version = 5, bootswatch = "flatly", primary = "#1b6b5f"),
  fillable = FALSE,

  nav_panel("Ringkasan",
    layout_column_wrap(width = 1/4,
      vb("Penduduk miskin", paste0(fmt(L$p0$nilai, "p0"), "%"), paste("Jawa Barat,", L$p0$tahun), "◐", "danger"),
      vb("IPM", fmt(L$ipm$nilai, "ipm"), paste("Jawa Barat,", L$ipm$tahun), "▲", "primary"),
      vb("Pengangguran terbuka", paste0(fmt(L$tpt$nilai, "tpt"), "%"), paste("Jawa Barat,", L$tpt$tahun), "◆", "warning"),
      vb("NTP Gabungan", fmt(ntp_last$value, "ipm"), format(ntp_last$bulan, "%b %Y"), "◎", "success")
    ),
    br(),
    layout_column_wrap(width = 1/3,
      card(card_header("1 · Kesenjangan menyempit, kemiskinan makin menggumpal"),
           p("Koefisien variasi P0 antar kab/kota turun signifikan setiap tahun (σ-konvergensi) dan daerah termiskin
              menurunkan kemiskinan lebih cepat (β = −0,010, p = 0,004). Namun Moran's I P0 naik dari 0,43 (2015) ke 0,52 (2026):
              sisa kemiskinan makin terkonsentrasi di sabuk timur — Cirebon, Majalengka, Indramayu menjadi hot spot 12 tahun berturut-turut.")),
      card(card_header("2 · PDRB tinggi ≠ sejahtera"),
           p("Koridor industri (Kab. Bogor, Purwakarta, Karawang) mencatat PDRB per kapita lebih tinggi dari rata-rata kota,
              tetapi rata-rata lama sekolahnya 8,3 tahun dan kemiskinannya 7,6%. Sebaliknya Kab. Bekasi berperilaku seperti kota,
              sementara Kota Tasikmalaya dan Kota Banjar lebih mirip kabupaten.")),
      card(card_header("3 · Pandemi menggeser peta pengangguran"),
           p("Moran's I TPT melonjak dari 0,40 (2019) ke 0,61 (2020) dan belum kembali. Hot spot pengangguran ada di koridor industri barat
              (Bogor–Karawang–Bekasi); selatan-timur yang agraris justru cold spot. Disparitas TPT tidak menyempit."))
    ),
    card(card_header("Tentang atlas ini"),
         p("Atlas ini memadukan tipologi multivariat, analisis spasial, dan peramalan untuk 27 kabupaten/kota Jawa Barat
            berbasis data resmi BPS. Gunakan menu di atas untuk menjelajah. Detail metode & sumber ada di tab Metodologi."))
  ),

  nav_panel("Peta indikator",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        selectInput("ind", "Indikator", ind_choices, selected = "p0"),
        sliderInput("yr", "Tahun", min = 2015, max = 2026, value = 2025, step = 1, sep = "",
                    animate = animationOptions(interval = 1200)),
        helpText("Skala warna tetap untuk semua tahun, sehingga perubahan antar-tahun bisa dibandingkan.",
                 "Klik wilayah untuk melihat profilnya."),
        helpText("IPM & komponennya memakai basis UHH SP2020 (mulai 2020). Penduduk 2018–2019 masih proyeksi SP2010.")
      ),
      layout_columns(col_widths = c(7, 5),
        card(full_screen = TRUE, card_header(textOutput("map_title")), leafletOutput("map_ind", height = 560)),
        card(card_header(textOutput("sel_name")),
             plotOutput("trend_plot", height = 260),
             tableOutput("profile_tbl"))
      )
    )
  ),

  nav_panel("Tipologi",
    layout_sidebar(
      sidebar = sidebar(width = 320,
        radioButtons("typ", "Pengelompokan",
                     c("Tipologi kondisi (2023–2025)" = "tipologi",
                       "Lintasan 2020–2025" = "lintasan",
                       "Regionalisasi SKATER" = "skater")),
        uiOutput("typ_text")
      ),
      layout_columns(col_widths = c(6, 6),
        card(full_screen = TRUE, leafletOutput("map_typ", height = 520)),
        card(full_screen = TRUE, plotOutput("typ_plot", height = 520))
      ),
      card(card_header("Anggota & nilai rata-rata 2023–2025"), DTOutput("typ_tbl"))
    )
  ),

  nav_panel("Hot spot",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        selectInput("lv", "Variabel", lisa_vars),
        selectInput("lp", "Tahun / periode", choices = NULL),
        checkboxInput("fdr", "Hanya yang lolos koreksi FDR", FALSE),
        helpText("LISA (Local Moran's I), 9.999 permutasi, bobot queen. Dengan hanya 27 wilayah,",
                 "tidak ada hasil lokal yang lolos koreksi FDR: baca peta ini sebagai eksplorasi.",
                 "Bukti yang lebih kuat: Moran's I global dan persistensi hot spot lintas tahun.")
      ),
      layout_columns(col_widths = c(6, 6),
        card(full_screen = TRUE, card_header(textOutput("lisa_title")), leafletOutput("map_lisa", height = 500)),
        card(full_screen = TRUE, card_header("Moran's I global dari tahun ke tahun"), plotOutput("moran_plot", height = 500))
      ),
      card(card_header("Persistensi hot/cold spot kemiskinan 2015–2026 (jumlah tahun)"), tableOutput("persist_tbl"))
    )
  ),

  nav_panel("Konvergensi",
    layout_sidebar(
      sidebar = sidebar(width = 280,
        radioButtons("cv_ind", "Indikator", c("Kemiskinan P0 (2015–2025)" = "p0", "IPM (2020–2025)" = "ipm")),
        helpText("β-konvergensi: kemiringan negatif berarti daerah yang awalnya tertinggal tumbuh lebih cepat.",
                 "σ-konvergensi: koefisien variasi antar kab/kota menurun.")
      ),
      layout_columns(col_widths = c(7, 5),
        card(full_screen = TRUE, plotOutput("beta_plot", height = 480)),
        card(card_header("Estimasi β (OLS vs model spasial)"), tableOutput("beta_tbl"),
             p(class = "small text-muted",
               "Half-life = waktu untuk menutup separuh kesenjangan, diekstrapolasi dari jendela 5–10 tahun: baca sebagai orde besaran."))
      ),
      card(full_screen = TRUE, plotOutput("sigma_plot", height = 300))
    )
  ),

  nav_panel("NTP & ramalan",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        selectInput("seri", "Seri NTP", setNames(names(atlas$lab_seri), atlas$lab_seri)),
        selectInput("mdl", "Model", c("Terbaik menurut CV" = "best", "COMBO", "ETS", "ARIMA", "THETA", "RW_drift", "SNAIVE")),
        radioButtons("pi", "Interval prediksi",
                     c("Konformal (terkalibrasi CV)" = "conf", "Parametrik model" = "param")),
        sliderInput("from", "Tampilkan sejak", min = 2018, max = 2026, value = 2021, step = 1, sep = ""),
        helpText("NTP > 100: harga yang diterima petani naik lebih cepat daripada harga yang dibayar (2018 = 100).")
      ),
      card(full_screen = TRUE, card_header(textOutput("fc_title")), plotOutput("fc_plot", height = 420)),
      layout_columns(col_widths = c(6, 6),
        card(card_header("Akurasi rolling-origin CV (MASE, h = 1–12)"), tableOutput("acc_tbl"),
             p(class = "small text-muted", "MASE < 1: lebih akurat dari naive musiman in-sample. Model terbaik ditebalkan.")),
        card(card_header("Cakupan interval pada origin paruh akhir"), tableOutput("cov_tbl"),
             p(class = "small text-muted", "Ideal 0,80 dan 0,95. Interval parametrik cenderung terlalu sempit."))
      ),
      card(full_screen = TRUE, card_header("Apa yang menggerakkan NTP Tanaman Pangan? (yoy, % log)"),
           plotOutput("dec_plot", height = 340))
    )
  ),

  nav_panel("Metodologi",
    card(
      h4("Data"),
      tags$ul(
        tags$li("BPS Provinsi Jawa Barat: IPM & komponen (UHH basis SP2010 dan SP2020), persentase penduduk miskin, TPT, TPAK, Gini ratio,
                 PDRB per kapita ADHK 2010, kependudukan, serta NTP bulanan per subsektor (2018 = 100)."),
        tags$li("Batas administrasi: geoBoundaries ADM2 Indonesia, disederhanakan (toleransi 150 m)."),
        tags$li("Validasi: IPM dihitung ulang dari komponen (selisih maks. 0,005), dua sumber TPT dicocokkan, jumlah penduduk 27 wilayah = provinsi,
                 NTP = It/Ib × 100.")
      ),
      h4("Metode"),
      tags$ul(
        tags$li("Tipologi: PCA + Ward.D2; k dipilih via silhouette, Calinski–Harabasz, dan gap statistic; stabilitas via bootstrap Jaccard (500×)."),
        tags$li("Lintasan: longitudinal k-means atas perubahan terstandar IPM, P0, TPT terhadap 2020."),
        tags$li("Spasial: Moran's I global & LISA (9.999 permutasi; queen dan kNN-4 sebagai uji robust); SKATER untuk regionalisasi."),
        tags$li("Konvergensi: β (OLS, SEM, SAR; uji LM robust) dan σ (tren koefisien variasi)."),
        tags$li("Peramalan: SNAIVE, RW-drift, ETS, ARIMA, Theta, dan kombinasi; rolling-origin CV (origin tiap 3 bulan, h = 1–12);
                 uji Diebold–Mariano dengan koreksi Harvey–Leybourne–Newbold; interval konformal dari galat CV.")
      ),
      h4("Referensi"),
      tags$ul(class = "small",
        tags$li("Anselin, L. (1995) 'Local indicators of spatial association—LISA', Geographical Analysis, 27(2), pp. 93–115."),
        tags$li("Assunção, R.M., Neves, M.C., Câmara, G. and da Costa Freitas, C. (2006) 'Efficient regionalization techniques for socio-economic geographical units using minimum spanning trees', International Journal of Geographical Information Science, 20(7), pp. 797–811."),
        tags$li("Barro, R.J. and Sala-i-Martin, X. (1992) 'Convergence', Journal of Political Economy, 100(2), pp. 223–251."),
        tags$li("Diebold, F.X. and Mariano, R.S. (1995) 'Comparing predictive accuracy', Journal of Business & Economic Statistics, 13(3), pp. 253–263."),
        tags$li("Harvey, D., Leybourne, S. and Newbold, P. (1997) 'Testing the equality of prediction mean squared errors', International Journal of Forecasting, 13(2), pp. 281–291."),
        tags$li("Hennig, C. (2007) 'Cluster-wise assessment of cluster stability', Computational Statistics & Data Analysis, 52(1), pp. 258–271."),
        tags$li("Hyndman, R.J. and Athanasopoulos, G. (2021) Forecasting: principles and practice. 3rd edn. Melbourne: OTexts."),
        tags$li("Runfola, D. et al. (2020) 'geoBoundaries: A global database of political administrative boundaries', PLoS ONE, 15(4), e0231866."),
        tags$li("Vovk, V., Gammerman, A. and Shafer, G. (2005) Algorithmic learning in a random world. New York: Springer.")
      ),
      p(class = "small text-muted", paste("Data dikemas:", format(atlas$dibuat, "%d %B %Y")),
        " · Kode: github.com/rhntsqf/jabar-development-atlas")
    )
  )
)

# ----------------------------------------------------------------------------
# Server
# ----------------------------------------------------------------------------
server <- function(input, output, session) {

  # ---------- Peta indikator ----------
  observeEvent(input$ind, {
    yy <- years_of(input$ind)
    updateSliderInput(session, "yr", min = min(yy), max = max(yy),
                      value = min(max(yy), max(2025, min(yy))))
  })

  sel <- reactiveVal("3273")
  observeEvent(input$map_ind_shape_click, sel(input$map_ind_shape_click$id))
  observeEvent(input$map_typ_shape_click, sel(input$map_typ_shape_click$id))

  ind_data <- reactive({
    req(input$ind, input$yr)
    v <- input$ind
    kab |> filter(tahun == input$yr) |> select(kode, nama, val = all_of(v))
  })

  output$map_title <- renderText({
    i <- ind_info(input$ind)
    paste0(i$label, if (nzchar(i$unit)) paste0(" (", i$unit, ")") else "", ", ", input$yr)
  })

  output$map_ind <- renderLeaflet({
    v <- input$ind; i <- ind_info(v)
    d <- peta |> left_join(ind_data() |> select(kode, val), by = "kode")
    req(any(!is.na(d$val)))
    tr <- if (i$logscale) log10 else identity
    dom <- tr(kab[[v]][!is.na(kab[[v]])])
    palname <- if (is.na(i$good)) "Purples" else if (i$good) "YlGnBu" else "YlOrRd"
    pal <- colorNumeric(palname, domain = dom, na.color = "#cccccc")
    lbl <- sprintf("<b>%s</b><br/>%s: %s %s", d$nama, i$label, fmt(d$val, v), i$unit)
    leg_vals <- pretty(range(dom), 5)
    leg_vals <- leg_vals[leg_vals >= min(dom) & leg_vals <= max(dom)]
    base_map() |>
      addPolygons(data = d, layerId = ~kode, fillColor = pal(tr(d$val)), fillOpacity = 0.85,
                  color = "white", weight = 1,
                  highlightOptions = highlightOptions(weight = 3, color = "#333", bringToFront = TRUE),
                  label = hover_lbl(lbl)) |>
      addLegend("bottomright", colors = pal(leg_vals),
                labels = fmt(if (i$logscale) 10^leg_vals else leg_vals, v),
                title = i$unit, opacity = 0.9)
  })

  output$sel_name <- renderText({
    r <- cl |> filter(kode == sel())
    paste0(r$nama, " — ", sub("^K\\w+ · ", "", r$tipologi))
  })

  output$trend_plot <- renderPlot({
    v <- input$ind; i <- ind_info(v)
    rng <- kab |> filter(!is.na(.data[[v]])) |> group_by(tahun) |>
      summarise(lo = min(.data[[v]]), hi = max(.data[[v]]), .groups = "drop")
    lines <- bind_rows(
      kab |> filter(kode == sel()) |> transmute(tahun, val = .data[[v]], who = cl$nama[cl$kode == sel()]),
      prov |> transmute(tahun, val = .data[[v]], who = "Jawa Barat")
    ) |> filter(!is.na(val))
    ggplot() +
      geom_ribbon(data = rng, aes(tahun, ymin = lo, ymax = hi), fill = "grey90") +
      geom_line(data = lines, aes(tahun, val, colour = who), linewidth = 1.1) +
      geom_point(data = lines, aes(tahun, val, colour = who), size = 1.8) +
      scale_colour_manual(values = c("#1b6b5f", "grey40") |> setNames(c(unique(lines$who[lines$who != "Jawa Barat"]), "Jawa Barat")),
                          name = NULL) +
      scale_x_continuous(breaks = function(l) seq(ceiling(l[1]), floor(l[2]), by = 2)) +
      labs(title = i$label, subtitle = "Pita abu-abu = rentang 27 kab/kota", x = NULL, y = i$unit) +
      theme_atlas
  })

  output$profile_tbl <- renderTable({
    k <- sel()
    rows <- lapply(seq_len(nrow(ind)), function(j) {
      v <- ind$var[j]; y <- max(years_of(v))
      d <- kab |> filter(tahun == y) |> select(kode, val = all_of(v))
      val <- d$val[d$kode == k]
      rk <- if (is.na(ind$good[j])) NA else
        rank(if (ind$good[j]) -d$val else d$val, ties.method = "min")[d$kode == k]
      data.frame(Indikator = ind$label[j], Tahun = as.character(y),
                 Nilai = fmt(val, v), `Peringkat (1 = terbaik)` = ifelse(is.na(rk), "–", paste0(rk, "/27")),
                 check.names = FALSE)
    })
    do.call(rbind, rows)
  }, striped = TRUE, spacing = "xs", width = "100%")

  # ---------- Tipologi ----------
  output$typ_text <- renderUI(typ_desc[[input$typ]])

  output$map_typ <- renderLeaflet({
    g <- input$typ
    d <- peta |> left_join(cl |> select(kode, grp = all_of(g)), by = "kode")
    lv <- sort(unique(d$grp))
    pal <- colorFactor(RColorBrewer::brewer.pal(max(3, length(lv)), "Set2")[seq_along(lv)], domain = lv)
    base_map() |>
      addPolygons(data = d, layerId = ~kode, fillColor = ~pal(grp), fillOpacity = 0.85,
                  color = "white", weight = 1,
                  highlightOptions = highlightOptions(weight = 3, color = "#333", bringToFront = TRUE),
                  label = hover_lbl(sprintf("<b>%s</b><br/>%s", d$nama, d$grp))) |>
      addLegend("bottomright", pal = pal, values = lv, title = NULL, opacity = 0.9)
  })

  output$typ_plot <- renderPlot({
    g <- input$typ
    if (g == "lintasan") {
      tr <- kab |> filter(tahun %in% 2020:2025) |>
        select(kode, tahun, ipm, p0, tpt) |>
        pivot_longer(c(ipm, p0, tpt), names_to = "var") |>
        group_by(kode, var) |> arrange(tahun, .by_group = TRUE) |>
        mutate(delta = value - first(value)) |> ungroup() |>
        left_join(cl |> select(kode, grp = lintasan), by = "kode") |>
        mutate(var = recode(var, ipm = "Δ IPM", p0 = "Δ P0 (poin %)", tpt = "Δ TPT (poin %)"))
      ggplot(tr, aes(tahun, delta, colour = grp)) +
        geom_hline(yintercept = 0, colour = "grey70") +
        geom_line(aes(group = kode), alpha = 0.3) +
        stat_summary(aes(group = grp), fun = mean, geom = "line", linewidth = 1.5) +
        facet_wrap(~ var, ncol = 1, scales = "free_y") +
        scale_colour_brewer(palette = "Set2", name = NULL) +
        labs(title = "Perubahan terhadap 2020", x = NULL, y = NULL) +
        guides(colour = guide_legend(ncol = 1)) +
        theme_atlas
    } else {
      z <- atlas$zprof |> filter(grouping == g) |>
        mutate(var = factor(var, levels = c("uhh", "hls", "rls", "pengeluaran", "pdrb_kapita",
                                            "p0", "gini", "tpt", "tpak", "kepadatan")),
               grp = paste0(grp, " (n=", n, ")"))
      ggplot(z, aes(var, grp, fill = z)) +
        geom_tile(colour = "white") +
        geom_text(aes(label = formatC(z, format = "f", digits = 1, decimal.mark = ",")), size = 3.6) +
        scale_fill_gradient2(low = "#b2182b", mid = "white", high = "#2166ac", limits = c(-2.5, 2.5),
                             oob = scales::squish, name = "z") +
        labs(title = "Profil rata-rata (z-score antar 27 kab/kota)", x = NULL, y = NULL) +
        theme_atlas + theme(axis.text.x = element_text(angle = 35, hjust = 1), legend.position = "right")
    }
  })

  output$typ_tbl <- renderDT({
    g <- input$typ
    d <- atlas$raw_prof |>
      transmute(Kelompok = .data[[g]], `Kab/Kota` = nama, UHH = round(uhh, 2), HLS = round(hls, 2),
                RLS = round(rls, 2), `Pengeluaran` = round(pengeluaran), `P0 (%)` = round(p0, 2),
                `PDRB/kapita` = round(pdrb_kapita), Gini = round(gini, 3), `TPT (%)` = round(tpt, 2),
                `TPAK (%)` = round(tpak, 2), Kepadatan = round(kepadatan)) |>
      arrange(Kelompok, `Kab/Kota`)
    datatable(d, rownames = FALSE, options = list(pageLength = 27, dom = "ft", scrollX = TRUE),
              class = "compact stripe")
  })

  # ---------- Hot spot ----------
  observeEvent(input$lv, {
    per <- atlas$lisa |> filter(var == input$lv) |> distinct(periode) |> pull(periode) |> sort()
    sel_p <- if ("2025" %in% per) "2025" else tail(per, 1)
    updateSelectInput(session, "lp", choices = per, selected = sel_p)
  })
  lisa_sel <- reactive({
    req(input$lp)
    d <- atlas$lisa |> filter(var == input$lv, periode == input$lp)
    if (isTRUE(input$fdr)) d <- d |> mutate(kelas = if_else(p_fdr < 0.05, kelas, "Tidak signifikan"))
    d
  })
  output$lisa_title <- renderText(paste(names(lisa_vars)[lisa_vars == input$lv], "·", input$lp))
  output$map_lisa <- renderLeaflet({
    d <- peta |> left_join(lisa_sel() |> select(kode, kelas, Ii, p), by = "kode")
    req(nrow(d) > 0, any(!is.na(d$kelas)))
    pal <- colorFactor(unname(lisa_cols), levels = names(lisa_cols))
    base_map() |>
      addPolygons(data = d, fillColor = ~pal(kelas), fillOpacity = 0.85, color = "white", weight = 1,
                  label = hover_lbl(sprintf("<b>%s</b><br/>%s<br/>I<sub>i</sub> = %.2f, p = %.3f",
                                            d$nama, d$kelas, d$Ii, d$p))) |>
      addLegend("bottomright", colors = unname(lisa_cols), labels = names(lisa_cols), opacity = 0.9)
  })
  output$moran_plot <- renderPlot({
    base_var <- sub("^d_", "", input$lv)
    m <- atlas$moran |> mutate(fokus = var == base_var)
    ggplot(m, aes(tahun, I, group = label)) +
      geom_hline(yintercept = -1 / 26, linetype = 2, colour = "grey60") +
      geom_line(aes(colour = fokus, linewidth = fokus)) +
      geom_point(aes(colour = fokus, shape = p < 0.05), size = 2.4) +
      geom_text(data = m |> group_by(label) |> slice_max(tahun, n = 1),
                aes(label = label, colour = fokus), hjust = -0.05, size = 3.4) +
      scale_colour_manual(values = c(`TRUE` = "#1b6b5f", `FALSE` = "grey70"), guide = "none") +
      scale_linewidth_manual(values = c(`TRUE` = 1.4, `FALSE` = 0.6), guide = "none") +
      scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1), name = "p < 0,05") +
      scale_x_continuous(breaks = seq(2015, 2026, 2), expand = expansion(mult = c(0.02, 0.28))) +
      labs(x = NULL, y = "Moran's I", subtitle = "Garis putus = E[I] tanpa autokorelasi") +
      theme_atlas
  })
  output$persist_tbl <- renderTable({
    atlas$persist |> transmute(`Kab/Kota` = nama, `Tahun sebagai hot spot (HH)` = tahun_HH,
                               `Tahun sebagai cold spot (LL)` = tahun_LL)
  }, striped = TRUE, spacing = "xs")

  # ---------- Konvergensi ----------
  output$beta_plot <- renderPlot({
    d <- atlas$conv |> filter(indikator == input$cv_ind)
    ggplot(d, aes(l0, g)) +
      geom_smooth(method = "lm", formula = y ~ x, colour = "grey30", fill = "grey88") +
      geom_point(aes(colour = tipologi), size = 3) +
      geom_text(aes(label = sub("^Kota ", "Kt. ", nama)), size = 3, vjust = -0.9, colour = "grey30") +
      scale_colour_brewer(palette = "Set2", name = NULL) +
      labs(title = paste0("β-konvergensi ", d$label[1], ", ", d$periode[1]),
           x = "log nilai awal", y = "pertumbuhan log per tahun") +
      guides(colour = guide_legend(nrow = 2)) +
      theme_atlas
  })
  output$beta_tbl <- renderTable({
    atlas$beta |> filter(indikator == input$cv_ind) |>
      transmute(Model = model, `β` = sprintf("%.4f", beta), p = sprintf("%.4f", p),
                `ρ / λ` = ifelse(is.na(spasial), "–", sprintf("%.2f", spasial)),
                AIC = sprintf("%.1f", AIC), `Half-life (th)` = sprintf("%.0f", half_life))
  }, striped = TRUE, spacing = "xs")
  output$sigma_plot <- renderPlot({
    ggplot(atlas$sigma, aes(tahun, cv, colour = ind)) +
      geom_line(linewidth = 1) + geom_point() +
      scale_x_continuous(breaks = 2015:2026) +
      scale_colour_brewer(palette = "Dark2", name = NULL) +
      labs(title = "σ-konvergensi: koefisien variasi antar 27 kab/kota", x = NULL, y = "CV") +
      theme_atlas
  })

  # ---------- NTP ----------
  best_of <- reactive(atlas$ntp_best$best_model[atlas$ntp_best$series == input$seri])
  mdl_use <- reactive(if (input$mdl == "best") best_of() else input$mdl)
  output$fc_title <- renderText(paste0(atlas$lab_seri[[input$seri]], " — ramalan ", mdl_use(),
                                       if (input$mdl == "best") " (terbaik menurut CV)" else "",
                                       " s.d. Desember 2027"))
  output$fc_plot <- renderPlot({
    h <- atlas$ntp_hist |> filter(series == input$seri, bulan >= as.Date(paste0(input$from, "-01-01")))
    f <- atlas$ntp_fc |> filter(series == input$seri, model == mdl_use())
    if (input$pi == "conf") f <- f |> mutate(lo80 = conf_lo80, hi80 = conf_hi80, lo95 = conf_lo95, hi95 = conf_hi95)
    ggplot() +
      geom_hline(yintercept = 100, linetype = 2, colour = "grey60") +
      geom_ribbon(data = f, aes(bulan, ymin = lo95, ymax = hi95), fill = "#fdae61", alpha = 0.3) +
      geom_ribbon(data = f, aes(bulan, ymin = lo80, ymax = hi80), fill = "#fdae61", alpha = 0.55) +
      geom_line(data = h, aes(bulan, value), colour = "grey15", linewidth = 0.8) +
      geom_line(data = f, aes(bulan, mean), colour = "#d7191c", linewidth = 1) +
      scale_x_date(date_breaks = "6 months", date_labels = "%b\n%Y") +
      labs(x = NULL, y = "Indeks (2018 = 100)",
           subtitle = "Pita gelap = interval 80%, pita terang = 95%") +
      theme_atlas
  })
  output$acc_tbl <- renderTable({
    atlas$ntp_acc |> filter(series == input$seri) |> arrange(MASE) |>
      transmute(Model = ifelse(.model == best_of(), paste0("<b>", .model, "</b>"), .model),
                MASE = sprintf("%.3f", MASE), RMSE = sprintf("%.2f", RMSE), `MAPE (%)` = sprintf("%.2f", MAPE))
  }, sanitize.text.function = identity, striped = TRUE, spacing = "xs")
  output$cov_tbl <- renderTable({
    atlas$ntp_cov |> transmute(Model = .model,
                               `Param 80%` = sprintf("%.2f", param80), `Konformal 80%` = sprintf("%.2f", konformal80),
                               `Param 95%` = sprintf("%.2f", param95), `Konformal 95%` = sprintf("%.2f", konformal95))
  }, striped = TRUE, spacing = "xs")
  output$dec_plot <- renderPlot({
    d <- atlas$tp_dec |>
      pivot_longer(c(c_it, c_ib), names_to = "komp", values_to = "v") |>
      mutate(komp = recode(komp, c_it = "Harga diterima petani (It)",
                           c_ib = "Harga dibayar petani (Ib, tanda dibalik)"))
    ggplot(d, aes(bulan)) +
      geom_col(aes(y = v, fill = komp), width = 25) +
      geom_line(data = atlas$tp_dec, aes(bulan, d_ntp), linewidth = 0.9) +
      geom_hline(yintercept = 0) +
      scale_fill_manual(values = c("#d7191c", "#1a9641"), name = NULL) +
      labs(x = NULL, y = "% (log, yoy)", subtitle = "Garis = perubahan NTP; batang = kontribusi It dan Ib (identitas eksak)") +
      theme_atlas
  })
}

shinyApp(ui, server)
