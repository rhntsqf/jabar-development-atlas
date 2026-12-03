# West Java Development Atlas

**Live dashboard:** https://rhntsqf.github.io/jabar-development-atlas/

A reproducible R pipeline and interactive atlas of development across West Java's 27 regencies and cities (*kabupaten/kota*), built entirely from official BPS (Statistics Indonesia) tables. It combines multivariate typology, spatial statistics, and forecasting to answer three questions: which regions are alike, where development clusters on the map, and where farmers' terms of trade are heading.

## Key findings

1. **The gap is narrowing, but poverty is clustering.** The coefficient of variation of the poverty rate across regions falls every year (σ-convergence, p < 0.001), and the poorest regions reduced poverty fastest between 2015 and 2025 (β = −0.010, p = 0.004). Yet global Moran's I for poverty rose from 0.43 (2015) to 0.52 (2026): the poverty that remains is increasingly concentrated in an eastern belt. Cirebon, Majalengka, and Indramayu are poverty hot spots in all 12 years.
2. **High GRDP does not mean high welfare.** An industrial corridor (Kab. Bogor, Purwakarta, Karawang) has a higher GRDP per capita than the city group (about Rp53.7 million), but mean years of schooling of only 8.3 and a poverty rate of 7.6%. Administrative status is also a poor guide: Kab. Bekasi profiles as a city, while Kota Tasikmalaya and Kota Banjar profile as regencies.
3. **The pandemic moved unemployment west.** Moran's I for open unemployment jumped from 0.40 (2019) to 0.61 (2020) and has not returned. Unemployment hot spots sit in the Bogor–Karawang–Bekasi corridor; the agrarian south-east is a cold spot. Unlike poverty, regional unemployment gaps are not narrowing.
4. **Farmers' terms of trade (NTP) depend on output prices.** All eight NTP series are forecast to stay above 100 through December 2027. For food crops, the 2023 jump (+9.7%) came almost entirely from higher prices received, while input costs pull NTP down by 2–3.5% every year.

## Methods

| Module | Script | Methods |
|---|---|---|
| Cleaning & validation | `R/01_clean.R` | Parsing 150+ BPS tables, name harmonisation, 10 automated checks (IPM recomputed from components: max error 0.005; two TPT sources reconciled; population sums; NTP = It/Ib × 100) |
| Typology | `R/02_cluster.R` | PCA + Ward clustering; k chosen by silhouette, Calinski–Harabasz, and gap statistic; bootstrap Jaccard stability; two-level typology; longitudinal k-means for 2020–2025 trajectories; SKATER regionalisation |
| Spatial | `R/03_spatial.R` | Global Moran's I per year (queen and kNN-4 weights); LISA with 9,999 permutations and FDR correction; β-convergence (OLS, SEM, SAR, robust LM tests) and σ-convergence |
| Forecasting | `R/04_forecast.R` | SNAIVE, RW drift, ETS, ARIMA, Theta, and a combination; rolling-origin cross-validation (16 origins, h = 1–12); Diebold–Mariano tests; STL decomposition; conformal prediction intervals; exact It/Ib decomposition |
| Dashboard data | `R/05_prepare_app.R`, `R/06_export_web.R` | Exports results for the Shiny app (`app/`) and the static web atlas (`docs/`) |

## Limitations

- **Small n.** With 27 regions, no local LISA result survives FDR correction; the hot-spot maps are exploratory. The stronger evidence is the global Moran's I (significant every year under both weight matrices) and the 12-year persistence of hot spots.
- **Series breaks.** IPM uses life expectancy based on the 2020 Population Census from 2020 onward; the older SP2010-based series is not spliced, because life expectancy differs by 1.9 years on average in the overlap. Population figures for 2018–2019 are SP2010-based projections.
- **Weak trajectory structure.** The 2020–2025 trajectory clusters have a silhouette of 0.29, and the three-member industrial corridor is only moderately stable (Jaccard 0.57); both are presented as patterns rather than firm groups.
- **Convergence half-lives** are extrapolated from 5–10 year windows and should be read as orders of magnitude.
- **NTP coverage.** Capture and aquaculture fisheries are only published from June 2020. Model-based prediction intervals were too narrow in cross-validation (80% intervals covered 64–75% of outcomes), so the dashboard defaults to conformal intervals.

## Reproduce

1. Download the BPS tables listed in `data/README.md` into `data/raw/` (raw files are not redistributed here).
2. In R (≥ 4.3), from the project root:

```r
install.packages(c("readxl", "dplyr", "tidyr", "purrr", "stringr", "tibble", "sf", "tsibble",
                   "cluster", "factoextra", "fpc", "spdep", "spatialreg", "ggplot2",
                   "fable", "feasts", "fabletools", "jsonlite"))
source("R/01_clean.R")
source("R/02_cluster.R")
source("R/03_spatial.R")
source("R/04_forecast.R")
source("R/06_export_web.R")
```

3. Open `docs/index.html` in a browser. The page runs offline; no server is needed.

Figures are written to `output/figures/` and tables to `output/tables/`.

## Repository structure

```
R/        analysis pipeline (01–06)
docs/     static web atlas (GitHub Pages)
app/      alternative Shiny dashboard
output/   figures and result tables
data/     data checklist (raw and processed data are git-ignored)
```

## Data sources and references

- Badan Pusat Statistik Provinsi Jawa Barat (2026) *Statistik menurut subjek* [tables on IPM, poverty, labour, Gini ratio, GRDP, population, and farmers' terms of trade]. Bandung: BPS Provinsi Jawa Barat. Available at: https://jabar.bps.go.id (Accessed: 3 December 2026).
- Runfola, D. et al. (2020) 'geoBoundaries: a global database of political administrative boundaries', *PLoS ONE*, 15(4), e0231866.
- Anselin, L. (1995) 'Local indicators of spatial association—LISA', *Geographical Analysis*, 27(2), pp. 93–115.
- Assunção, R.M. et al. (2006) 'Efficient regionalization techniques for socio-economic geographical units using minimum spanning trees', *International Journal of Geographical Information Science*, 20(7), pp. 797–811.
- Barro, R.J. and Sala-i-Martin, X. (1992) 'Convergence', *Journal of Political Economy*, 100(2), pp. 223–251.
- Diebold, F.X. and Mariano, R.S. (1995) 'Comparing predictive accuracy', *Journal of Business & Economic Statistics*, 13(3), pp. 253–263.
- Hennig, C. (2007) 'Cluster-wise assessment of cluster stability', *Computational Statistics & Data Analysis*, 52(1), pp. 258–271.
- Hyndman, R.J. and Athanasopoulos, G. (2021) *Forecasting: principles and practice*. 3rd edn. Melbourne: OTexts.
- Vovk, V., Gammerman, A. and Shafer, G. (2005) *Algorithmic learning in a random world*. New York: Springer.

Fonts: Bitter and Fira Sans (SIL Open Font License). Charts and maps: D3.js.

## Author

Raihan Tsaqif — Statistics, Universitas Padjadjaran · [github.com/rhntsqf](https://github.com/rhntsqf)
