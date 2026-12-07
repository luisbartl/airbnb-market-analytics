# NYC Airbnb Price Gap Decomposition — Location vs. Offer

Spatial and econometric decomposition of **48,847 New York City Airbnb listings** in R (`tidyverse`, `sandwich`, `lmtest`), asking two questions: *(A) Which factors are most strongly associated with nightly asking prices?* and *(B) Is Manhattan expensive because of **where it is** or because of **what it offers**?*

> **Headline Result:** Controlling for room type, letting conditions, and dual-center Haversine distance (Times Square & Wall Street) shrinks Manhattan's price premium over Brooklyn from **+54% to +12%** (`Adj. R² = 0.542`, neighbourhood-clustered SEs). Order-invariant decomposition assigns **~60%** of the gap to location and **~10%** to room-type/offer differences.

---

## Key Findings

1. **Distance to Manhattan's dual business centres dominates borough labels.** Computing the minimum great-circle (Haversine) distance from each listing to Midtown (Times Square) and Lower Manhattan (Wall Street) yields the strongest numeric correlation with log price (*Spearman ρ* = −0.51). Across every borough, nightly prices follow the urban bid-rent curve—falling steeply over the first 8–10 km and flattening further out. Once distance is controlled for, borough dummies add minimal explanatory power.
2. **Manhattan's premium is mostly location, not listing mix.** Raw median prices in Manhattan (`$150`) sit **+54%** above Brooklyn (`$90`). While Manhattan lists more entire homes (60.9% vs. 47.6%), controlling for room type and letting conditions still leaves a large premium; adding dual-center distance brings the residual premium down to **+12%** (`β = −0.114**` for Brooklyn, neighbourhood-clustered SEs).
3. **Forensic data-quality auditing prevents silent leakage & spurious inference.** Systematic inspection of all 48,895 raw records flagged two traps before modelling:
   * A `size_category` column derived deterministically from price brackets (`$0–80`, `$81–150`, `$150+`), which would be circular if used as a predictor.
   * Six synthetic/uncorrelated supplementary columns (`|ρ| ≤ 0.01`, `Cramér's V ≤ 0.01`) where 10,052 unreviewed listings still carried identical satisfaction scores (`85.0` vs. `84.9`), deliberately excluded from causal/substantive interpretation.

---

## Visual Highlights

### Spatial Price Surface Across NYC (670 m Grid)
![NYC Median Price Map](assets/fig_map_median_price.png)

### Bid-Rent Distance Gradient & Manhattan–Brooklyn Gap Decomposition
| Median Price by Distance to Nearer Center (1-km Rings) | Log-Price Gap Decomposition (Location vs. Offer) |
| :---: | :---: |
| ![Price Gradient](assets/fig_price_gradient.png) | ![Gap Decomposition](assets/fig_gap_decomposition.png) |

### Room-Type Price Distributions & Rank-Correlation Audit
| Median Price & IQR by Borough and Room Type | Spearman Rank-Correlation Audit |
| :---: | :---: |
| ![Borough & Room Type](assets/fig_price_by_borough_and_room_type.png) | ![Correlations](assets/fig_correlations.png) |

---

## Econometric Results (Log Nightly Price, *n* = 48,847)

Linear models estimated on `log(price)` with **neighbourhood-clustered standard errors** (reference: Manhattan, Entire home/apt, single-listing host, 1-night minimum stay, 0 days available):

| Specification | M1 (Boroughs) | M2 (+ Offer & Demand) | M3 (Offer + Distance) | M4 (Full Model) |
| :--- | :---: | :---: | :---: | :---: |
| Borough: Brooklyn | −0.433*** | −0.328*** | — | −0.114** |
| Borough: Queens | −0.628*** | −0.474*** | — | −0.168*** |
| Borough: Bronx | −0.756*** | −0.604*** | — | −0.164*** |
| Borough: Staten Island | −0.628*** | −0.590*** | — | −0.165*** |
| Room type: Private room | — | −0.793*** | −0.731*** | −0.729*** |
| Room type: Shared room | — | −1.203*** | −1.134*** | −1.135*** |
| Minimum stay: 30+ nights (NYC law spike) | — | −0.265*** | −0.272*** | −0.279*** |
| Availability: 365 days | — | +0.512*** | +0.527*** | +0.529*** |
| Distance to nearer center (km) | — | — | −0.136*** | −0.117*** |
| Distance squared (km²) | — | — | +0.005*** | +0.004*** |
| **Adjusted R²** | **0.132** | **0.486** | **0.536** | **0.542** |
| **Observations** | **48,847** | **48,847** | **48,847** | **48,847** |

*\*p < 0.05, \*\*p < 0.01, \*\*\*p < 0.001 (neighbourhood-clustered SEs). Robustness checks confirm stability across price caps (≤ $1,000), alternative distance bands, and subsample restrictions.*

---

## Repository Structure

```text
├── src/
│   └── airbnb_nyc_analysis.R   # End-to-end R pipeline (cleaning, Haversine distance, plots, M1–M4 & robustness)
├── assets/                     # Publication-grade PNG visuals (300 DPI)
└── LICENSE
```

---

## Reproducibility

1. Required R packages: `tidyverse`, `sandwich`, `lmtest`, `knitr`.
2. Place the NYC Airbnb snapshot (`data/airbnb_data.csv`) and NYC Department of City Planning borough outlines (`data/nyc_borough_outlines.csv`) in `data/`.
3. Run `source("src/airbnb_nyc_analysis.R")` — full end-to-end execution completes in under 1 minute.

*Context: Developed as part of a 5-person M.Sc. team project in Programming for Data Analytics at the University of Cologne (WS 2026/27).*
