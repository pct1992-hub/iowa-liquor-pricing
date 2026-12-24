# Iowa Liquor Pricing Analysis

How do liquor stores change their orders when the wholesale price of vodka, whiskey or tequila changes? This project estimates price elasticity and promotion lift from the State of Iowa's public sales records, January 2023 to October 2025.

## What I found

- **Raising a vodka's price sells fewer bottles, with no clear evidence that it grows sales dollars.** A 10% rise goes with about 10.5% fewer bottles (95% range 3.0% to 17.8% fewer). Sales dollars change by about -1.6%, and could go either way (-9.5% to +6.7%).
- **Temporary vodka cuts move a lot of bottles.** A typical 26% cut goes with 61% more bottles while it runs (33% to 89%). Nearly all of these promotions, 95%, came from one supplier, so this is not a general result for vodka.
- **Whiskey and tequila could not be measured.** Their estimates changed sign between checks. The dashboard leaves them out of the price simulator for that reason.

Read the [one-page summary](report/one_page_summary.md) for the recommendations.

![Vodka orders by week before, during and after a one-month price cut. Orders peak in the last week of the cut.](report/images/promotion_weeks.png)

## The dashboard

**Price simulator.** Choose a vodka and a price change to see the estimated effect on bottles, sales dollars and the state's margin, with the 95% range. This example raises the price of a typical vodka by 10%.

![Vodka price simulator set to a 10% price rise: bottles down 10.5%, sales dollars down 1.6%, state margin up 16.3% if the state's cost stays the same.](dashboard/images/price_simulator.png)

**Price, volume and mix.** Vodka sales fell $3.4 million (3.5%) from 2024 to 2025, mostly because stores ordered fewer bottles.

![Breakdown of the change in vodka sales from 2024 to 2025: price down $0.7 million, volume down $2.2 million, mix down $0.8 million, products added or dropped up $0.3 million.](dashboard/images/price_volume_mix.png)

**Method and limits.** How the numbers were estimated, and what they cannot explain.

![Method page with the elasticity and promotion lift for each spirit group, and which ones are reliable enough to use.](dashboard/images/method_and_limits.png)

## Before you use these numbers

- **These are store orders, not shopper purchases.** Iowa is the wholesaler for all spirits in the state. Stores hold stock, so their orders can differ from what shoppers buy.
- **The results apply to Iowa only.** Most states leave wholesaling to private companies, with different rules on prices and promotions.
- **Prices were not changed at random.** If suppliers cut prices when demand was already rising, the estimates give price too much credit.
- **Promotions are inferred from price patterns.** All 44 vodka promotions I could check appear on the state's published lists. I could not find lists for the other 82.
- **State cost was published only from July 2025.** Earlier cost is estimated as price divided by 1.5.

Each report has its own full list of limitations.

## What is here

| Item | What it covers |
|---|---|
| [`report/01_data_quality`](https://pct1992-hub.github.io/iowa-liquor-pricing/report/01_data_quality.html) | Missing values, duplicates, odd prices, store openings and closings |
| [`report/02_elasticity`](https://pct1992-hub.github.io/iowa-liquor-pricing/report/02_elasticity.html) | Mixed-effects models with partial pooling, bootstrapped intervals, robustness checks |
| [`report/03_promotions`](https://pct1992-hub.github.io/iowa-liquor-pricing/report/03_promotions.html) | Promotion lift, orders after a cut ends, and the check against the state's lists |
| [`report/04_vodka_tiers_and_places`](https://pct1992-hub.github.io/iowa-liquor-pricing/report/04_vodka_tiers_and_places.html) | Cheap against premium vodka, and differences between areas |
| `report/modeling_plan.md` | The plan agreed before modeling, with later changes listed |
| `dashboard/` | Power BI project: price simulator, price/volume/mix breakdown, method page |
| `R/` | Every script, numbered in run order |

Each report link opens the finished report as a web page. The `.qmd` source files are in `report/`.

## Open the dashboard

The dashboard needs Power BI Desktop (Windows). The four data files it reads are included, so you do not need to run R.

1. Open `dashboard/IowaLiquorPricing.pbip`.
2. Select **Transform data > Edit parameters** and set `DataFolder` to the full path of `data/processed` on your computer, ending in `\`.
3. Select **Refresh**.

## Rebuild everything

You need R 4.6 with `tidyverse`, `data.table` and `lme4`, plus Quarto. The check against the state's lists also needs `pdftotext`, which comes with Git for Windows. Run from the project root, in this order:

1. `Rscript R/01_download.R` downloads about 1.6 GB of source files to `data/raw/`
2. `Rscript R/02_build_slice.R` groups the products, keeps the three spirits and flags known problems
3. `quarto render report/01_data_quality.qmd`
4. `Rscript R/03_model_data.R` builds the monthly product data
5. `Rscript R/04_bootstrap.R` fits the models and bootstraps the intervals (about 20 minutes on 12 cores)
6. `Rscript R/05_checks.R` runs the robustness checks
7. `Rscript R/06_export.R` writes `elasticities.csv` and `baseline.csv`
8. `quarto render report/02_elasticity.qmd`
9. `Rscript R/07_promotions.R` measures promotion lift and writes `promo_lift.csv` (about 4 minutes)
10. `Rscript R/08_vodka_tiers.R` compares cheap and premium vodka (about 3 minutes)
11. `Rscript R/09_places_data.R` downloads Census data and joins it to stores
12. `Rscript R/10_pvm.R` writes `pvm.csv`
13. `Rscript R/11_check_promotions.R` downloads the state's price reduction lists and compares them with the promotions
14. `quarto render report/03_promotions.qmd` and `quarto render report/04_vodka_tiers_and_places.qmd`

The state's website keeps only recent price reduction lists on its pricing page. The older ones in `R/tpr_sources.csv` were found by search and may be taken down.

## Data source

State of Iowa, [Iowa Data Hub](https://data.iowa.gov), datasets [1260](https://data.iowa.gov/catalog/dataset/1260) (2023), [1261](https://data.iowa.gov/catalog/dataset/1261) (2024) and [1262](https://data.iowa.gov/catalog/dataset/1262) (2025), licensed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). I filtered, grouped and summarized the data. The files in `data/processed/` are derived from it.
