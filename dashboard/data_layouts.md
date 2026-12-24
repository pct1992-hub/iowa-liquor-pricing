# File layouts for the Power BI dashboard

**Status: agreed on December 23, 2026, before any modeling.**

R writes four CSV files to `data/processed/`. Power BI reads them and does no modeling of its own.

## Rules for all four files

- `spirit_group` links the files. It has four values: `whiskey`, `flavored whiskey and liqueur`, `vodka`, `tequila`.
- Percentages are decimals: a 10% cut is `-0.10`.
- Dollars are not rounded. Power BI handles the display.
- "Low" and "high" are the ends of the 95% bootstrap interval (see `report/modeling_plan.md`). Low is always the smaller number, so for elasticity it is the more negative one.
- `is_reliable` is `TRUE` or `FALSE`. The dashboard hides or grays out anything marked `FALSE`. The rule for setting it will be fixed before looking at results.

## 1. elasticities.csv

One row per spirit group, plus one row per product. Feeds the simulator.

| Column | Type | Meaning |
|---|---|---|
| `level` | text | `group` or `item` |
| `spirit_group` | text | Group |
| `item_no` | text | Product. Blank on group rows |
| `elasticity` | number | % change in bottles for a 1% change in price. On item rows, the partially pooled estimate |
| `elasticity_low`, `elasticity_high` | number | 95% bootstrap interval |
| `elasticity_unpooled` | number | The item's own estimate without pooling. Blank on group rows and where it cannot be estimated |
| `n_obs` | integer | Product-months in the model |
| `n_items` | integer | Products in the model. 1 on item rows |
| `n_price_changes` | integer | Price changes of more than 2% behind the estimate |
| `price_change_min`, `price_change_max` | decimal | Largest cut and rise observed |
| `price_change_p05`, `price_change_p95` | decimal | Range covering the middle 90% of observed changes. Blank on item rows |
| `n_boot` | integer | Bootstrap refits that succeeded, out of 1,000 |
| `period_start`, `period_end` | date | Data used |
| `is_reliable` | TRUE/FALSE | Whether there is enough evidence to show it |
| `in_simulator` | TRUE/FALSE | Whether the simulator may use it. Also needs the group to pass the checks in `report/02_elasticity.qmd`. **Added after approval** |

- **Filter on `level` first.** Group and item rows sit in one file and must never be averaged together.
- **Changed for the mixed-effects model:** item rows are now included, with `level`, `elasticity_unpooled` and `n_boot` added.
- **Item choice in the simulator:** offer only rows with `in_simulator` TRUE. That is 29 products, all vodka. Another 14 whiskeys and tequilas have enough price changes to show, but their groups fail the checks.
- **Category scenarios use the group row,** not a sum of item results. Item intervals cannot simply be added up.
- **Out-of-range warning:** use the middle-90% range for groups, and the smallest and largest change for items, which have too few changes for a percentage range.

## 2. baseline.csv

One row per product. Feeds the simulator's starting point.

| Column | Type | Meaning |
|---|---|---|
| `spirit_group` | text | Group |
| `item_no`, `item_name` | text | Product. The name includes the bottle size, because sizes share a name |
| `baseline_bottles` | integer | Bottles bought, net of returns |
| `sales_dollars` | number | Dollars, net of returns |
| `cost_dollars` | number | State cost of those bottles |
| `margin_dollars` | number | `sales_dollars - cost_dollars` |
| `avg_price`, `avg_cost` | number | Dollars divided by bottles |
| `cost_published_share` | decimal | Share of sales with a published cost. The rest is estimated |
| `period_start`, `period_end` | date | Baseline period |

- **Period: November 2024 to October 2025.** It is the latest full year of months with cents, so it covers one of every season.
- **Cost:** published where available, otherwise price divided by 1.5. The 1.5 is confirmed only for July to October 2025.
- **Products only, no category totals.** Power BI adds them up. Mixing both would double count.
- **Gift packs are left out,** to match the price model.

`cost_dollars` is new. Category average cost must be total cost divided by total bottles, not an average of product averages.

## 3. promo_lift.csv

One row per spirit group. Feeds a summary on the method page or beside the simulator.

| Column | Type | Meaning |
|---|---|---|
| `spirit_group` | text | Group |
| `n_promotions` | integer | Temporary price cuts found |
| `typical_discount` | decimal | Median price cut |
| `pre_change`, `pre_change_low`, `pre_change_high` | decimal | Change just before the cut |
| `lift`, `lift_low`, `lift_high` | decimal | Extra bottles during the cut |
| `post_dip`, `post_dip_low`, `post_dip_high` | decimal | Change after the cut. Negative means a dip |
| `net_lift`, `net_lift_low`, `net_lift_high` | decimal | `pre_change + lift + post_dip` |
| `weeks_before`, `weeks_after` | integer | Length of each window |
| `is_reliable` | TRUE/FALSE | Whether to show it |

Every percentage uses the same base: expected bottles during the promotion without a cut. That is what allows them to be added together.

**Added to the brief's list:** `pre_change`. If stores know a cut is coming, they may hold off buying, which would make the lift look bigger than it is.

## 4. pvm.csv

One row per spirit group and year pair (2023 to 2024, 2024 to 2025). Feeds the price, volume and mix page.

| Column | Type | Meaning |
|---|---|---|
| `spirit_group` | text | Group |
| `year_from`, `year_to` | integer | Years compared |
| `dollars_from`, `dollars_to` | number | Net sales in each year |
| `price_effect` | number | Same products at new prices |
| `volume_effect` | number | More or fewer bottles in total |
| `mix_effect` | number | Shift toward dearer or cheaper products and sizes |
| `turnover_effect` | number | Products sold in only one of the two years |

The four effects add up exactly to `dollars_to - dollars_from`, and R will check this. Price, volume and mix use only products sold in both years.

**Added to the brief's list:** `turnover_effect`. A new product has no earlier price, so its sales cannot be split into price and volume. Without this column they would be buried in mix.

**Limits:** 2025 dollars are slightly understated because November and December lost their cents. Gift packs are included here, because this page explains total sales.

## How the simulator uses them

For a price change `x`, summed over the chosen products:

- New bottles = `baseline_bottles * (1 + x) ^ elasticity`
- New sales = new bottles * `avg_price * (1 + x)`
- New margin, with the switch on **cost stays the same** (default) = new sales - new bottles * `avg_cost`
- New margin, with the switch on **markup stays at 50%** = new sales / 3

The low and high ranges repeat this with `elasticity_low` and `elasticity_high`. They cover uncertainty in the elasticity only.

**Made-up example for checking the DAX by hand:** 1,000 bottles at $15.00, cost $10.00, elasticity -1.5, price up 10%.

| | Baseline | Cost stays the same | Markup stays at 50% |
|---|---:|---:|---:|
| Bottles | 1,000 | 866.8 | 866.8 |
| Sales | $15,000 | $14,302 | $14,302 |
| Margin | $5,000 | $5,634 | $4,767 |

The switch matters: the same price rise raises margin in one case and lowers it in the other.
