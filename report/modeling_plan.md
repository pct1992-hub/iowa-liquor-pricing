# Modeling plan: price elasticity and promotion lift

**Status: agreed on December 23, 2026, before any modeling.**

The plan uses two methods: mixed-effects models with partial pooling, and bootstrapped intervals.

**Changes made while modeling (December 23, 2026),** explained in `report/02_elasticity.qmd`:

- The active-store term was dropped, because the month effects already absorb it.
- Twelve products whose pack or bottle size changed together with the price were trimmed to one stretch.
- Supplier resampling was added to the bootstrap, because a supplier's products change price together. The widest of the three intervals is published.
- A version with product trends was added as a check.
- A second gate, `in_simulator`, was added after seeing results. I limited the simulator to vodka on December 23, 2026. It needs better held-out predictions and one sign across all checks. Only vodka passes.

The rest of this document is the plan as approved.

## What the data can support

Price changes are what identify an elasticity, and they are scarce. The table counts month-to-month changes of more than 2%, January 2023 to October 2025, without gift packs.

| Group | Products | At least 1 change | At least 2 | At least 3 | At least 3, and 24+ months of sales |
|---|---:|---:|---:|---:|---:|
| Whiskey | 1,537 | 337 | 86 | 13 | 9 |
| Tequila | 519 | 163 | 55 | 7 | 5 |
| Vodka | 669 | 186 | 60 | 34 | 29 |
| Flavored whiskey and liqueur | 360 | 99 | 11 | 0 | 0 |

*A product-month counts only if it has at least 5 invoice lines. A cut that starts and ends inside one month can be missed.*

**What this means:** partial pooling makes item estimates steadier, but it cannot add information. Most products will get an estimate close to their group's average. Only 43 have much evidence of their own, none of them flavored whiskeys. They make up about 3% of vodka sales and less in the other groups.

## 1. Data for the model

- **One row per product per month,** for the whole state. Every store pays the same price in almost every month, so splitting by store would add millions of rows but no new price information. It would also make the intervals look far too narrow.
- **Store openings and closings:** control for the number of active stores. Repeat the model using only stores active throughout.
- **Left out:** returns, gift packs, the 6 exact duplicates, and November and December 2025.
- **Zero-sales months:** logs cannot use them. Count them and report how many are dropped.

## 2. Mixed-effects model

Fitted separately for each spirit group:

```
log(bottles) ~ log(price, relative to the item's own average)
             + the same for the next month and the last two months
             + log(active stores) + calendar month effects
             + (1 + log(price, relative) | item)
```

- **Partial pooling** is the last line. Each item gets its own sales level and its own elasticity. The less evidence an item has, the more its elasticity is pulled toward the group average.
- **Price is measured against the item's own average.** Otherwise the model would mix up "this item got cheaper" with "cheap items sell more".
- **Calendar month effects** (one for each month in the data) absorb seasonality and statewide trends.
- **Months before and after** matter because stores stock up when prices drop. Same-month response alone would overstate the effect of a lasting price change. The simulator will use the combined effect, not the same-month spike.
- **The group elasticity is a sales-weighted average of the item elasticities,** because the simulator applies it to total sales.

**Tool:** R's `lme4`, a free package that needs installing. `nlme`, already installed, will be used as a check because it can also allow for month-to-month correlation.

## 3. Bootstrapped intervals

All published intervals are 95% bootstrap intervals from 1,000 refits.

- **Group elasticities: resample whole products,** keeping each one's months together. Resampling single rows would treat 34 months of one product as 34 independent facts.
- **Item elasticities and shared shocks: resample blocks of consecutive months.** Every product stays in each refit, so each one gets an interval.
- For groups, run both and **publish the wider interval.**
- Refits that fail are counted and reported. If more than 5% fail for a group, simplify the model rather than ignore them.

**Limit:** the intervals cover sampling uncertainty. They do not cover a wrong model or price changes timed to expected demand. Item intervals describe estimates that have already been pulled toward the group, so they can look narrower than the item's own evidence deserves. The number of price changes is shown beside them for that reason.

## 4. Checks

- Compare with a plain fixed-effects regression, which has no pooling.
- Compare each item's pooled and unpooled estimates in one chart. This shows what partial pooling does, and is a good chart to present.
- Repeat without the largest buyers, on steady stores only, and with and without look-alike orders and price outliers.
- Hold out the last six months and test whether the model predicts better than a no-price model.

## 5. Which estimates are shown

Set now, before seeing any results:

- **Group:** at least 30 products with a price change of more than 2%, and at least 95% of refits succeed.
- **Item:** at least 3 price changes of more than 2%, at least 24 months of sales, and at least 95% of refits succeed.

The rule uses only the amount of evidence. Hiding results because they look odd or are not significant would bias what remains.

## 6. Promotion lift

- Find temporary cuts: a drop of at least 5% that returns to near the earlier price within three months.
- Estimate the change just before, during and just after each cut, using the same mixed-effects approach with promotions grouped by item.
- Bootstrap by resampling whole products.

Weekly data will be tried here, because monthly totals can hide the dip after a promotion.

## Main risk

Price changes are not random. If suppliers cut prices when they expect demand to rise, the model will credit the price cut with demand that was coming anyway. Calendar effects reduce this but cannot remove it. Results will be described as estimates under these assumptions.
