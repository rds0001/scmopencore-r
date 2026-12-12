# Compare stocking rules on an unseen demand path

Use `scmopencore.workflows.plan_replenishment` in Python or
`scmopencore::plan_replenishment` in R with `profile="holdout"`. The ordinary
W14 entry accepts forecast history, firm sales orders and material planning
terms to make a forward MRP proposal. This additional profile measures how
two previously specified rules would have served actual demand at one stocking
point. Each rule carries its own orders, stock and backlog across all periods.

## An example where the fixed rule costs less

At the close of period 0, prior demand was two units and stock is zero. Subsequent
realized demands are two, six and zero. One rule orders up to the latest observation;
the other orders up to four units. Orders arrive one period later. Each outstanding
unit of lost demand costs 3, end stock costs 1 per unit and period, its financing costs
0.5 per unit and period, and each placement costs 1.

```python
from scmopencore.workflows import plan_replenishment

case = dict(
    profile="holdout", training_series=[2], realized_demand=[2, 6, 0],
    policy_frozen_at=0, method="last", window=1, seasonal_period=1,
    inventory_policy=dict(
        opening_stock=0, opening_orders=[], lead_time=1, protection_periods=1,
        lot_multiple=1, minimum_order=0, safety_stock=0, control_target=4,
        unit_cost=5, holding_cost=1, finance_rate="0.1", shortage_cost=3,
        order_cost=1, shortage_mode="lost_sales",
    ),
)
result = plan_replenishment(case)
assert result["inventory"]["forecast"]["on_time_qty"] == "4"
assert result["inventory"]["control"]["on_time_qty"] == "6"
assert result["inventory"]["delta_cost"] == "6"
```

| Observed outcome | Forecast target | Fixed target |
| --- | ---: | ---: |
| On-time units out of eight | 4 | 6 |
| Closing serviceable stock | 6 | 4 |
| Sum of daily closing units | 6 | 6 |
| Shortage cost | 12 | 6 |
| Holding, financing and ordering cost | 6 + 3 + 3 | 6 + 3 + 3 |
| Total modeled cost | 24 | 18 |

To reproduce the example in R, pass the same field names as a named list to
`plan_replenishment()`. Use R lists for order and revision records, and numeric
vectors or lists of decimal strings for quantities.

## Information available at release

Index periods from zero. The first holdout period is the length of
`training_series`. Freeze the forecasting method, its window and season,
stocking rules, terms and costs before that period. Record the last eligible
choice date in `policy_frozen_at`. Each holdout origin updates its observations
using information available at that close. The requested method stays fixed
while later observations become available. Selection or tuning on this same
holdout would invalidate its use as an independent evaluation.

- By default a training value or an actual demand becomes observable in its own
  period. A training record may have `qty`, `stockout` and `project_id`. Missing
  observations, stockout-censored sales and nonrecurring project quantities
  are excluded from baseline estimates. A confirmed zero remains an observation.
- With `observation_vintages`, provide the **complete feed** of observation versions,
  including eligible holdout periods. Each record has `period`, `known_at` and
  `value`, optionally `stockout` and `project_id`. At each decision use the
  last version currently known for each period. A missing version remains missing,
  even when the evaluator knows the eventual demand. A revision cannot be known
  before its observation period, and each period/knowledge pair must be unique.
  `training_series` determines the length of the initial calendar in this mode.
- `realized_demand` contains the mature, uncensored demand used for scoring
  and physically offered to both policies. If only constrained shipment volumes
  are known, supply the missing value until demand can be established. Missing
  realized demand yields `UNDETERMINED` with its period. Inadequate observable
  history identifies the first affected origin and forecasting method.

The selected method is `last`, `moving_average` over the final `window` calendar
slots, or `seasonal_naive` on a fixed seasonal phase. Each decision also scores
the moving-average and seasonal-naive benchmarks, using the same as-of data.
A missing slot never shifts a seasonal phase. Each period's log contains its
actual, predictions, dated source observations, quality counts and the selected
cumulative forecast through the protection period. One-step forecast metrics
report count, signed mean error (forecast minus actual), MAE and MSE.

## Replenishment and economic boundaries

`inventory_policy` accepts the public continuous inventory replay terms of
`demand.backtest`. Set `opening_stock`, optional `opening_backlog`,
`opening_orders`, `lead_time`, `protection_periods`, `minimum_order`,
`lot_multiple`, `safety_stock`, `control_target`, `holding_cost`, `unit_cost`,
`finance_rate`, `order_cost`, `shortage_cost` and `shortage_mode`. Lead time and
protection length are positive whole periods. The order-up-to comparison uses:

1. Opening orders may have several dated promise versions. Each record has an
   `id`, a `plan` of `{known_at,due_day,qty}` records, and separate physical
   `arrival_day` and `received_qty` values (both null for an outstanding receipt).
   Only promises already known at release enter the protection horizon.
2. On each holdout day receive actual opening orders and the policy's own due
   purchases. Clear prior arrears, then serve current demand. Lost sales expire
   in `lost_sales`; `backorder` charges the closing backlog per unit and period.
3. At a decision close, position equals on-hand stock minus backlog plus committed
   receipts due within the protection window. The forecast target equals the
   sum of its period forecasts plus safety stock; the fixed target is
   `control_target`. If a gap remains, order the smallest legal multiple covering
   that gap and the minimum order. The first decision is at the close preceding
   the holdout; the last is before its final demand. Actual realized arrivals or
   demand after an origin are excluded from its decision.
4. Fill rate is immediately served units divided by mature demand, and is null
   when demand is zero. Average stock uses holdout end-of-period balances.
   The trace reports lost units, remaining backlog and outstanding pipeline.
   `delta_cost` equals forecast-policy cost minus fixed-policy cost. Totals include
   declared holding, inventory financing, order placement and shortage charges.
   Unit acquisition value is the financing base. Stock remaining after the last
   period is reported with no terminal sale or invented salvage credit.

This comparison uses an exogenous uncensored demand path and exogenous opening
supply for one item and location. It measures within-horizon economic effects;
an outstanding order may mature later. The same chosen method and policy were
declared before the evaluation. The result does not estimate an optimal target,
unobserved demand or demand changes caused by different customer service.
The rolling-origin convention follows Hyndman and Athanasopoulos, *Forecasting:
Principles and Practice*, §5.10. [Forecast evaluation](https://otexts.com/fpp3/toolbox.html#time-series-cross-validation)
