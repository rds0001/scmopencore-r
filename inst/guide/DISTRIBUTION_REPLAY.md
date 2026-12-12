# Rolling distribution and replenishment

`plan_partner_rebalance` accepts a `distribution_replay` object. The included three-site example has two available parts at A, a firm commitment for two at B on day 1 and eight units at C without disposition rights. An eligible one-day transfer completes the order on time for EUR 2. The local reorder-point rule serves the order on day 2. Its two unit-days of delay and two purchase orders contribute to EUR 12.10 in operating cost.

```python
import json
from importlib.resources import files
from scmopencore.workflows import plan_partner_rebalance

path = files("scmopencore.datasets").joinpath("distribution_replay.json")
result = plan_partner_rebalance(json.loads(path.read_text()))
print(result["policies"]["coordinated"]["dispatches"])
```

```r
case <- jsonlite::fromJSON(system.file("extdata", "distribution_replay.json",
                           package = "scmopencore"), simplifyVector = FALSE)
result <- scmopencore::plan_partner_rebalance(case)
result$policies$coordinated$daily
```

## Decision data

The world supplies integer days starting at zero, pieces and EUR. Give one stock row per material and site, a positive purchasing MOQ, lot multiple and nominal lead per material, and uniquely identified firm orders with material, site, date `due` and quantity. Optional order `known_day` defaults to zero. A stock row without disposition rights is physically present and excluded from purchases, transfers and consumption for that pool throughout the study.

Pass dated due-date revisions as `event_history` rows with id, entity (order ID), field `due`, value, valid_from and known_from. Select the most recent effective revision revealed by the current day. Fulfilled orders stay closed. Optional `forecast` rows have material, site, day, qty and known_day. At each review take the newest visible gross forecast per bucket and subtract all firm quantities in the same bucket, flooring at zero. A forecast affects purchase planning. Physical withdrawals require a real firm or spot order.

`realized_periods` contains one row per operating day with period, known_from **after** the period, customer_spot_pcs and receipt_transit_days. Set `spot_cycle` to an ordered array of material/site assignments. One global spot quantity is assigned each day by cycling through these pairs. Each quantity is incremental spot business. The day's supplier order uses the nominal lead. Its physical ETA is the dispatch day plus the nominal lead adjusted by the difference between realized and reference transit, with a minimum duration of one day. The policy sees the corrected ETA from known_from, and observes physical receipts when they occur. Eligible transfer lanes have from, to and positive lead_days. Their travel time is fixed. Optional `open_receipts` carry id, material, site, qty, expected_day, arrival_day and known_day (visibility of the corrected ETA). Units in these shipments already belong to the network.

## Timeline and rules

Every policy starts from the same inventory and transit. Each morning it receives physical arrivals and serves due whole firm orders by due date and then ID. An unfillable due order blocks later firm orders in its pool. Outstanding firm demand carries into subsequent days. Next it decides purchases and transfers using visible history and commitments. It then serves the day's spot demand from stock above the known firm requirement through the nominal lead. Lost spot demand is recorded at day's end. Daily traces show both gross and unconsumed forecast, firm backlog, receipts, net physical movements, end stock, transit and financing principal.

* FIFO purchases and transfers nothing.
* Local EOQ and local reorder points trigger when stock plus open supply less due backlog is at or below ceiling(daily rate × lead). The rate equals known firm units divided by the horizon plus the larger of published spot demand per elapsed day and residual forecast per remaining day. EOQ uses annualized demand, fixed order cost, warehousing and capital charges. The reorder-point order targets twice the trigger. Both round up for MOQ and grid.
* The coordinated rule covers open firms through lead plus review_days minus one, plus the larger of residual forecast and extrapolated published spot in that window. It deducts timely open supply. It uses entitled surplus above the source's own target, in order of earliest due receiving pool, shortest eligible transfer and stable site ID, provided the lane is at least as fast as procurement. It orders the remaining shortage on the supplier's grid. This rolling heuristic supplies feasible actions and has no optimality certificate.

Purchases must have nominal arrival inside the horizon. A subsequently delayed delivery remains in closing transit. Supplier capacity is unrestricted under this profile. Costs are synthetic and declared through `terms`: purchase_order_eur, annual_holding_eur_per_unit, transfer_eur_per_unit, late_firm_eur_per_unit_day, unserved_spot_eur_per_unit, annual_capital_bps, reference_transit_days and review_days. Monetary inputs have cent precision. Operating cost adds ordering, transfer, storage, financing, daily firm delay and lost spot cost. Storage and financing use a 365-day year, and each aggregate charge rounds half up to cents. Principal values end-of-day entitled on-hand and owned transit at the material purchase price. Capital figures include euro-days and peak closing principal. Purchase cash is reported separately. To inspect each dated dispatch and closed order add `include_events: true`.

## Full synthetic W01 scenario

The factory's `work/tools/prepare_w01_replay.py OUTPUT.json` constructs the replay from the original 180 days, 1,500 orders, 120 materials, five sites and 600 physical pools. It keeps all initial orders and the dated revision history. The evaluator's published pairs of demand and transit changes drive execution together, one pair per day. The fixed spot-destination cycle rotates through materials and sites independently of realized demand and stock rights. The synthetic gross forecast at day zero covers the original firm orders and three additional spot units per day on this same cycle. The exercise explicitly permits one-day transfers between distinct eligible sites and uses EUR 5 per purchase, EUR 1 annual storage per unit, EUR 1 per transferred unit, EUR 1 per late firm unit-day, EUR 2 per lost spot unit, 800 annual capital basis points, two reference transit days and a three-day review. Rights, prices, forecasts, supplier rules and known information are identical for the four policies. These parameters are scenario assumptions. Runtime scales with the number of pools, orders, open receipts and days. The result reports the achieved service and cost of these policies for the chosen scenario.
