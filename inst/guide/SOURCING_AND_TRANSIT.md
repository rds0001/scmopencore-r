# Competing supply sources and inventory in transit

B and A each hold one unit. A can ship for EUR 2 and B for EUR 4. A customer at C needs one unit tomorrow. If A holds consigned stock with local-use rights only, the feasible plan ships B's single unit. Granting transfer rights to A allows the cheaper source to supply C. If C needs two units, both sources can contribute once. The sample contains these inputs alongside a physical shrinkage example and a donor-valuation comparison.

```python
import json
from importlib.resources import files
from scmopencore import planning, multiechelon
x = json.loads(files("scmopencore.datasets").joinpath("sourcing_and_transit.json").read_text())
print(planning.drp(**x["drp"])["value"]["shipments"])
print(multiechelon.rebalance(**x["loss"])["value"]["network_ledger"])
print(multiechelon.rebalance(**x["comparison"])["value"]["comparison"])
```

```r
x <- jsonlite::fromJSON(system.file("extdata","sourcing_and_transit.json",
                        package="scmopencore"), simplifyVector=FALSE)
do.call(scmopencore::planning_drp, x$drp)$value$shipments
do.call(scmopencore::multiechelon_rebalance, x$loss)$value$network_ledger
do.call(scmopencore::multiechelon_rebalance, x$comparison)$value$comparison
```

## Alternative suppliers in a dated DRP

A destination with at least two inbound lanes activates the coupled network model. Pass `sourcing="network"` to apply the model explicitly to a tree. Quantities must be whole units on a common time grid. Alongside source, destination, id, capacity and lead_time, the coupled model accepts eligible (boolean or vector by departure day), unit_cost per dispatched unit, fixed_cost per used lane and departure day, dispatch_lot and received_lot. A batch of three dispatched units with received_lot two delivers two units and records one unit lost. A received lot of zero models a complete write-off on arrival. The default batch size and yield are one. Nodes must form an acyclic directed network. Zero lead represents delivery within the same period. Scheduled receipts are external to modeled transfer lanes.

The primary integer optimization maximizes total customer units served across all nodes and days. It fixes that quantity and minimizes freight. Stable model ordering resolves equivalent plans. Supplier selection, shared source inventory, eligibility, capacity and batch size are common constraints across destinations. Each eligible opening lot can issue for local demand or its explicitly permitted lane. Once an allowed transfer arrives, the recipient has full disposal rights. The model disallows storage at internal allocation points so lot authorizations and actual physical dispatch take effect together. Closing stocks, uncovered demand, admissible lot withdrawals and a physical network ledger explain the choice. The traditional single-parent procedure remains available for divisible quantities without the network flag. Whole-unit deterministic plans use SciPy MILP in Python and lpSolve in R.

## Net transfer economics

Use `dated.balance_detail=true` to see physical stock in both custody states. On departure, the entire dispatch joins transit. The planned shrinkage becomes a loss at arrival; a three-unit, two-day dispatch therefore closes days zero and one with three units in transit, and day two with two arrivals and one lost unit. The per-period check adds opening on-hand, opening transit and scheduled external receipts, and reconciles this with served demand, closing on-hand, closing transit and recognized loss. The loss is deterministic. A shipment whose ETA exceeds the horizon is ineligible.

Set `dated.comparison_policy="freight_and_shortage"` to optimize freight plus same-period shortage on the identical constrained network, then value that routing with the full holding and terminal economics. The local cost measure excludes inventory carrying and residual values. It still respects dated source, service, network and capacity constraints. Alternatively, supply `dated.comparison_dispatches`, for example `[{"lane":"AC","ship_day":0,"sent":1}]`, to price an observed or externally selected local dispatch plan. This fixes every listed shipment and sets unlisted shipments to zero. A validly specified plan that exhausts protected inventory is classified as infeasible. Unserved demand, freight, holding and terminal credits are itemized together with the end state and a comparable net saving. A total cost below zero represents a terminal credit larger than expenditures.

In the sample, unrestricted A and B have one unit each; A's remaining unit has terminal credit EUR 10. C needs one unit. The local cost measure chooses A at EUR 2. The complete model spends EUR 4 from B, retains A's EUR 10 credit and records net cost −6. The improvement against the local dispatch is EUR 8, including the extra EUR 2 freight. With no transfer, a EUR 20 shortage less the EUR 10 terminal credit gives net cost EUR 10.

## Place dated orders against future requirements

Call `sourcing.allocate(portfolio=p)` or `sourcing_allocate(portfolio=p)`. The bundled `sourcing_calendar.json` example has one adapter due in period 0 and three due in period 2. A factory supplies lots of three at EUR 1 per adapter after two periods. A local supplier delivers immediately at EUR 4. With zero opening stock, buy three from the factory and one locally, both in period 0. The period-end stocks are 0, 0 and 0, and the total landed purchase cost is EUR 7. A binding 50% local unit quota instead leads to three local and three factory units for EUR 15, with two surplus units. The example scripts show how to read the package data in both languages.

| Input in the portfolio | Interpretation |
|---|---|
| `requirements`, `opening` | Map each item to nonnegative whole-unit requirements for periods 0 through H−1 and to its opening quantity. All calendars share the same H periods. Optional `currency` names the common valuation currency. |
| `lanes` | Each has id, item, qualified flag, lead_time, capacity, minimum_order, multiple, fixed_cost and landed unit_cost. Lead time and purchasing capacity can be scalars or vectors per release date. Zero capacity or a closed order_calendar disallows release. A closed receipt_calendar pushes arrival to the next open period. Each lane can name its dependency_group and a horizon-wide contract_minimum. Lanes sharing a supplier can draw from a joint contract capacity. |
| `quotes` within a lane | Replaces the flat unit price with mutually exclusive quotes for a lane and order date. Each quote has id, qualified and a nonempty list of tiers containing from_qty and unit_cost. The first tier starts at unit one; later thresholds need not align with the purchase multiple. Optional valid_from and exclusive valid_to restrict release dates. Optional known_day must be at or before both known_at and order day. known_at defaults to zero. A quote may override the per-order fixed charge. All prices are landed rates in the portfolio currency. |
| `pricing` in a quote | The default all_units charges the final tier's price on every unit. Incremental pricing charges each successive quantity band at its own rate. The unit at the threshold belongs to the new band. For four units with prices 5 from unit one and 2 from unit three, the variable charge is 8 under all_units and 14 under incremental. |
| `contracts` | A contract names id and lanes. minimum_qty and maximum_qty cover gross purchases across all listed lanes and dates. Optional capacity limits joint releases each period. Optional minimum_share or maximum_share are fractions of total physical purchases over share_lanes, defaulting to all lanes. The denominator must include the contracted lanes and use commensurate units. A share alone does not force purchases when total volume is zero. |
| `scenarios` | Each scenario has id, probability weight and delivered_fraction for every lane. Fractions and optional lane-specific extra_lead can vary by order date. Each joint scenario applies simultaneously to all suppliers. Weights sum to one. The default has full delivery and zero delay. A fraction is applied to ordered units and can yield fractional usable supply in a divisible stock measure. |
| `service`, `max_scenario_shortage` | The default hard service requires all item requirements to be met on time in every declared path, including any zero-weight stress. Penalized service allows lost sales at the supplied item-specific shortage_cost. A separate cap can limit total unserved units in every scenario. This common cap presumes commensurate units across items. Per-item holding_cost values all period-end units, including the final period. Both cost maps default to zero. |

The binary purchase decisions choose at most one quote and quantity tier on each lane and date. Positive orders meet the minimum and the integer multiple. Contract minimums operate across dates. There is one common order book for the scenario set. Arrivals use the lane lead time and the scenario's additional delay. Available on-hand stock serves current demand first. Deficits are lost in their own period, while usable stock carries forward. A contract may require a purchase arriving beyond the horizon. Its commitment is paid; it remains in terminal transit and cannot serve earlier demand. A reported arrival exactly on the horizon is the first outside bucket. When the receipt calendar stays closed through the end, that boundary represents an arrival deferred beyond the modelled days. There is no terminal resale credit or within-horizon recourse.

The objective minimizes purchase spend plus expected holding and shortage costs. Equal-cost solutions minimize gross orders in lane-ID and release-period order. The results detail order quantities, purchases and their scenario-specific arrivals, delivered quantities, on-time service and balances. `full_service_probability` sums only weights of paths with zero shortage. `risk_status` also flags shortage in a zero-weight stress. Two suppliers in the same failure path both lose supply. Distinct supplier IDs imply no independence assumption. Unresolved permissions are excluded from executable orders. If hard constraints become feasible only on admitting an unknown permission, the result is UNDETERMINED. The calculated amounts describe a purchasing proposal.
