# Restoration, returned parts and final purchases

## A service deadline ends at the customer's site

`service.repair_availability` and `service_repair_availability` accept an optional named `downtime_components` map. Add only mean durations outside the time already included in `mttr_hours`. With 90 operating hours, 4 hours of active restoration and 6 additional hours waiting for a part, stationary availability is 90/(90+4+6) = 0.9. Overlapping waits must be measured once before calling the method. The system boundary and down-state accounting determine the result. [Operational availability and mean downtime](https://www.acq.osd.mil/asds/ps/metrics.html).

The optional `cycle` argument to `service.spares` or `service_spares` models one pool of interchangeable units. It accepts a fixed path of failures in daily buckets. Supply `delivery_days` from pool to asset, `core_transport_days` from site to repair center, `repair_days` as the existing argument, `return_transport_days` for the tested unit's trip back, `repair_yield` between zero and one and `sla_days` from failure to completed swap. Optional `new_receipts` supplies separately purchased serviceable units.

Each day first completes workshop repairs and releases arrivals into stock. The depot then dispatches in original failure order. Delivery restores the asset and produces exactly one removed core. The workshop can start a repair after the core arrives, subject to daily start slots. Positive repair duration prevents a same-day return loop. A failed repair is scrapped at completion. A passed core becomes serviceable only after its return trip.

Units are indivisible. Irrregular yields are a deterministic planning assumption: after N repair completions, exactly floor(N × repair_yield) have passed. For a 50% yield, the first completed unit fails and the second passes. This convention preserves whole units in every period. It represents a stipulated path; probabilities of passing and distributions of arrival times need separate scenario evidence. Each service order is either restored by its inclusive deadline, restored late, overdue at the close or still within its allowed time.

```python
from scmopencore import service

cycle = {"delivery_days": 2, "core_transport_days": 1, "return_transport_days": 1,
         "repair_yield": "0.5", "sla_days": 1}
result = service.spares([2, 0, 0, 0, 0, 0, 0], 2, 2, 2, cycle=cycle)
# Both assets return to service on day 2. Repairs start on day 3.
# One core passes on day 5 and reaches the spares depot on day 6.
```

In R, use `service_spares(c(2, 0, 0, 0, 0, 0, 0), 2, 2, 2, cycle = list(delivery_days=2, core_transport_days=1, return_transport_days=1, repair_yield="0.5", sla_days=1))`. Every daily row separates outbound replacements, removed cores in transit, waiting and in-repair units, passing returns travelling to the depot, serviceable stock and cumulative scrap. Their sum recovers opening units plus new receipts.

`price_spares_service` accepts a `cycle` on each candidate pool. An optional `target_sla` adds a common on-time restoration target alongside immediate fill and the cost of missed unit-days. All candidates use the same deadline. For failures still within their deadline at the final cutoff, it reports lower and upper attainable on-time fractions. A candidate whose interval straddles the target has undetermined eligibility; its denominator includes every failure.

## Return entitlement and technical release

Pass `as_of` to `service.return_disposition` or `service_return_disposition` for a dated decision. Each identified lot must have explicit `hazardous` and `blocked` flags. A true flag blocks stock release and an unknown flag sends the item to review. Ownership and known condition remain required for a technical route. A `serial_id` identifies exactly one physical unit and must be unique within the input. The workflow consumes externally established findings; it neither decides a transport classification nor authorizes physical handling. [GS1 Core Business Vocabulary dispositions](https://ref.gs1.org/cbv/Disp).

An optional `warranty` records the supplied contract's inclusive `valid_from`, exclusive `valid_until`, `claim_day`, coverage decision `covered`, agreed `unit_refund` and `payment_lag`. Contractual refund is assessed on the claim date, separately from technical disposition and recovered value. For two units at 7 each, a covered claim on day 4 under [0,5) with lag 2 produces refund amount 14 and scheduled payment day 6. A claim on day 5 is expired even when a qualified repair remains available. A future claim or missing coverage remains unresolved. The scheduled refund is not evidence that cash has already been paid.

A qualified option may state `turnaround_days` for its planned completion date. Its yield generates `expected_output`. Only a separate `release={option_id,day,qty}` dated by the cutoff can produce `available_qty`. An observed release binds the executed option. Use `returns_to_stock` on a route to declare eligibility for stock release. Repair, reuse and refurbish default to true. A documentary hold overrides route profitability and an otherwise successful inspection. `unreleased_qty` retains the residual physical units; further disposition or destruction needs evidence. Exposure and refund values are reported separately.

## Perishable stock at end of support

`service.last_time_buy` and `service_last_time_buy` keep the original candidate-quantity comparison. The optional `shelf` profile specifies an integer `order_day`, inclusive `last_order_day`, `purchase_lead`, positive `shelf_life` from receipt, and optional per-unit `disposal_cost`. A candidate positive acquisition must be committed by the deadline and arrive within the service horizon. A zero candidate remains available after last order. Supply the actual MOQ and lot constraints through the allowed quantity grid.

Opening lots can declare `id, qty, expiry_day`; their total must equal `opening_stock`. Scenario `return_lots` add a `day` field and must reconcile exactly to the existing repair-return path. An omitted or null lot expiry represents stock remaining usable over the modeled horizon. An explicit `expiry_day` at method level further bounds purchased stock. The planner makes one common purchase decision, then issues serviceable units first-expiry-first-out in each scenario. Stock entering on day t with shelf life L is usable through day t+L−1. Expiry is processed before demand and before terminal valuation at time T. Expired stock incurs disposal cost and earns no salvage; the supplied terminal salvage price applies to usable purchased units only. Holding cost uses the end-of-day physical balance. Absent separate evidence, the software assumes no extension of storage life. [Shelf-life assessment and recorded expiration](https://www.dla.mil/Working-With-DLA/Applications/Details/Article/2923146/sles-shelf-life-extension-system/).

For demand [0,0,2], no opening stock, an immediate purchase at day 0 and shortage penalty 5 per unit, two units costing 3 each save 4 if life is three days. With life two days, they expire before demand, and buying zero costs 10. Review the chosen path's `expired_purchase`, total `expired`, `remaining_purchase`, unmet demand and `purchase_cash`. The W11 `plan_obsolescence` scenario/program interface accepts the same shelf profile when comparing revised demand paths.

## Last purchase after a completed retrofit

Pass `retrofit` to `service.last_time_buy` in Python or `service_last_time_buy` in R to replay demand for one legacy spare. Each service requirement belongs to one physical `(asset_id, generation)`. Supply the initial installed revision and the set of revisions that still use this spare. Use `start_day` and exclusive `end_day` when a serial is reassigned to a new generation. The defaults are day zero and an open end. Generations sharing a serial must have disjoint service intervals.

Each scenario supplies one `asset_demand` row per installed generation with integer `quantities` for all periods, including explicit zeros. These are service requirements in legacy-spare equivalents if the installed revision uses that spare. The calculator derives old-part `demand` from these rows. A separate `returns` vector supplies repair receipts for the legacy part. New-generation spare supply and the cost of servicing new parts need their own model.

A work row records `id, asset_id, generation, status, day, known_day, from_revision, to_revision, cost`. A completed row must identify a completion record in `evidence_id`. At the beginning of its completion day the revision switches for the specified generation, provided the record was visible by the profile's inclusive `known_day`. Planned or cancelled work leaves demand and cost unchanged. A move between compatible revisions still incurs work cost. A later documented reversion can restore legacy demand. A completed change with conflicting revisions, ambiguous same-day sequencing or missing evidence produces an error. Future knowledge stays outside the replay.

The following example is a retrospective quantity comparison. One asset consumes one unit per service period while on revision A. Its completed day-1 retrofit was recorded on day 2. A second generation under the same serial starts on day 3 and still uses A.

```r
library(scmopencore)
path <- list(id="service", weight="1", returns=c(0,0,0,0), asset_demand=list(
  list(asset_id="S", generation="g1", quantities=c(1,1,1,0)),
  list(asset_id="S", generation="g2", quantities=c(0,0,0,1))))
ledger <- list(known_day=2, legacy_revisions="A", assets=list(
  list(id="S", generation="g1", revision="A", end_day=3),
  list(id="S", generation="g2", revision="A", start_day=3)), events=list(
  list(id="w1", asset_id="S", generation="g1", status="completed", day=1,
       known_day=2, from_revision="A", to_revision="B", cost="2",
       evidence_id="signed-service-1")))
replay <- function() service_last_time_buy(list(path), 0, c(0,2,4), 3, 10, 0, 0,
                                         retrofit=ledger)$value
value <- replay()
stopifnot(identical(unlist(value$demand_paths$service$legacy_demand), c(1,0,0,1)),
          value$qty==2, value$expected_cost=="8", value$retrofit_cost=="2",
          value$without_retrofit$expected_cost=="12")
ledger$known_day <- 1
stopifnot(replay()$qty==4)
```

Each scenario and each feasible order quantity bears the realized work charge exactly once. `expected_cost_saving` subtracts the replayed total from the independently optimized no-work counterfactual. Both use the same demand drivers, opening stock, repair returns, quantity grid, inventory prices and shelf constraints. The work alternative is historical. The comparison gives no authority to undo completed work or reopen an expired ordering window. An as-of purchasing analysis should use only information available at its actual order decision. Supply `shelf` to enforce the order deadline and lead time. Costs are undiscounted in one currency over the input horizon.

## Distinguish repaired stock, purchase cash and service

`repair_availability(..., detail=True)` identifies its single-entity stationary time fraction. Establishing restoration performance for a whole repair network requires the network timing and demand data. In `spares`, `cycle.new_receipts` are serviceable new purchases; `released` is serviceable stock returned by repairs after transport. Both sources may arrive on the same day. The trace and core conservation account for each incoming unit once.

The `last_time_buy` shelf profile checks `order_day` against `last_order_day` before admitting a purchase. An eligible order can arrive after the cutoff if its lead time places it within the planning horizon. A new request after the cutoff can only select zero; a candidate grid requiring a positive buy then gives `INFEASIBLE`. Set `shelf.compare_service_capital=true` for a separate report per admissible order quantity on the same service-demand paths. Expected served and unmet quantities use the scenario probabilities. Expected inventory unit-days sum usable on-hand stock after each day's demands. Multiplying by the common unit replacement cost gives `inventory_value_days` in currency-days; `purchase_cash` is the initial procurement outlay. These are distinct from holding charges already included in expected cost.

## Distinguish the supplied kit from its OTIF result

Use `metrics.service(..., kit_detail=True)` or `metrics_service(..., kit_detail=TRUE)`. A kit comprises all submitted lines of one order. The physical result compares actual net receipts with every full line quantity at the observation date. A cancellation can close commercial backlog while leaving a component physically missing. The chosen OTIF tolerance and due date apply to punctuality. Lines with a missing selected date are identified in `unknown_due_lines`, and the other measurable lines remain in the denominator. An order with an unknown line date is excluded from the order OTIF denominator. Physical completeness can still be established for that order.

A release record with qty 1 and scrap_qty 2 against four returns moves one unit into stock, removes two destroyed units and leaves one unreleased. The release date must have been reached and the safety checks must pass.


## Size the service pool

With two failures on day zero, zero repair capacity and candidate stocks of
0, 1 and 2, set pool_options to those three sizes, acquisition_cost to 3 and
unserved_unit_cost to 10. The costs are 20, 13 and 6. The chosen size is two.
Each failure lacking an immediate replacement incurs the penalty once.
An optional target_fill rejects pools below the specified immediate fill rate.

For a separate criticality analysis, criticality_policy compares a fractional
threshold with the decline in fulfilled_orders or margin after reallocation.
A loss of one of two orders can represent only 1% of margin. The threshold
is inclusive. A nonpositive baseline leaves the share and decision undefined.
