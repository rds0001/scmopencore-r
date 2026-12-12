# Release dates, available stock and customer commitments

## Two assembly orders cross an engineering change

Two assemblies are due on day 3. Assembly takes one working bucket. Five boards are on hand. Issue A uses two boards and expires at the start of day 2. Issue B requires three from that day onward. The planner knew both bills on day 0.

One confirmed run retains issue A and its scheduled release on day 2. The second assembly needs a new release. Supply the confirmed run in `firm_orders`, exclude it from `scheduled_receipts`, and declare `require_bom_coverage=["assembly"]`. With a freeze through day 1 the additional release can start on day 2.

| Release day | Source | Issue | Boards | Receipt day |
| --- | --- | --- | ---: | --- |
| 2 | Confirmed run | A | 2 | 3 |
| 2 | New release | B | 3 | 3 |

The component issue ledger accounts for all five boards. If the confirmed run has already drawn its two boards, supply opening stock of three and mark that run with `components_issued=true`. Material planning then reports only the outstanding issue of three. An inclusive freeze through day 2 would instead leave one missing assembly at the close of day 3. Additional receipts can occur once a release and its lead time fit the remaining calendar. The plan exposes this shortage by material and bucket.

`planning.mrp` / `planning_mrp` evaluate effective and knowledge intervals as half-open and use listed working buckets for lead offsets. A declared manufactured item with a positive unissued release and missing BOM coverage returns `UNDETERMINED`. Other items may be purchased parts on a day without a bill. Past-due proposals enter component netting at the first modeled bucket and retain an exception. To resolve their original issue date, supply an earlier calendar. Confirmed receipts predating the calendar belong in opening stock. An outstanding receipt from a pre-horizon release requires explicit confirmation that its components were already issued.

## Check the production resource

For six units due in the second period, an integer production run uses lots of three, two capacity units per piece and one unit per setup. Available capacities of seven and twelve imply limits of three and five pieces after setup. An additional availability cap of four pieces in period two leaves one legal lot in each period. Both periods must produce three.

Pass `bound_details=true` to `planning.capacitated_lot` / `planning_capacitated_lot`. The `activation_bounds` records expose the capacity, availability, horizon and lot limits. The solver enforces the rounded lot-count bound on each setup. An internally consumed component may need more than its external demand, so its horizon limit conservatively sums the physical period maxima. For finished items the exact terminal balance bounds horizon production. Shared capacity and concurrent family setups can further restrict use. A missing physical capacity yields `ERR_UNPROVEN_LOT_BOUND`.

## Apply the holder's disposal rights

Seven units sit at the hub. A supplier permits five of them to be consumed locally and prohibits onward shipment. A branch needs five tomorrow and the overnight lane has eight places. Enter physical opening stock of seven and add one `stock_lots` row for five units with `local_use=true` and an empty `transfer_lanes` list. The free two can ship today. Five remain at the hub, and the branch misses three. The `planning.drp` / `planning_drp` result exposes individual draws from restricted lots and their remaining balances. Receipts and unrestricted opening stock can serve any eligible use. An expressly permitted transfer conveys general disposal rights at destination. Retained supplier rights across multiple transit legs require a separate ownership model.

## Check working hours and the delivery promise

With mean demand eight and variance four per eight-hour shift, twelve working hours of lead time and six hours of review represent 2.25 shifts. Under independent stationary demand increments, expected demand is 18 and variance is nine. A safety factor of two gives six units of protection and a reorder point of 24. Select `time_profile="continuous_increments"` and give the four `calendar_hours` fields to `inventory.safety_stock` / `inventory_safety_stock`. Whole-period random sums accept integer review periods and lead moments attainable by an integer count. Convert timestamps to working hours before the call.

An option that saves stock can still miss delivery. With two promises of two days, local delivery times of one and two qualify. Pooled delivery times of three and two miss the first promise by a day. `multiechelon.risk_pooling` / `multiechelon_risk_pooling` report both delay vectors, the eligible layouts and the stock comparison. The customer-day check uses supplied times for the modeled layouts. Route optimization and uncertain transit-time service levels require a separate transport model.

Run the included Python or R example named `release_planning` to reproduce the engineering-change, protection-stock and customer-delivery decisions.

## Production planning with a decision deadline

A planner needs one part in the second period. Making it early costs 1. Waiting until the due period costs 5. Both periods have capacity for one unit, with zero setup and holding cost. A search with four nodes reaches the first complete feasible plan, producing in the due period. The cost lower bound is 1, so the remaining absolute gap is 4.

```python
from scmopencore.planning import capacitated_lot

plan = capacitated_lot(
    demand=[0, 1], capacity=[1, 1], setup_cost=0, unit_cost=[1, 5],
    holding_cost=0, search={"node_limit": 4, "time_limit_seconds": 2},
)
assert plan["status"] == "FEASIBLE"
assert plan["value"]["search"]["absolute_gap"] == "4"
```

```r
plan <- scmopencore::planning_capacitated_lot(
  demand = c(0L, 1L), capacity = c(1L, 1L), setup_cost = 0,
  unit_cost = c(1, 5), holding_cost = 0,
  search = list(node_limit = 4L, time_limit_seconds = 2)
)
stopifnot(plan$status == "FEASIBLE", plan$value$search$absolute_gap == "4")
```

With a larger budget the model produces in the first period, attains the lower bound and proves optimality. A zero-node or expired time budget returns `NOT_SOLVED` with no production decision if no feasible leaf has been reached. Exhausting the entire tree without a viable leaf proves `INFEASIBLE`. Fractional seconds are accepted. Timeouts are cooperative: elapsed time includes model preparation, and a single preparation or leaf verification may finish after the requested deadline.

For declared budgets the model enumerates whole production decisions in increasing lot order. All states at an information node share the same decision. For each complete policy it checks period capacity, component availability, setup families, lot restrictions and terminal balances in every scenario. The cost lower bound for nonnegative costs prices the minimum net production at the cheapest unit rate and omits setup and holding costs. Scenario bounds use the original probability weights. This bound can be loose. For large production grids an explicitly budgeted enumeration may terminate before its first feasible solution. An omitted search budget uses the existing dynamic program or shared-resource MILP.

## Preserve a booked distribution transfer

Pass `fixed_shipments` to `planning.drp` (Python) or `planning_drp` (R) to preserve
previously agreed departures in the whole-unit network plan. A firm row has a
unique `id`, a `lane_id`, a zero-based `ship_day` inside the horizon and a
positive `qty` in physical units sent. Each booking must be an integral number
of dispatch lots. Booked departures may require earlier replenishment through
the network. They compete for the same entitled stock and daily lane capacity
as newly planned transfers.

For example, the hub has two units. Tomorrow B needs both, while one unit
is already booked to A today. Both routes take one period and each has capacity
two. With `fixed_shipments=[{"id":"booking","lane_id":"HA","ship_day":0,"qty":1}]`
the plan sends one unit on each lane. A finishes tomorrow with one unit in
stock and B has one unmet unit. The day-zero ledger closes with two in transit.
Without the booking, both units can serve B.

A feasible result preserves every ID in `fixed_shipments`. Each aggregated
shipment separates `fixed_qty` from `additional_qty`. Multiple bookings on
one lane and day share its capacity and incur one lane-day activation charge.
The final ledger includes goods already sent whose arrival falls outside the
horizon. Transit losses are recognized at arrival. A physically infeasible
booking set returns `INFEASIBLE` and the commitment IDs under consideration.
Invalid identifiers, a duplicate ID or a departure outside the planning
horizon return an input error. Supply `scheduled_receipts` only for independent
external deliveries; the model posts the arrivals of booked transfers itself.
