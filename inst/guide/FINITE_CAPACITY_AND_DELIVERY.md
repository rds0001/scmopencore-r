# Delivery evidence and shared physical capacity

The five runnable input objects in `finite_capacity_cases.json` cover orders delivered in parts, measurement of the first promised date, moving a production line, sharing an express contract and checking a vehicle manifest.

```python
import json
from importlib.resources import files
from scmopencore import allocation, network
x = json.loads(files("scmopencore.datasets").joinpath("finite_capacity_cases.json").read_text())
print(allocation.repromise(**x["otif"])["value"]["otif"])
print(network.transport_plan(**x["express"])["value"]["departures"])
```

```r
x <- jsonlite::fromJSON(system.file("extdata","finite_capacity_cases.json",
                        package="scmopencore"), simplifyVector=FALSE)
do.call(scmopencore::allocation_repromise, x$otif)$value$otif
do.call(scmopencore::network_transport_plan, x$express)$value$departures
```

## Splits and first promises

For single-period whole-order allocation, `partial_deliveries` gives unique dated-or-undated historical posting IDs, the order ID and positive quantities per component. Pass physical supply remaining **after** these issues. The optimizer allocates only remaining requirements and credits the complete order once. A previously completed order remains credited even at negative margin. Each order's `completion` lists previously delivered, newly allocated and still outstanding quantities. New allocations represent proposed shipments. A duplicate posting ID, component outside the bill or overdelivery is invalid. With free capacity, the optimal lexicographic value cannot decrease. An additional high-priority order can reduce gross margin while improving that primary tier objective.

For a dated repromise, `delivery_evidence` lists required quantity for each original order and actual shipments with id, order, day, known_day and quantity. Quantities use the same deliverable unit within each order. Only events known by as_of_day count. complete_through_day is the inclusive date for which shipment reporting is complete. Compare observed quantity by the original and revised due dates. Orders past due with incomplete evidence receive unknown, future maturities pending, and withdrawn proposals withdrawn. Report passed and failed counts with the exact passed/evaluated fraction and both order-level assessments. In the example the first unit met day zero, the second met the revised date two. The original two-unit OTIF failed and the revised promise passed.

## Facility transitions and express quotas

Supply `transition={horizon,assets}` in a location study to choose a single site/module portfolio for the entire horizon. Demand, site and lane capacities and lane eligibility can vary by day. Demand is due in its own period. Charge site/module fixed costs once; base and flexible capacities belong to their own site and exclude any physical capacity separately listed as an asset. Each asset has an id, a capacity calendar and dated placements with site, inclusive from_day and exclusive until_day. Gaps are downtime. A shareable pool can supply multiple currently eligible open sites using its single daily capacity. An indivisible asset reported simultaneously at two different sites gives UNDETERMINED until its location is resolved. The daily result identifies each asset's units actually used at each site. Moving a four-unit line between plants never creates eight daily units.

Pass `shared_capacity` to transport planning for external carrier allotments. Each row gives id, integer capacity and a list of departure IDs. Each shipment unit on a listed departure consumes one unit of every applicable allotment; the scope is the listed departures across the modeled dates. The integer minimum-cost plan preserves the original origin/destination of every eligible lane and publishes actual shared usage. In the example only one of two expedites can operate. The one-unit quota goes to A, where the saving is 6 instead of 3; B uses its regular service. Total modeled cost is 5.

## Vehicle and packing evidence

For independent mass and cubic-volume limits, use the existing load_change, initial_load and capacity fields in one consistent mass unit, and supply volume_change on **every** stop plus volume_capacity and initial_volume on **every** vehicle. The trace lists service arrival/start/finish, onboard mass and volume after each visit, and return time. A pickup/delivery pair travels on one vehicle in the required order. Exact finite routing covers at most nine stops. An exact route failure in the two-dimensional profile includes a feasible partial assignment and missing mandatory stops. The insertion heuristic returns NOT_SOLVED if it stalls, with its current partial routes and outstanding stops. Partial assignments do not satisfy the full manifest.

Aggregate load consolidation checks declared mass, volume, compatibility, dates and any named standard pallet positions. With missing box dimensions the geometry flag is NOT_CHECKED. Counting standard floor positions produces STANDARD_PALLET_POSITIONS. A spatial packing certificate requires qualified dimensions, orientations and a separate geometric model.

planning_day bounds new operations. Fixed starts preserve existing capacity commitments. A fixed three-day operation starting on day zero still occupies its resource until day three when the next quote is calculated on day one.


## Partial acceptance and compensation

For a dated order or route, split_delivery can specify an accepted schedule.
For example, with one K available today and one arriving tomorrow, use
`{"accepted":true,"installments":[{"day":0,"requirements":{"K":1}},{"day":1,"requirements":{"K":1}}]}`
against a total requirement of two K. Each part uses stock on its own day.
The offer is accepted as a whole. Its final shipment determines lateness.
Use alternative configurations to compare permitted schedules. For a revised
promise, reschedule_cost is a fixed charge for changing the original delivery
date. Net margin deducts this charge once alongside route and delay costs.

For rationing, minimum_lots gives the smallest positive allocation per claimant.
Protected quotas are raised to that floor. Exclude impossible lots before
sharing stock. Reapply the policy after removing the smallest subminimum
award, breaking ties against the last identifier. carryover_rules caps the
amount of unmet demand to take forward per claimant. Unlisted claims expire.
