# Planning physical freight

## Freight already in transit

A vessel carries two pallets to hub H. It arrives on day 1. Customs clearance is due on day 2. The hub handles freight on days 1 and 3. Both pallets first become available on day 3, in time for the truck reaching the customer on day 4. At 0.50 per pallet-day, holding the pallets costs 2.00. The truck costs 4.00 per pallet, bringing the decision cost to 10.00.

```r
library(scmopencore)
result <- network_transport_plan(
  nodes=c("H","B"), supply=list(),
  demand=list(list(id="order", node="B", day=4, qty=2)),
  departures=list(list(id="truck", from="H", to="B", departure_day=3,
                       arrival_day=4, capacity=2, unit_cost="4")),
  horizon_day=4, holding_cost="0.5",
  in_transit=list(list(id="vessel", destination="H", arrival_day=1,
                       clearance_day=2, qty=2)),
  handling_days=list(H=c(1,3), B=4)
)
stopifnot(result$value$total_cost == "10")
```

Each arrival contributes supply once. Enter freight already underway in `in_transit` with its fixed destination. Include confirmed opening stock and other inbound supplies in `supply`. An explicit unknown clearance date produces `UNDETERMINED` for the balanced full-delivery problem. Use the date available at the planning cutoff. The function takes no decision about customs entitlement. A node omitted from the handling calendar operates every day. At a listed node, a planned departure needs a loading slot on departure day and an unloading slot at its destination on arrival day. Available stock may wait at a node at the supplied unit holding cost.

## Pallet positions

In load consolidation, set `pallet_positions` to the number of standard footprints in each vehicle. One shipment row represents one pallet. Give stackable rows a common `stack_class` and set its maximum permitted height in pallets through `stack_limits`. A fragile or unclassified pallet takes one position. Two matched crates stackable two high plus one fragile crate need two positions, provided their combined weight and volume also fit. Shape, axle loading and securing the load require separate checks.

## Incompatible consignments

In vehicle routing, identify each consignment by its pickup stop and pair it with the matching delivery. Pass `cargo_conflicts` as pairs of pickup IDs. The positive pickup quantity must match the quantity removed on delivery. The same vehicle can carry incompatible consignments on successive legs once the first delivery is complete. These checks apply to exact routing and to insertion routing. An unsuccessful insertion leaves feasibility unresolved.

## Capacity purchases

A facility with one installed unit can buy a line supplying three additional units for a single charge of 5, or rent up to two units at 3 per unit used. With one additional unit of demand, renting costs 3. With two additional units, the line costs 5 and leaves one installed unit unused. Supply each line as a distinct capacity module with its own identifier. A site must be open before it can buy modules or rent capacity. The result reconciles site and module fixed costs, variable capacity charges and transport costs.
