# Freight tariffs, driver breaks and facility end values

## Choose a bookable departure

An explicit departure tariff has a unit price, an optional fixed charge for using the slot once, and an optional minimum quantity when the slot is used. Closed slots incur no cost. Set `eligible=False` in Python or `FALSE` in R to close a departure. The inclusive `booking_cutoff_day` requires `as_of_day`; a booking at the cutoff is permitted. A new shipment can only use a departure at or after the origin. Previously dispatched stock belongs in `in_transit`. Shared quotas, loading/unloading calendars and clearance continue to constrain quantities. A booking cutoff later than departure is invalid.

```python
from scmopencore.network import transport_plan

route = {"from": "A", "to": "B", "departure_day": 1, "arrival_day": 2, "capacity": 4}
r = transport_plan(
    ["A","B"], [{"id":"s","node":"A","day":0,"qty":3}],
    [{"id":"d","node":"B","day":2,"qty":3}],
    [dict(route,id="rail",unit_cost=1,fixed_cost=3,minimum_qty=3,booking_cutoff_day=0),
     dict(route,id="van",unit_cost=4)], 2, as_of_day=0)
assert r["value"]["departures"] == {"rail": 3, "van": 0}
assert r["value"]["total_cost"] == "6"
```

```r
library(scmopencore)
slot <- list(from="A",to="B",departure_day=1L,arrival_day=2L,capacity=4L)
r <- network_transport_plan(c("A","B"),list(list(id="s",node="A",day=0L,qty=3L)),
  list(list(id="d",node="B",day=2L,qty=3L)),
  list(c(slot,list(id="rail",unit_cost=1,fixed_cost=3,minimum_qty=3L,booking_cutoff_day=0L)),
       c(slot,list(id="van",unit_cost=4))),2L,as_of_day=0L)
stopifnot(r$value$total_cost == "6", r$value$fixed_departure_cost == "3")
```

At origin 1 the rail booking has closed. The van moves the same three units for 12. A movement of two units falls below the rail minimum even when the booking window is open. The returned activated departure IDs identify the actual slots used. A fixed departure charge is distinct from the unit freight and holding amounts.

## Driver calendar

Each vehicle may include `breaks=[{"start":1,"finish":3}]` in Python or `breaks=list(list(start=1L,finish=3L))` in R. The intervals must be disjoint and within the declared shift. A nonpreemptive drive of two units starting at time zero would cross this break. Its earliest departure is therefore time 3 and arrival 5. A driver already waiting at the customer may take the break there. The same calendar applies to service and the return leg. Exact and insertion routing use identical feasibility rules. Routes with breaks report `route_trace`. Each visit gives arrival, start and finish, and each vehicle records its depot return time.

## Container type and tariff

Pass `container_types` to `network.load_consolidation` or `network_load_consolidation` as a list of types with `id`, `weight_capacity`, `volume_capacity` and `fixed_cost`. `available_count` limits the number of containers of that type across the plan. Omitting it allows enough containers for all shipments. `per_weight_cost` and `per_volume_cost` multiply actual loaded mass and volume. The type rows specify the tariffs and capacities used when this option is enabled. Global waiting cost, pallet geometry, incompatible shipments and latest departure remain active. Each returned load identifies its type and tariff excluding wait charges.

For example, two shipments of mass 2 each fit either two small containers (capacity 2, fixed charge 4) or one large container (capacity 4, fixed charge 6). With equal readiness the large container costs 6. If the second shipment is ready two days later and the first costs 2 per day to hold, consolidation costs 10; two small containers cost 8.

## Facility horizon

Each selected site pays its original opening cost plus any `closure_cost` and recovers its declared `terminal_value` at the horizon. Enter all three on the same discounted valuation and currency basis. A selected site must satisfy `minimum_operating_periods`. For a static facility portfolio the explicit `horizon_periods` is the duration of operation, starting at period zero; it does not multiply the once-only input demand or freight. Dated transition profiles use their own horizon and independently dated demand and asset capacities.

With opening 4, transport 2, closure 5 and a realizable terminal credit of 7, the net cost is 4. A minimum term of two periods rules this site out for a one-period horizon. The economic profile returns `objective_lower_bound`, `absolute_gap` and `optimal` after exact portfolio enumeration and flow checks. The guarantee concerns the finite supplied candidates and terms. Deferred openings, later closure choices and uncertain asset resale require alternative dated scenarios.

