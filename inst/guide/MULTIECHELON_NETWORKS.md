# Assembly service promises and dated stock transfers

## Position inventory at shared assembly stages

Use `scmopencore.multiechelon.guaranteed_service(stages, demand_basis="external")`
or `multiechelon_guaranteed_service(stages, demand_basis="external")`. Each stage
provides a unique ID, processing time in periods, possible integer outbound
service times, mean demand per period, a nondecreasing cumulative demand bound
indexed from exposure zero, and linear cost per unit of safety stock. The first
bound is zero. A root sets `inbound_service`. An assembly specifies every required
parent as `{"stage": "motor", "lag": 1, "units": 2}`. Lag is a fixed transfer
time and units is the positive BOM usage per unit of child output. An optional
`external_service_max` caps the stage's outbound promise.

An assembly can start once its last required input is ready. Its input service
time equals the maximum upstream promise plus the corresponding edge lag.
Exposure is the positive part of inbound service plus processing time less the
outbound promise. A promise allowing additional slack has zero exposure. Safety
stock is the positive part of the bound at that exposure less expected demand.
Each physical stage is costed once, including a supplier serving several paths.

With `demand_basis="stage"`, each curve already includes all demand for the
stage in its own units. With `"external"`, specify only local external demand
at each stage and equally long curves throughout the network. The method sums
downstream means and envelopes in reverse dependency order using the BOM usage
at each edge. If frame F requires two bolts directly and three modules each use
a bolt, one frame induces five bolts. Summing envelopes allows simultaneous
peaks and can be conservative. All input curves must cover every evaluated
exposure. Processing times and entitlements are fixed. The model assumes
periodic base stock, guaranteed supply within the promise and sufficient capacity.
The frontier dynamic program merges paths with the same promises still needed
downstream. Its memory grows with the number of jointly active choices. For
equal costs it chooses the smallest promise vector in topological order, with
stages ordered by ID within each dependency layer.

The bounded-demand model and maximum predecessor service follow Graves and
Willems. The published spanning-tree algorithm and this finite DAG frontier
recurrence have different computational costs. [Graves and Willems (2000)](https://pubsonline.informs.org/doi/10.1287/msom.2.1.68.23267)

### Reconcile local buffers and check the production boundary

Request `detail=True` in Python or `detail=TRUE` in R to inspect each physical
stage's mean demand, demand bound at its chosen exposure, mean exposure demand,
safety stock, holding rate and resulting local holding cost. Summing the local
costs reproduces the optimized network cost. Stage quantities use that stage's
own units. The reported `critical_parents` are all required immediate suppliers
whose promise plus lag attains the inbound service time. For a root the inbound
promise comes from the declared external lead and this list is empty.

For example, one assembly unit at the left branch uses two raw components and
one at the right branch uses three. Let the branches' one-period external
means be 1 and 2, and their demand bounds be 2 and 4. With one period of net
exposure at all three stages, local raw protection is
`2 × 2 + 3 × 4 − (2 × 1 + 3 × 2) = 8` raw units. Local finished-goods
protection is one left and two right units. At holding rates of 2, 4 and 5,
the network cost is `8 × 2 + 1 × 4 + 2 × 5 = 30`. Internal demand has
already entered the raw envelope through the bill of material.

The model scope identifies a rooted tree, a forest or an assembly DAG.
All incoming edges are required together. An optional `parent_mode` accepts
`"all"`. Alternative sourcing requires a routing decision and is rejected;
a directed physical rework loop also fails topology validation. The reported
optimum covers only the declared service choices, periodic base-stock operation,
deterministic lead times and the supplied bounded-demand curves.

To assess a nominal production constraint, add `capacity_per_period` to each
stage with an applicable finite limit, expressed in that stage's units per
period. The screen compares the sustainable stationary mean (including BOM
loads when `demand_basis="external"`) with its constant throughput. A rate
below that mean makes indefinite service from finite opening stocks infeasible.
In the example, seven units of capacity cannot sustain eight units of mean
raw demand. Eight or twenty units pass this necessary condition. Calendars,
batching, contention and transient queues still determine whether the finite
resource can support the proposed promise. The screen then reports
`UNDETERMINED` with headroom by stage and withholds an optimal promise.
Omit the capacity fields to evaluate the explicitly uncapacitated GS model.

## Route one stock item across several periods

Pass `dated={}` in Python or `dated=list()` in R to activate the calendar
profile of `multiechelon.rebalance` / `multiechelon_rebalance`. Opening stock
is an integer per node. Demand is a vector of integer quantities per node with
the same number of periods everywhere. Protected stock is a scalar or vector
per node, binding at each period close. A lane has `id`, `from`, `to`,
positive integer `lead_time`, integer departure-unit `capacity`, explicit
boolean `eligible`, and `unit_cost` per dispatched unit. Capacity and eligibility
can vary by departure period. Optional `dispatch_lot` and `received_lot` state
integer units per complete lot sent and received. A fixed dispatch fee
`fixed_cost` applies once per used lane and departure period.

The optional fields in `dated` are maps by node. Use `receipts` for pre-existing
incoming units, `holding_cost` per unit of closing inventory per period,
`terminal_minimum` for a hard final stock floor, and `terminal_value` for
a credit per unit of final inventory. Missing map entries default to zero.
Arrivals, including eligible pre-existing receipts, are available for local
demand and onward dispatch in their arrival period. Departures whose arrival
would fall outside the horizon are excluded. Unserved demand incurs the supplied
per-unit penalty in its own period and expires. A single whole-unit item, freely
allocable opening stocks and exogenous, certain lane lead times are assumed.
Protected quantities and terminal minima reserve units even when demand remains.
A terminal credit above the shortage penalty may make retaining stock economical.
Incorrect residual values can therefore change service decisions.

The native integer solver minimizes freight, fixed dispatch fees, shortage and
holding cost less terminal credit. Equal-cost plans first minimize unmet demand
in node-ID and period order, then dispatched lots in lane-ID and period order.
The method reconstructs each node-period inventory ledger and the cost
components from physical flows. The no-transfer comparator uses the identical
service, protection and residual-value rules. If only transfers make the
terminal floor feasible, its comparator status is `INFEASIBLE` and both the
comparator cost and savings are null.

For example, A has two units, B and C have none, and C needs one unit on day 2.
Let A→B ship both units on day 0, with one serviceable unit arriving on day 1.
B→C can dispatch that unit on day 1 for arrival on day 2. At unit freight of 1
on each lane, zero holding cost, no fixed fees and a shortage cost of 8, the
fulfilled route costs 3 and saves 5. Closing B→C on day 1 removes the route.
A terminal reserve of one at C requires an additional received unit to meet both
objectives. The returned ledger shows whether the reserve displaces service.

## Contracted minimum fulfillment and custody

In the dated redistribution model, `minimum_served` maps each node to a per-period number of units that must be fulfilled. A mandatory delivery of one unit can justify a transfer costing 7 even when the ordinary shortage penalty is 2. If the baseline cannot supply the unit, its status is `INFEASIBLE` and no monetary savings are calculated.

Use `restricted_pools` for opening stock or dated receipts that cannot leave a node. Each entry has a unique `id`, a `node`, an `owner`, an `opening` quantity, optional `receipts` over the common horizon, and a Boolean `local_use`. These quantities are subsets of the declared physical opening and receipts. With local use permitted they can satisfy that node's demand. Otherwise they stay in custody. The output shows each pool's use and ending balance by day. Stock outside these pools is available under the declared lane eligibility and protection constraints.

A single-source lane with explicit eligibility, conversion lots, transport charges or period-specific capacities uses the same whole-unit network optimizer as a multisource lane. In uncapacitated lot sizing, `unit_costs` sets the purchase price at each order date. `terminal_policy` sets either an exact or minimum closing quantity. Opening stock remaining after all demand can make an exact terminal target infeasible. End-period carrying cost includes the requested terminal stock.
