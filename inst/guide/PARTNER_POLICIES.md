# Comparing independent depot replenishment with network coordination

A stocking point deciding from its own reorder point can miss a partner's
imminent demand, even when the network owns enough stock. W07 can replay that
policy and optimize a coordinated alternative against the same dated, firm
customer commitments. Both policies use the same opening receipts, title,
source reserves, dispatch capacities, lead times, costs and terminal valuation.

```python
import json
from importlib.resources import files
from scmopencore.workflows import plan_partner_rebalance

path = files("scmopencore").joinpath("datasets/partner_policies.json")
comparison = plan_partner_rebalance(json.loads(path.read_text()))
assert comparison["local"]["served"] == 1
assert comparison["coordinated"]["served"] == 2
assert comparison["savings"] == "13"
```

In R, load `system.file("extdata","partner_policies.json",package="scmopencore")`
using `jsonlite::fromJSON(..., simplifyVector=FALSE)` and pass the result to
`plan_partner_rebalance()`.

## Shared planning boundary

The `policy_comparison` input covers one fungible item in integer units and a
finite period calendar starting at zero. `demand` maps each physical node to a
vector of commitments known at the planning origin. If input records include
`demand_known_day`, give a knowledge date for every node and period. Later-known
or unresolved commitments return `UNDETERMINED` before either policy is scored.
The planning-origin commitments can include peaks. Historical calibration
and prior demand estimates must likewise be frozen before evaluation.

- Each node gives an ID, a primary replenishment lane, annual demand in its own
  units (including dependent withdrawals where relevant), maximum quantity per
  primary dispatch, any nonallocable protected units, and a per-unit warehouse
  holding charge per period. The primary arcs form an acyclic network rooted
  at named external suppliers. A supplier's stock is outside the capital
  boundary until dispatch.
- The local safety-stock calculation uses an ex ante discrete distribution of
  cumulative demand during the lead time of that node's primary lane. Supply
  integer `qty` and probability `prob` per scenario and a target
  `service_probability`. The reorder point is its lower quantile and safety
  stock is that quantile less mean protection demand. Optional
  `protection_periods` must match the lane lead time.
- Each lane gives an ID, source, destination, whole-period positive lead time,
  departure capacity and eligibility (scalars or vectors), optional
  `lot_multiple`, unit cost per piece and fixed cost per active dispatch date.
  External unit costs include acquisition and any variable freight; internal
  unit costs are transfer charges. Primary maximum quantities and all physical
  capacities bind in both plans.
- Inventory lots have unique `id, node, qty, disposal_right`. In-transit movements
  have unique `id, from, to, qty, arrival_day, disposal_right`. Initial entitled
  transit has already left the source before period zero. Only its arrival
  increases destination stock. Foreign lots remain outside both planning
  balances. Holding and finance costs start at the evaluation boundary.
- Declare common `unit_value` for inventory capital, `capital_rate` per period,
  `periods_per_year` for EOQ calibration, `shortage_cost` for each unmet unit,
  and `terminal_value` per final owned unit. The residual value represents the
  future use or recovery of closing stock. A high residual value can therefore
  change service decisions. Both alternatives admit the same closing inventory
  possibilities. Each new departure must arrive within the horizon.

## Decisions and physical accounting

The local policy chooses the legal order quantity Q minimizing
`annual_demand × fixed_cost / Q + annual_unit_holding_cost × Q / 2` on the
primary lane's lot grid. Annual unit holding cost includes warehouse holding and
inventory financing. Positive demand, ordering cost and annual holding cost each
have to be supplied for a meaningful EOQ. Each period opens with due arrivals,
then serves local demand from unprotected stock. At close, each node's inventory
position equals available stock plus deliveries already in transit to it. When
position is at or below its reorder point s, it requests sufficient full Q lots
to exceed s, constrained by the lane, maximum dispatch quantity and source stock.
Insufficient current offers are reviewed again next period. Depot reviews start
at the deepest dependency level; same-level requests follow node-ID order.
The isolated policy places orders along its designated primary supply chain.

The coordinated policy chooses all legal external purchases and qualified
internal transfers in a single time-expanded integer model. An arrival can
continue on another positive-lead lane in the same period. It minimizes
acquisition and handling, active dispatch charges, warehouse holding, financing
of owned on-hand and in-transit stock, and lost-service penalties, less final
residual value. The deterministic integer optimizer breaks ties by shortfall and
then dispatch quantities. Local inventory targets are stocking decisions in the
baseline; source reserves representing contractual obligations bind in both.
The optimality claim applies to this finite, fully known calendar. Uncertain
future demand, a stochastic service guarantee, joint optimization of safety stock
for several SKUs and accounts-receivable or accounts-payable financing require
additional evidence and models.

Each reported trace gives opening and closing quantities, arrivals, departures,
fulfilled commitments and losses per node and period, with one network-wide
in-transit balance. A purchased unit enters the capital boundary at dispatch.
Capital-periods sum all closing on-hand and transit quantities multiplied by the
common unit value. The average divides that sum by the number of periods.
Cost uses actual dispatched quantities, active dates, actual inventory exposure
and actual lost demand. The calibration EOQ cost is a rate used to set Q.

In the packaged example a depot owns two units while a partner has seven
unentitled units and a two-unit commitment in period 1. The lane takes one
period. Local Q of one sends one unit, leaving one unmet, and binds 30 currency
unit-periods of capital. The network sends two on day 0 and binds 20. Both use
the same one-unit dispatch fee. The local plan incurs storage 2, financing 3
and shortage 20, and receives a residual credit of 10, for net cost 16.
Coordination incurs financing 2 and the dispatch fee 1, for net cost 3.

The local reorder rule follows the economic order quantity and inventory-position
models described in the [MITx Supply Chain Fundamentals key concepts](https://scx-static-assets.s3.amazonaws.com/SCx%20Key%20Concept%20Documents/KeyConcept_SC1x_SV.pdf#page=39).
