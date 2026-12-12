# Buying lots, paying for overtime and carrying backorders

A planner can cover dated customer demand with stock, internal production or externally purchased finished units. In `planning.capacitated_lot` (R `planning_capacitated_lot`), three optional arguments give these choices finite capacity and explicit prices.

| Argument | Fields | Meaning |
| --- | --- | --- |
| `outsourcing` | `capacity`, `unit_cost`, optional `lead_time` (default 0) | Maximum whole units the supplier accepts per item and order period. An order placed in period t arrives in t + lead_time[t]. Its price is set in the order period. |
| `overtime` | `capacity`, `unit_cost` | Extra units of the shared production resource available in a period, and price per extra capacity unit used. Item and family setup time also consume this resource. |
| `backlog` | `limit`, `unit_cost` | Maximum outstanding customer units by item at period close, and charge per outstanding unit for that period. A unit outstanding for two periods incurs two charges. |

Item-period fields accept a scalar, a sequence matching the horizon, or an item-keyed mapping containing all planned items. Overtime accepts a shared scalar or period sequence. Quantities, resource loads and lead times are nonnegative whole numbers. Prices use a common currency and may be nonnegative decimal strings. Omitting an option gives it zero capacity. All backorders must be filled and exact terminal stock reached in the last period. Supplier orders must arrive within the horizon.

## Two products competing for tomorrow's capacity

Two A units are due today, and two B units tomorrow. There is no internal capacity today. Tomorrow one regular capacity unit and two overtime units are available. The sole supplier can receive one order for B today and deliver it tomorrow. The customer accepts a one-period delay for A.

```python
from scmopencore.planning import capacitated_lot

r = capacitated_lot(
    demand={"A": [2, 0], "B": [0, 2]}, capacity=[0, 1],
    setup_cost=0, unit_cost=2, holding_cost=1,
    outsourcing={"capacity": {"A": [0, 0], "B": [1, 0]}, "unit_cost": 3, "lead_time": 1},
    overtime={"capacity": [0, 2], "unit_cost": 2},
    backlog={"limit": {"A": [2, 0], "B": [0, 0]}, "unit_cost": 1},
)
assert r["status"] == "OK"
assert r["value"]["total_cost"] == "15"
```

```r
library(scmopencore)
r <- planning_capacitated_lot(
  demand=list(A=c(2,0), B=c(0,2)), capacity=c(0,1),
  setup_cost=0, unit_cost=2, holding_cost=1,
  outsourcing=list(capacity=list(A=c(0,0), B=c(1,0)), unit_cost=3, lead_time=1),
  overtime=list(capacity=c(0,2), unit_cost=2),
  backlog=list(limit=list(A=c(2,0), B=c(0,0)), unit_cost=1))
stopifnot(r$status == "OK", r$value$total_cost == "15")
```

| End-of-period posting | Today | Tomorrow |
| --- | ---: | ---: |
| B ordered from supplier | 1 | 0 |
| B received from supplier | 0 | 1 |
| A remaining on backorder | 2 | 0 |
| A produced internally | 0 | 2 |
| B produced internally | 0 | 1 |
| Regular capacity used | 0 | 1 |
| Overtime used | 0 | 2 |

Three internal units cost 6, one supplier unit costs 3, overtime costs 4 and the two delayed units cost 2. `cost_breakdown` records each of these amounts, plus setup and holding costs. Removing any one of the three options makes this plan infeasible.

## Interpreting a plan

- `outsourced_orders` and `outsourced_receipts` follow the same units at different dates. Only receipts enter inventory. Deliveries of whole outsourced items consume neither internal production capacity nor internal components. Purchased components can be issued on arrival. Internally produced components become issuable in the next period.
- End inventory less end backlog equals the previous net balance plus production, supplier arrivals and other scheduled receipts, less demand and component issues. Each item's positive stock and outstanding customer backlog are mutually exclusive at the period close. A component issue always requires physical stock. The planner aggregates backorders by item and period. Customer-specific late-order priority and age-specific penalties require separate inputs and models.
- Overtime pays for realized load above regular capacity. Supplier capacity is independent per item and purchase period. The current profile models a single shared internal resource and a stated unit purchase price. Replenishment contracts requiring minimum external order lots, tier prices or supplier-specific shared quotas can use `sourcing.allocate`.
- In finite scenarios, internal production and supplier orders placed at the same information node are identical across those paths. `policy` and `purchase_policy` expose these decisions. Each scenario reports its realized receipts, capacity use, end stock, backorders and cost. Overtime is charged on use. A staffing agreement requiring advance booking calls for a separate decision.
- For a small exhaustive regression, pass `search={"node_limit": 1000}` in Python or `search=list(node_limit=1000)` in R. Read the returned termination, bound and incumbent status before treating a limited search as optimal. The normal integer backend applies when search is omitted.
