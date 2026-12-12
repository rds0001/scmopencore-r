# Make, buy or combine capacity over several periods

Use `sourcing.make_or_buy(model=model)` or `sourcing_make_or_buy(model=model)`. The original positional call continues to compare the cost of making, buying or mixing a single quantity. The model profile optimises one specified deliverable over equally spaced periods, using incremental future cash and the value of foregone contribution. It evaluates three strategies using identical demand and service requirements.

| Strategy | Decisions |
|---|---|
| MAKE | Fulfil each due quantity from existing or newly commissioned internal capacity. |
| BUY | Fulfil each due quantity from one or more eligible suppliers. |
| MIX | Combine internal production, investments and eligible supply contracts. |

The result identifies the best strategy and returns a separate feasible plan or solver status for each. Common revenue can be included as end-of-period receipts. A negative `economic_npv` with no receipts represents the present value of the economic cost. For identical top-level economic values within the documented numerical tolerance, the report lists MAKE first, then BUY, then MIX. The mixed strategy is allowed to select a pure plan.

## Requirements and decision timing

Supply a common `currency`, a per-period `discount_rate` greater than −1, and integer `demand` due in each period. A requirement record declares `functional_unit`, `service_class` and `max_lead_periods`. Every eligible source must be qualified, supply the same unit and service class, and meet the maximum lead time. A lower quoted price cannot make a different service equivalent. An absent decisive qualification gives UNDETERMINED with the incumbent among documented eligible sources. Excluded sources cannot supply a unit. This profile assumes one quality-adjusted deliverable per accepted unit.

Number operating buckets from 0 to T−1. An order released in bucket j with integer lead L delivers in bucket j+L. In the default profile, deliveries match demand exactly in each due bucket. The optional `inventory` record enables opening stock, committed inbound units and carryover. Source capacities are measured in units available to release per order bucket. Cost and capacity parameters can be scalar or a vector of length T. The investment and offer lists contain unique IDs.

**Own capacity.** `make.capacity` is the maximum available base capacity. Its `free_capacity` portion is genuinely spare. Each base unit above free capacity consumes `opportunity_per_unit` in displaced contribution. This is separate from manufacturing `unit_cost`. The avoidable `fixed_cost` is incurred once in every production period with any production, also when the work uses a newly purchased asset. Previously incurred cost and unchanged allocated overhead do not belong in this input.

**Additional capacity.** Each investment has candidate `start_periods`, `commission_lag`, incremental per-period `capacity`, `capex` and horizon-end `residual_value`. Investments in the same optional `exclusive_group` are alternatives. Independent investments may coexist. At most one start is chosen per investment. Capacity becomes usable in order bucket start+commission_lag, then remains installed through the horizon. If declared, `fixed_operating_cost` is charged in every commissioned bucket, including idle ones, and `unit_extra` applies to the actual volume on that asset. Variable manufacturing cost applies to all internal units. Each selected asset must serve some actual demand in the model. Residual value means incremental expected cash recoverable at the common appraisal horizon; historical carrying value is excluded.

**External supply.** Each offer declares `capacity`, `unit_cost`, `min_term` and an eligible qualification, unit, service class and lead time. Optional price components are `quality_unit_cost` and `transport_unit_cost`. The solver can activate a supplier once, during a contiguous interval beginning on an allowed `start_period` from its `start_periods` list. An eligible offer with no list may start in any horizon bucket. The one-time transition charge is `start_fee`. The per-period `retainer` is charged throughout the active contract, even without an order that period. A last-bucket start must pay the remaining minimum term past the service horizon. The final stated retainer rate continues for the compulsory tail. A selected contract must serve at least one unit. Multiple suppliers may each serve part of an order.

## Carrying stock and settling committed receipts

With `model.inventory`, each period opens with the previous closing balance. Add committed receipts and completed make/buy deliveries before deducting the full due demand. The closing quantity must lie between zero and the declared closing `capacity`. Opening inventory and committed units are assumed fungible, qualified and available to every strategy in the stated functional unit. The strategy name describes subsequent discretionary releases. Contractual receipts are fixed in time, quantity and price, including in the pure MAKE alternative.

| Inventory field | Meaning |
|---|---|
| `opening_stock` | Nonnegative whole available units before period zero. Defaults to zero. Historical acquisition costs have already been incurred. |
| `holding_cost` | Cost per unit of closing stock, paid at finance time period+1. A scalar or a vector of period rates. Includes the final bucket. Defaults to zero. |
| `capacity` | Optional nonnegative integer cap on closing units, scalar or one value per period. Same-period receipt and consumption require no closing storage. |
| `firm_receipts` | Each row has a unique `id`, physical `arrival_period` from 0 to T−1, positive integer `qty`, nonnegative `unit_cost` and an absolute nonnegative finance `payment_period`. Payment may precede delivery or fall after T. A prepaid historic invoice has zero outstanding unit cost. |

Each feasible plan returns `inventory_trace` with opening stock, dated firm/make/buy receipts, demand and closing stock. `firm_receipts` identifies the individual contracts. The cash ledger charges `firm_supply` once at the contracted payment date and `inventory_holding` on each closing balance. New releases may supply later demand. The required terminal stock equals the unavoidable residual from opening stock and committed receipts after satisfying demand on or after their physical availability. This excludes speculative terminal production and assigns no resale credit to the residual. Optional price sensitivity applies to new discretionary purchases only. Valuation includes future committed payments in every strategy. Past opening-stock cost has no incremental effect.

## Cash flow, displacement and capital

The opening of bucket j is finance time j, with the bucket closing at j+1. The input discount rate is effective per bucket. All amounts use the same currency and price basis.

| Event | Finance time | Ledger sign |
|---|---|---|
| Equipment purchase or supplier transition | At start j | Negative |
| Manufacturing or purchasing, quality and freight | j+1 plus the source's nonnegative `payment_lag` | Negative |
| Avoidable production fixed charge, running cost, contractual retainer | End of the operating or committed bucket | Negative |
| Refundable incremental working capital per ordered unit | Release of the order at j, recovery at delivery+1 | Negative, then positive |
| Common customer receipts | At end of each service bucket | Positive |
| Residual proceeds on purchased assets | At T | Positive |
| Lost contribution on displaced internal capacity | At j+1 | Positive opportunity cost, excluded from booked cash |

Use `working_capital_per_unit` for a refundable deposit or net incremental operating capital requirement outside the quoted expense. A payable already represented by a lagged unit price should not also appear as a deposit. `initial_cash` affects the displayed liquidity balance, not project value. `sunk_costs` records identified historical amounts; the reported total is excluded from all alternatives' cash, valuation and ranking.

For each plan the software reconstructs actual financing-date cash entries from selected starts, contract end dates, orders, capital deposits and residual proceeds. It independently verifies original integer feasibility, demand fulfilment, displacement and the optimisation objective. The results include:

- `make` and `buy` by **delivery** bucket; `base_orders`, `displaced`, `asset_orders` and `offer_orders` by **release** bucket.
- `investments` and `contracts` record selected starts and inclusive contract ends; an end may fall beyond T−1.
- `cashflows` reports actual cash, non-cash displacement, signed components and closing cash from time zero to the last payment. `peak_funding` is the largest shortfall against zero. `peak_working_capital` is the maximum net recoverable deposit outstanding.
- `cash_npv` discounts actual cash at (1+r)^(−t). `economic_npv` subtracts `opportunity_pv` from that cash value. `verified=true` requires the reconciled economic result to match the primary solver objective within relative tolerance 10⁻⁸, with a unit absolute floor.

The optimiser solves bounded integer models with activity indicators, one-time starts, capacity activation, minimum-term obligations and per-bucket supply balances. Python uses SciPy/HiGHS through the optimisation extra, R uses lpSolve. On the primary optimal face a stable sequential tie rule minimises decision columns in order: base production/displacement, investments and their production in sorted asset-ID order, activation, then supplier starts, activation and quantities in sorted supplier-ID and chronological order. INFEASIBLE indicates an empty strategy feasible set. NOT_SOLVED distinguishes unavailable backends, numerical limits and a failed replay. A partly qualified source can make the overall conclusion UNDETERMINED while leaving the documented incumbent available for inspection.

## Break-even and sensitivity

The single-period quantity profile also returns `pure_cost_crossing_feasibility` with `common_capacity` and `status`. The candidate quantity solves equality of the two active pure cost lines including opportunity cost. A `FEASIBLE` crossing has positive integer units within both capacities. `BETWEEN_INTEGER_QUANTITIES`, `OUTSIDE_CAPACITY` and `NONPOSITIVE` distinguish algebraic intersections outside this operating domain. `COINCIDENT` means identical cost for every positive integer quantity within the common capacity. `PARALLEL`, `NO_COMMON_CAPACITY` and `NO_QUALIFIED_BUY` identify the other cases. At zero units neither strategy incurs an activation cost. For make cost 100+q, buy cost 6q and capacities 2 and 3, the mathematical crossing is 20 and the common feasible limit is 2. This quantity result concerns pure strategies; the best mixed plan still receives its separate evaluation.

`fixed_plan_buy_price_crossing_delta` is the uniform change to every purchased unit price that would equalise the two reported **pure** plans. Divide the buy-minus-make economic NPV by the discounted units paid for under the pure-buy plan. A positive value means the present pure-buy plan can absorb a price rise up to that amount before reaching this fixed-plan crossing. Reoptimising supplier choices or contract terms may move the overall break-even. The crossing is undefined if either pure plan is infeasible or there are no bought units.

Optional `sensitivities` reoptimise complete alternatives under a new demand vector, new base `capacity` and `free_capacity`, or revised common `receipts`. They report the winning strategy and economic NPV for that input. Receipts stay at the base assumption unless explicitly overridden. Alternatives within a run always meet the same demand. These comparative statics do not impose nonanticipative policies across different future demands.

The model covers dated, noncancellable supply already committed at a fixed unit price. Contract amendments, alternative uses of reserved stock, taxes, inflation forecasts and foreign exchange require separate valuation. The primary objective is economic NPV; peak funding is a measured consequence, with no financing ceiling or interest charge built in.

[ACCA on relevant costs, capacity displacement and sunk costs](https://www.accaglobal.com/gb/en/student/exam-support-resources/fundamentals-exams-study-resources/f5/technical-articles/relevant-costs.html) · [ACCA on discounted investment cash flows, working capital and residual value](https://www.accaglobal.com/gb/en/student/exam-support-resources/fundamentals-exams-study-resources/f9/technical-articles/advanced-investment-appraisal.html)

## Worked investment decision

An existing production cell can make one module in each of two delivery periods. A second cell costs 5 at time zero, adds one unit of capacity after one period and returns 2 at the end. Outsourcing the second unit would cost 7 per unit plus the active supplier retainer. Both make and mix can achieve the same optimum, so the report selects MAKE. Four deliveries earn 30. Manufacturing costs 20, and the net equipment expense is 3. Economic and cash NPV are both 7 at a zero discount rate. The refundable capital deposits cause peak funding of 9 despite the positive NPV. A historical engineering expense of 100 is reported separately.

```json
{
  "currency": "EUR",
  "discount_rate": 0,
  "demand": [
    0,
    2,
    2
  ],
  "requirements": {
    "functional_unit": "completed_module",
    "service_class": "tested",
    "max_lead_periods": 1
  },
  "make": {
    "functional_unit": "completed_module",
    "service_class": "tested",
    "qualified": true,
    "lead_periods": 0,
    "capacity": [
      0,
      1,
      1
    ],
    "free_capacity": [
      0,
      1,
      1
    ],
    "unit_cost": 5,
    "opportunity_per_unit": 4,
    "working_capital_per_unit": 2
  },
  "offers": [
    {
      "functional_unit": "completed_module",
      "service_class": "tested",
      "qualified": true,
      "lead_periods": 0,
      "id": "external",
      "capacity": 1,
      "unit_cost": 7,
      "min_term": 2,
      "retainer": 1
    }
  ],
  "investments": [
    {
      "id": "second-cell",
      "start_periods": [
        0
      ],
      "commission_lag": 1,
      "capacity": 1,
      "capex": 5,
      "residual_value": 2
    }
  ],
  "receipts": [
    0,
    15,
    15
  ],
  "initial_cash": 0,
  "sunk_costs": [
    {
      "id": "past-engineering",
      "amount": 100
    }
  ],
  "sensitivities": [
    {
      "id": "lower-demand",
      "demand": [
        0,
        1,
        1
      ],
      "receipts": [
        0,
        8,
        8
      ]
    }
  ]
}
```

## Worked stock and contract decision

Three tested modules are due in period 1. The plant can make two in period 0 for 1 each. A contract signed earlier brings the third in period 1 for 5, payable at finance time 3. Holding costs 1 per closing unit. At a zero rate, MAKE closes period 0 with two modules, serves all three in period 1 and has zero ending stock. Cash movements at times 0–3 are 0, −4, 0 and −5. The economic NPV is −9. Reducing the period-0 closing capacity to one makes the due quantity infeasible when no additional supplier is available.

```python
from scmopencore.sourcing import make_or_buy

requirements = dict(functional_unit="module", service_class="tested", max_lead_periods=0)
plant = dict(functional_unit="module", service_class="tested", qualified=True,
             lead_periods=0, capacity=[2, 0], free_capacity=[2, 0],
             unit_cost=1, opportunity_per_unit=0)
receipt = dict(id="committed", arrival_period=1, qty=1, payment_period=3, unit_cost=5)
model = dict(currency="EUR", discount_rate=0, demand=[0, 3], requirements=requirements,
             make=plant, inventory=dict(holding_cost=1, firm_receipts=[receipt]))
plan = make_or_buy(model=model)["value"]["variants"]["MAKE"]
assert [row["closing"] for row in plan["inventory_trace"]] == [2, 0]
```

```r
requirements <- list(functional_unit="module", service_class="tested", max_lead_periods=0L)
plant <- list(functional_unit="module", service_class="tested", qualified=TRUE,
              lead_periods=0L, capacity=c(2,0), free_capacity=c(2,0),
              unit_cost=1, opportunity_per_unit=0)
receipt <- list(id="committed", arrival_period=1L, qty=1L, payment_period=3L, unit_cost=5)
model <- list(currency="EUR", discount_rate=0, demand=c(0L,3L), requirements=requirements,
              make=plant, inventory=list(holding_cost=1, firm_receipts=list(receipt)))
plan <- scmopencore::sourcing_make_or_buy(model=model)$value$variants$MAKE
stopifnot(plan$economic_npv == -9)
```
