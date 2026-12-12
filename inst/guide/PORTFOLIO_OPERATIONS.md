# Manufacturing and dispatch portfolios

## Select complete manufacturing orders

Pass the observed manufacturing world to the native order-insertion workflow. Python users call `assess_order_insertion({"manufacturing": reference_world("W02")})`. In R use `assess_order_insertion(list(manufacturing = reference_world("W02")))`.

Each order fixes its revision, kit quantity, assembly cell, inspection cell and due day. Its optional `release` is the earliest assembly day, defaulting to zero. All kits occupy their assembly cell on day *t* and their inspection cell on *t* + 1. The finished order is available on *t* + 2. Capacity is a whole kit count per day. Supply a constant or one number per day for `kit_capacity_per_day`. Optional `resource_bookings` with `id, resource, day, qty` reserve capacity for accepted work.

Every BOM edge declares `revision, parent, child, units_per_parent, yield_ratio`. The planner sums all paths to each leaf before rounding. Choose `rounding_scope` **inside the world**. The default `"order"` multiplies each leaf's exact requirement by order quantity and rounds up once. With `"kit"`, each kit is rounded individually. Two kits at 2.5 pieces each require five pieces with order rounding or six with kit rounding. Components come from finite opening stock and leave on the assembly day.

In the 80-order world both settings complete 19 orders on time. The calendar witness reaches the stock upper bound of 19. If a candidate portfolio cannot be placed on the calendar, the planner solves the joint integer model over eligible order/start dates. Use `schedule`, `withdrawals`, `remaining_stock` and `resource_usage` to replay the optimum. `proof` gives the stock upper bound and the proven complete-order count. The scripts `manufacturing_portfolio.py` and `manufacturing_portfolio.R` print the first accepted order and its component requirements.

## Assign complete shipments

Pass the dispatch world to the supply network comparison. Python users call `compare_supply_networks({"dispatch": reference_world("W05")})`. In R use `compare_supply_networks(list(dispatch = reference_world("W05")))`.

Materials declare kilograms and litres per unit. Each shipment specifies a destination zone, material, quantity, release day and due day. Its entire quantity departs one warehouse on an allowed dispatch day. One trip per lane per day shares its mass and volume capacity among shipments and incurs a fixed freight charge once. A warehouse's available stock limits its shipments of the same material across all days. Arrival is the actual dispatch day plus the lane's transit days.

The planner first maximizes on-time shipments, next the total number delivered and finally minimizes freight. The W05 world delivers 184 shipments, 177 on time, at total freight cost 6282. Inspect `assignments` to identify the lane used for a particular shipment, and `transport_cost` for the total. The scripts `regional_dispatch.py` and `regional_dispatch.R` illustrate consolidation under a shared trip charge.

### Compare dispatch rules on shared trips

Set `compare_rules = TRUE` in R or `"compare_rules": True` in Python alongside `dispatch`. The two entries in `baselines` process shipments by release day and then ID. `cheapest_lane` chooses the lowest published trip charge among feasible lanes, with lane ID as tie-breaker. `nearest_warehouse` uses lane distance and requires `distance_km`. Missing distance gives this baseline status `UNDETERMINED`. Both rules and the optimizer use the same permitted departure dates, warehouse stock, mass and volume limits, transit times, deadlines and one fixed charge per active lane and day. Every result includes the actual assignments, trips and remaining stock.

| W05 policy, initial snapshot | Delivered out of 200 | On time | Freight EUR |
| --- | ---: | ---: | ---: |
| Optimize punctuality, count, then price | 184 | 177 | 6,282 |
| Cheapest feasible lane | 185 | 156 | 6,361 |
| Nearest feasible warehouse | 185 | 139 | 8,111 |

The archived SCM-SYN-1 single-shipment-per-lane-day experiments produced 168 deliveries at EUR 11,403 and 171 at EUR 11,870. They reserve an entire vehicle after its first shipment, so their freight totals measure that additional operating restriction. The common-trip comparison above measures priority under equal operating rules. In this snapshot every shipment must depart on its release day and every stock pool is available.

## Compare whole-order priorities

Call `allocate_scarce_components({"scarce_portfolio": reference_world("W07")})` in Python or `allocate_scarce_components(list(scarce_portfolio = reference_world("W07")))` in R. Every rule reserves hard orders first, issues complete kits against the same physical stock, debits the same hours and subtracts each unfulfilled order's penalty once. A joint shortage for hard orders yields `INFEASIBLE`. The returned `optimized` and `baselines` entries show selected orders, remaining stock and hours, counts by tier, gross margin, unfulfilled penalties and net contribution.

| W07 policy, initial snapshot | Completed out of 50 | Net contribution EUR |
| --- | ---: | ---: |
| Optimize tier counts, then contribution | 20 | −163 |
| Earliest due date | 20 | −205 |
| Highest full-order margin | 20 | 197 |
| Tier, then margin | 20 | −191 |
| Highest unfulfilled-order penalty | 20 | −162 |

The first row prioritizes the number of complete orders in each tier before money. The observed orders have due dates and IDs. A FIFO result requires an observed integer `arrival_day` on every order. Where supplied, `valid_at` and `known_at` limit visibility and `arrival_known_day` dates the arrival evidence. IDs settle ties. The packaged W07 snapshot returns `UNDETERMINED` for FIFO. The historical SCM-SYN-1 label “FIFO” ordered these rows by due date, and “isolated recovery ranking” ranked their unfulfilled-order penalties.

## Dispatch calendars and inventory rights

A shipment can provide `dispatch_days`, the allowed departure days on or after
its release. With no calendar it must depart on its release day. An empty
calendar leaves it unassigned. A lane can close departures on specific dates
with `closed_days`. A later departure can consolidate released goods
onto one lane-day trip. Each delivery reports the original release, selected
dispatch day and resulting arrival. In the trip ledger, `release` is the
actual departure day. Optimized and benchmark policies share these options.
For each warehouse/material balance, explicitly false or unknown
`disposal_right` prevents withdrawals. A right published after `known_at`
has the same pending status. An unmarked pool retains the original assumption
of available stock. Residual balances include protected inventory.

For a full-book FIFO comparison, the optional W07 order-intake journal records
50 synthetic order arrivals and their publication dates. In Python, call
`reference_world("W07", 2, 3, order_intake=True)`. In R, use
`reference_world("W07", 2, 3, order_intake=TRUE)`. Pass the result as
`scarce_portfolio`. At effective day 2 and knowledge day 2, two records
are still unpublished and FIFO remains undetermined. At knowledge day 3
all 50 records are visible. FIFO completes 20 orders with net contribution
of −179 EUR. This supplemental scenario has its own identifier and preserves
the original book for historical comparisons.

## Price a recovery action

In a `scarce_portfolio`, supply `recovery_options` to compare mutually
exclusive capacity or inventory purchases. An option has an id, qualified
status, nonnegative `cost_eur`, and `additions` keyed by existing material
or bottleneck ID. A dated option uses `known_day` and the portfolio's
`known_at`. Each eligible option reruns the whole-order allocation with
its incremental resources. The `NONE` option reuses the original balances.
The decision prioritises mandatory commitments, then order counts by tier,
then contribution after the action cost. A tie favours the existing plan.
`best_known` uses qualified options only. Each feasible option retains the
selected orders, unfulfilled penalties and remaining physical quantities.


## Interpreting the closing date

A dispatch horizon is inclusive. A departure after that date leaves the
shipment unassigned and its stock at the warehouse. Freight that departs by
closing is charged and leaves inventory immediately. A later arrival appears
in `in_transit_shipments` and the dated shipment ledger. The optimizer first
maximizes on-time receipts by closing, then other receipts by closing, then
shipments in transit, and finally minimizes freight.

A recovery option may specify `available_day` for its material and capacity
additions. An order due earlier must draw entirely on the opening pool.
All selected orders share the combined supply. An addition available exactly
on the due date may serve that order. An addition after the portfolio
`horizon` contributes zero supply within the plan. The optional `known_day`
dates the evidence for the option. Without an availability date the action
is physically available from day zero.

## Compare commissioning sections across sites

In Python, call `plan_commissioning({"commissioning_portfolio": reference_world("W03")})`.
In R, use `plan_commissioning(list(commissioning_portfolio = reference_world("W03")))`.
The portfolio contains outstanding sections and closing stock as of the operating snapshot. New work can start on or after `valid_at`. Each site's inventory belongs to that site. Each crew has a daily limit shared
across projects. The planner reviews released sections after their predecessors
finish. Its daily priority uses the fraction of required material lines fully
available, then the due day and section ID. Work begins only with a complete
kit, an approved licence and enough consecutive crew slots. A higher fraction
for an incomplete section changes its review position. It cannot authorize
a material withdrawal.

`shared` contains the executable dispatch-rule schedule. `independent_projects`
schedules each project with its own view of the same initial stock and crews.
It reports resulting shared-site shortages in `overdrawn_stock` and counts
overloaded crew-days. In both results, `schedule` identifies the quantities
issued, and `unserved` lists unfinished sections. The exact finite calendar
solver is available through the activity-based form of `plan_commissioning`.

A portfolio can include `revisions`. Each record identifies its `id`,
`section`, `field`, replacement `value`, `valid_from` and `known_from`.
Supported fields are `release_day`, `licence` and `required_materials`.
The last field replaces the section's entire bill. The planning knowledge date
fixes the visible revisions. Their effective dates determine which bill applies
at material issue and whether a licence covers every occupied workday. A variant change can make
already procured material unusable for the revised section.


## Dated manufacturing receipts and common disruptions

A manufacturing world may carry `component_receipts`, one row per shipment
with `id`, `supplier`, `material`, `qty`, promised `day` and `known_day`.
The opening stock excludes those receipts. Each visible shipment can fund
assembly from the beginning of its arrival day. The solver enforces cumulative
availability across all orders drawing the same part.

Optional `supplier_holds` identify a supplier, an `id`, `known_day` and a
half-open interval `[start, end)`. A hold on an upstream supplier applies to every downstream receipt using that supplier.
The optional qualified-source register restricts the supplier for each listed material.
A receipt falling inside a known hold moves
to its end. Overlapping or consecutive holds can move it further. This scenario
assumes the delayed shipment arrives in full once the supplier reopens.
Receipts on or beyond the ending boundary contribute no stock to this
manufacturing horizon. The receipt ledger identifies original and revised dates.

Set `compare_rules` inside the manufacturing world to compare the optimized
complete on-time portfolio with two due-date priority plans. Both priority
plans issue the order-specific BOM and honor known receipts, release dates
and stock. `finite_edd` reserves assembly and inspection capacity.
`uncapacitated_mrp` takes the earliest feasible material date and reports
overloaded resource-days when replayed against the real work centres.
Either rule can finish an order late. The result distinguishes total
completions from on-time completions and reports unused parts.

Use `order_revisions` to replace an outstanding order's bill after a known
engineering change. Each row supplies `id`, `order`, `revision`,
`valid_from` and `known_from`. Each known change takes effect on its stated day. Assembly of an outstanding order can start at the planning date or later. Each possible assembly day uses the bill then in force. The optimized plan and both baseline rules issue the corresponding components. The snapshot field `applied_revisions` gives the bill effective at the planning date, and `schedule[order].revision` identifies the bill actually issued.

## Inventory decisions and operating costs

For `feasible_lot`, request `detail` to see the feasible interval endpoints
and grid neighbors around the continuous optimum, their annual costs, and
the binding rule. For `discount_lot`, `capital_detail` includes the lowest
total-cost feasible lot in each price tier and the winning tier's lower limit.

For `policy`, supply `parameters.cost_rates` in one currency. The optional
keys are `order` per order placed, `purchase` per unit ordered, `holding`
and `backorder` per unit outstanding at period close, `lost_sale` per lost
unit and `expiry` per expired entitled unit. Unspecified rates are zero.
The returned `costs` is a planning cost breakdown on these bases.

For `service_metrics`, `cycle_detail` reports the total unserved demand of
completed cycles and `expected_shortage`, the empirical mean units short per
completed cycle. The unfinished cycle contributes to fill rate. It contributes
to mean cycle shortage only after closing. With no completed cycles, the mean
is undefined. The normal safety-stock result's `mean` is expected demand over
lead plus review time, in demand units.

In a scarce-order portfolio, an explicit order-level `qualified` flag applies to every priority rule and to the optimizer. False excludes the order, and null marks its qualification unresolved. A mandatory order with either state prevents an award. Optional unserved orders still incur their stated penalties. Previously qualified portfolios can omit the field.

For a new customer quote, the first possible award day is the knowledge day or a later `terms.award_day`. Optional `terms.valid_from_day` and `terms.valid_until_day` bound acceptance inclusively. An award after expiry blocks the offer. An award installment and its lag run from the feasible award day. Installation may occur after quote expiry.

A variant can carry its own ISO dates `valid_from` (inclusive) and `valid_to` (exclusive). The award date is obtained from the effective date and the distance in days between the effective and award model days. Only valid variants enter the comparison.

For an engineering change with an execution snapshot, milestone fields `accepted_day` and `paid_day` record actual events through the effective cutoff. A payment settled through this cutoff belongs to opening cash. The milestone remains in the schedule with its historical payment day. For an outstanding payment, `expected_collection_day` can specify an updated cash date.
