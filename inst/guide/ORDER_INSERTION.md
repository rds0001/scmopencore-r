# Costing an order in a live production calendar

Use `assess_order_insertion(inputs)` to compare taking one new order with keeping the current book. The optional `comparison` record enables a generic order comparison on the current WIP, bills, capacities and commercial terms. The alternative `manufacturing` world entry point optimises a portfolio of whole orders.

## Worked case

One booked operation needs two machine-days and one component. It can use the shared cell at no extra charge or an outside cell for 4. A new customer requests a two-day operation on the shared cell with a second component. Both orders are due at day 2. Daily damages are 20 for the booked order and 15 for the bid. Price is 40 and incremental production cost is 20. Both cells are available daily. All gates are approved.

| Plan | Existing operation | New operation | Additional portfolio cost | Incremental contribution |
|---|---|---|---:|---:|
| Detailed schedule | Outside cell, days 0–1 | Shared cell, days 0–1 | 24 | 16 |
| FIFO, EDD and SPT | Shared cell, days 0–1 | Shared cell, days 2–3 | 50 | −10 |
| Material plan with resource limits relaxed | Shared cell, days 0–1 | Shared cell, days 0–1 | 20 | 20 |

The baseline needs no paid alternate and incurs no damages. The detailed schedule incurs 4 for the booked order's machine change. With the common due day and duration, the dispatch tie sends the booked operation to the shared cell first. The bid finishes two days late. The material plan finds enough components, then its resource replay identifies both overloaded days.

```r
file <- system.file("extdata", "order_insertion_comparison.json", package="scmopencore")
input <- jsonlite::read_json(file, simplifyVector=FALSE)
result <- scmopencore::assess_order_insertion(input)
stopifnot(result$decision=="ACCEPT", result$margin=="16",
          identical(unlist(result$comparisons$fine$affected_existing_orders), "booked"),
          !result$comparisons$material_mrp$with_order$physical_feasible)
```

## Inputs and dates

* `comparison.currency` names the single accounting currency. `candidate_id` identifies the new customer order. Each `existing_orders` record supplies `id, operations, release_day, due_day, late_penalty_per_day` and an optional `penalty_cap`. Every existing operation belongs to exactly one order. Candidate operations inherit the top-level due date and lateness rate. Optional `candidate_release_day` defaults to the planning snapshot and `candidate_penalty_cap` limits the new contract's damages.
* An operation is a whole, non-splittable order batch. Mode durations and renewable-resource loads describe the entire batch. Each `mode.execution_cost` is the remaining total cash-equivalent cost of using that mode. Enter zero for absorbed or sunk amounts. State the other incremental cost once in `incremental_cost`. Charge the input price once upon accepting the complete bid. All amounts are undiscounted within this finite scheduling horizon.
* The integer day `as_of` is the first day available for remaining work. Day `t` denotes the interval from `t` to `t+1`. Completion and due dates are boundaries. Receipt events on day `t` precede start-of-operation withdrawals. `opening` is the stock before current-day receipts and after all prior consumption. The comparison skips older receipts and receipts with a `known_day` later than `known_at`, which defaults to `as_of`.
* The candidate bill is issued at the start of `consume_at`. Each proposed start uses the components effective on its actual withdrawal day. A nested knowledge cutoff may restrict the revisions visible under the workflow cutoff. Per-operation `material_demand` contains additional outstanding requirements only. All policies share the same bills, residual quantities and dated supply. Stock must cover every operation starting through every checked day.
* Confirmed nonpreemptible WIP occupies its residual interval on the bound resource. Supply `wip.actual_mode` if multiple possible modes match a bound resource. A future `wip.frozen_start` reserves its remaining duration. A complete historical operation needs an `actual_finish` to price the customer contract. An optional `wip.known_day` records when the observation was available. A known cancellation requires a revised contract state before a service date can be valued.
* An operation needs a positive gate covering the whole operation. Mode `qualified` defaults to true for a listed route. Either a gate or mode qualification can be a boolean, null, or a dated record with `status, known_day, valid_from, valid_to`. End days are exclusive. A withheld or incomplete qualification can leave a physically executable incumbent with an unresolved economic comparison.

## Methods and economics

The detailed schedule searches all eligible mode/start combinations subject to precedence, release, deadline, freeze, inventory and renewable capacity. It minimises total contract damages plus remaining mode costs. Economic ties prefer earlier candidate completion, then a smaller sum of order completion days, then the earliest start, finish and mode ID by sorted operation ID. The bid's fixed direct cost is constant within the accepted-order scenario.

Each dispatch rule selects feasible starts at the current day. Fixed single-mode slots are reserved in advance. Priority is the order release day for FIFO, contract due day for EDD and available processing duration for SPT. A tie uses operation ID. Available modes favour earliest completion, lowest cost and mode ID. Dispatch can miss a feasible schedule requiring intentional idle time. The status `HEURISTIC_DEAD_END` records this outcome.

The material plan, `material_mrp`, solves the same operation and inventory problem with renewable machine and labour capacity relaxed. It retains precedence, release/qualification windows, hard committed dates, WIP and lead times. Independent replay reports the actual capacity usage, dated material balances, overloads and `physical_feasible` for the resulting dates. A `RELAXED_OPTIMAL` result describes the relaxation. This bounded profile uses the supplied bills, routes and supply without creating replenishment or overtime.

The `aggregate_capacity` comparison pools each resource's available work units over consecutive periods starting at the planning day. Set `comparison.aggregate_period_days` to the positive number of days in a period (default: the whole remaining horizon). The result identifies available and used capacity for each period and preserves daily material withdrawals, mode qualifications and precedence. Daily replay shows overloads hidden by pooling. One-day periods recover the detailed capacity constraint.

Each method has its own `without_order` and `with_order` plans. `existing_order_changes` shows dates and changes in customer penalties. `operation_changes` shows the exact mode/start/finish change even when the customer date holds. `affected_existing_orders` identifies the corresponding orders. `contribution_delta` subtracts the change in all relevant portfolio costs from the bid price. Existing project revenue cancels in that difference. Daily `resource_used` and `material_balance` arrays begin at `as_of`.

The exact searches admit checked dispatch incumbents and use optimistic mode costs and earliest dates for pruning. The optional nonnegative `comparison.node_limit` defaults to 20,000 visited feasible partial assignments per exact run. Each of the two order scenarios and three exact views has its own limit. With an exhausted search, `FEASIBLE` identifies a validated incumbent and `NOT_SOLVED` identifies a search without one. A `CONDITIONAL` result identifies a plan among currently qualified modes while material qualification evidence is outstanding. The final economic decision is `ACCEPT`, `INDIFFERENT` or `DECLINE` based on a certified comparison. A proved infeasible insertion into a feasible baseline yields `DECLINE`. Other incomplete combinations leave the decision `UNDETERMINED`.
