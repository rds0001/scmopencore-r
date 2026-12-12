# Finite production and execution state

## Changing a machine's family

Pass an optional `setups` record to `schedule.job_shop` in Python or `schedule_job_shop` in R. The original interface continues to optimize flexible routes on renewable capacity calendars. In the setup profile each operation has a `family`; each eligible mode identifies its `machine`, positive processing `duration`, and `loads` including one unit of that machine. Other loads can represent operators, test equipment or other pooled capacity. Each family machine has capacity zero or one in each common time bucket.

```python
from scmopencore import schedule

operations = [{"id": job, "family": family, "ready_day": 0, "predecessors": [],
               "modes": [{"id": "run", "machine": "cell", "duration": 1,
                          "loads": {"cell": 1}, "setup_loads": {"fitter": 1}}]}
              for job, family in [("P1", "A"), ("P2", "B")]]
calendars = {"cell": [1] * 6, "fitter": [1] * 6}
setups = {"machines": {"cell": {"initial_family": "A",
                                "transitions": {"A": {"B": 2}, "B": {"A": 1}}}}}
plan = schedule.job_shop(operations, calendars, setups=setups)
# P1 runs [0,1). P2 changes the cell [1,3) and runs [3,4).
```

In R pass the equivalent named list via `schedule_job_shop(operations, calendars, setups = setups)`. A change time applies between successive operations actually run on the chosen machine. Staying in the same family takes zero time. A missing transition between distinct families forbids that change. An idle bucket preserves the machine family, including through a shutdown. Each change occupies the machine and any `setup_loads` for one contiguous interval immediately before processing. Processing uses its own loads. Neither stage may cross an unavailable bucket. All predecessors must have finished, and the operation must be ready, when setup starts. Optional `fixed_start` pins the processing start; `fixed_mode` pins the route. An in-progress operation starting at the current cutoff can use its residual duration and already-established initial machine family.

The model sends one unit of flow through each machine's time and family states. It selects one processing arc per operation and enforces pooled capacities across machines. The primary objective minimizes makespan. On that optimal face it minimizes processing start, mode ID, setup start and preceding family in sorted operation-ID order. It separately reconstructs each realized changeover and calls the resource-interval checker. Reported `finish_day` is the exclusive finish. An optional positive `time_limit_seconds` activates the bounded search described below. Python's solver is in the `optimization` extra; R uses lpSolve. Size depends on horizon, candidate modes and reachable families. This profile covers deterministic nonpreemptive setup followed by nonpreemptive work. [IBM documentation on machine state functions](https://www.ibm.com/docs/en/icos/22.2.0?topic=scheduling-state-functions).

## Material-constrained dispatch around frozen work

The optional `state` argument to `schedule.dispatch` / `schedule_dispatch` specifies the decision day `as_of`, single `resource`, `opening` inventory by material, unique dated `receipts` (id, material, day and qty) and `bindings` (id, resource, start and exclusive finish). Job rows can add `materials`, the complete quantities required when work starts. Opening stock is the current usable balance after prior consumption. Any receipt represented separately must date at or after the cutoff.

Each day first posts available receipts, including those arriving on a closed day. Frozen operations occupy their stated interval; work already committed is kept in `bindings` and excluded from the queue. The dispatcher takes a whole kit only for the job it actually starts, checking the complete nonpreemptive availability window against both the calendar and frozen work. It records individual withdrawals, ending inventory and competing ties. The result also lists a reason for each residual job based on end-of-horizon evidence: `RELEASE`, `MATERIAL` or `CALENDAR`. A dispatching rule produces a feasible baseline and does not optimize the order globally.

For example, preserve a running job on [0,1) and open with zero free controllers. A due-day-1 job needs a controller that arrives on day 2. A later-due material-free job can therefore use [1,2), and the earlier job uses [2,3). The previous running job's controller is never withdrawn again.

## Aggregate capacity and subcontract eligibility

Pass `basis` to `schedule.aggregate_plan` / `schedule_aggregate_plan` to declare one `output_unit` and a record for every production channel. Each record supplies its `capacity_unit`, matching `rate_unit` of the form output/capacity, positive `units_per_capacity` and `qualified`. A scalar rate or one rate per period is accepted. E.g., 2 h × 2 pcs/h permits four units of output. Input unit costs remain costs per produced unit. A disqualified subcontract channel contributes zero productive capacity. An unresolved qualification returns `UNDETERMINED`; a mismatched denominator is an input error.

The output includes each channel's qualified output capacity and its resource-unit use. Offset stock and backlog follow the existing inventory balance and terminal constraints. Aggregated feasibility does not guarantee a detailed shop schedule with the same deliveries.

## Execution evidence across cutoffs

`schedule.execution_bindings` / `schedule_execution_bindings` accepts `known_at` and dated `revisions`. A revision records a unique id, operation, `effective_day`, `known_day` and a `changes` map of replacement field values. Apply only revisions effective by `as_of` and known by `known_at`. Later knowledge can reconstruct an earlier effective state. Two visible corrections of the same field on identical effective and knowledge cutoffs are ambiguous. Supply an opening operation snapshot and only the permitted correction records; the result lists which were applied.

A started `kind="travel"` operation binds its resource even if work would otherwise be preemptible. A supplied `arrival_day` sets its remaining travel endpoint; otherwise use the declared remaining workload from the cutoff. A future `frozen_start` reserves unopened work at its bound start. A dated `cancellation` has a day, a knowledge day, a Boolean authorization, an incremental cost and `scrap_qty` per material. An authorized known cancellation releases pending work, accounting for charges and identified scrap. A journey already underway still occupies the travelling resource until arrival. Its consumed material remains consumed. Scrap is disclosed as an identified portion of prior consumption; the function posts neither recovery stock nor duplicate withdrawals. Event versions and commercial authorization are caller-supplied evidence.

## Project budgets across alternative modes

In Python, pass `budgets={"cash": 5}` to `project.resource_schedule`. In R,
use `budgets = list(cash = 5)` with `project_resource_schedule`. A crew
capacity calendar describes how many people are available each day. The cash
budget applies once across all activities over the planning horizon. Specify
each mode's total consumption in its `budget_use` mapping. For an activity
with a one-day express mode costing 7 and a two-day regular mode costing 3,
a budget of 5 permits the regular mode and leaves 2 available. Inspect
`budget_balance` for the realized use and residual of every supplied budget.


## Interruptible makespan search

Supply `search={"node_limit": 2000}` in Python or `search=list(node_limit=2000)`
in R to cap the number of visited partial assignments, including the root and
complete trial schedules. A zero budget permits no trial visits. Add
`time_limit_seconds` to stop on elapsed time. The first reached limit applies.
The older `setups.time_limit_seconds` field uses the same bounded search.
A portable deterministic test uses the node budget. Clock limits also depend
on validation costs, machine load and clock resolution.

The search orders operations by dependency layer and ID, considers eligible
mode IDs in ascending order, and tries processing starts from earliest to
latest. It rejects processing overloads as it goes. At each full assignment,
the actual processing order on each machine determines its previous family,
the required setup immediately before work, and all auxiliary loads. This
permits operations later in the search order to run earlier on the same machine
when precedence allows. Fixed work, ready dates, latest finishes and both
phases of every calendar are checked against the exact selected slots. A final
resource replay verifies the returned incumbent.

The makespan lower bound propagates the earliest allowed start and the shortest
eligible processing duration through the precedence graph, ignoring setup and
competition for capacity. It remains valid when those effects worsen a plan.
If the search exhausts all unpruned choices or achieves this bound, `OK` and
`optimal=true` certify the makespan. An interrupted search with a reconstructed
plan returns `FEASIBLE`, `optimal=false`, its exclusive `finish_day`, the
conservative `lower_bound` and `absolute_gap` in periods. The actual optimality
gap can be smaller. A limit before finding any feasible plan returns
`NOT_SOLVED` with no schedule. Exhaustion without any feasible plan returns
`INFEASIBLE`. `termination` reports `BOUND_MATCH`, `EXHAUSTED`, `NODE_LIMIT`
or `TIME_LIMIT`. The bound and plan cover only the declared finite deterministic
calendar; ties between optimal plans use the first encountered witness. The
bounded processing-slot search is intended for small calendars and can grow
exponentially with the number of alternatives and time slots. Clock checks
occur between search trials. Initial validation and the final calendar audit
can add elapsed time.

For example, one assembly is bound to start processing on day 1. Its modes
`slow` and `swift` take three and one periods. A change from family A to B
occupies its machine on day 0. With a two-node budget the first visited complete
assignment uses the slow mode, finishes on day 4, and reports a lower bound of
2. With enough search budget, the swift mode uses the same valid setup and
finishes on day 2. The earlier witness therefore has a demonstrated two-period
optimality gap.


## Headcount and machine calendars

For aggregate_plan, staffing names one production channel and supplies initial
staff, minimum and maximum headcounts, units_per_worker, wage, hire_cost and
release_cost. Scalars repeat across periods. The chosen integer headcount
constrains output together with installed capacity. hire_lead counts whole
periods from recruitment order to productive start. Opening staff are already
available. No earlier recruitment pipeline is assumed. The plan reports
effective hires and releases, plus hire_orders for a positive lead time.
The hire cost is measured at order time and wages apply to active staff.

For example, consider demand 2 then 4, a regular line capped at 2 then 4,
two units per worker and no opening staff. With hiring cost 3, wage 1,
unit production cost 1 and zero terminal backlog, hire one worker per
period. Total cost is 6 for production, 6 for hiring and 3 for wages.
A one-period hiring lead makes the same instance infeasible.

For job_shop, objective lists the measures to minimize in priority order.
makespan uses the final completion, tardiness sums positive delays from
each operation's due_day, and cost sums the selected modes' cost fields
(default zero). A mode lasting two days at cost 1 beats a one-day mode
at cost 10 on cost alone. A day-one due date reverses the choice with
tardiness first. Ordered search enumerates finite start and mode choices.
Use search to bound effort. The bound and gap refer to the first objective.

For capacity_check, resource_skills maps resources to their certifications.
Set required_skills on each job by assigned resource. Calendar breaks can
be represented by uncovered intervals. Pass capacity to execution_bindings
to test the projected frozen work against the same calendars. One active
binding consumes one unit until its exclusive finish.
