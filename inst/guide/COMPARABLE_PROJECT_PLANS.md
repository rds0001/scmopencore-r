# Contract milestones and comparable delivery plans

## Capacity, completion and acceptance

Pass `calendar` to `project.change_milestones` in Python or `project_change_milestones` in R to compare a baseline and a duration revision. Each resource has one nonnegative capacity per day. Jobs specify `id`, positive integer `duration`, `predecessors`, and `loads` per occupied day. A job starting on day 1 and lasting two days occupies days 1 and 2, then releases the resources at day 3. Optional `lags` add whole days after each named predecessor finishes. Job `gates` identify prerequisite dates in the calendar. Jobs can also specify `ready_day`, `latest_finish` and `fixed_start`.

Supply `calendar.capacities` and `calendar.prerequisites` for the baseline, and optional replacement maps `revised_capacities` and `revised_prerequisites`. To verify committed plans, supply full job-to-day maps `original_starts` and `revised_starts`. Each absent start map instructs the finite scheduler to minimize the corresponding makespan. Equal makespans may admit several schedules with distinct milestone dates. Supply the actual selected starts for a reproducible payment comparison. Both plans return per-day resource use and job starts and finishes. A conflicting submitted plan returns VIOLATION with its offending rows. An unresolved job gate returns UNDETERMINED.

For each milestone, supply the jobs in `requires`, an `amount` and a `payment_lag`. Contractual acceptance can have independent earliest sign-off dates in `acceptance_days.original` and `acceptance_days.revised`. Trigger occurs after every required job finishes and sign-off is available. A null date on either side keeps that payment unknown. Omitting `acceptance_days` makes physical completion sufficient. Optional `due_day` and `daily_penalty` charge each day the trigger is late.

For example, baseline delivery takes three days from day 0 and revised delivery takes one. Commissioning requires delivery plus one elapsed day, site access on day 4, and a crew and bay simultaneously. A previous job occupies both on days 1 and 2. Commissioning starts on day 4 and finishes on day 5 under both plans. Customer acceptance on day 5 plus two payment days yields day 7 under both. The earlier component delivery saves two physical days. If the bay closes on day 4, submitting the same revised dates produces a capacity violation and no payable milestone.

## Delivery, margin, liquidity and emissions

Pass `plan_basis` to `promise.compare_variants` or `promise_compare_variants`. It carries `request_id`, `required_qty`, `quantity_unit`, `currency`, `emissions_unit` and `opening_cash`. A candidate has `id`, `complete`, `qualified`, `equivalent`, and a `plan` with its own `id`, the shared request ID and units, and a list of deliveries. Each delivery gives a unique `id`, a `resource`, positive `qty`, integer `start` and exclusive `finish`, `unit_cost`, `unit_revenue`, `unit_emissions`, `payment_day` and `collection_day`.

For a three-piece request, deliver two pieces in days [0,1) and the last in [1,2). Unit costs of 4 and 3 give total cost 11. Unit emissions of 1 and 5 give 7. A price of 10 per piece gives contribution 19. With opening cash 4, paying 8 on day 0 and 3 on day 1 gives peak funding 7. Collecting 30 on day 3 gives closing cash 23. A slower three-piece plan costing 6 with emissions 3 and completion on day 3 is also Pareto efficient. The priority order selects the preferred plan.

The physical fingerprint binds request, units, variant identity, plan ID and every quantity, assigned resource, start and finish in delivery-ID order. Each result axis carries that fingerprint. A supplied `axis_plan_sha256` map can pin individual axes to previously reviewed physical plans. A changed assignment on a single lot invalidates a stale pin even when totals stay equal. Economic rates and cash dates remain explicit assessment inputs. Cash flows on the same day are netted. The comparison assumes the declared resource assignments are feasible and the qualification flags are supported externally. Use a finite capacity schedule to establish that feasibility before commercial comparison.

On a milestone with documented actual acceptance, supply `achieved_day` or `accepted_day`. The two fields must agree if both are supplied. Subsequent plan revisions preserve the actual acceptance and its payment trigger. Calendar replay also reports the modeled technical completion dates for the original and revised schedules.


A service_horizon_days value on plan_basis must match the value on each plan.
Optional max_finish_day, max_cost, max_peak_funding, max_emissions and
min_contribution are inclusive limits applied before ranking. A missing
unit_emissions value places the plan in conditional. Inspect exclusion_reasons
and the dominated identifiers alongside the Pareto set.
