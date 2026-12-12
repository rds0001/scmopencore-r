# Plan a service and repair network

Use one full fleet opening snapshot to schedule swaps and trace the removed cores through inspection, repair and release. The packaged synthetic W04 contains 1,000 installed assets, 30 spare types, four depots, two shared centers, and 250 planned service visits over 365 days.

```python
from scmopencore import reference_world
from scmopencore.workflows import plan_repair_network

world = reference_world("W04")
local = plan_repair_network({"world": world})
late = plan_repair_network({"world": world, "shortage": "backorder"})
misses = [j for j in local["jobs"] if j["status"] == "MISSED"]
```

```r
world <- scmopencore::reference_world("W04")
local <- scmopencore::plan_repair_network(list(world = world))
late <- scmopencore::plan_repair_network(list(world = world, shortage = "backorder"))
local$summary
```

## Operating data

Use a day-zero opening snapshot. Periods run from 0 through `horizon - 1`. Every depot and spare combination must have a stock row with separate nonnegative integer counts for `serviceable` and `quarantine`. The fleet register supplies each asset's site and revision. The qualification table lists approved spare IDs per revision. A job identifies its asset, requested spare, repair center and due day. Each job requires one part and one visit. Supply a unique job ID or keep the stable input order used for generated IDs such as `service-000001`.

A center's `inspection_slots_per_day` is a nonnegative integer or a calendar with one integer per day. Its positive `repair_days` measures elapsed time from inspection start until release. A center shares its starts across all depots and spare types. The optional `technician_slots` map imposes a scalar or daily visit limit at each named depot. Omitted depots assume sufficient technicians. Qualification applies to the actual requested spare. No automatic substitution, cross-depot transfer or overtime takes place.

## Dispatch and return decisions

1. At the start of each day, completed repairs return to the serviceable pool for the originating depot and spare.
2. The planner processes previously deferred work by original due day, then today's requests in their input order. A swap requires approved revision, local serviceable stock and a technician slot. An unapproved part is marked `UNQUALIFIED`. The default `shortage="miss"` marks other unfilled visits `MISSED`. Set `"backorder"` to retry them on succeeding days until served or the horizon closes.
3. Each swap sends exactly one removed core to its center's first-in, first-out queue. The default `policy="finite"` respects the center calendar. `"unlimited"` inspects every available return and records each day and center exceeding its actual limit.
4. An optional service-row `return_quality` declares the condition at inspection. A repairable core becomes available after the center's lead time. An unknown or explicitly null result enters quarantine, and a scrap result leaves the usable pool. The packaged baseline omits the field and assumes every inspected core is repairable. Quality never influences dispatch before inspection. Previously quarantined stock has no documented release in this model.

## Reconcile a plan

Each job reports the actual service and inspection dates, planned return date, and closing disposition. A return date beyond the reporting horizon remains in repair. Each swap replaces its core with another unit of the same spare type. In each depot/spare pool, opening serviceable and quarantined units equal the closing sum of serviceable, quarantined, waiting, in-repair and scrapped cores. Outstanding customer jobs have not yet produced a removed core. Daily rows report these balances across the network. Center rows provide the nominal cap, actual inspections, and closing queue.

The full-year finite policy serves **237 of 250 on the due date**, for an on-date fill rate of **0.948**. Unlimited inspection serves **238** and exceeds actual inspection capacity on **14 center-days**. Both finish with **296 serviceable units** and **four in repair**. Opening quarantine of **120** stays excluded. With finite capacity and FIFO retry, **all 250** jobs are completed by year-end and **236** keep their original due date. Deferring a job consumes a later slot and can affect punctuality for a newly due job. These quantities describe the supplied deterministic schedule. The fill rate is a unit fraction rounded to six decimals. Overall status `OK` indicates a completed simulation; the job rows identify missed, deferred or unqualified visits.

The input includes planned services and explicit scenario assumptions. The workflow does not forecast unobserved breakdowns, optimise depot placement, fit return yields, book teams into timed travel routes or infer downtime of unreported assets. Supply technician calendars and repair outcomes when those limits are known.

## Replace an obsolete spare and maintain a local reserve

Pass `lifecycle` alongside `world` to track installed parts, engineering changes and local purchases. The original opening snapshot and its policies remain usable directly. The six-day example is packaged as `repair_revision_policy.json`.

```python
import json
from importlib.resources import files
from scmopencore.workflows import plan_repair_network

case = json.loads(files('scmopencore.datasets').joinpath('repair_revision_policy.json').read_text())
plan = plan_repair_network(case)
print(plan['lifecycle']['orders'], plan['closing_stock'])
```

```r
case <- jsonlite::fromJSON(system.file('extdata', 'repair_revision_policy.json',
                           package = 'scmopencore'), simplifyVector = FALSE)
plan <- scmopencore::plan_repair_network(case)
plan$lifecycle$orders
```

Asset A starts with O installed. The first swap on day 0 uses one local O and sends its O core for two days of repair. A bulletin applies from day 1 and becomes known on day 2. Day 1 therefore still requires O, and the repair has yet to complete. On day 2 the bulletin changes the asset to revision R1 and withdraws O at all depots. The returning O enters quarantine. Two newly purchased N units arrive that morning. The day-2 and day-3 visits issue one N each. The day-2 visit takes an O off the asset, the day-3 visit takes an N. The final depot holds one serviceable N and three quarantined O, including one originally quarantined unit.

The local target of one N triggers a purchase of two on day 0 because the order multiple is two. Confirmed purchases cover the day-1 review. Later the inspected N covers the target until it comes back. The purchase costs EUR 17, daily holding charges total EUR 1 and the single missed due date costs EUR 3. Total cost is EUR 21.

| Field | Decision rule |
|---|---|
| `world.installed_assets[].mounted_spare` | The physical part initially installed on that asset. Each successful job records `issued_spare` and `core_spare` and updates the asset for later visits. For an unspecified initial part the first successful visit assumes its requested spare was mounted. |
| `world.planned_services[].alternatives` | Explicit replacement IDs in preference order following the requested spare. Service uses the first stocked, qualified option. A job deferred for lack of stock or qualification is reconsidered on the next day under `shortage="backorder"`. |
| `lifecycle.asset_revisions` | An entry has a unique `id`, `asset`, catalogued `revision`, `valid_day` and `known_day`. Eligibility changes at the later date. A later report documenting an older effective revision cannot overwrite a more recent effective change. |
| `lifecycle.withdrawals` | An entry has a unique `id`, `spare`, `valid_day` and `known_day`. A known and effective withdrawal blocks that spare at every depot permanently. On-hand stock moves to quarantine immediately. Firm orders and previously inspected repairs arriving later are held. A core already withdrawn at inspection enters quarantine there, unless its inspection records scrap. Changing one asset's revision alone leaves other qualified applications available. |
| `lifecycle.stock_targets` | One rule per depot/spare pair sets `target`, positive `lead_days`, positive `review_interval`, optional `minimum_order` and positive `lot_multiple`. Both optional quantities default to one. The first review occurs at the end of day 0. Orders are unrestricted external purchases under the declared lead time. |
| `lifecycle.economics` | `holding_eur_per_unit_day` applies to closing serviceable stock. `missed_due_eur_per_job` applies once to each job missed on its due day, including jobs subsequently completed. Each target can set `unit_cost_eur` and `order_cost_eur`. Costs are committed at placement, including open terminal orders. Omitted rates default to zero. |

For each local review, the inventory position is serviceable stock plus firm purchases plus inspected repairable cores in process, less qualified backorders for that pool. A backorder is counted once against its first eligible alternative when all eligible pools are empty. Unqualified demand is tracked as a job and creates no purchase entitlement. A positive deficit triggers the smallest legal lot at least as large as both the deficit and the minimum. The position includes all firm arrivals, even beyond the review interval. Independent pool targets make no transfer decisions. Quarantine, uninspected cores, and speculative repair yields provide no purchasing credit. The purchase ledger distinguishes open commitments, actual receipts, quarantined receipts, holding costs and late-service charges. Daily physical units equal initial stock plus received external buys, including queue, repair, quarantine and scrap.

`examples/local_repair_policy.py` and the installed R example `examples/local_repair_policy.R` compare a repair-only rule and 120 independent depot/spare targets using the same 1,000 assets, 365 days, 250 planned visits, two extra visits, costs, and inspection capacities. One observed day-6 service has an O core in repair when the dated withdrawal takes effect on day 8. The bulletin, two follow-ups, purchase terms and rates are explicitly specified scenario data. Historical target levels and engineering bulletins are unobserved in the generated opening file. Results quantify the declared policies and costs. Fixed supplier lead times, permanent withdrawals and one tracked mounted spare per asset define this profile. Depot transfers, multiple mounted component positions per asset and probabilistic repair yield require additional modeling.

In this 252-visit example the repair-only rule completes 223 visits on time at a total cost of EUR 3,947.78. The local targets complete 235 on time at EUR 5,277.34, including EUR 2,320 of purchase commitments. The 12 additional on-time visits cost EUR 1,329.56 under the example rates. Report the service result alongside the economic result when comparing policies.
