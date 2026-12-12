# Installation kits and qualified project modes

A retrofit uses a common controller. One site can accept two units of the new revision instead of one old controller, provided it also receives an adapter. Another site has no approval for the new revision. Both installations draw from the same warehouse. One original controller is already committed to a third party.

```python
from scmopencore.project import kit_ready, resource_schedule

kits = kit_ready(
    requirements={"old": 1}, opening={"old": 2, "new": 2, "adapter": 0},
    receipts=[{"id": "delivery", "material": "adapter", "qty": 1, "day": 2}],
    prerequisites={"drawings": 1}, site_windows=[{"start": 0, "end": 4}], horizon_day=3,
    kits=[{"id": "North"}, {"id": "South"}],
    substitutions=[{"id": "approved_retrofit", "kit_id": "North", "required": "old",
                    "provided": "new", "units_per_required": 2, "extras": {"adapter": 1},
                    "qualified": True, "valid_from": 1, "valid_to": 3}],
    allocations=[{"id": "firm", "day": 0, "material": "old", "qty": 1}],
)
assert kits["value"]["complete_kits"] == 2
assert kits["value"]["assignments"]["South"]["day"] == 1
assert kits["value"]["assignments"]["North"]["day"] == 2
```

The R call takes the same fields and returns a CalcResult. For example, a two-day release of one kit is directly reproducible:

```r
k <- scmopencore::project_kit_ready(
  requirements=list(old=1), opening=list(new=2), receipts=list(),
  prerequisites=list(drawings=1), site_windows=list(list(start=0,end=3)),
  horizon_day=2, kits=list(list(id="North")),
  substitutions=list(list(id="revision",required="old",provided="new",
    units_per_required=2,qualified=TRUE,valid_from=1,valid_to=2)))
stopifnot(k$value$assignments$North$day == 1, k$value$remaining_free$new == "0")
```

Each request ID represents one complete installation. A local requirements list replaces the common bill. Common and local prerequisite dates and half-open site windows all apply. Materials and dated receipts must be eligible, in the same supply pool and measured in their respective issue units. Quantities use at most six fractional digits, including converted substitution requirements. Each selected rule replaces one entire requirement line in the stated direction. Its extra parts are issued once for that line. Reverse and transitive substitutions require their own explicit approvals. Rules are checked on the actual allocation date in the half-open interval.

Dated allocations move usable stock into segregated pools. The named kit spends its own reserved quantities first. External reservations and other kits' balances are unavailable. A binding allocation beyond the horizon requires a longer supplied horizon. Joint decisions maximize complete installations and then minimize the sum of ready days. Equal solutions prefer lexical kit IDs, earlier dates and then the original line before substitute IDs at the first differing ordered bill position. The result accounts separately for issued components, unspent free stock, kit-owned balances and external reservations. Unassigned kits identify the constraining materials and whether any permissible site date existed. A missing prerequisite or unresolved substitution yields a conditional result when it can improve the count or total timing over the proven plan.

A one-day installation with a certified specialist costs 12.50. An eligible general crew takes three days at 4.00. The specialist and general crew share a tool; its dated calendar is enforced under either objective.

```python
activities = [{"id": "install", "ready_day": 0, "predecessors": [], "modes": [
    {"id": "specialist", "duration": 1, "loads": {"team": 1, "tool": 1},
     "cost": "12.5", "skill_requirements": {"team": ["HV"]}},
    {"id": "general", "duration": 3, "loads": {"tool": 1}, "cost": 4}]}]
calendar = {"team": [1, 1, 1], "tool": [1, 1, 1]}
for objective in ("finish_then_cost", "cost_then_finish"):
    plan = resource_schedule(activities, calendar, skills={"team": ["HV"]},
                             objective=objective)["value"]
    print(plan["schedule"]["install"]["mode"], plan["finish_day"], plan["total_cost"])
# specialist 1 12.5
# general 3 4
```

```r
a <- list(list(id="install", ready_day=0, predecessors=list(), modes=list(
  list(id="specialist", duration=1, loads=list(team=1,tool=1), cost="12.5",
       skill_requirements=list(team=list("HV"))),
  list(id="general", duration=3, loads=list(tool=1), cost=4))))
p <- scmopencore::project_resource_schedule(a, list(team=c(1,1,1),tool=c(1,1,1)),
  skills=list(team=list("HV")), objective="cost_then_finish")
stopifnot(p$value$finish_day == 3, p$value$total_cost == "4")
```

Mode cost is a once-per-activity amount in a common currency. Each skill-bearing resource must have a positive renewable load. An explicit skill list for a resource declares its complete certified skill set. An omitted resource with a required skill leaves eligibility uncertain. Explicit mode qualification can independently deny execution. A named resource with several simultaneous capacity units represents a skill-homogeneous pool; separate resource IDs distinguish heterogeneous teams. Per-task latest_finish implements a hard milestone. Both objectives retain dated material issues, full-activity gate coverage, shared resources, fixed assignments and nonrenewable budget constraints. Tight-resource rows report every occupied resource-day at available capacity. They do not measure the causal benefit of adding more capacity. A proven plan and an optimistic objective bound are reported when unknown qualifications could change the objective. Equal-cost, equally early schedules can have different physical assignments.

For a homogeneous-kit calculation, zero requirements are rejected by the original strict bill convention. Use `zero_policy="ignore"` to omit optional zero-quantity lines. An entirely empty effective bill cannot define a physical kit. The portfolio defaults to ignoring optional zero lines. Specify `zero_policy="reject"` to validate it strictly. In the homogeneous profile, `detail=True` (R: `TRUE`) supplies the stock left after the largest whole material kit count, every part that prevents assembling one additional kit, open prerequisite dates and the site-window decision per day.
