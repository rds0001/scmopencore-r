# Dispatch named technicians to a common shutdown

Use Python `service.dispatch(jobs, teams, travel_time, distance)` or R `service_dispatch(jobs, teams, travel_time, distance)`. For every mandatory job, decide which people attend, when the entire crew works together, how carried parts reach the site, and which route returns each person to their own depot before shift end.

Adding `crew_size`, `roles`, `fixed_technicians`, `shutdown` or `fixed_start` to any job activates synchronized crew routing for the entire call. Each row of `teams` now represents one named technician travelling independently, with a depot, shift bounds, skills and opening on-board spares. Jobs without these fields retain the single-attendee default. Calls with none of the new fields continue to use the previous single-team route profile.

## Worked visit

Two technicians leave the same depot at time zero. An electrician performs the isolation, and a second person witnesses the test. Each carries one fuse. The plant grants one shutdown from time 2 to time 4.

```python
from scmopencore import service

jobs = [{"id": "SWAP", "location": "Plant", "earliest": 0, "latest": 4,
         "sla_finish": 5, "duration": 2, "skills": [], "spares_required": {"fuse": 2},
         "crew_size": 2, "shutdown": [2, 4],
         "roles": [{"id": "isolate", "skills": ["electrical"]},
                   {"id": "witness", "skills": ["test"]}]}]
teams = [{"id": name, "depot": "Depot", "shift_start": 0, "shift_end": 6,
          "skills": [skill], "spares": {"fuse": 1}}
         for name, skill in [("A", "electrical"), ("B", "test")]]
travel = {"Depot": {"Depot": 0, "Plant": 1}, "Plant": {"Depot": 1, "Plant": 0}}
plan = service.dispatch(jobs, teams, travel, travel)
# plan.value["crews"]["SWAP"] == ["A", "B"]
# plan.value["start_days"]["SWAP"] == 2
```

In R, the same four arguments are nested named lists. Access `plan$value$role_assignments$SWAP` and `plan$value$technician_time$A` for the assigned responsibility and shift breakdown. Both people arrive at 1, wait until 2, finish together at 4 and return at 5. Their combined round-trip distance is 4. Each spends two units travelling, two working and one waiting. If B's shift ends at 4, the job is infeasible.

## Times, roles and parts

Use one common integer time unit for all shifts, durations, windows and travel times. Windows are half-open occupied intervals. A job starts no earlier than `earliest`, starts no later than `latest`, and finishes no later than `sla_finish`. The entire positive service duration must also fit in the optional `shutdown = [open, close]`. `fixed_start` pins the job to a single time. Distances use one nonnegative unit with at most six fractional decimals. Supply complete time and distance matrices across used customer sites and depots. Directional times and distances may differ.

- `crew_size` is the exact number present from start to finish. Its default is one or the number of specified roles, whichever is larger.
- `skills` lists skills required collectively. Every named role requires a separate attendee holding all of that role's skills. A multi-qualified technician can cover several collective skills and hold one simultaneous role. Unassigned helpers can fill remaining places.
- `fixed_technicians` requires all listed people to attend. `fixed_team` carries its existing identifier meaning and requires that individual on this crew.
- `spares_required` and on-board `spares` are integer unit counts. Attendees may split the required units. A person's supplies stay on their vehicle until used at their assigned jobs. The model conserves carried inventory across every visit.

## Reading the result

The planner minimizes total distance over all mandatory jobs and personal depot returns. It next minimizes job start times in ascending job-ID order, then resolves ties by roster, role/kit allocation and routes using stable identifier order. The integer model links personal route arcs to common job start variables and individual skill-role assignments. After optimization, the software reconstructs each route, verifies arrival and return times, and replays skills, headcounts, consumed spares and distance. SciPy/HiGHS is used by Python's `optimization` extra; R uses lpSolve.

Each job has `crews`, `role_assignments`, `start_days`, `finish_days`, `arrival_days`, positive `spare_issues` and `sla_slack`. Each technician has a `route` in `routes`, `return_days` and a `technician_time` breakdown. Arrival assumes departure at shift start or immediately after the previous job. Waiting reported at the site can also represent an equivalent departure delay. `INFEASIBLE` identifies an impossible mandatory assignment; `NOT_SOLVED` identifies an unavailable or unsuccessful optimization backend. A successful solution has `optimal=true` under the solver's numerical tolerances.

The field service workflow `plan_field_service` applies supplied access evidence before dispatch and prices the resulting travel distance. Supply `unit_wait_cost` per technician and time unit to obtain `waiting_time`, `waiting_cost` and `travel_and_wait_cost` for the chosen route. Two technicians waiting three time units each incur six units of paid waiting. This is a cost breakdown for the distance-optimal plan. If access gates or routing constraints prevent the mandatory plan, `unserved_jobs` lists all jobs without a dispatched assignment. Some may still be feasible individually. This deterministic profile covers one uninterrupted shift per person. Initial on-board stock is fixed. Carpooling, en-route parts deliveries, statutory breaks, optional job selection and uncertain travel times require additional inputs and scheduling constraints. Exact mixed-integer routing can be expensive on larger portfolios.

The constraints follow the technician routing literature on complementary skills and simultaneous visits. [Technician teaming and routing](https://www.sciencedirect.com/science/article/pii/S0360835219302839) and [Solving routing problems with pairwise synchronization constraints](https://pmc.ncbi.nlm.nih.gov/articles/PMC5945728/).
