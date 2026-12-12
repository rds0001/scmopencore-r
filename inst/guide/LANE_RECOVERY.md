# Supply disruptions and partial deliveries

Use `resilience.disruption_impact(world, disruption)` in Python or
`resilience_disruption_impact(world, disruption)` in R to compare promised deliveries
before and after a loss of throughput. Use `recovery_plan(world)` in the same Python
module or `resilience_recovery_plan(world)` in R to compare corrective actions on that network.
Set `world.profile` to `"lane_network"`. The existing customer-solution portfolio
uses its own receipt, material, assembly, test and installation model.

## Describe the physical network

| Field | Interpretation |
| --- | --- |
| `resources` | Map each physical bottleneck, such as a plant or port, to its whole-unit departure capacity for each day, starting at day zero. All calendars have the same positive length. |
| `lanes` | Each row has an `id`, a nonempty list of distinct required `resources`, a daily `capacity` vector and an integer `lead_time`. A departure uses one slot per unit on the lane and on **each** listed resource. Multiple lanes can share the same upstream facility. |
| `orders` | Each row has an `id`, positive integer `qty`, earliest `release_day`, arrival deadline `due_day`, allowed `lanes`, `partial_acceptance`, `late_unit_day_cost` and `unmet_unit_cost`. The two cost rates share one declared currency. |
| `disruption` | The affected `resource`, `start_day` and a nonempty `available_fraction` vector. Multiply the baseline capacity by each day's fraction and round down to whole slots. Nominal capacity resumes after the vector ends. Carry a permanent loss through the full remaining horizon. |
| `known_day`, `known_at` | Optional event knowledge date on the disruption (defaults to its start), and optional observation cutoff on the world. The cutoff controls when the information is visible. With no cutoff the supplied event is visible. |

A shared mill with four westbound slots and three eastbound slots still contributes
only its physical throughput across both routes. If the mill operates at half of
three nominal units on day 1, all dependent lanes combined can dispatch one unit
that day. Departures already in transit arrive after their specified lead time.

Each day, process released orders by earliest due date and then by ID. Consider
their lanes by earliest arrival, then by ID. An ordinary order waits for one
departure that can carry its whole quantity. A selected split action can use
several departures and lanes only when the customer accepts partial deliveries.
Deliveries must arrive within the finite horizon. For each delivered unit, charge
the daily late rate on days after its due date. For each unit still outstanding,
charge the stated terminal unit cost once. A partially served order has a null
completion date. The result includes every departure, arrival, order balance and
daily use of each lane and shared resource.

## Compare corrective actions

Store the same event in `world.disruption` and place action rows in
`world.options`. Each row has a unique `id`, fixed nonnegative `cost` and
`qualified` flag. Optional `split_orders` names customer orders.
`extra_capacity` and `extra_lane_capacity` map individual resources or lanes
to calendars of committed additional whole-unit capacity after the shock.
Extra capacity is additive to the surviving base. A nonzero addition must be
dated on or after both the event and its knowledge date. A split can first be
used on that same date. An optional `exclusive_group` makes alternatives
sharing its ID incompatible. Assign it when two proposals purchase the same slots.

The method enumerates action subsets, including no action, up to 16 supplied
proposals. It minimizes fixed action cost plus the realized penalties under
the declared dispatch policy. Equal totals favor fewer actions, then sorted
IDs. Missing authorization yields `UNDETERMINED` for the affected alternative.
Explicit refusal, failed qualification or a mutually exclusive combination yields
`INELIGIBLE`. These alternatives have a quoted action cost and null realized
penalty and total. The chosen plan includes only confirmed actions.

## Worked example

A customer needs three units today. Two outbound lanes carry two and one units,
respectively. Both share a disabled port and the customer has signed a partial
acceptance agreement. Restoring three port slots costs 2. Activating split
delivery costs 1. Each outstanding unit costs 10. Either action alone leaves
all three units outstanding. Buying both restores all three, leaving a total
cost of 3 and a net benefit of 27.

```python
from scmopencore import resilience

world = {
    "profile": "lane_network",
    "resources": {"PORT": [3]},
    "lanes": [
        {"id": "A", "resources": ["PORT"], "capacity": [2], "lead_time": 0},
        {"id": "B", "resources": ["PORT"], "capacity": [1], "lead_time": 0},
    ],
    "orders": [{"id": "P", "qty": 3, "release_day": 0, "due_day": 0,
                "lanes": ["A", "B"], "partial_acceptance": True,
                "late_unit_day_cost": "2", "unmet_unit_cost": "10"}],
    "disruption": {"resource": "PORT", "start_day": 0, "available_fraction": ["0"]},
    "options": [
        {"id": "STAFF", "qualified": True, "extra_capacity": {"PORT": [3]}, "cost": "2"},
        {"id": "SPLIT", "qualified": True, "split_orders": ["P"], "cost": "1"},
    ],
}
assert resilience.recovery_plan(world).value["improvement"] == "27"
```

The same JSON object can be read in R with `jsonlite::fromJSON(..., simplifyVector=FALSE)`.
R also accepts native lists and vectors. Use whole units for capacities and orders,
and decimal strings of up to six fractional digits for currency and capacity fractions.

## Scope and method

This is a deterministic stress test for a single physical capacity shock with
disclosed restoration and demand. Its optimization ranges over action combinations
under one fixed dispatch rule. Arbitrary job resequencing, manufacturing recipes,
endogenous failure probabilities, divisible fractional units, storage, and
in-transit damage require different physical assumptions. Reported loss depends
on the selected service horizon and terminal penalty. Network dependency and
recovery-time reasoning are informed by the supplier-disruption study of
Simchi-Levi et al. (2015). [Institutional source](https://dspace.mit.edu/entities/publication/d44ef29a-78b6-4ec5-a537-d6e4c4f3f55a)

## Compare survival and recovery on the same disruption

`time_survival` can compare an externally specified restoration time with the availability of stock under a disruption. Supply `restoration` with `scenario_id`, `disruption_day` and `restored_day` (null when unknown). Receipt and demand rows must describe service **without** the restoration. TTS counts periods from disruption to the first breach of the supplied fill threshold. TTR counts periods until the specified restoration. `restoration_before_failure` tests a strict inequality. If no breach has been observed, `tts_lower_bound` reports the number of observed surviving periods. A restoration earlier than this lower bound certifies the strict comparison for this path; later or unknown restoration can leave it unresolved. The input is invalid when a prior service breach makes this disruption baseline incomparable.

Set `audit_alternatives=true` in a `lane_network` recovery world to inspect each admissible option's actual shipments, lane and shared resource capacity and usage by day, per-order penalties, and portfolio cost. The dispatch policy is fixed. A partial fulfillment that saves 16 for an early order can displace a later order with penalties of 40. An action costing one then increases the system cost by 25. For common-cause criticality, include both isolated and combined capacity losses; a customer order requiring two components is lost only once in the union.
