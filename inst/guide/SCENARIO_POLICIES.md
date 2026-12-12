# Executable decisions and a perfect-information bound

Supply a finite matrix with an outcome for each action and scenario, weights
summing to one, and the signal label observable in each state when the action
is taken. The decision maker commits to a rule before the state is known.
States sharing a label must use the same action. One common label represents
a decision before any state information. Labels that distinguish every state
are appropriate only when the state is actually observable before commitment.

For a cost matrix, a rule minimizes the sum of probability times realized cost.
For a given label, evaluate each admissible action over all of its member
states and choose the least weighted cost. For benefits, use `sense="max"` and
choose the greatest weighted benefit. Candidate IDs break exact ties in ascending
order. A feasible policy can depend on the observable label only. The method
assumes one decision, additive scenario probabilities, and no constraints
coupling decisions across distinct signal labels.

The perfect-information comparator picks the best available action separately
after each state is revealed. Its reported choices are a hindsight witness.
For costs the information gap is executable cost less the hindsight bound.
For benefits it is the hindsight bound less executable benefit. The result also
reports statewise regret, its probability-weighted mean, the adverse outcome
over all declared states and improvement over the supplied fixed baseline.
These figures describe the supplied finite distribution. Establishing
out-of-sample performance needs separate realized data. The information
constraint follows the scenario formulation of stochastic programming.
[GAMS stochastic programming guide](https://www.gams.com/latest/docs/UG_EMP_SP.html)

```python
from scmopencore import scenarios

plans = {"A": {"low": 0, "high": 8}, "B": {"low": 4, "high": 4}}
weights = {"low": "0.25", "high": "0.75"}
signal = {"low": "unrevealed", "high": "unrevealed"}
value = scenarios.evaluate(plans, weights, "A", information_sets=signal)["value"]
assert value["executable"]["policy"] == {"unrevealed": "B"}
assert value["executable"]["expected"] == "4"
assert value["perfect_information"]["expected"] == "3"
assert value["information_gap"] == "1"
```

In R call `scenarios_evaluate(plans, probabilities, baseline, information_sets)`
with named lists. Interpreting these same entries as benefits chooses A before
revelation, producing expected benefit 6. Hindsight selects B in the low state
and A in the high state, for expected benefit 7.

Use the optional `feasibility` map when actions have state-dependent constraints.
Supply one flag per action and scenario. An action must be feasible in every
member of its information set, including explicitly declared zero-weight stress
states. Such states contribute no expected cost but still affect feasibility,
the reported adverse outcome and the statewise hindsight choices. With a
zero-probability information set, all weighted objectives tie, so deterministic
ID order specifies the executable action. If each state separately allows an
action but their information set has no common feasible action, the executable
status is `INFEASIBLE` and the hindsight result remains available. A null flag
denotes missing evidence. If it could change the winning action, the affected
comparison is `UNDETERMINED`. Missing state keys and invalid probability
normalization are input errors. Baseline improvement requires a confirmed
feasible baseline on all declared states.

Calling the original three-argument cost profile returns expected costs,
fixed-plan improvements and the best fixed plan. Pass observable labels for
the detailed policy comparison. Supplying `sense="max"` or a feasibility
matrix alone uses one common information set.

## Verify common scenarios and price the value of advance information

`evaluate(..., scenario_snapshots=...)` accepts a mapping by candidate and state of frozen UTF-8 scenario text. The same IDs must cover every candidate, and each realization must have exactly the same bytes across candidates. An accepted comparison returns one `scenario_sha256` digest per state. Freeze the actual state inputs (including dates, quantities, units and sampled outcomes) before calculating candidate-specific plan costs. A seed alone cannot reproduce a comparison across changed inputs. Different whitespace also produces a different byte record.

`stochastic_plan(..., hindsight=True)` separately prices a decision maker who observes the complete state before choosing both stages. Its weighted sum of statewise minimum costs is a lower bound. The executable first-stage choice is common to all states; the recourse policy uses only the supplied information sets. `cost_of_information_restriction` is the difference in expected cost. With nonanticipative cost 6 and oracle cost 1, the reported gap is 5. This is a finite decision table whose costs are all measured on the same basis.

`pareto(..., weights=...)` evaluates a user's explicit weighted sum on the nondominated candidates. Set nonnegative weights summing to one on the supplied, appropriately scaled metrics. Minimized metrics contribute positively and maximized metrics negatively; the lowest score wins. Ties are retained. The Pareto front remains unchanged under different user preferences. With positive grid widths this ranking applies to the reported grid front. Missing feasibility or metrics can make the front provisional.

## Valuing a signal before its reliability has been measured

For two equally likely states, let plan A cost 0 or 12 and plan B cost 12 or 0. Either fixed plan costs 6 on average. Perfect information saves 6. With no signal likelihoods, `information_value` returns the prior action and sharp gross bounds of 0 through 6. A fee of 2 changes the net bounds to −2 through 4. A signal received after commitment has gross bounds of 0 through 0. When a signal identifies the correct state with probability 0.75 in either state, choosing the indicated plan costs 3 on average. Gross value is 3 and net value is 1. Supply `detail=True` in Python or `detail=TRUE` in R to see the bounds alongside the measured signal value.

## Evaluate a frozen policy on a holdout

Supply a separate evaluation sample to `evaluate`. The selection uses the training costs. Each holdout state's observed information label selects the previously fitted action. Holdout metrics never change that choice. Unseen labels produce an undetermined evaluation and reused training state IDs are rejected. Keep the underlying observations independent when preparing both samples.

```python
from scmopencore.scenarios import evaluate

holdout = {
    "information_sets": {"quiet": "all", "peak": "all"},
    "probabilities": {"quiet": "0.75", "peak": "0.25"},
    "metrics": {"emissions": {
        "unit": "kgCO2e", "direction": "min", "limit": 4,
        "values": {"fit": {"quiet": 4, "peak": 8}, "base": {"quiet": 3, "peak": 1}}
    }}
}
result = evaluate({"fit": {"train": 1}, "base": {"train": 2}},
                  {"train": 1}, "base", evaluation_holdout=holdout)
```

In R, pass the same named lists to `scenarios_evaluate(..., evaluation_holdout = holdout)`. The policy selects `fit` in both holdout states. Its expected emissions are 5 kgCO2e, against 2.5 for the baseline. Its worst observation is 8, and the probability of exceeding the limit is 0.25. For maximized metrics a violation is strictly below the limit. Omit probabilities for unweighted stress cases. State outcomes and the worst observation are still available, while weighted results are null.

## Determine where each two-objective preference wins

Pass one objective name as `weight_axis` to `pareto`. Its weight ranges from zero to one and the other weight is its complement. The supplied objective units and scales define that tradeoff. Each front member gets the inclusive interval where it minimizes the signed weighted score, or appears in `unsupported` when no weight selects it. Exact numerator and denominator strings preserve ties, including choices that win at a single point. When observations are incomplete, interpret the intervals on the provisional front reported by the method.

## Plan material decisions across several information stages

Pass `material_tree` as the sole input to `stochastic_plan`. Supply `root` (node ID), `opening_stock` (material quantities) and `nodes` (records). Each node represents one observable history. Its `children` map gives conditional probabilities summing to one. Each non-root node has one parent. A terminal node has no children. Its optional `terminal_min` sets a physical reserve by material.

Each node receives its declared `receipts` before choosing one action from `actions`. Each action has an ID, a cost in the common currency, and optional material maps `consume` and `produce`. Consumption must be covered before that action's production arrives. Closing stock passes to every possible child. For each feasible opening stock the recursion minimizes immediate cost plus conditional expected continuation cost. Every supplied branch must be feasible, including explicit zero-probability stress branches. Ties are settled by action ID. Output includes opening and closing quantities, the chosen action and conditional cost to go at each node. Finite enumerated alternatives can become expensive for large action sets or numerous reachable stock vectors.

For example, one unit is initially in stock and must be retained as a terminal reserve. A breakdown would consume one unit. Buy a second unit now for 3, or expedite it for 10 after a breakdown is signalled and before replacement. With breakdown probability 0.5 the purchase costs 3 against expected expediting cost 5. At probability 0.1, waiting costs 1 on average and preserves the reserve on either branch.

### Ex-ante tail risk and service targets

To compare complete policies under risk, add a `risk` record with `alpha` in [0,1) and `tail_weight` in [0,1]. Each terminal path carries the product of its conditional probabilities and the sum of all action costs along it. The score is (1 − tail_weight) times expected path cost plus tail_weight times upper-tail CVaR at alpha. For fixed stock and reserve constraints a rare disruption can change the purchase decision. Paying 6 for certainty beats a 90% chance of zero and a 10% chance of 40 under pure 90% CVaR. Under expected cost the latter policy costs 4.

Optionally supply `service_min` and `max_violation_probability` together. The former maps terminal node IDs to desired reserves by material. At a listed terminal, missing one or more requested reserves counts as one service failure. The probability cap is inclusive. Physical material constraints and declared hard terminal reserves still apply on every branch. Risk evaluation enumerates up to 100,000 complete policies, including alternatives on all branches, and returns an explicit size error above this limit. Ties on the score are settled by expected cost and then by action IDs in node-ID order.
