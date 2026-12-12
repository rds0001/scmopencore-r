# Choosing a plan under budgeted coefficient uncertainty

Use `scenarios.robust_budget(model=model)` in Python or `scenarios_robust_budget(model=model)` in R to choose bounded continuous, integer or binary decisions. The objective and right-hand sides are deterministic. For every constraint, the solution must satisfy the inequality for every coefficient vector allowed by the stated uncertainty set. The Python model profile uses SciPy's MILP interface to HiGHS. R uses lpSolve. The original positional call `robust_budget(nominal, deviations, gamma, capacity)` continues to evaluate the worst load and slack of an already chosen plan.

## Example

A planner needs six units of effective supply. Imported units cost 2 and can lose half their contribution. Local units cost 3 with stable yield. Under the nominal coefficients, six imported units meet the requirement for 12. Under full protection, six local units meet it for 18. The price of robustness is 6 cost units.

```json
{
  "variables": [
    {"id": "local", "kind": "continuous", "lower": 0, "upper": 10},
    {"id": "import", "kind": "integer", "lower": 0, "upper": 10}
  ],
  "objective": {"sense": "min", "coefficients": {"local": 3, "import": 2}},
  "constraints": [
    {"id": "delivery", "sense": ">=", "rhs": 6, "gamma": 1,
     "nominal": {"local": 1, "import": 1},
     "deviations": {"import": {"down": 0.5, "up": 0}}}
  ]
}
```

All variable and row IDs are unique. Lower and upper bounds are finite and may be negative. A binary variable's declared bounds must lie in [0,1]. Integer variables occupy the integers inside their declared interval. Empty integer domains are infeasible. Specify objective sense `min` or `max`. Sparse objective and nominal coefficient maps default missing variables to zero. Each row has `<=` or `>=`, a right-hand side and an explicit map of uncertain variables. A deterministic row uses empty deviations and Gamma zero. Row and objective coefficients may be signed. Declare the downward and upward magnitudes separately, both nonnegative. Values can be JSON numbers or fixed-point decimal strings.

## Uncertainty set and dual formulation

For coefficient j in a row, the nominal value a_j can fall by d_j or rise by u_j. The normalized shifts lie in [-1,1]. Spending 0.5 of the budget on an upward shift adds 0.5 u_j; spending it downward subtracts 0.5 d_j. The sum of absolute shifts in the row cannot exceed Gamma. An integer Gamma permits that many simultaneous full changes, and a fractional remainder permits one partial change at an extreme point.

Use a scalar `gamma` for one row budget. Alternatively, supply `groups` in its place to partition all uncertain variables into disjoint sets with independent budgets. Each group record contains `id`, `gamma` and `variables`. The group budgets can be spent simultaneously. Every uncertain variable belongs to exactly one group. For example, two separately budgeted regional disruptions can both occur. Each budget must be between zero and the number of its members. Overlapping budgets, cross-row linked factors and a probability law require a different uncertainty model.

For a normalized upper-bound row take s=1 for an original upper bound and s=−1 for a lower bound. Let c_j(x)=max(0,s u_j x_j,−s d_j x_j). For each budget group g introduce nonnegative z_g and p_j. The solver enforces

    s Σ a_j x_j + Σ_g (Γ_g z_g + Σ_{j in g} p_j) ≤ s b
    z_g + p_j ≥ s u_j x_j
    z_g + p_j ≥ −s d_j x_j

These linear inequalities dualize the adversary's budgeted selection problem. The original decision variables retain their declared integrality. The two protection inequalities permit decision variables to cross zero and handle asymmetric intervals. A zero-budget group contributes no adverse increment.

After solving, the method independently replays the original inequalities. For every group it sorts the realized adverse exposures and fills at most one unit per coefficient until the budget is used. It returns the signed normalized shifts in `rows[row].adversary`, the nominal and worst activities, the nonnegative adverse increment and the slack in the original inequality direction. A negative decision can turn a downward coefficient move into the adverse choice for an upper-bound row. Equal positive exposures go to the lexically first variable ID. The witness need not spend any budget on a zero exposure.

## Results and numerical conventions

An optimal verified solution includes `decision`, `objective_value`, `active_rows`, and the per-row witnesses. The nominal comparison fixes the same model's budgets at zero and retains every original bound, cost, constraint and integrality declaration. It returns `nominal_decision`, `nominal_objective` and `nominal_solver_status`. The price of robustness reports the cost increase for minimisation or lost objective for maximisation, in original objective units. An empty robust feasible set can coexist with a finite nominal optimum; in that case the robust objective and its price are undefined.

The primary optimum is solved first. Among optimal plans the solver successively minimises the original variables in ascending ID order, locking the preceding choices. The two backends use numerical linear algebra. Row replay allows negative slack up to 10⁻⁸ times max(1, absolute right-hand side, absolute worst activity). The audit treats a row as active within that same tolerance and checks variable bounds, integrality and the primary objective after tie resolution. Specify coherently scaled physical and monetary units. The useful precision of a near-degenerate model depends on the solver and the magnitudes of its coefficients.

A verified optimum has status OK and solver_status OPTIMAL. Proven empty feasible sets have status INFEASIBLE. A missing optional Python solver, a solver limit, numerical failure or failed replay returns NOT_SOLVED with a reason. Malformed declarations are input errors. A Gamma budget describes the allowed simultaneous coefficient deviations; it provides no calibrated probability guarantee by itself.

The shared row-budget dual follows Bertsimas and Sim, “The Price of Robustness,” *Operations Research* 52(1), 35–53 (2004), §3, Theorems 1–2. The two one-sided support inequalities above give the signed asymmetric extension. [Publisher and DOI](https://doi.org/10.1287/opre.1030.0065) · [Author's full text](https://www.mit.edu/~dbertsim/papers/Robust%20Optimization/The%20price%20of%20Robustness.pdf)
