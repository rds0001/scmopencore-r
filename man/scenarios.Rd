\name{scenarios_evaluate}
\alias{scenarios_evaluate}
\alias{scenarios_pareto}
\alias{scenarios_robust_budget}
\alias{scenarios_stochastic_plan}
\alias{scenarios_information_value}
\title{Finite decisions under uncertainty}
\description{Apply the named calculation to caller-supplied local records.}
\usage{
scenarios_evaluate(plans, probabilities, baseline, information_sets = NULL,
    sense = "min",
    feasibility = NULL, scenario_snapshots = NULL, evaluation_holdout = NULL)
scenarios_pareto(candidates, directions, hard_thresholds = NULL, resolution = NULL,
    priority = NULL, weights = NULL, weight_axis = NULL)
scenarios_robust_budget(nominal = NULL, deviations = NULL, gamma = NULL, capacity =
    NULL, model = NULL)
scenarios_stochastic_plan(first_stage = NULL, probabilities = NULL,
    information_sets = NULL, hindsight = FALSE, material_tree = NULL)
scenarios_information_value(plans, probabilities, likelihoods = NULL,
    information_cost = "0",
    commitment_day = NULL, signal_day = NULL, detail = FALSE)
}
\arguments{
\item{plans}{Named cost matrix by plan and state, or identified comparable emission-plan records.}
\item{probabilities}{Named nonnegative scenario weights summing to one.}
\item{sense}{Use min for costs or max for benefits. A common label enforces one binding action across its scenarios.}
\item{feasibility}{Optional complete action-by-state map. TRUE permits an action, FALSE prohibits it, and NULL identifies missing evidence.}
\item{baseline}{Baseline events or baseline candidate identifier, as used by the method.}
\item{candidates}{Candidate records with unique id, feasible flag and named objective values.}
\item{directions}{Named objective directions min or max.}
\item{hard_thresholds}{Inclusive per-objective feasibility bounds in the stated direction.}
\item{resolution}{Positive per-objective grid widths in the original measurement units, anchored at zero.}
\item{priority}{Ordered objective names to rank the Pareto front lexicographically.}
\item{nominal}{Nominal activity in the constrained resource unit.}
\item{deviations}{Named maximum increases in row activity at the supplied fixed decision.}
\item{gamma}{Fractional uncertainty budget between zero and the number of deviations.}
\item{capacity}{Resource upper bound.}
\item{model}{Linear or mixed-integer model with named decision variables, objective, constraints and row uncertainty budgets.}
\item{evaluation_holdout}{Separate states with information_sets, optional probabilities, and named metrics with unit, direction, action-by-state values and an optional inclusive limit. Scores the fitted policy and baseline.}
\item{scenario_snapshots}{Per-candidate and per-state UTF-8 scenario payloads. Bytes must match across candidates.}
\item{weight_axis}{One of two objective names. Return inclusive intervals on which each front member minimizes the weighted sum on the supplied scales. The other weight is one minus the chosen weight. Endpoints are rational numbers.}
\item{weights}{Caller-defined weights on the supplied objective scales. Nonnegative weights sum to one.}
\item{hindsight}{Return statewise perfect-information lower bound and cost of information restrictions.}
\item{material_tree}{A finite rooted tree of observable decision nodes with opening stock, dated receipts, alternative actions, conditional branch probabilities and leaf stock requirements. See the installed SCENARIO_POLICIES.md guide.}
\item{first_stage}{Feasible first-stage choices with id, cost and recourse costs by state and action.}
\item{information_sets}{Observable information-set identifier for each scenario.}
\item{likelihoods}{Conditional signal probabilities for each state. Omit to obtain sharp bounds between an uninformative and a perfectly revealing signal.}
\item{detail}{Report the optimal prior plan, the perfect-information value and the timing-adjusted gross and net bounds.}
\item{information_cost}{Cost paid to observe the signal.}
\item{commitment_day}{Optional nonnegative integer day of the binding decision. Supply it with signal_day.}
\item{signal_day}{Nonnegative integer day on which the signal is observed. A same-day signal precedes commitment.}
}
\details{
\code{scenarios_evaluate} Compare fixed costs, or evaluate an executable decision rule against perfect information. Supply observable information sets, an objective sense or state feasibility to evaluate a policy sharing one action across each set. See the installed SCENARIO_POLICIES.md guide.

\code{scenarios_pareto} Compare feasible choices on observed objectives. A hard threshold is an inclusive upper limit for a minimised objective or a lower limit for a maximised objective. Positive per-objective resolution groups oriented values into half-open grid cells anchored at zero. Dominance across cells is transitive. Missing objectives yield a provisional front and an explicit review list. Optional priority ranks the front lexicographically on the original measurements.

\code{scenarios_robust_budget} Assess one fixed capacity row or optimise a bounded robust LP/MILP.  The four-argument profile evaluates nonnegative adverse contributions for an existing plan. Supply model alone to optimise decisions under row-specific Gamma budgets, asymmetric coefficient intervals and signed decision bounds. See guide/ROBUST_BUDGET.md for the model and the worst-case witnesses.

\code{scenarios_stochastic_plan} Exact finite two-stage cost minimisation on enumerated decisions.  Each first-stage row has id, cost and recourse[state][action] cost. An action is eligible at an information set only when offered in every member.

\code{scenarios_information_value} Value a signal for one irrevocable decision. Conditional signal probabilities sum to one per state. A signal received on the commitment day is available when choosing. A later signal incurs its fee and leaves the prior decision in force.
}
\value{A calculation list with method, status, value, units, context, provenance, diagnostics and limits.}
