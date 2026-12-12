\name{schedule_job_shop}
\alias{schedule_job_shop}
\alias{project_resource_schedule}
\alias{promise_ctp}
\alias{promise_prerequisites}
\alias{promise_compare_variants}
\alias{schedule_execution_bindings}
\alias{schedule_dispatch}
\alias{schedule_aggregate_plan}
\alias{project_kit_ready}
\alias{project_change_milestones}
\alias{allocation_ration}
\alias{allocation_capacity_value}
\alias{allocation_repromise}
\title{Finite-capacity scheduling, promise eligibility and order allocation}
\description{Allocate indivisible orders, schedule nonpreemptive operations on finite
capacity calendars and date milestones using their explicit prerequisites.}
\usage{
schedule_job_shop(operations, capacities, setups = NULL, search = NULL,
                  objective = NULL)
project_resource_schedule(activities, capacities, budgets = NULL,
                          material_demand = list(), opening = list(), receipts = list(),
                          gates = NULL, known_at = NULL, skills = NULL, objective = NULL)
promise_ctp(operations, capacities, material_demand, opening, receipts, gates,
            completion_operations = NULL, alternatives = NULL, known_at = NULL,
            planning_day = NULL)
promise_prerequisites(requirements, evidence, as_of, known_at,
    execution_until = NULL,
                      responsibilities = NULL, detail = FALSE)
promise_compare_variants(variants, priority = c("finish_day", "cost", "emissions"),
                         plan_basis = NULL)
schedule_execution_bindings(operations, as_of, known_at = NULL, revisions = list(),
                            capacity = NULL)
schedule_dispatch(jobs, available_days, rule = "edd", state = NULL)
schedule_aggregate_plan(demand, capacities, unit_costs, holding_cost, backlog_cost,
                        initial_inventory = "0", initial_backlog = "0",
                        terminal_inventory = "0", terminal_backlog = "0",
    basis = NULL, staffing = NULL)
project_kit_ready(requirements, opening, receipts, prerequisites,
                  site_windows, horizon_day, kits = NULL, substitutions = list(),
                  allocations = list(), zero_policy = NULL, detail = FALSE)
project_change_milestones(jobs, changed_durations, milestones, calendar = NULL)
allocation_ration(available, claims, protected = NULL, policy = "proportional",
                  minimum_lots = NULL, carryover_rules = NULL)
allocation_capacity_value(supply, orders, changes, node_limit = NULL)
allocation_repromise(supply, orders, originally_promised, frozen,
    horizon_day = NULL,
                     receipts = NULL, commitments = NULL, protected = NULL,
    freeze_through = NULL, delivery_evidence = NULL)
}
\arguments{
 \item{capacity}{Optional resource capacities or interval calendars. Each frozen execution binding consumes one resource unit on its half-open interval.}
\item{planning_day}{Earliest permissible operating day for new CTP work. Defaults to known_at when receipt publication days are supplied.}
 \item{zero_policy}{How to handle a zero requirement. The legacy homogeneous profile rejects zero requirements by default. The portfolio profile ignores them by default. Use "ignore" or "reject" to select a convention; at least one positive requirement must remain.}
 \item{skills, objective}{Optional named skill certifications by renewable resource.
 Modes may declare cost, qualified and skill_requirements by resource.
 Job-shop objective is an ordered vector of makespan, tardiness (sum of delays from due_day) and cost (sum of chosen mode costs).
 Project objectives are finish_then_cost and cost_then_finish. Hard latest_finish,
 fixed starts and nonrenewable budgets remain binding in both objectives.}
 \item{kits, substitutions, allocations}{A named-by-id list of installation requests sharing
 the dated stock pool. Each individual kit can supply its own requirements, prerequisite
 dates and site windows. Directed, certified substitutes give required, provided,
 units_per_required, optional extras per kit, effective interval and optional kit_id.
 Allocations segregate material and quantity on a day for a particular kit_id or
 an external owner. See \code{system.file("guide","PROJECT_KITS_AND_MODES.md",package="scmopencore")}.}
 \item{search}{Optional bounded search with node_limit, time_limit_seconds or both. The result gives a reconstructed schedule when available, a makespan lower bound, absolute_gap in periods, nodes_explored and termination reason. A limited feasible incumbent has status FEASIBLE. See the installed FINITE_PRODUCTION.md guide.}
 \item{node_limit}{Optional nonnegative number of search nodes for each single-period portfolio. A cutoff returns a feasible incumbent and lexicographic upper bound, or NOT_SOLVED if no feasible plan was found. An unfinished investment comparison reports net-margin bounds.}
 \item{budgets}{Optional named whole-project limits on nonrenewable resources. Each selected mode consumes its budget_use amounts once. The result reports used and remaining quantities.}
 \item{setups}{Optional family-dependent machine profile with machines identified by ID, each
 declaring initial_family and directional transitions. Each mode consumes one
 named machine throughout setup and work. Optional setup_loads supply ancillary
 resources during the change. A positive time_limit_seconds limits optimization.}
 \item{revisions}{Dated field updates with unique id, operation, effective_day, known_day
 and changes. Travel, cancellation and future binding records retain physical resource
 and consumed-material balances.}
 \item{state}{Optional single resource, as_of day, usable opening inventory, dated receipts,
 and frozen half-open resource bindings. The dispatcher issues each open job's
 complete materials requirement at its scheduled start.}
 \item{staffing}{Optional channel, initial employee count, minimum, maximum, units_per_worker, wage, hire_cost and release_cost. Optional hire_lead shifts hiring orders before their effective starts. The integer workforce is chosen jointly with production and remains subject to installed capacity.}
 \item{basis}{Optional output_unit and channels map with capacity_unit, rate_unit,
 units_per_capacity and qualified. Unqualified subcontract output is excluded. See
 \code{system.file("guide","FINITE_PRODUCTION.md",package="scmopencore")}.}
 \item{alternatives}{Complete CTP routes with id, qualified, cost, operations, gates,
 optional material_demand and terminal completion_operations. In this profile common
 operations retain their fixed execution bindings and deadlines. Optional kits name
 operation, root, qty, edges and BOM effective day as_of. Each route is optimized
 for earliest finish and admissible routes are ranked by finish, cost and ID.}
 \item{execution_until, responsibilities, detail}{Optional exclusive execution end
 and fact-to-party mapping. Distinct evidence records may share a fact_id.
 Conflicting approvals and refusals produce REVIEW. Detail exposes decisions
 by fact and outstanding actions for the requested logic. For homogeneous kits, detail reports parts limiting the next kit, residual stock, pending gates and site availability each day.}
 \item{commitments, freeze_through}{For dated repromising, preserve dated
 commitments and protected stock in every period. Originally promised maps order
 IDs to dates. Frozen orders and those dated on or before freeze_through keep
 their exact promise date. Other changes are recorded with both dates.}
 \item{completion_operations}{Optional subset of operation IDs whose completion defines the objective. All operations remain subject to capacity, precedence and optional latest_finish bounds.}
 \item{operations, activities}{Job-shop and project rows with id, ready_day,
 predecessors, modes (id, duration and loads by resource), optional fixed_start and
 fixed_mode. Execution-binding rows instead give id, planned_work, completed_work,
 preemptible, resource, actual_start and consumed_material.}
 \item{capacities, material_demand, opening, receipts, gates}{Capacity vectors by resource or
 production channel; material consumption per operation; opening stock per material;
 receipts with id, material, day and qty; and explicit logical operation eligibility.
 A gate can carry status, known_day, valid_from and exclusive valid_to and must cover
 the entire operation. For dated allocation receipts instead name their stock pool.}
 \item{requirements, evidence, as_of, known_at}{For promise checking specify an
 all/any tree of fact IDs. Evidence rows carry id, status, known_day, valid_from and
 valid_to. The as-of day is a validity day; known-at restricts visibility. For kit
 readiness supply quantities required per identical kit.}
 \item{calendar}{Optional original and revised renewable capacity calendars, prerequisite
 ready dates and submitted job starts. Jobs may declare resource loads, finish-to-start
 lags, gates, ready dates and frozen starts. Milestones may bind physical completion
 to dated customer acceptance before payment.}
 \item{plan_basis}{The optional service_horizon_days must match each plan. Apply inclusive max_finish_day, max_cost, max_peak_funding, max_emissions and min_contribution before Pareto ranking. Optional shared request ID, required quantity, unit, currency,
 emissions unit and opening cash. Derive dates, costs, contribution, cash and emissions
 from each variant's complete dated delivery plan. The installed guide
 \code{COMPARABLE_PROJECT_PLANS.md} gives the input fields and worked examples.}
 \item{variants, priority}{Rows with id, complete, qualified, equivalent, finish_day,
 cost and emissions. Order the three numerical fields according to decision priority.}
 \item{jobs, available_days, rule}{Dispatch rows with id, ready_day, duration and due_day;
 open working days; and fifo, edd, spt or critical_ratio. For milestone changes jobs
 instead use the precedence-only profile of project_critical_path.}
 \item{demand, unit_costs, holding_cost, backlog_cost, initial_inventory, initial_backlog,
 terminal_inventory, terminal_backlog}{Aggregate period demand, channel unit costs, stock
 and backlog charges; initial and exact terminal levels. Supply scalars or period vectors for costs.}
 \item{prerequisites, site_windows, horizon_day}{Ready days by prerequisite, half-open site windows
 with start and end, and final observation day.}
 \item{changed_durations, milestones}{New durations by job, and payment rows with id,
 requires (job IDs), amount and payment_lag.}
 \item{minimum_lots, carryover_rules}{Named positive minimum awards and nonnegative caps on unmet units carried forward. Unspecified caps are zero. Positive protected awards are raised to their minimum. Exclude infeasible lots first. Reapply the distribution policy after excluding the smallest subminimum award, removing the last identifier on a tie.}
 \item{available, claims, protected, policy}{Integer stock, integer maximum and guaranteed
 minimum per claimant. Choose proportional largest-remainder, max_min, or lexicographic_service.}
 \item{supply, orders, changes}{Supply and whole-order profile used by allocation_optimize.
 Capacity changes supply id, additional_capacity by material and incremental cost. Alternatively, cost_breakdown records avoidable,
 opportunity and sunk amounts. The first two determine incremental cost. A supplied
 cost must agree with their sum.}
 \item{delivery_evidence}{Optional dated actual quantities, complete reporting cutoff and snapshot day for actual in-full/on-time measurement against original and revised dates. See FINITE_CAPACITY_AND_DELIVERY.md.}
 \item{originally_promised, frozen}{Original order IDs and subset which must remain promised. A dated order may specify a fixed reschedule_cost for changing its promised date.}
}
\details{The time-indexed job-shop model minimizes makespan with one mode and start per
operation and checks all realized loads, material withdrawals and precedence relations.
Equal makespans may correspond to different feasible schedules. Dispatch is a separate
single-machine priority policy. Aggregate production uses a continuous linear flow model.}
\value{A calculation result with the applicable schedule, bindings, allocations or
milestone comparison. Unknown evidence, business blocks and optimization infeasibility
have distinct statuses. All model day indices are zero-based.}
\examples{
task <- list(id="commission",ready_day=0L,predecessors=list(),
             modes=list(list(id="regular",duration=1L,loads=list(crew=1))))
fast <- list(id="express",duration=1L,loads=list(crew=1),budget_use=list(cash=7))
regular <- list(id="regular",duration=2L,loads=list(crew=1),budget_use=list(cash=3))
phase <- list(id="test",ready_day=0L,predecessors=list(),modes=list(fast,regular))
project_resource_schedule(list(phase),list(crew=c(1,1)),budgets=list(cash=5))$value

gate <- list(status=TRUE,known_day=0L,valid_from=1L,valid_to=3L)
route <- list(id="standard",qualified=TRUE,cost=8,operations=list(task),
              material_demand=list(commission=list(controller=1)),gates=list(commission=gate))
promise_ctp(list(),list(crew=c(1,1,1)),list(),list(controller=1),list(),list(),
            alternatives=list(route),known_at=0L)$value$finish_day

allocation_ration(5L, list(a = 4L, b = 2L), policy = "max_min")$value
}
