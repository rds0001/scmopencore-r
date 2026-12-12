\name{bom_explode}
\alias{bom_explode}
\alias{bom_validate_dag}
\alias{allocation_optimize}
\alias{promise_atp}
\alias{project_critical_path}
\alias{schedule_capacity_check}
\alias{economics_recovery_compare}
\title{Material, project, capacity and recovery calculations}
\description{Evaluate a planning decision against explicit material, timing or
economic inputs. Inputs are ordinary R scalars, named lists and lists of rows.}
\usage{
bom_validate_dag(edges, as_of = NULL, known_at = NULL, detail = FALSE,
    configuration = NULL)
bom_explode(root = NULL, qty = NULL, edges, as_of = NULL, known_at = NULL,
    trace = FALSE, demands = NULL, rounding_policy = NULL, configuration = NULL)
allocation_optimize(supply, orders, model_instance = FALSE, horizon_day = NULL,
                    receipts = NULL, commitments = NULL, protected = NULL,
    node_limit = NULL, partial_deliveries = NULL)
promise_atp(initial_free_qty, protected_qty, promise_day, horizon_day,
            receipts, commitments, event_order = "net_day",
    opening_basis = "net_free",
            basket = NULL, detail = FALSE)
project_critical_path(jobs, deadline = NULL, detail = FALSE, working_dates = NULL)
schedule_capacity_check(capacity, jobs, resource_skills = NULL)
economics_recovery_compare(delay_days, daily_penalty, options, penalty_cap = NULL,
    economic_boundary = NULL)
}
\arguments{
 \item{resource_skills}{Skills by resource. In a multiple-resource job required_skills maps each assigned resource to the skills it must hold. Missing skills are reported by job and resource.}
\item{economic_boundary}{Common due day, required_qty and optional baseline_finish. A dated option plan supplies the finish and fulfilled quantity or identified deliveries. Approval limits and approval_granted determine eligibility.}
 \item{working_dates}{Strictly increasing ISO workday boundaries including project start and exclusive completion. Omitted dates are nonworking. Each job may have nonnegative work-period lags keyed by predecessor. Durations and lags use this common calendar.}
 \item{node_limit}{Optional nonnegative number of search nodes for each single-period portfolio. A cutoff returns a feasible incumbent and lexicographic upper bound, or NOT_SOLVED if no feasible plan was found. An unfinished investment comparison reports net-margin bounds.}
 \item{edges}{Directed parent-child pairs for DAG validation, or rows with
 parent, child, positive coefficient, scrap and scrap_mode for explosion.
 The optional relation is component by default. Rows marked external_return
 are excluded from DAG validation and component explosion. Use
 \code{"loss"} for yield loss and \code{"additive"} for a proportional markup.}
 \item{as_of, known_at, trace}{Effective and observation day for dated BOM edges; optional root-to-leaf quantity attribution. Validation detail reports topological order or a closed cycle witness.}
 \item{configuration}{Optional configuration ID. Untagged common edges and edges tagged with this configuration form the selected bill.}
 \item{demands}{Optional end-item demands with unique ID, root, quantity in qty and optional batch identifier.}
 \item{rounding_policy}{A mode (operation, batch or aggregate) and material-specific positive increments. Upward rounding precedes explosion at each configured material.}
 \item{root, qty}{Root material identifier and nonnegative requested quantity.}
 \item{partial_deliveries}{For single-period allocation, previously issued components by unique posting id, order and quantities. Supply is post-issue. Whole orders count once their residual bill is fully covered.}
 \item{model_instance}{Return the canonical bounded binary allocation model including every constraint, objective tier and tie-break. Larger portfolios are solved with staged binary optimization.}
 \item{event_order, opening_basis, basket}{ATP uses net free opening stock. Net-day
 or receipts-first allows same-day receipts at dispatch. Commitments-first dispatches
 before receipts. A basket maps material-location pool IDs to quantities for an
 indivisible fulfillment. Movements then also name a pool and opening/protection
 are maps. A commitment with included_in_opening true is already reserved.}
 \item{protected}{Optional minimum daily closing quantity by stock pool for dated
 allocation. Supplies, receipts and existing commitments are common to all alternatives.}
 \item{supply}{Named list of available quantities by material.}
 \item{orders}{Rows with unique id, integer tier, requirements by material,
 whole-order margin and logical mandatory flag. Dated allocation requires due_day
 and daily_penalty and accepts earliest_day, latest_day and fixed_day. Alternative
 rows have id, qualified, cost and requirements. Selection maximizes complete
 orders by tier then margin net of penalties and alternative costs. Subsequent
 ties prefer stable order IDs, earlier dates and then lexical configuration IDs.}
 \item{initial_free_qty, protected_qty}{Free opening quantity after prior
 reservations, and stock protected against additional promises.}
 \item{promise_day, horizon_day}{Inclusive day indices. Day zero is the first
 modeled day. ATP supports up to 100,000 days.}
 \item{receipts, commitments}{Lists of dated movement rows with day and qty.
 Commitments represent obligations still to debit.}
 \item{jobs}{For project analysis, rows with id, nonnegative duration and
 predecessor IDs. For resource analysis, rows with id, start, duration and
 load. Resource intervals are half-open and end at or before day 100,000.}
 \item{deadline, detail}{For ATP, detail returns existing protection shortfalls at every dispatch cutoff, including before the promise date. For project scheduling, optional external milestone day and logical request for the technical backward pass, complete set of longest paths and critical edges. Deadline-relative slack is reported separately.}
 \item{capacity}{Constant daily resource capacity or a named map of resources. Each map value is a constant or a list of disjoint start/finish/capacity windows. With mapped capacities jobs have a loads map and optional predecessors and fixed_start. The half-open interval sweep returns segments and capacity, precedence and fixed-start violations.}
 \item{delay_days, daily_penalty}{Nonnegative baseline delay in days and
 penalty per late day.}
 \item{penalty_cap}{Optional maximum monetary penalty.}
 \item{options}{Mutually exclusive rows with unique id, saved_days and additional_cost.
 Optional qualified flags restrict the ranking to confirmed options. Omitted
 flags indicate prequalified inputs. NONE is reserved for taking no action.}
}
\details{
A dated order or route can carry split_delivery with accepted set to TRUE and installments listing day and requirements. Days increase strictly. All installments are selected together, consume stock on their dates and must sum to the full requirement.

Shared subassemblies accumulate demand from every parent. BOM loss rates must
be less than one. Whole-order allocation enumerates feasible subsets, maximizes
counts at each ascending tier, then margin, then prefers the smallest ID vector.
The critical path uses the smallest ID sequence among longest terminal paths.
ATP protects commitments after the proposed promise date. A stock shortfall
already present in the ledger returns a separate error.
Recovery compares incremental expenditure plus the remaining capped penalty.
Coverage is the stated deterministic profile. Quantities and commercial values
are computed using a six-decimal fixed-point grid with exact integer operations.
Intermediate values exceeding the grid or its exact range return an error.
}
\value{A calculation result with method ID, status, value, units, context,
provenance, diagnostics and limits. Value contains leaf requirements,
selection and resource use, daily balances, critical path, daily loads or
economic options, according to the method. Money and quantities are decimal
strings. A cyclic graph returns ERROR with a diagnostic code, while an
overloaded date returns VIOLATION with its load.}
\examples{
basket <- promise_atp(list(controller=2,sensor=3),list(controller=1),0L,3L,
                      list(),list(),basket=list(controller=1,sensor=2))
basket$value$max_additional_qty
requests <- lapply(c("east","west"),function(k) list(id=k,tier=1L,margin=100,
  mandatory=TRUE,due_day=1L,daily_penalty=10,requirements=list(controller=1,sensor=2)))
arrivals <- list(list(pool="controller",day=2L,qty=1),list(pool="sensor",day=2L,qty=1))
allocation_optimize(list(controller=2,sensor=3),requests,horizon_day=3L,receipts=arrivals,
                    protected=list(controller=1))$value$deliveries

bom_validate_dag(list(c("kit", "motor"), c("motor", "bearing")))$value
promise_atp("5", "1", 0L, 2L, list(),
            list(list(day = 2L, qty = "3")))$value$max_additional_qty
}
