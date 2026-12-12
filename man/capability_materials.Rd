\name{planning_mrp}
\alias{planning_mrp}
\alias{planning_drp}
\alias{planning_capacitated_lot}
\alias{planning_wagner_whitin}
\alias{bom_select_configuration}
\alias{bom_change_impact}
\alias{bom_pegging}
\title{Configuration eligibility, material attribution and time-phased planning}
\description{Allocate available components to dated demands; compare configurations and
revisions; calculate single-material replenishment, production lots and distribution flows.}
\usage{
bom_select_configuration(candidates = NULL, facts = NULL, as_of = NULL,
    qualification_detail = FALSE, engineering = NULL)
bom_change_impact(old_requirements, new_requirements, available, reuse_rules,
                  execution = NULL)
bom_pegging(demands, supplies, fixed_links = NULL)
planning_mrp(demand, scheduled_receipts, initial_stock, lead_time,
             minimum_lot = "0", lot_multiple = "1", safety_stock = "0",
             working_days = NULL, edges = NULL, known_at = NULL, firm_orders = NULL,
             freeze_through_day = NULL, require_bom_coverage = NULL)
planning_wagner_whitin(demand, setup_cost, holding_cost, initial_stock = "0",
                       capacity = NULL, unit_costs = NULL, terminal_policy = NULL)
planning_capacitated_lot(demand, capacity, setup_cost, unit_cost,
                         holding_cost, initial_stock = 0L, terminal_stock = 0L,
                         lot_multiple = 1L, minimum_lot = 1L, unit_load = 1L,
                         setup_load = 0L, available_qty = NULL,
    fixed_production = NULL,
                         scenarios = NULL, information_sets = NULL,
    setup_families = NULL,
                         family_setup_cost = 0, family_setup_load = 0L,
                         component_requirements = NULL, material_receipts = NULL,
    bound_details = FALSE, search = NULL, outsourcing = NULL,
    overtime = NULL, backlog = NULL)
planning_drp(demand, opening, lanes, scheduled_receipts = NULL, stock_lots = NULL,
  sourcing = NULL, fixed_shipments = NULL)
}
\arguments{
 \item{engineering}{Optional parts identified by material and revision, base slots, one-step directed substitution rules with quantity factors and extra parts, application context, joint constraints, evidence and optional available stock. Null candidates enumerate directly permitted slot combinations. See the installed CONFIGURATION_RELEASE.md guide.}
 \item{qualification_detail}{Include candidate status, failed requirements and missing evidence for each bill of materials.}
 \item{candidates, facts, as_of}{Complete configuration rows with id, components, requires,
 valid_from, valid_to and additional_cost. Facts are logical values by ID. The end day is exclusive.}
 \item{old_requirements, new_requirements, available}{Maps of material quantities before and
 after the change, and the quantities on hand.}
 \item{reuse_rules}{Ordered source-target conversions with a positive target-per-source factor
 and explicit logical qualification. Same-material use is applied first.}
 \item{unit_costs}{Optional scalar or period-specific unit purchase prices for uncapacitated lot sizing.}
\item{terminal_policy}{Optional list with kind (exact or minimum) and nonnegative qty for closing inventory after final demand.}
\item{execution}{Optional decision snapshot with as_of, need_day, unit_costs, installed quantities, open purchase_orders and change-only work. Approved recoveries, cancellation and return rights, deposits, cash dates and a supplied noncash write-down are evaluated against the original bill. See installed guide ENGINEERING_CHANGES.md.}
 \item{fixed_links}{Optional binding rows with id, supply_id, demand_id and positive qty. Reserve these quantities jointly before assigning free balances. An incompatible binding or overdraw returns INFEASIBLE. Unknown qualification returns CONDITIONAL.}
 \item{demands, supplies}{Rows with id, day, material, qty and optional revision.
 Supply defaults to qualified unless explicitly flagged. Optional owner and location on demand constrain supply. Demand parent_id names the preceding cause in the returned demand paths. Matching uses day then ID.}
 \item{fixed_shipments}{Optional list of binding departures with unique id, lane_id,
 ship_day and positive whole qty. Each quantity must fit the lane dispatch lot.
 Additional shipments share the same capacity and stock rights. The ledger reports
 freight once and preserves outstanding terminal transit. See RELEASE_AND_DISTRIBUTION.md.}
 \item{demand, scheduled_receipts}{Quantities in ordered periods, or one vector by node for DRP.}
 \item{component_requirements, material_receipts}{Optional acyclic mapping of
 parent items to required integer component quantities per unit and dated
 external receipts by item. Production consumes available opening stock and
 current external receipts. Internally produced components are issuable from
 the subsequent period. Returned consumption is reported by component and period.}
 \item{setup_families, family_setup_cost, family_setup_load}{Optional mapping of item
 IDs to setup families and family-level cost and capacity load. A family incurs
 one charge and one load per period when one or more members run. Item-level
 setups remain additive. Realized plans report each family activation.}
 \item{scenarios, information_sets}{Optional finite scenario rows with id,
 probability weight and overrides for demand, capacity or available quantity. Supply the
 ordered information-node labels for each scenario. Production at a common node
 is identical across those scenarios; once separated the histories cannot merge.
 The model minimises probability-weighted cost with exact terminal requirements on every path.}
 \item{unit_load, setup_load, available_qty, fixed_production}{With demand mapped
 by item the lot model shares a single finite capacity across all items. Per-item
 unit and setup capacity consumption are nonnegative integers (unit load positive).
 Additional production limits express material availability; fixed quantities
 impose commitments in individual buckets, and NULL entries leave a bucket open.}
 \item{initial_stock, terminal_stock, opening}{Initial or exact terminal inventory in base units.
 Use a named opening list for distribution nodes.}
 \item{lead_time, minimum_lot, lot_multiple, safety_stock, working_days}{MRP release offset in
 working buckets, minimum receipt size, positive lot grid, target safety stock and optional
 strictly increasing model days. Past releases are recorded as conditional exceptions.}
 \item{setup_cost, holding_cost, unit_cost, capacity}{Per-period fixed cost for positive orders,
 charge on ending inventory, unit production cost and available integer production capacity.
 A scalar applies across the horizon.}
 \item{known_at, firm_orders, freeze_through_day, require_bom_coverage}{A BOM is effective on its parent's release day and visible at the planning origin (first working day unless known_at is supplied). Firm rows contain id, material for multilevel plans, release_day, receipt_day and qty. Optional bom_revision pins a known issue. Set components_issued to TRUE after actual issue. Exclude these receipts from scheduled_receipts. The inclusive freeze blocks new releases and shortages carry forward. List materials in require_bom_coverage when a positive release requires a documented bill. Missing coverage returns UNDETERMINED.}
 \item{search}{Optional named list with nonnegative \code{node_limit} and/or \code{time_limit_seconds}. They apply once to the complete search, including all scenarios. The root is node one. The solver checks elapsed time at decision nodes. An interrupted run returns \code{FEASIBLE} with a verified incumbent, or \code{NOT_SOLVED} before any feasible plan is known. The \code{search} result contains the stopping condition, explored nodes, economic lower bound, incumbent cost, absolute gap and optimality flag.}
 \item{outsourcing}{Optional whole-unit external order capacity, unit_cost and lead_time by item and order period. Orders arrive after the specified whole periods and must arrive within the horizon.}
 \item{overtime}{Optional extra shared capacity and unit_cost per capacity unit actually used above regular capacity. Item and family setup loads count towards usage.}
 \item{backlog}{Optional end-period customer backorder limit and unit_cost per outstanding unit and period, by item. Final backorders must be zero. The plan reports ordered and received quantities, end backlog, capacity usage and cost components. See the installed LOT_SUPPLY_OPTIONS.md guide.}
 \item{bound_details}{Report the per-period upper limit in units and lot multiples, based on remaining capacity, unit load, input availability and horizon balance.}
 \item{sourcing}{Use \code{"network"} for the joint whole-unit dated sourcing model. Multiple inbound lanes activate it automatically. It maximizes units delivered before minimizing freight, respecting lot-specific rights and dispatch capacities. See SOURCING_AND_TRANSIT.md.}
 \item{stock_lots}{Opening-stock partitions with id, node, qty, logical local_use and permitted transfer_lanes. Residual stock is unrestricted. Shipment on a permitted lane transfers disposal rights to its destination.}
 \item{edges}{Optional active BOM edges. Rows with relation external_return are excluded from material requirements. For multilevel MRP supply all stock, receipt, lead-time and gross-demand inputs by item. Parent releases create child requirements, with overdue releases identified separately.}
 \item{lanes}{Directed rows with id, source, destination, lead_time in periods and daily
 capacity. Multiple suppliers share the same destination demand. The network must be acyclic.}
}
\details{Wagner-Whitin minimizes fixed order and holding costs for divisible demand under
unlimited supply. Supplying capacity returns ERR_CAPACITATED_MODEL_REQUIRED. Capacitated lot sizing uses an exact integer dynamic program, minimizing
total cost including variable production costs; equally good plans prefer lexicographically
smaller production vectors. Distribution planning reserves permissible lane days backwards
and replays finite on-hand inventory forwards, serving local demand before outbound shipments.}
\value{A calculation result. The value records configuration sets or material allocations,
dated quantities and financial totals, according to the method. Stock quantities and
commercial values are six-decimal fixed-point inputs and are returned as decimal strings,
except for the integer production and inventory profiles of capacitated lot sizing.}
\examples{
planning_wagner_whitin(c(2, 1, 2), 5, 1)$value
# One component arrives externally in period 2. Make its companion in period 1.
plan <- planning_capacitated_lot(
    demand=list(core=c(0L,0L),kit=c(0L,2L)), capacity=c(1L,2L),
    setup_cost=0, unit_cost=1, holding_cost=1,
    component_requirements=list(kit=list(core=1L)),
    material_receipts=list(core=c(0L,1L)))
plan$value$production
plan$value$component_consumption
# Two units due before capacity opens. Buy one today and make one tomorrow.
flex <- planning_capacitated_lot(c(2L,0L),c(0L,0L),0,1,0,
  outsourcing=list(capacity=c(1L,0L),unit_cost=3),
  overtime=list(capacity=c(0L,1L),unit_cost=2),
  backlog=list(limit=c(1L,0L),unit_cost=1))
stopifnot(flex$value$total_cost == "7")
}
