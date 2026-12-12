\name{network_facility_location}
\alias{network_facility_location}
\alias{network_transport_plan}
\alias{network_vehicle_routes}
\alias{network_load_consolidation}
\alias{multiechelon_echelon_stock}
\alias{multiechelon_risk_pooling}
\alias{multiechelon_guaranteed_service}
\alias{multiechelon_rebalance}
\title{Distribution networks, inventory pooling and service positioning}
\description{Choose sites and shipments, route complete pickups and deliveries, calculate
entitled echelon inventory, or place safety stock across a supply tree.}
\usage{
network_facility_location(sites, demand, lanes, transition = NULL, horizon_periods = NULL)
network_transport_plan(nodes, supply, demand, departures, horizon_day,
    holding_cost = "0", in_transit = list(), handling_days = NULL,
    shared_capacity = NULL, as_of_day = NULL)
network_vehicle_routes(stops, vehicles, travel_time, distance, pairs = list(),
                       method = "exact", cargo_conflicts = NULL)
network_load_consolidation(shipments, weight_capacity = NULL,
                           volume_capacity = NULL, fixed_cost = NULL,
                           wait_cost_per_day = "0", pallet_positions = NULL,
                           stack_limits = NULL, container_types = NULL)
multiechelon_echelon_stock(root, edges, inventory, transit, external_backorders,
                          detail = FALSE)
multiechelon_risk_pooling(means = NULL, covariance = NULL, weights = NULL,
                         service_factor = NULL, joint_scenarios = NULL,
    service_probability = NULL,
                         holding_cost = 0, pooled_access_cost = 0,
    separate_access_cost = 0, customer_delivery = NULL)
multiechelon_guaranteed_service(stages, demand_basis = "stage", detail = FALSE)
multiechelon_rebalance(opening, demand, protected, lanes, shortage_cost,
    dated = NULL)
}
\arguments{
 \item{horizon_periods}{Operating periods for the static site portfolio. Optional per-site closure_cost is paid and terminal_value recovered at the horizon, on the same present-value basis. A minimum_operating_periods exceeding this horizon excludes that site. Dated portfolios use the transition horizon. The economic profile reports the enumeration lower bound and absolute gap.}
 \item{as_of_day}{Planning origin for new departures. The inclusive booking_cutoff_day on a departure requires an explicit origin. Optional departure minimum_qty and fixed_cost apply only to positive shipments. A false eligible flag closes a departure.}
 \item{container_types}{Alternative indivisible container rows with id, weight_capacity, volume_capacity, fixed_cost and optional per_weight_cost, per_volume_cost and available_count. These replace the generic capacity and fixed tariff. Waiting and compatibility rules apply over the same shipment set.}

 \item{sites, lanes}{Up to 16 facility rows with id, capacity, fixed_cost and optional
 mandatory_open. Facility lanes give id, site, customer, capacity and unit_cost. Optional
 logical eligible defaults to TRUE. A FALSE lane carries zero flow.
 Optional site capacity_modules have id, capacity and lump-sum cost.
 flexible_capacity and flexible_unit_cost add capacity billed per unit used.
 The combined number of optional sites and individually selectable modules is limited to 16.
 Rebalancing lanes give from, to, capacity, unit_cost and explicit timely and eligible flags.}
 \item{demand, supply, nodes, departures, horizon_day, holding_cost}{Facility and rebalancing
 demand is an integer quantity per customer or node. Time-expanded transport uses node IDs,
 supply and demand rows (id, node, day, qty), departures (id, from, to, departure_day,
 arrival_day, capacity, unit_cost), an inclusive horizon and unit holding cost per day.
 Total supply must equal total requirements including any declared terminal stock.}
 \item{transition}{Dated physical assets, their calendars and site placements. Shared assets have one daily capacity across all active locations.}
 \item{shared_capacity}{Carrier capacity pools with id, capacity and departure IDs. Each dispatched unit draws from every listed pool that covers its departure.}
 \item{in_transit, handling_days}{Fixed incoming movements with id, destination, arrival_day and qty.
 Supply or incoming rows may have clearance_day; NULL marks missing evidence. Named node
 calendars list open handling days. A fixed incoming movement is first available at its
 destination on an open day at or after arrival and clearance. Departure arcs require
 open loading and unloading days. Cost includes stock held from arrival to release
 and excludes sunk freight on fixed movements.}
 \item{cargo_conflicts}{Optional pairs of pickup stop IDs whose loads cannot share a vehicle simultaneously. Providing this list, including an empty list, requires each pickup to add a positive quantity and its paired delivery to remove that quantity.}
 \item{method}{Use exact enumeration for up to nine stops or insertion to construct feasible routes. Insertion checks every pickup, delivery and route resource. A failed construction reports NOT_SOLVED; a feasible route carries no optimality claim.}
 \item{stops, vehicles, travel_time, distance, pairs}{Indivisible stops with id,
 location, earliest, latest, duration and signed load_change. Vehicles may declare breaks as half-open start/finish intervals within their shift. Driving, service and depot return must fit the remaining time. Vehicles specify depot,
 capacity, initial_load and shift_start/shift_end. Travel times and distances are origin
 to destination maps. Each pair requires pickup before delivery on the same vehicle.}
 \item{pallet_positions, stack_limits}{Optional number of standard pallet positions and named maximum layers per stack class. Each shipment represents one pallet. Unclassified pallets occupy individual positions. Members of different classes cannot be stacked together.}
 \item{shipments, weight_capacity, volume_capacity, fixed_cost, wait_cost_per_day}{Up to 16
 shipment rows with id, weight, volume, ready_day, latest_day and optional incompatible IDs.
 Each load has two aggregate capacities, a fixed cost and a charge per shipment-day of waiting.}
 \item{root, edges, inventory, transit, external_backorders}{Supply root and parent-child
 pairs. Inventory rows (id, node, qty, disposal_right) and transit rows (id, from, to,
 qty, disposal_right) identify unique physical quantities. External backorders by node.}
 \item{joint_scenarios, service_probability, pooled_access_cost, separate_access_cost}{
 For a discrete comparison supply scenarios with id, weight and a demand vector,
 plus a protection quantile. The full stock targets incur the supplied holding cost.
 Optional pooled_demand on every scenario states a changed pooled exposure.
 Charge access costs over the same period.}
 \item{customer_delivery}{Optional list with equally sized promised_days, separate_days and pooled_days vectors in customer order. A layout qualifies only when every customer receives delivery by its promise. If neither layout qualifies, the result is INFEASIBLE.}
 \item{means, covariance, weights, service_factor}{Mean demand vector, symmetric
 positive-semidefinite covariance on the same lead-time basis, nonnegative aggregation
 weights, and shared nonnegative safety factor.}
 \item{stages}{Supply-tree rows with id, parent (NULL for root), root inbound_service,
 processing_time, available integer service_times, mean_demand, holding_cost and
 demand_bound indexed from exposure 0. The dynamic program chooses service time per stage.}
 \item{detail}{For echelon stock, return the included inventory, transit and external backorder IDs. Supply backorder rows with id, node and qty for order-level reconciliation, or named totals for node-level reconciliation. For guaranteed service, report the demand bound, mean exposure demand, marginal holding cost, local cushion and limiting parents at each stage. A stage may declare capacity_per_period to screen sustainable throughput. A mean shortfall is infeasible. A passing mean alone leaves finite-capacity promises undetermined. Only obligatory acyclic dependencies are supported.}
 \item{demand_basis}{Use stage for local aggregate demand bounds, or external for BOM-weighted propagation of local external demand. Stage rows may specify parents with stage, lag and units, and an external_service_max. All required parents must arrive before assembly.}
 \item{dated}{Optional list with node maps receipts, holding_cost, terminal_minimum and terminal_value. Demand vectors define the period horizon. Lane lead_time, capacity, eligible, dispatch_lot, received_lot and fixed_cost support dated transshipment and explicit transfer losses. Set balance_detail for physical on-hand and transit reconciliation, or comparison_policy to \code{"freight_and_shortage"} to compare a locally priced dispatch plan under full net costs. Alternatively comparison_dispatches fixes a feasible allocation of sent units by lane and ship_day. See the installed MULTIECHELON_NETWORKS.md and SOURCING_AND_TRANSIT.md guides.}
 \item{opening, protected, shortage_cost}{Integer opening stocks and protected quantities
 per node, and penalty per unit of outstanding demand.}
}
\value{A calculation result with the selected flow, route sequence, loading groups,
echelon balances, service times or transfer quantities. Cost components use the supplied
currency. Load consolidation checks aggregate mass, volume, incompatible groups and
time windows; geometry is reported separately as unchecked.}
\seealso{Open \code{system.file("guide", "PHYSICAL_FREIGHT.md", package = "scmopencore")} for a worked transport example.}
\examples{
multiechelon_risk_pooling(c(3,5), diag(c(9,16)), c(1,1), 2)$value
component <- function(id, t) list(id=id, parents=list(), inbound_service=0,
    processing_time=t, service_times=t, demand_bound=c(0,0,0),
    mean_demand=0, holding_cost=1)
assembly <- list(id="assembly",
    parents=list(list(stage="left", units=2), list(stage="right", units=1)),
    processing_time=0, service_times=0, demand_bound=c(0,3,5),
    mean_demand=1, holding_cost=2)
multiechelon_guaranteed_service(
    list(component("left", 1), component("right", 2), assembly),
    demand_basis="external")$value$stages$assembly
lane <- list(id="ab", from="A", to="B", lead_time=1, capacity=2,
             eligible=TRUE, unit_cost=1)
multiechelon_rebalance(list(A=2,B=0), list(A=c(0,0),B=c(0,1)),
    list(A=0,B=0), list(lane), 5, dated=list(terminal_minimum=list(B=1)))$value
}
