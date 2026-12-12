\name{data_asof}
\alias{data_asof}
\alias{data_unit_convert}
\alias{demand_consume_forecast}
\alias{trade_evaluate_rules}
\alias{network_min_cost_flow}
\title{Snapshots, demand, unit conversion, rules and network flow}
\description{Apply the specified supply-chain calculation to local data.}
\usage{
data_asof(records, as_of, known_at, key_fields = NULL)
data_unit_convert(qty, from_uom, to_uom, density_kg_per_l = NULL, decimal_places =
    NULL, conversion_context = NULL, detail = FALSE)
demand_consume_forecast(forecasts, orders, period_order = NULL, backward = 0,
    forward
    = 0, direction = "backward_first", population_fields = NULL, trace = FALSE)
trade_evaluate_rules(profile, sanction_hit = NULL, classification_known = NULL,
    license_required = NULL, license_valid = NULL, transaction = NULL, as_of = NULL,
    known_at = NULL)
network_min_cost_flow(supply, demand, arcs, detail = FALSE)
}
\arguments{
\item{records}{Version records with id, value and valid/known bounds. Publication revisions may use available_at in place of the knowledge bounds for a fixed key and effective interval.}
\item{key_fields}{Optional ordered names of nonempty text business-key columns. Batch results list each selected record, conflict or gap and identify excluded versions with their interval reasons. Start dates are inclusive and end dates exclusive.}
\item{detail}{Include the applied target units per source unit, its exact numerator and denominator, and the signed rounding residual. For feasible network flows, report node balances, potentials and residual arc capacities and reduced costs.}
\item{as_of}{Effective date (YYYY-MM-DD).}
\item{known_at}{Knowledge cutoff (YYYY-MM-DD).}
\item{qty}{Quantity in the input unit.}
\item{from_uom}{Source unit (G, KG, T, ML, L or M3).}
\item{to_uom}{Target unit.}
\item{density_kg_per_l}{Positive density for mass/volume conversions.}
\item{decimal_places}{Requested decimal places, 0 to 12, for explicit half-up rounding and signed residual.}
\item{conversion_context}{Material, optional lot, as_of, known_at and versioned records of mass per piece or density.}
\item{forecasts}{Named nonnegative quantities by forecast period, or a list of forecast rows with period, qty and all specified population fields.}
\item{orders}{Firm orders with unique id, period and qty.}
\item{period_order}{Chronological period labels for windowed consumption.}
\item{backward}{Number of eligible earlier buckets.}
\item{forward}{Number of eligible later buckets.}
\item{population_fields}{Optional nonempty vector of dimension names shared by forecasts and orders, such as item and location. Only rows with the same dimension values consume one another.}
\item{trace}{Return individual order-to-period consumption links in the single-population default profile. Grouped results always include links.}
\item{direction}{Order in which eligible forecast periods are consumed.}
\item{profile}{Synthetic rule profile identifier.}
\item{sanction_hit}{Logical hit flag or NULL for unknown.}
\item{classification_known}{Whether classification is known.}
\item{license_required}{Whether a licence is required, or NULL.}
\item{license_valid}{Whether the licence is valid, or NULL.}
\item{transaction}{Qualified transaction facts supplied for an identified evidence profile.}
\item{supply}{Named nonnegative integer external supplies.}
\item{demand}{Discrete demand records with qty and prob, or named node requirements for a flow.}
\item{arcs}{Directed arc records with id, from, to, integer capacity and unit cost.}
}
\details{
\code{data_asof} Select the single version effective and known on the supplied ISO calendar dates.

\code{data_unit_convert} Convert mass or volume with an optional positive cross-dimensional density.

    A conversion_context selects the exact material and lot at as_of and known_at.
    Its records use the data.asof intervals and carry a value with kg_per_piece
    and/or density_kg_per_l. EA denotes pieces. A null lot selects material-level
    records only. The output identifies the version used.

    Internal ratios are exact. Recurring outputs use 40 significant digits.
    Optional decimal_places (0–12) rounds half away from zero and records
    the signed remainder in the target unit, equal to exact minus rounded.
    

\code{demand_consume_forecast} Combine firm orders and remaining forecast separately for each specified population.

    By default a firm order consumes its own bucket. For cross-period windows
    supply the complete ordered list of periods. Match same period, then nearest
    eligible prior/future buckets in the chosen direction. Earlier due orders
    precede later orders; ID resolves equal dates. Optional cancelled = TRUE
    excludes a cancelled order. Repeated IDs are rejected.
    

\code{trade_evaluate_rules} Screen qualified facts using the simple synthetic profile or a dated rule table.

    A screening_table groups rules by issue. Each rule has id, issue, numeric
    priority, effect (PASS or BLOCK), and an all list of predicates. Predicates
    specify fact, type (text, boolean, date or number), op and value. Use eq
    or in for all types, and lt, le, gt or ge for dates and quantities. A
    smaller priority number takes precedence within its issue. Equal-priority
    conflicts require review. A material unknown prevents a definitive decision.
    An established block on a separate issue prevents clearance.
    

\code{network_min_cost_flow} Minimise cost, then the flow vector in increasing arc-ID order. Nodes may transship.

    Each arc can specify an integer lower bound (lower, default zero). A compulsory
    shipment consumes capacity and incurs its ordinary cost, including on cycles.
    
}
\value{A calculation list with status, value, units, context, provenance, diagnostics and limits.}

\examples{
forecast <- list(list(item = "drive", location = "north", period = "Q1", qty = 10))
order <- list(list(id = "O1", item = "drive", location = "south", period = "Q1", qty = 3))
balance <- demand_consume_forecast(forecast, order, population_fields = c("item", "location"))
stopifnot(balance$value$total_requirement == "13")
order[[1]]$location <- "north"
balance <- demand_consume_forecast(forecast, order, population_fields = c("item", "location"))
stopifnot(balance$value$total_requirement == "10",
          balance$value$populations[[1]]$consumption[[1]]$qty == "3")
}
