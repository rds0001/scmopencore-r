\name{service_spares}
\alias{service_spares}
\alias{service_dispatch}
\alias{service_return_disposition}
\alias{service_last_time_buy}
\alias{service_trace_recall}
\title{Repairable spares, field service, returns and end-of-life supply}
\description{For independent paths in one event, supply lines. Each line contains nonempty inputs, outputs and optional assets. Their unions must match the event. Only lines with affected inputs propagate exposure. Lines are simultaneous. Omit them for a common mixture.
Replay repairable inventories, assign skilled teams with consumables,
value return dispositions, size last purchases, and trace known downstream lots.}
\usage{
service_spares(failures, initial_spares, repair_capacity, repair_days, cycle = NULL,
    pool_options = NULL, acquisition_cost = NULL, unserved_unit_cost = NULL,
    target_fill = NULL)
service_dispatch(jobs, teams, travel_time, distance)
service_return_disposition(items, options, as_of = NULL)
service_last_time_buy(scenarios = NULL, opening_stock = NULL,
    quantities = NULL, unit_cost = NULL, shortage_cost = NULL,
    holding_cost = NULL, salvage_value = NULL, expiry_day = NULL,
    shelf = NULL, retrofit = NULL, portfolio = NULL)
service_trace_recall(events, affected, as_of, known_at, detail = FALSE)
}
\arguments{
 \item{portfolio}{Alternative to all other last-buy arguments. Supply the
 installed base, dated failures, qualified exchanges, purchases, repair capacity
 and costs as described in the installed guide RETROFIT_FLEET.md. Include a
 combined purchase list to assess joint repair and exchange. Returns a policy
 comparison and the cheapest policy providing full service, if feasible.}
 \item{detail}{Report a shortest documented event path to each affected asset.
 Visible events with explicit lines also enable this output. Equal path lengths
 are resolved by the lexicographic sequence of event IDs in chronological order.}

 \item{pool_options, acquisition_cost, unserved_unit_cost, target_fill}{Optional candidate opening stocks replacing initial_spares, cost per stocked unit, one-time cost per failure not served immediately and optional minimum immediate fill fraction. Ties favor smaller stocks.}
 \item{failures, initial_spares, repair_capacity, repair_days}{Integer failures per
 period, opening stock of serviceable spares, maximum repair starts per period,
 and positive repair duration. Completed swaps produce repairable cores.}
 \item{cycle}{Optional dated single-pool profile. Supply delivery_days to the customer,
 core_transport_days to the workshop, return_transport_days for released repairs,
 cumulative repair_yield, and sla_days from failure to restoration. An optional
 new_receipts vector contains separately sourced serviceable units.}
 \item{retrofit}{Optional installed revisions, legacy_revisions, assets, work events and
 inclusive known_day. Each scenario supplies one asset_demand quantity path per
 serial and generation, including zero needs. A visible completed event with
 evidence_id switches the recorded revision before service demand on its day.
 Each order alternative includes the realized work charge. The result includes
 a separately costed without_retrofit counterfactual.}
 \item{shelf}{Optional perishable stock profile. Supply order_day, last_order_day,
 purchase_lead and shelf_life for the one possible acquisition. Optionally add
 disposal_cost per expired unit and opening_lots with id, qty and expiry_day.
 Scenario return_lots may identify the date and expiry of repaired stock.}
 \item{jobs, teams, travel_time, distance}{Jobs give id, location, earliest,
 latest, duration, sla_finish, skills, spares_required and optional fixed_team.
 Teams give id, depot, shift_start, shift_end, skills and spares.
 Travel time and distance are origin-destination maps. A job with crew_size, roles,
 fixed_technicians, fixed_start or shutdown enables named-person synchronized routing
 for the whole call. Roles have id and skills. Each role requires one distinct
 qualified attendee. A shutdown interval must contain the entire visit. Each
 technician starts with their own integer spares and returns to their own depot
 by shift end. See \code{system.file("guide", "CREW_DISPATCH.md",
 package = "scmopencore")} for the schedule, time, parts and distance outputs.}
 \item{items, options}{Return lots with id, qty, owner_ok and condition_known.
 Each option has id, item, disposition, qualified, capacity, yield, unit_value and unit_cost.}
 \item{scenarios, opening_stock, quantities, unit_cost, shortage_cost, holding_cost,
 salvage_value, expiry_day}{Each weighted scenario gives id, weight and integer
 demand and repair returns per period. Compare the candidate integer purchase
 quantities against opening stock. Charge purchase, lost-demand and end-of-period
 holding cost. Credit terminal salvage only for unexpired purchased units.}
 \item{events, affected, as_of, known_at}{Transformation/installation rows with
 id, day, known_day, inputs, outputs, optional assets and same-day sequence, and
 logical complete. Seed the trace with affected lot IDs. For reused identifiers give a list with id
 and generation on every lot or asset occurrence. Mixing qualified and bare
 identifiers in the visible ledger yields an undetermined result. Limit physical events
 and decision-time evidence with the two day cutoffs. In return disposition, as_of
 activates separate warranty entitlement, safety hold and actual release decisions. A dated release may include scrap_qty. Released stock and scrap together cannot exceed the returned quantity. The remaining units are unreleased.}
}
\value{A calculation result with repair and stock balances, field route and
completion days, return decisions, expected and pathwise last-buy costs, or the
known downstream lots and assets. Incomplete reached records remain visible as
coverage gaps.}
\seealso{\code{system.file("guide", "SERVICE_LIFECYCLE.md", package = "scmopencore")} for
 service timing, dated claims, expiry conventions and worked cases.}
\examples{
service_spares(c(2L,0L,0L), 1L, 1L, 1L)$value
}
