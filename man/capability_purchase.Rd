\name{sourcing_qualify_lanes}
\alias{sourcing_qualify_lanes}
\alias{sourcing_allocate}
\alias{sourcing_make_or_buy}
\alias{procurement_should_cost}
\alias{procurement_negotiate}
\title{Qualify supply, compare make-or-buy portfolios and assess quotations}
\description{Apply dated sourcing gates, value integer purchasing lots under shared
supplier-yield scenarios, calculate a should-cost price and evaluate one negotiation round.}
\usage{
sourcing_qualify_lanes(lanes, material, revision, required_day, known_at,
                       end_user = NULL, upstream_capacity = NULL, detail = FALSE)
sourcing_allocate(demand = NULL, lanes = NULL, scenarios = NULL,
                  shortage_cost = NULL, portfolio = NULL)
sourcing_make_or_buy(demand = NULL, make_capacity = NULL, buy_capacity = NULL,
                     make_fixed = NULL, make_unit = NULL, buy_fixed = NULL,
                     buy_unit = NULL, opportunity_per_unit = "0",
                     buy_qualified = TRUE, model = NULL)
procurement_should_cost(materials, processes, lot_size, setup_cost, overhead_rate,
                        profit_rate, profit_basis = "markup",
    quoted_unit_price = NULL, scenarios = NULL)
procurement_negotiate(round_number, offer, eligible_terms, target, walk_away,
                      approval_limit, concession_curve, deadline, known_at,
                      event_id = NULL, processed_events = list(), authorization = NULL)
}
\arguments{
\item{detail}{Report each visible lane qualification interval and its intersection with arrival availability. End days are exclusive.}
 \item{lanes, material, revision, required_day, known_at}{Qualification rows with id,
 material, revision, known_day, valid_from, valid_to (exclusive), arrival_day,
 capacity, committed and three gates: qualified, trade_clear and disposal_right.
 Use known_at as the decision-time information cutoff. For purchasing, each lane
 instead specifies id, capacity, minimum_order, multiple, fixed_cost, unit_cost and qualified. Optional contract_minimum states the outstanding binding purchase in units, including at zero demand. Round up to the lot multiple.}
 \item{end_user, upstream_capacity}{Optional intended end user and named upstream pools. A lane can specify licensed_end_users or an explicit licence_required of FALSE. Each pool supplies known_day and remaining available units. Lanes name their upstream pool. The joint_available ledger caps simultaneous draws across eligible lanes.}
 \item{event_id, processed_events}{Optional offer-event ID and previously processed records from the same negotiation. Each row has id, offer, eligible_terms and known_day. Only events visible at the cutoff are considered.}
 \item{portfolio}{Optional dated purchase model supplied on its own. Provide requirements and opening stock by item, qualified lanes, receipt delays, order lot sizes, dated price tiers, supplier capacities and optional joint disruption scenarios. The Sourcing and Transit guide explains the common purchasing plan, shortages, terminal in-transit supply, risk limits and contract quotas. The installed sourcing_calendar.json example has a three-period optimum of EUR 7.}
 \item{demand, scenarios, shortage_cost}{Integer demand, a set of weighted joint
 scenarios (id, weight, delivered_fraction by lane) and penalty per unserved unit. For should-cost, scenarios provide named alternative cost assumptions and process time factors relative to the same functional unit. The corridor includes the baseline.}
 \item{make_capacity, buy_capacity, make_fixed, make_unit, buy_fixed, buy_unit,
 opportunity_per_unit, buy_qualified}{Integer capacities and incremental fixed, variable
 and opportunity costs, with eligibility of the external source.}
 \item{model}{Optional multi-period make-or-buy list, supplied on its own. Supply
 currency, discount_rate, demand by due period, requirements (functional_unit,
 service_class, max_lead_periods), make, offers and investments. An internal source
 distinguishes free from opportunity-cost capacity. Supplier terms include minimum
 duration and recurring charges. Investments declare permissible starts, commissioning
 lag, added capacity, capital expense and residual value. Optional receipts, initial_cash,
 sunk_costs and sensitivities support cash reconciliation and volume comparisons.
 See the installed guide at \code{system.file("guide", "MAKE_OR_BUY.md",
 package = "scmopencore")} for field definitions and a complete example.}
 \item{materials, processes, lot_size, setup_cost, overhead_rate, profit_rate, profit_basis}{
 Per-unit material rows (id, good_qty, yield, unit_cost) and process rows (id, time, rate),
 optional scrap_mode (loss or additive), scrap fraction and scrap_basis, batch quantity and setup cost, overhead on direct cost, and either markup on cost or
 margin on final price.}
 \item{authorization}{Optional exposure terms including quantity, committed_amount, other_charges, aggregate_limit and named terms flags. See the installed PURCHASE_CONTRACTS.md guide.}
 \item{quoted_unit_price}{Optional quote in the model currency per finished unit. The signed deviation is quote less modeled selling price. A below-model quote prompts review.}
 \item{round_number, offer, eligible_terms, target, walk_away, approval_limit,
 concession_curve, deadline}{Zero-based round, offered amount, logical eligibility,
 buyer price target, walk-away amount, authorization ceiling, non-decreasing fractions
 of the gap conceded by round, and final negotiation day.}
}
\details{Process energy records give kwh_per_hour, price_per_kwh and included_in_rate. Separately billed energy enters direct processing cost before overhead and profit.
The sourcing allocation method enumerates portfolios with up to 100,000 combinations. Larger portfolios use a mixed-integer model with purchase multiples, lane activation and scenario-specific shortage. Equal total cost selects the lexicographically smallest order vector on sorted lane identifiers.
The multi-period model maximises discounted incremental economic value for pure
internal, pure external and mixed strategies. Deliveries meet the same due quantities
and service criteria. The model separately replays dated monetary movements,
working capital, post-horizon minimum contract commitments and displaced contribution.}
\value{A calculation result containing lane-by-lane eligibility, portfolio purchases
and scenario shortages, or make/buy quantities and costs. Multi-period plans return
verified economic and cash net present values, a financing-date cash ledger, funding
needs, investment and contract decisions, and the status of each strategy. Should-cost returns the direct,
overhead and profit bridge to price. Negotiation returns a decision and proposal for the
given round. No business record is changed.}
\examples{
sourcing_make_or_buy(5L, 2L, 4L, 1, 1, 2, 2)$value
}
