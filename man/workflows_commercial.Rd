\name{compare_customer_solutions}
\alias{compare_customer_solutions}
\alias{reconcile_project_invoice}
\alias{plan_replenishment}
\alias{compare_supply_networks}
\alias{select_trade_route}
\alias{value_information}
\alias{plan_recall}
\title{Integrated commercial, planning and traceability workflows}
\description{Evaluate a dated planning case using the listed native supply-chain calculations. Supply one named list, including the argument records of the component calculations.}
\usage{
compare_customer_solutions(inputs)
reconcile_project_invoice(inputs)
plan_replenishment(inputs)
compare_supply_networks(inputs)
select_trade_route(inputs)
value_information(inputs)
plan_recall(inputs)
}
\arguments{\item{inputs}{A named list. The fields for each workflow are given below. Day zero is the first planning bucket. Supply decimal quantities or monetary values as numbers or character strings. Identifiers are case-sensitive.}}
\details{
\describe{
\item{\code{compare_customer_solutions} (W12)}{For functionally comparable qualified alternatives, combine capable-to-promise completion, discounted lifecycle costs and product emissions. Return the nondominated alternatives on these three objectives. Emissions are per functional unit. Supply common \code{initial_cash} and dated signed \code{payments} for each option to compute peak funding. An optional \code{funding_limit} applies to that peak. Separate benchmarks use each quote's \code{purchase_price} and \code{standalone_ready_day}. Input fields include \code{alternatives}, \code{functional_unit}, \code{horizon_years}, \code{discount_rate}, \code{currency}.}
\item{\code{reconcile_project_invoice} (W13)}{Derive the landed contract price under the stated index rules and match the invoice to the order and receipt evidence. An approved invoice creates a planned outflow subject to its optional invoice_milestone. A commercial_review compares the indexed price with an eligible proposed settlement. Supply should_cost, negotiation, project_events and proposal_day. The proposal_milestone can condition its projected payment. See the installed INVOICE_NEGOTIATION.md guide. With \code{procure_to_pay} and optional \code{procurement_evidence}, reconcile a dated order book through evidenced bank settlement as described in PROCURE_TO_PAY.md. Input fields include \code{indexation}, \code{match}, \code{initial_cash}, \code{currency}, \code{invoice_day}, \code{other_payments}.}
\item{\code{plan_replenishment} (W14)}{Evaluate historical forecast errors at the stated origins and horizons, forecast forward, consume forecast against firm orders, and calculate time-phased planned receipts and releases. Input fields include \code{series}, \code{origins}, \code{horizons}, \code{forecast_horizon}, \code{method}, \code{window}, \code{seasonal_period}, \code{firm_orders}, \code{planning_periods}, \code{initial_stock}, \code{scheduled_receipts}, \code{lead_time}, \code{minimum_lot}, \code{lot_multiple}.
With \code{profile="holdout"}, supply \code{training_series}, \code{realized_demand},
\code{policy_frozen_at}, \code{method}, \code{window}, \code{seasonal_period}, and
\code{inventory_policy}. Optional \code{observation_vintages} fixes what was known at
each historical decision. Compare cumulative forecast and fixed order-up-to targets
on the same realized demand, beginning inventory, supply promises and constraints.
Return per-origin predictions, benchmark scores, daily stock/order ledgers, fill
rates and costs. See \code{system.file("guide","REPLENISHMENT_HOLDOUT.md",package="scmopencore")}.}
\item{\code{compare_supply_networks} (W15)}{Site dependency_groups and scenario_outages disable linked lanes while preserving opening costs. Optional max_fixed_cost and max_cvar cap opening charges and tail cost. With \code{dispatch}, supply \code{compare_rules=TRUE} for cheapest-lane and nearest-warehouse comparisons under identical shared trip limits, departure dates and charges. The distance rule requires \code{distance_km}. Choose common facility openings across the demand states for each network. Price feasible state-specific shipping plans and compare expected total cost and conditional value at risk. Input fields include \code{networks}, \code{probabilities}, \code{alpha}. Alternatively supply only \code{dispatch}, an observed W05-style snapshot of materials, finite warehouse stocks, shipments and lanes. Optimize on-time complete shipments, then other complete shipments and finally fixed trip costs. One trip per lane and release date shares both weight and volume capacity. The result includes assignments, arrival days, trip loads, unassigned shipments and ending stocks.}
\item{\code{select_trade_route} (W16)}{Evaluate route-specific trade rules and evidence. Optional origin_check, diligence_check, product_check, customs_check and cbam_check supply arguments for the matching trade functions. Duty or settlement economic cost and certificate costs are additional buyer expenses. Supply customs_fx_to_currency if the declared customs currency differs from the comparison currency. For non-EUR prices provide eur_to_currency for CBAM conversion. Calculate landed costs for passing routes and select the lowest cost, using the route identifier to resolve ties. Input fields include \code{routes}, \code{currency}.}
\item{\code{value_information} (W17)}{Compare expected values before and after the offered information. Supply both signal_day and commitment_day to evaluate dated information. Perfect information is the timely upper bound. Deduct its acquisition and delay costs, and report the funding required for a positive-value purchase. Input fields include \code{plans}, \code{probabilities}, \code{likelihoods}, \code{information_cost}, \code{delay_cost}, \code{initial_cash}, \code{currency}.}
\item{\code{plan_recall} (W18)}{Trace forward from the affected lots using the event and knowledge cutoffs. Route known affected assets to qualified service and evaluate the disposition choices for traced lots. Outstanding evidence gaps produce an undetermined status. The optional \code{restoration} profile compares the traced, blanket and direct-serial policies and reports dated custody, serviceable stock, expenses, cash, emissions and separately observed execution. For complete kit withdrawals, payment transaction IDs and partial settlement, see the installed RECALL_SETTLEMENT.md guide and \code{system.file("extdata", "recall_cycle.json", package="scmopencore")}. Input fields include \code{events}, \code{affected}, \code{as_of}, \code{known_at}, \code{items}, \code{options}, \code{asset_lots}, \code{asset_jobs}, \code{teams}, \code{travel_time}, \code{distance}.}
}}
\value{A named list with \code{workflow_id}, \code{status} and workflow-specific decisions and supporting quantities. Infeasible or missing-evidence cases carry their status through to the decision.}
