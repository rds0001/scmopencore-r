\name{inventory_policy}
\alias{inventory_policy}
\alias{inventory_service_metrics}
\alias{inventory_discount_lot}
\alias{resilience_time_survival}
\alias{resilience_disruption_impact}
\alias{resilience_recovery_plan}
\alias{resilience_criticality}
\title{Replay inventory policies, compare discounted lots and measure disruption effects}
\description{For a kit portfolio set impact_detail in the world to true. Compare baseline_schedule with disrupted_schedule. The first deficit against cumulative baseline assembly starts appears in first_shortage, with day, material shortages and projects starting that day. A null result means no deficit at scheduled starts. Unscheduled work is outside this comparison.
Apply deterministic inventory policies to explicit demand and receipts.
Assess disruption impact, realized service and portfolio recovery on the same baseline.}
\usage{
inventory_policy(demand, opening_lots, receipts, policy, parameters, lead_times,
                 shortage_mode = "backorder", issuing = "fefo", review_days = NULL,
                 shelf_life = NULL)
inventory_service_metrics(trace, cycle_ends, cycle_detail = FALSE)
inventory_discount_lot(annual_demand, order_cost, holding_rate, price_tiers, model,
                       moq, multiple, max_qty, capital_detail = FALSE)
resilience_time_survival(demand, receipts, opening, threshold = "1",
    sustain_periods = 1L, shortage_mode = "lost_sales", restoration = NULL)
resilience_disruption_impact(world, disruption)
resilience_recovery_plan(world)
resilience_criticality(supply, orders, failures, criticality_policy = NULL)
}
\arguments{
 \item{criticality_policy}{Optional metric (fulfilled_orders, margin or milestones with milestone_weights by order) and inclusive fractional threshold. Loss is relative to the baseline. A nonpositive denominator leaves the classification undefined.}
 \item{demand, opening_lots, receipts}{Demand per day; lots with id, qty, disposal_right and
 expiry_day (NULL or first unusable day); receipt lots add day. For time_survival,
 receipts are instead a vector of quantities per day.}
 \item{policy, parameters, lead_times, shortage_mode, issuing, review_days, shelf_life}{
 Select sQ (reorder_point, order_qty), sS (reorder_point, order_up_to) or RS
 (review_period, order_up_to). Use positive lead times, backorder or lost_sales,
 fifo or fefo, optional review dates, and optional shelf life of replenishments.
 Optional parameters$cost_rates supplies nonnegative order, purchase, holding,
 backorder, lost_sale and expiry charges. The bases are orders placed, units
 ordered, closing unit-days in stock or backlog, lost units and expired units.
 Unspecified rates are zero. All charges use the same currency.
 For survival analysis, backorder carries arrears forward and serves them first.
 A day meets service when all earlier arrears clear and current demand meets the threshold.}
 \item{cycle_detail}{Return observed days in the trailing open cycle and the number of shortage-free completed cycles, their total shortage and empirical mean shortage per completed cycle.}
 \item{trace, cycle_ends}{Inventory trace rows with day, demand, immediate, and the
 inclusive closing dates of complete review cycles.}
 \item{annual_demand, order_cost, holding_rate, price_tiers, model, moq, multiple,
 max_qty}{Annual demand, fixed ordering cost, annual carrying charge relative to
 acquisition price, tiers with min_qty and unit_price starting at 1, all_units or
 incremental, minimum order, lot multiple and upper search bound.}
 \item{capital_detail}{Include the winning tier, cost-minimizing candidate in each feasible tier, average cycle stock and average
 inventory value at acquisition cost before applying the annual holding rate.}
 \item{restoration}{Optional scenario_id, disruption_day and restored_day (NULL if unknown). The supplied receipt and demand paths must represent the counterfactual service path without the restoration. Returns observed survival time or its censored lower bound and the strict comparison within that scenario.}
 \item{opening, threshold, sustain_periods}{Initial stock, required fraction of daily
 demand served, and minimum consecutive periods to confirm sustained recovery.
 The remaining observation horizon must also meet the threshold.}
 \item{world, disruption}{Customer solution portfolio and dated change to a baseline receipt.
 Alternatively, use a world with \code{profile="lane_network"}, shared resource calendars,
 outbound lanes and dated orders. Specify the disrupted resource, start day and
 successive available fractions. For recovery, put the disruption and the
 qualified capacity and split options into the world. See
 \code{system.file("guide", "LANE_RECOVERY.md", package="scmopencore")}.}
 \item{supply, orders, failures}{Complete-order allocation inputs and failure rows
 with id and capacity_losses by material.}
}
\details{For discounted lots the annual cost within each price tier equals a constant plus an inverse-quantity term and a linear holding term. The calculation checks legal neighbouring lots around the stationary point, and the binding bracket endpoints. Full rational costs determine the selected quantity.}
\value{A calculation result. The inventory trace distinguishes immediate service, backlog,
lost sales, expiry, stock on hand, stock on order and inventory position. Aggregate
service metrics treat incomplete final cycles explicitly. Resilience comparisons return
dated installation outcomes, costs and the projects gained or lost under each perturbation.}
\examples{
w <- list(profile="lane_network", resources=list(Port=c(2,2)),
          lanes=list(list(id="L", resources="Port", capacity=c(2,2), lead_time=0L)),
          orders=list(list(id="A", qty=2L, release_day=0L, due_day=0L, lanes="L",
                           partial_acceptance=FALSE, late_unit_day_cost="3",
                           unmet_unit_cost="10")))
event <- list(resource="Port", start_day=0L, available_fraction=c("0.5","1"))
resilience_disruption_impact(w, event)$value$penalty_increase # "6"
resilience_time_survival(c(1,1,1), c(0,0,1), 1)$value
resilience_time_survival(c(4,0,1), c(1,2,2), 0, shortage_mode="backorder")$value
}
