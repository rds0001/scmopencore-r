\name{inventory_eoq}
\alias{inventory_eoq}
\alias{inventory_feasible_lot}
\alias{inventory_newsvendor}
\alias{inventory_safety_stock}
\title{Lot sizing and stock protection}
\description{Apply the specified supply-chain calculation to local data.}
\usage{
inventory_eoq(annual_demand, order_cost, annual_holding_cost,
    production_rate = NULL, detail = FALSE)
inventory_feasible_lot(annual_demand, order_cost, annual_holding_cost, moq,
    multiple,
    max_qty, production_rate = NULL, detail = FALSE)
inventory_newsvendor(demand, underage_cost, overage_cost,
    feasible_quantities = NULL,
    detail = FALSE)
inventory_safety_stock(mean_daily_demand = NULL, sd_daily_demand = NULL,
    mean_lead_days = NULL, sd_lead_days = NULL, z = NULL, iid_demand = NULL,
    independent_lead = NULL, review_days = 0, protection_distribution = NULL,
    service_probability = NULL, protection_paths = NULL, fill_rate_target = NULL,
    stock_levels = NULL, time_profile = "integer_periods", calendar_hours = NULL,
    detail = FALSE)
}
\arguments{
\item{annual_demand}{Annual demand in item units.}
\item{order_cost}{Fixed cost per replenishment.}
\item{annual_holding_cost}{Annual holding cost per unit.}
\item{production_rate}{Optional production units per year, greater than demand.}
\item{moq}{Minimum order quantity.}
\item{multiple}{Positive lot increment.}
\item{max_qty}{Maximum order quantity.}
\item{demand}{Discrete demand records with qty and prob, or named node requirements for a flow. For the newsvendor, a named list can specify family="uniform" with low and high, family="piecewise_uniform" with disjoint intervals of low, high and probability mass prob, or family="exponential" with positive mean.}
\item{underage_cost}{Marginal cost per unit short.}
\item{overage_cost}{Marginal cost per surplus unit.}
\item{feasible_quantities}{Optional feasible order quantities. Equal expected costs select the smallest quantity.}
\item{detail}{For the explicit z safety-stock profile, include mean protection demand. For newsvendor, include expected unserved demand and expected excess
stock in physical units. For EOQ and EPQ, include peak and average cycle stock,
cycle length in years, and the annual ordering and holding charges. For feasible lots,
return boundary and adjacent grid candidates with their annual costs and binding rule.}
\item{mean_daily_demand}{Expected units per day.}
\item{sd_daily_demand}{Daily demand standard deviation.}
\item{mean_lead_days}{Expected lead time in days.}
\item{sd_lead_days}{Lead-time standard deviation in days.}
\item{z}{Explicit normal safety multiplier.}
\item{iid_demand}{Whether daily demand is independent and identically distributed.}
\item{independent_lead}{Whether lead time is independent of demand.}
\item{review_days}{Additional protection days.}
\item{protection_distribution}{Optional finite distribution of protection-period demand, with qty and prob in each row.}
\item{service_probability}{Target quantile probability for protection-period demand.
In the independent moment profile, use an open-interval probability instead of
\code{z} to select the normal approximation. The resulting quantile, buffer
and reorder point are reported to 14 significant digits.}
\item{protection_paths}{Joint scenarios with unique id, prob, integer lead_days and daily_demand starting on the first day of protection.}
\item{fill_rate_target}{Target fraction of expected protection-period demand served immediately from opening stock. Specify stock_levels.}
\item{stock_levels}{Feasible nonnegative stock quantities in the same units as daily demand.}
\item{time_profile}{Use integer_periods for random counts of whole demand periods or continuous_increments for independent stationary increments over fractional periods.}
\item{calendar_hours}{Optional period_hours, mean_lead_hours, sd_lead_hours and review_hours in working hours. Replaces direct lead and review parameters.}
}
\details{
\code{inventory_eoq} Minimise ordering plus cycle-stock cost. Supply an annual rate for EPQ.

\code{inventory_feasible_lot} Minimise annual ordering and cycle-stock costs on legal EOQ or finite-rate EPQ lots.

\code{inventory_newsvendor} minimises the single-period sum of the expected shortage and excess costs, using nonnegative demand, linear marginal costs and the smallest cost-minimising feasible quantity. For continuous demand, \code{detail=TRUE} also gives the two cost components, expected demand, cycle service probability and immediate unit fill rate. Uniform intervals use rational arithmetic. Exponential quantiles and loss integrals are reported to 14 significant digits. With positive shortage cost and zero excess cost, exponential demand on an unrestricted quantity domain gives \code{NOT_ATTAINED} and a zero cost infimum. A finite grid still selects its largest quantity. The installed method guide gives the assumptions, equations and a worked example.

\code{inventory_safety_stock} Independent random-sum moments or the exact quantile of a finite protection-period distribution.

    In the discrete profile supply protection_distribution and service_probability
    only. Order up to the smallest quantity whose cumulative probability reaches
    the target. For correlated demand and replenishment time, supply weighted
    protection_paths with id, prob, lead_days and daily_demand. Each path covers
    lead_days plus the common review_days. Choose a cycle service probability
    or a target share of units met from initial stock in this single period.
    A fill rate target requires an explicit grid of feasible stock levels.
    Safety stock is measured relative to mean demand during protection.
    For independent stationary increments, time_profile="continuous_increments"
    admits fractional working periods. calendar_hours converts lead and review
    durations using the supplied number of working hours per demand period.
    
}
\value{A calculation list with status, value, units, context, provenance, diagnostics and limits.}
