\name{plan_repair_network}
\alias{plan_repair_network}
\title{Plan service swaps, inspections and repair returns across a depot network}
\description{Replay all scheduled services from a day-zero fleet snapshot. Track each
work order from its due day through replacement, core inspection and release.}
\usage{plan_repair_network(inputs)}
\arguments{
 \item{inputs}{A named list with \code{world}, a W04 opening snapshot or an equivalent
 list of assets, depots, spare types, revision qualifications, opening stock,
 centers and planned services. Optionally supply \code{policy} (finite or unlimited
 inspections), \code{shortage} (miss or backorder), and \code{technician_slots}
 (depot-specific integer daily limits, scalar or one value per day). Optional
 \code{lifecycle} supplies dated \code{asset_revisions}, permanent spare
 \code{withdrawals}, local \code{stock_targets}, and shared \code{economics}.}
}
\details{Daily processing first releases completed repairs, then assigns prior
backorders and today's jobs in source order, and finally inspects withdrawn cores
in queue order. Each service needs a local serviceable unit of the stated spare
approved for the asset revision. Unknown return quality is held in quarantine.
A dated revision or withdrawal requires both its valid day and knowledge day.
When lifecycle tracking is active, each visit selects a qualified stocked part
from its requested spare and explicit alternatives. The removed part keeps its
identity in repair. Withdrawn parts return to quarantine. Local end-of-day
order-up-to reviews count serviceable stock, firm orders, inspected repairable
cores and eligible backorders. Minimum and multiple round an external purchase.
Opening quarantine stays blocked. The unlimited comparison reports the number of
center-days exceeding declared capacity. See the worked example and conventions in
\code{system.file("guide", "REPAIR_NETWORK.md", package = "scmopencore")}.}
\value{A list with job decisions, daily balances, center loads, closing stock
and aggregate service measures. The on-date unit fill rate is rounded to six
decimals. The optional lifecycle ledger adds orders, receipts, review positions,
movements, closing mounted parts and economic totals. The upper-level status records successful execution of the simulation.}
\examples{
world <- reference_world("W04")
plan <- plan_repair_network(list(world = world))
plan$summary$on_date_service
}
