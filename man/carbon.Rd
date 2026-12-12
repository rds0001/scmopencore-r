\name{emissions_transport_chain}
\alias{emissions_transport_chain}
\alias{emissions_product_footprint}
\alias{emissions_scope_allocate}
\alias{emissions_scenario_compare}
\title{Reconcile activity and emissions boundaries}
\description{Apply the named calculation to caller-supplied local records.}
\usage{
emissions_transport_chain(elements, reporting = NULL)
emissions_product_footprint(activities, required_segments, functional_units,
    profile =
    NULL, as_of = NULL, known_at = NULL)
emissions_scope_allocate(activities, rules = NULL, profile = NULL, as_of = NULL,
    known_at = NULL)
emissions_scenario_compare(plans, baseline, shadow_price_per_tonne, profile = NULL,
    as_of = NULL, known_at = NULL)
}
\arguments{
\item{reporting}{Optional freight service output record for the published Regulation
(EU) 2026/1030. Supply service id, service_kind, as_of, known_at, scope and
inventory. The inventory identifies a complete WTW boundary, a GWP basis and
its physical elements. Supply dated activity and factor evidence for each
element. The freight metric divides allocated kg CO2e by distinct leg
tonne-kilometres or unique tonnes handled through the stated hub.}
\item{elements}{Unique vehicle, hub or intensity elements with identified energy and operational factors in the same unit.}
\item{activities}{Identified product or inventory records. Dated product activities refer to factor IDs, activity units and process segments. Dated corporate activities give gross kg_co2e, purchasing/control roles and optional includes records.}
\item{required_segments}{Process nodes or atomic segments forming the required product system boundary.}
\item{functional_units}{Number of equivalent functional units in the supplied production quantity.}
\item{profile}{Dated methodology or rule with id, version, source, valid_from, known_from and optional exclusive end dates. Carbon profiles declare the functional or organisational boundary and factor metadata. Trade profiles also declare scope, thresholds and evidence requirements.}
\item{as_of}{Effective transaction date in YYYY-MM-DD format.}
\item{known_at}{Latest observable knowledge date, or working-day index for the event ledger.}
\item{rules}{Named mapping from activity kind to category in a simple inventory; omit it for the role-based carbon profile.}
\item{plans}{Named cost matrix by plan and state, or identified comparable emission-plan records.}
\item{baseline}{Baseline events or baseline candidate identifier, as used by the method.}
\item{shadow_price_per_tonne}{Scenario value of one tonne of CO2 equivalent, separate from cash charges.}
}
\details{
\code{emissions_transport_chain} Allocate energy and operational CO2e across identified vehicle, hub and intensity records.  Vehicle energy includes both loaded and empty runs and is allocated by shipment tonne-km / pooled tonne-km. Hubs allocate measured energy by throughput mass. An intensity record includes utilization in the factor. Factors are kg CO2e per litre, kWh or tonne-km. Report subtotal and gaps separately whenever any input needed to quantify an element is absent.

\code{emissions_product_footprint} Aggregate disjoint process coverage for a stated functional unit.  With a dated profile, boundary maps assemblies to nested segment IDs. Factor records specify value, unit, GWP basis, source and validity/knowledge dates. Activities name factor_id, phase, unit and optional yield or allocation_basis. An included_in activity identifies detail already counted by a parent. Material-cycle activities calculate recycled-content or equivalent-quality closed-loop allocation. Displacement is reported separately from gross phases. Missing factor evidence gives a subtotal and no complete per-unit result.

\code{emissions_scope_allocate} Classify activities for a single entity and reconcile gross inclusions.  A dated control profile selects operational or financial control. Use distinct controller, purchaser, employer, generator, seller and customer identifiers. Transport classification takes the supply-chain leg and point of sale into account. When a purchased input includes a freight activity, its embedded gross amount is removed before recording the freight in its own category. Missing roles withhold the linked component from classified totals.

\code{emissions_scenario_compare} Compare equivalent fulfilled functions with complete, disjoint CO2e accounts.  A dated profile tests realised service quantities, horizon, functional unit, currency, process boundary, GWP basis and minimum evidence quality. It returns nondominated comparable plans and nonnegative shadow-price break-even points. Cost includes any actual carbon charges already paid. Modelled shadow costs are reported separately and never booked to cash or operating contribution.
}
\value{A calculation list with method, status, value, units, context, provenance, diagnostics and limits.}
\references{Regulation (EU) 2026/1030, Articles 1, 9(3)(a) and (b), and 20.
\url{https://eur-lex.europa.eu/eli/reg/2026/1030/oj/eng}.
GHG Protocol, \emph{Product Life Cycle Accounting and Reporting Standard}, chapters 7--9 and 13, \url{https://ghgprotocol.org/product-standard}.
GHG Protocol, \emph{Corporate Accounting and Reporting Standard}, \url{https://ghgprotocol.org/corporate-standard}.
GHG Protocol, \emph{Technical Guidance for Calculating Scope 3 Emissions}, categories 1, 4 and 9, \url{https://ghgprotocol.org/scope-3-calculation-guidance-2}.}
\seealso{For field definitions and numerical examples, open \code{system.file("guide", "CARBON_ACCOUNTING.md", package = "scmopencore")}.}
