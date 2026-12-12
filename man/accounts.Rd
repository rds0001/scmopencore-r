\name{economics_landed_cost}
\alias{economics_landed_cost}
\alias{economics_contribution}
\alias{economics_cashflow}
\alias{economics_lifecycle_tco}
\title{Economic cost and cash accounts}
\description{Apply the named calculation to caller-supplied local records.}
\usage{
economics_landed_cost(qty = NULL, unit_price = NULL, charges = NULL, currency = NULL,
    discount = NULL,
    delivery_terms = NULL, lines = NULL, settlement_quantum = NULL)
economics_contribution(baseline, candidate, currency, valuation_horizon = NULL,
    contracts = NULL)
economics_cashflow(initial_cash, payments, currency, milestones = NULL, discount = NULL)
economics_lifecycle_tco(alternatives, functional_unit, discount_rate, horizon_years,
    currency, price_basis = NULL, usage_profile = NULL)
}
\arguments{
\item{usage_profile}{Common usage unit, inclusive lower and upper bounds, reference usage and named scenarios. Flow cost_per_usage_unit gives the slope against that usage. A foreign-currency flow requires a positive fx_to_currency in reporting units per flow currency unit. This factor applies to the fixed cost and usage slope. A terminal residual is expressed in reporting currency.}
\item{lines}{Shipment lines with ID, quantity, unit price, optional discount, and weight or volume totals for the agreed charge bases.}
\item{settlement_quantum}{Positive common currency rounding unit. Round each charge to nearest, ties to even, then allocate by largest remainder with line-ID ties.}
\item{qty}{Purchased quantity.}
\item{unit_price}{Price per purchased unit.}
\item{charges}{Unique charge records with amount, payer, inclusion, recovery and FX conversion.}
\item{currency}{Common accounting currency.}
\item{discount}{For cashflow, discount basis with base_day, days_per_period and rate_per_period. For landed cost, commercial quantity discount with an explicit qualifying unit, conversion per purchased unit, eligible unit price, marginal or all-units tiers and optional prior volume.}
\item{delivery_terms}{Optional quote terms with incoterm, named_place and edition.}
\item{baseline}{Baseline events or baseline candidate identifier, as used by the method.}
\item{candidate}{Candidate recognition events.}
\item{valuation_horizon}{Optional inclusive pair of first and last day indices for dated recognition events.}
\item{contracts}{Named contracts with required_qty, due_day, late_day_rate and optional cap.}
\item{initial_cash}{Opening cash balance before events.}
\item{payments}{Signed dated payment records with id, day, amount and optional milestone.}
\item{milestones}{Named completion days; absent or NULL milestones defer the attached payment.}
\item{alternatives}{Qualified options with functional_unit and dated signed cost flows.}
\item{functional_unit}{Common service delivered by eligible alternatives.}
\item{discount_rate}{Discount rate per year.}
\item{horizon_years}{Last included year.}
\item{price_basis}{Optional real or nominal basis of the discount rate. Compared alternatives must use the same basis.}
}
\details{
\code{economics_landed_cost} Reconcile buyer cash and irrecoverable cost, excluding charges already included in price.  Charges have id, amount, fx_to_currency, buyer_pays, included_in_price and recoverable. A discount specifies method (all_units or incremental), basis_uom, basis_per_purchase_unit, eligible_unit_price and tiers with from_qty and rate. Optional prior_basis_qty qualifies the current order. An embedded recoverable tax is already paid in the purchase price. Optional delivery_terms identify the Incoterm, named_place and edition agreed in the quote.

\code{economics_contribution} Compare recognised revenues and expenses on the same currency and event basis.  Each identified event has a kind and a nonnegative amount. An inventory write_down reduces contribution. Explicit sunk_cost and inventory_release are reported separately with zero incremental contribution. Fixed_cost represents a recognised charge. For a penalty with cap, the amount is the gross obligation before applying its contractual cap per event. An optional inclusive [first_day,last_day] horizon uses dated events.

\code{economics_cashflow} Post signed cash events by day, subject to explicit milestone completion.  A payment specifies id, day, amount, and optionally milestone. An unconfirmed milestone defers the payment. Cash is observed after netting same-day flows.

\code{economics_lifecycle_tco} Discount signed cost events over a common service horizon, including explicit replacements.  For a finite service_life_years, repeat the complete cycle only if repeatable is true. Year zero is the acquisition date. At a replacement boundary both disposal of the expired unit and purchase of its successor count. A new unit is never purchased on the horizon itself. A caller may supply terminal_residual for the remaining unit at the end of a partial final cycle. Stream amounts and the discount rate must have the same price basis.
}
\value{A calculation list with method, status, value, units, context, provenance, diagnostics and limits.}
\seealso{Open \code{system.file("guide","SETTLEMENT_TIMING.md",package="scmopencore")} for dated import, receipt and expense examples.}
