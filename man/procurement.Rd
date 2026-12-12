\name{procurement_match_documents}
\alias{procurement_match_documents}
\alias{procurement_indexed_price}
\title{Contract pricing and invoice review}
\description{Apply the specified supply-chain calculation to local data.}
\usage{
procurement_match_documents(contract_unit_price, price_tolerance, qty_tolerance,
    received_qty, previously_invoiced_qty, invoice_qty, invoice_unit_price,
    absolute_qty_tolerance = "0", credit_against = NULL, basis = NULL,
    absolute_price_tolerance = "0", ordered_qty = NULL)
procurement_indexed_price(base_price, fixed_weight, indices, freight, duty, contract
    = NULL)
}
\arguments{
\item{contract_unit_price}{Agreed unit price.}
\item{price_tolerance}{Fractional upper tolerance on unit price.}
\item{qty_tolerance}{Fractional upper tolerance on cumulative quantity.}
\item{received_qty}{Total eligible quantity received.}
\item{previously_invoiced_qty}{Quantity previously invoiced on this contract line.}
\item{invoice_qty}{Quantity on this invoice.}
\item{invoice_unit_price}{Unit price on the current invoice.}
\item{absolute_qty_tolerance}{Absolute unit allowance; use the larger of this and the relative tolerance.}
\item{credit_against}{Optional original invoice_id, kind (quantity or price), remaining_qty, remaining_amount and original_unit_price, all on the same contract line.}
\item{basis}{Optional invoice and contract currencies, delivery terms, business and knowledge dates, FX series and linked events; see the installed PURCHASE_CONTRACTS.md guide.}
\item{absolute_price_tolerance}{Absolute unit-price allowance in contract currency. The greater of the absolute and relative allowance applies.}
\item{ordered_qty}{Optional binding purchase quantity in the matched unit; receiving extra stock does not authorise billing beyond it.}
\item{base_price}{Contract base price before freight and duty.}
\item{fixed_weight}{Unindexed contract share.}
\item{indices}{List of records containing weight, base and current index.}
\item{freight}{Per-unit freight amount or record with amount and included_in_base.}
\item{duty}{Per-unit duty amount or record with amount and included_in_base.}
\item{contract}{Optional dated index-price terms including currency pair, lag, floor, cap, and rounding boundary. See PURCHASE_CONTRACTS.md.}
}
\details{
\code{procurement_match_documents} Match one contract line against net receipts and its prior invoiced quantity.

    Quantity tolerance uses the larger of absolute units and the fractional
    allowance. A referenced credit has an invoice_id, kind (quantity or price),
    remaining_qty, remaining_amount and original_unit_price. Inputs are positive
    magnitudes. Only a quantity credit reverses invoiced units. The optional
    basis reconciles dated PO and invoice terms, linked postings and FX.
    Absolute price tolerance is measured in contract currency per unit. An
    explicit ordered_qty caps authorised cumulative billing independently of
    physical overdelivery or receipt tolerance.
    

\code{procurement_indexed_price} Apply the contract index formula and reconcile per-unit freight and duty.
    
    A scalar is payable separately. A charge record supplies amount and
    included_in_base. Positive charges with unknown inclusion need review.
    With contract, select dated editions and FX, then apply contractual
    lags, bounds and rounding. See guide/PURCHASE_CONTRACTS.md.
    
}
\value{A calculation list with status, value, units, context, provenance, diagnostics and limits.}
