\name{data_validate}
\alias{data_validate}
\alias{data_replay_inventory}
\alias{metrics_service}
\alias{metrics_working_capital}
\title{Validate records and replay material flows}
\description{Apply the named calculation to caller-supplied local records.}
\usage{
data_validate(tables, contracts, detail = FALSE)
data_replay_inventory(opening, events, cutoff, known_at, snapshot = NULL, detail = FALSE)
metrics_service(lines, deliveries, observation_day, date_basis = "original_due_day",
    quantity_tolerance = "0", denominator_detail = FALSE, kit_detail = FALSE)
metrics_working_capital(start_day, end_day, balances, sales, cogs, purchases,
    valuation_basis = NULL, dpo_basis = "purchases")
}
\arguments{
\item{detail}{For validation, return the original validated tables when all rows pass. For inventory, include blocked and reserved balances and event dates.}
\item{snapshot}{Optional closing balance boundary with through_day and known_at. A late prior-period event requires reconstruction from an earlier opening. Incoming transfers already dispatched can be supplied as incoming_transit keyed by transfer ID at the receiving account.}
\item{tables}{Named record lists by table name.}
\item{contracts}{Per-table key, field types and foreign-key references.}
\item{opening}{Named starting on-hand quantities by location.}
\item{events}{Dated movement, hold, commitment or transfer records.}
\item{cutoff}{Last effective working day to replay.}
\item{known_at}{Latest observable knowledge date, or working-day index for the event ledger.}
\item{lines}{Customer lines with order_id, unique id, quantity (qty) and original or promised due day.}
\item{deliveries}{Unique events with line_id, day and delivered qty.}
\item{observation_day}{Last observable delivery day.}
\item{date_basis}{Due date field to use on the order line.}
\item{kit_detail}{Report physical completion by order and outstanding line IDs at observation. Cancellation closes backlog without supplying the component.}
\item{denominator_detail}{Include exact counts, quantities, cancellations and right-censoring on the chosen date basis, and an explanation for each empty denominator.}
\item{quantity_tolerance}{Absolute per-line fulfillment tolerance, smaller than each ordered quantity.}
\item{start_day}{Inclusive first day of the accounting period.}
\item{end_day}{Exclusive end of period.}
\item{balances}{Dated inventory, receivables and payables snapshots.}
\item{sales}{Sales flow for the period.}
\item{cogs}{Cost of goods sold for the period.}
\item{purchases}{Purchases flow for the period.}
\item{valuation_basis}{Optional common valuation-basis identifier for active balances and flow records.}
\item{dpo_basis}{Purchases or an explicitly selected cogs_proxy.}
}
\details{
\code{data_validate} Validate local records using schema fields, primary keys and foreign-key tuples. For a composite reference specify ordered fields and target_fields plus target_table. A partly missing tuple is incomplete.  A field spec has type (string, decimal, integer, boolean or date) and optional nullable, nonnegative or integral flags. Each contract has key and fields. Specify unit_field and allowed_units for a quantity. For nullable fields use missing_reason_field and allowed_missing_reasons to require an explicit reason. Table-level intervals identify date columns using start_field and end_field. The end is exclusive and may be open for a nullable field.

\code{data_replay_inventory} Replay dated movements, linked commitments and transfers without double deduction.  Opening maps locations to on-hand quantities or to on_hand, blocked and named commitments. Each ordinary event has id, day, known_day, sequence, location, kind and qty. Use commitment_id for reservations or releases and transfer_id for dispatch and receipt. A reverse event names one visible prior event in reverses and restores its exact original movement, entitlement and transit quantities once. For mixed ownership, declare pools per location with owner, withdrawable, on_hand and optional blocked and commitments. Every movement then identifies its pool. Physical totals include consignment stock. Available quantities use only pools with withdrawal rights. A return_to_owner event releases restricted stock to its owner. A physical transfer preserves ownership and rights and requires custody_transfer_authorized when restricted.

\code{metrics_service} Count complete orders and lines at their due dates. Exclude right-censored orders.  Each line has id, order_id, qty and a date field selected by date_basis. Deliveries have unique id, line_id, qty and day. Overdeliveries do not compensate for late or short deliveries on another line. A visible cancel_delivery invalidates one original delivery; a physical return reduces fulfillment on its own day. A line cancelled by its due date is removed from the OTIF denominator; a late cancellation closes backlog without erasing the missed due date. quantity_tolerance is absolute.

For service metrics, net fulfillment must be nonnegative at each visible day end.
With no eligible due lines the result is \code{UNDEFINED} with reason \code{NO_ELIGIBLE_DUE_LINES}.

\code{metrics_working_capital} Integrate piecewise-constant balances on [start,end); use purchases as the DPO basis.  Balance snapshots have day, inventory, receivables and payables; a snapshot on or before start is required. Flow totals refer to the same period. In qualified mode each active snapshot and flow \{amount, valuation_basis\} must share the stated valuation basis. Inventory turnover is the period COGS divided by average inventory. Use cogs_proxy only by explicit choice.
}
\value{A calculation list with method, status, value, units, context, provenance, diagnostics and limits.}
