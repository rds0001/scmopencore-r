\name{trade_cbam}
\alias{trade_cbam}
\alias{trade_cbam_scope}
\alias{trade_cbam_default}
\alias{trade_cbam_free_allocation}
\alias{trade_cbam_certificate_price}
\alias{trade_eudr}
\alias{trade_customs_cost}
\alias{trade_origin}
\alias{trade_due_diligence}
\alias{trade_product_restrictions}
\title{Dated transaction and evidence calculations}
\description{Apply the named calculation to caller-supplied local records.}
\usage{
trade_cbam(quantity, specific_emissions, free_allocation, annual_reference_price,
    credits, in_scope, evidence_complete, import_year, known_at, cash_price = NULL,
    unit
    = "T", annual_scope = NULL)
trade_cbam_scope(importer, transaction_id, entries, annual_complete, import_year,
    known_at)
trade_cbam_default(country_table, commodity_code, import_year, known_at)
trade_cbam_free_allocation(transaction, known_at)
trade_cbam_certificate_price(import_date, known_at)
trade_eudr(transaction, as_of, known_at)
trade_customs_cost(transaction, profile, as_of, known_at)
trade_origin(transaction, profile, as_of, known_at)
trade_due_diligence(transaction, profile, as_of, known_at)
trade_product_restrictions(transaction, profile, as_of, known_at)
}
\arguments{
\item{quantity}{Qualified declared goods quantity in tonnes or MWh.}
\item{specific_emissions}{Tonnes CO2e per declared unit.}
\item{free_allocation}{Qualified free-allocation adjustment, in total certificates.}
\item{annual_reference_price}{Published yearly reference in EUR per tonne CO2e for the import year.}
\item{credits}{Disjoint id, scope, mode and price records. A default price also needs specific_emissions for its scope.}
\item{in_scope}{Qualified scope finding, or NULL for unknown.}
\item{evidence_complete}{Whether the required evidence was qualified.}
\item{import_year}{Year of import.}
\item{known_at}{Latest observable knowledge date, or working-day index for the event ledger.}
\item{cash_price}{Optional commercial EUR per certificate for a cash scenario.}
\item{unit}{T or MWH.}
\item{annual_scope}{Optional named arguments to trade_cbam_scope for a 2026 mass-threshold assessment.}
\item{importer}{Legal importer identifier.}
\item{transaction_id}{Import singled out for scope evaluation.}
\item{entries}{Qualified import records with id, importer, sector, import_date, known_from, qty and unit.}
\item{annual_complete}{Whether the complete year has been reconciled.}
\item{country_table}{Exact Annex I country heading or the qualified residual table.}
\item{commodity_code}{Qualified eight-digit CN or ten-digit TARIC code as text.}
\item{transaction}{Transaction facts on the product, role, quantities and required evidence for the selected branch.}
\item{import_date}{ISO date of the import.}
\item{as_of}{Effective transaction date in YYYY-MM-DD format.}
\item{profile}{Dated methodology or rule with id, version, source, valid_from, known_from and optional exclusive end dates. Carbon profiles declare the functional or organisational boundary and factor metadata. Trade profiles also declare scope, thresholds and evidence requirements.}
}
\details{
For the generic passport profile, \code{required_fields} specifies the named
fields of a supplied product-specific act. Optional \code{field_types}
maps required fields to string, integer, number or boolean. A missing field
gives an undetermined result and a known type mismatch gives a block.
The result reports the scope of the passport assessment and identifies
overall product conformity as \code{NOT_ASSESSED}.
For \code{trade_due_diligence} with a plots profile, set
\code{profile$geometry_detail} to true to return a named formal geometry
status for each required plot. A plot's \code{known_from} date limits its
availability. Straight-line polygons must have a simple closed boundary.
Rings crossing the antimeridian require geographic review. Record evidence
determines the overall status alongside these geometric checks.
\code{trade_cbam} Compute certificates for one qualified good and one import year.  Each actual credit price is EUR per tonne of good (or MWh), net of rebates. Each default credit price is EUR per tonne CO2e and needs part-specific emissions. Credit scopes must be disjoint; 'total' covers the entire good. A structured credits mapping qualifies actual amounts attributed to the good against a satisfactory Article 19 report and applicable rebates, or a Commission annual default price. Its trace identifies the evidence, foreign currency and the scope of each claim. Installation-level allocation and the authenticity of documents are external inputs. For a traceable free-allocation calculation, pass the transaction accepted by cbam_free_allocation in place of its numeric result. A default good uses the published intensity for the same country and commodity. With annual_scope, set transaction_id in the allocation record to the selected import entry.

\code{trade_cbam_scope} Apply the 2026 EU single mass threshold to dated imports of one legal importer.  Each entry has id, importer, sector, import_date, known_from, qty, unit. Power and hydrogen are assessed outside the mass exemption. A below-threshold incomplete year cannot prove a final exemption. Exceedance covers the entire eligible year's imports, including the first tonnes.

\code{trade_cbam_default} Select an official country/code total and apply the 2026 sector mark-up.  Supply the exact English country-table heading or 'Other Countries and Territories' for an externally qualified unlisted country. An eight-digit CN or ten-digit TARIC code is required. A missing country-specific value falls back to the official residual table. More-specific subheadings must be resolved. The published total is used directly, including its rounding.

\code{trade_cbam_free_allocation} Calculate the free-allocation adjustment for qualified 2026 imports. Give import_year, quantity, unit and good. Each good has an id, commodity_code, known_from and verified flag. Select actual or default to match the emissions declaration. Default uses country_table. Actual uses a qualified production route when needed and an explicit complete list of precursor lots. Supply consumed_tonnes per input and output_tonnes for the same production boundary. For multiple installations include their respective physical quantities. A nested verified report may supply specific_allocation and reporting_year. Goods with unresolved evidence return UNDETERMINED. The trace gives each process and precursor contribution before presentation rounding.

\code{trade_cbam_certificate_price} Look up the published 2026 purchase price for the quarter of import.  This frozen Commission snapshot covers Q1 through Q3 as of 7 December 2026. An unpublished price remains unknown at the knowledge date.

\code{trade_eudr} Assess one EUDR lot using dated Annex scope, operator dates and plot-level evidence.  as_of is the market placement or export date. known_at is the observation cutoff. A review of a particular placement uses the evidence available by the relevant legal decision time. Covered branches include ordinary operators, eligible primary operators using Article 4a, downstream operators and traders. Coordinates use longitude then latitude as strings with at least six decimal places. The EUDR_ROLES.md guide describes the data needed by role, including statement identifiers, supplier history, retention and notification timing. With transaction.assessment="annex_i", match a dated, externally assigned CN8 against the applicable Annex I table. A transaction with product also incorporates the matching findings into its role assessment. See EUDR_ANNEX.md for the version boundaries, species, row descriptions and applicable exclusions.

\code{trade_customs_cost} Apply the identified tariff measure to a declared customs value and quantity.  Optional profile.value_threshold specifies amount, currency and comparison (gt, ge, lt or le). The condition applies to the whole declared customs value in transaction.currency. A value outside the condition removes this measure from consideration. Other tariff measures are evaluated separately. An explicit measure_type selects ad_valorem, specific or compound. With transaction.valuation, supply invoice_value and distinct component records with id, amount and qualified treatment (embedded, addition or excluded) in transaction.currency. Only additions increase the basis. A separate customs_value, when supplied, must reconcile. Optional transaction.payment_profile and recoverable_tax derive economic cost, tax receivable and dated duty, tax and refund payments. Settlement entries feed economics_cashflow and economics_contribution directly.

\code{trade_origin} Evaluate a qualified product-specific origin test. The built-in EU_UK_TCA_ELECTRICAL_2025 profile checks bilateral trade in headings 8535 to 8537. Enter complete material values on the same currency basis as ex_works_price, EU or UK production and destination, and sufficient working beyond Article 43. Materials use origin_party and an identified dated origin_proof. Full bilateral cumulation requires the partner producer's supplier_declaration and complete nonoriginating_inputs. An unproven input is valued as non-originating. The trace separates restricted headings, ten-percent tolerance, MaxNOM at 50 percent and rejected cumulation. The result concerns product origin, with customs claim formalities and transport conditions assessed separately.

\code{trade_due_diligence} Check record completeness and, in the plot profile, formal lot-to-plot evidence.  Flags are qualified evaluations of each record. A failed requirement blocks; unknown evidence remains open. Geographic checks establish only formal validity. In a corrective_actions profile, required_actions identifies each action, its risk and its due date. Each transaction action may carry completion and effectiveness records, each with a date, known_from, risk and source. Effectiveness also carries the qualified Boolean finding effective. A late action remains open for disposition even after a positive review.

\code{trade_product_restrictions} Check a dated homogeneous-material limit, article disclosure, passport or EPR mass account. See guide/PRODUCT_PASSPORTS.md for passport inputs and guide/TRADE_CONTROLS.md for Annex II homogeneous-material concentration intervals and dated forced labour decisions.
}
\value{A calculation list with method, status, value, units, context, provenance, diagnostics and limits.}
\seealso{Open \code{system.file("guide", "EUDR_ROLES.md", package = "scmopencore")} for the dated role profiles and \code{system.file("guide", "EUDR_ANNEX.md", package = "scmopencore")} for historical Annex I product coverage.}
