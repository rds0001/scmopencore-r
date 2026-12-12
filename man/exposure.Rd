\name{service_repair_availability}
\alias{service_repair_availability}
\alias{sourcing_concentration}
\alias{scenarios_cvar}
\alias{emissions_transport}
\title{Service, supplier, loss and emissions measures}
\description{Apply the specified supply-chain calculation to local data.}
\usage{
service_repair_availability(mtbf_hours, mttr_hours, model = "alternating_renewal",
    downtime_components = NULL, detail = FALSE, declared_system_boundary = NULL)
sourcing_concentration(volumes, owners = NULL, upstream = NULL, volume_uom = NULL,
    target_uom = NULL)
scenarios_cvar(alpha, losses, detail = FALSE)
emissions_transport(qty = NULL, unit_mass_kg = NULL, distance_km = NULL,
    factor_kg_co2e_per_tkm = NULL, factor_id = NULL, shipments = NULL, services =
    NULL, baseline = NULL)
}
\arguments{
\item{mtbf_hours}{Mean operating hours per cycle.}
\item{mttr_hours}{Mean restoration hours per cycle already included in the downtime boundary.}
\item{model}{Alternating renewal model identifier.}
\item{declared_system_boundary}{Optional list with scope equal to single_entity, an entity_id, and character vectors included_in_mttr and excluded_effects. Additional downtime components must be disjoint from both. The result records the boundary and the names of all three sets.}
\item{downtime_components}{Optional named, non-overlapping additional hours per down cycle, including material or logistics waits.}
\item{volumes}{Named supplier volume list in one unit.}
\item{owners}{Optional named map from supplier to controlling owner.}
\item{upstream}{Optional per-supplier allocation to named upstream nodes. Node weights sum to one per supplier.}
\item{volume_uom}{Named supplier units for normalisation to one basis.}
\item{target_uom}{Common reporting currency or physical unit. Mixed physical dimensions require a separate valuation.}
\item{alpha}{Confidence level from zero inclusive to one exclusive.}
\item{losses}{Loss and probability records with fields loss and prob.}
\item{detail}{Include expected unserved demand and expected excess stock, in physical units.}
\item{qty}{Quantity in the input unit.}
\item{unit_mass_kg}{Mass per unit in kilograms.}
\item{distance_km}{Distance of the loaded leg in kilometres.}
\item{factor_kg_co2e_per_tkm}{Kilograms CO2 equivalent per tonne-kilometre, or a record with value, unit (kgCO2e/tkm), source, version, quality, boundary and gwp_basis. The calculation retains the declared provenance and identifies a factor-based estimate.}
\item{factor_id}{Identifier of the supplied factor.}
\item{shipments}{Shipment manifest with origin, destination and packaged cargo mass in kilograms, or net goods and packaging masses separately.}
\item{services}{Alternative transport services with ordered legs, participating shipments, loaded and empty distances, vehicle-kilometre factors and total cargo mass.}
\item{baseline}{Identifier of the reference transport service for the comparison.}
}
\details{
\code{service_repair_availability} Estimate time fractions from mean operating and total restoration times.

\code{sourcing_concentration} Report supplier concentration and optional common-owner and upstream exposures.

    With volume_uom, identify each supplier measurement unit and the target_uom.
    Mass units convert to mass and volume units to volume. Distinct currencies
    require external FX valuation on a common date. Owners map each
    supplier to a controlling entity. Upstream maps each supplier to exposure
    fractions by node that sum to one. A zero total has undefined concentration.
    

\code{scenarios_cvar} Upper-tail expected loss on the positive-probability support. Detail includes the total tail probability and the fractional probability used at VaR.

\code{emissions_transport} Compute tonne-kilometres and emissions for freight carriage.

    The scalar method applies a supplied tonne-kilometre factor to payload
    activity. For comparisons, supply a shipment manifest, candidate services
    and a baseline service ID. Enter either packaged cargo mass or net goods
    plus packaging. Each leg names the shipments and supplies loaded/empty
    distances and distinct vehicle-km factor records. Gross vehicle mass minus
    matched vehicle tare, or declared total carried mass, includes other cargo.
    Without either measurement the manifest is the complete cargo. Empty travel
    associated with a loaded leg receives the same cargo shares and zero tonne-km.
    Services must deliver the same manifest over connected routes with compatible
    boundaries and GWP bases for comparison. Totals retain unassigned emissions.
    
}
\value{A calculation list with status, value, units, context, provenance, diagnostics and limits.}
