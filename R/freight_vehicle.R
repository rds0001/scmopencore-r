# Freight shares use reduced rational arithmetic until the final decimal display.
.fr_rows <- function(rows) {
    .scm_require(is.list(rows) && length(rows) > 0)
    .p_named(rows)
}

.fr_mass <- function(row) {
    .scm_require(!any(c("vehicle_gross_kg","vehicle_tare_kg","total_cargo_kg") %in% names(row)), "ERR_CARGO_MASS_BASIS")
    if ("cargo_mass_kg" %in% names(row)) {
        .scm_require(!any(c("net_goods_kg","packaging_kg") %in% names(row)), "ERR_CARGO_MASS_BASIS")
        value <- .q_nonnegative(row$cargo_mass_kg)
    } else {
        .scm_require("net_goods_kg" %in% names(row), "ERR_CARGO_MASS_BASIS")
        packaging <- if ("packaging_kg" %in% names(row)) .q_nonnegative(row$packaging_kg) else .q(0)
        value <- .q_plus(.q_nonnegative(row$net_goods_kg), packaging)
    }
    .scm_require(value[1] > 0, "ERR_CARGO_MASS_BASIS")
    value
}

.fr_payload <- function(leg, manifest) {
    gross <- "vehicle_gross_kg" %in% names(leg)
    tare <- "vehicle_tare_kg" %in% names(leg)
    .scm_require(gross == tare && !(gross && "total_cargo_kg" %in% names(leg)), "ERR_CARGO_MASS_BASIS")
    total <- if (gross) .q_plus(.q_nonnegative(leg$vehicle_gross_kg), .q_nonnegative(leg$vehicle_tare_kg), -1)
             else if ("total_cargo_kg" %in% names(leg)) .q_nonnegative(leg$total_cargo_kg)
             else manifest
    .scm_require(total[1] > 0 && .q_cmp(total,manifest) >= 0, "ERR_CARGO_MASS_BALANCE")
    total
}

.fr_factor <- function(row, distance, boundary, split_empty) {
    if (is.null(row)) {
        .scm_require(distance[1] == 0, "ERR_MISSING_EMISSION_FACTOR")
        return(.q(0))
    }
    .scm_require(!is.null(row$id) && !is.null(row$value), "ERR_MISSING_EMISSION_FACTOR")
    .p_id(row$id)
    .scm_require(identical(row$unit,"kgCO2e/vehicle-km"), "ERR_VEHICLE_FACTOR_UNIT")
    .scm_require(is.null(row$boundary) || identical(row$boundary,boundary), "ERR_FACTOR_BOUNDARY")
    included <- row$includes_empty_running
    .scm_require(is.null(included) || identical(included,FALSE) || (identical(included,TRUE) && !split_empty),
                 "ERR_EMBEDDED_EMPTY_TRAVEL")
    .q_nonnegative(row$value)
}

.fr_service <- function(service, shipments, masses) {
    fields <- c("kg_co2e","allocated_kg_co2e","unallocated_kg_co2e","tonne_km","shipment_tonne_km")
    totals <- stats::setNames(lapply(fields,function(k) .q(0)),fields)
    by_ship <- lapply(masses,function(m) list(kg_co2e=.q(0),tonne_km=.q(0)))
    position <- lapply(shipments, function(r) r$origin)
    broken <- carried <- stats::setNames(rep(FALSE,length(shipments)),names(shipments))
    boundary <- .p_id(service$boundary)
    gwp <- .p_id(service$gwp_basis)
    legs <- list()
    factors <- stats::setNames(list(), character())
    movements <- character()
    for (leg in .fr_rows(service$legs)) {
        .scm_require(!any(c("factor_kg_co2e_per_tkm","fuel_litres","energy","loaded_energy_per_km",
                            "empty_energy_per_km","shipment_tkm") %in% names(leg)), "ERR_MIXED_TRANSPORT_BASIS")
        movement <- if ("movement_id" %in% names(leg)) .p_id(leg$movement_id) else leg$id
        .scm_require(!movement %in% movements,"ERR_DUPLICATE_MOVEMENT")
        movements <- c(movements,movement)
        origin <- .p_id(leg$origin)
        dest <- .p_id(leg$destination)
        ids <- unlist(leg$shipment_ids, use.names=FALSE)
        .scm_require(!is.null(leg$shipment_ids) && !anyDuplicated(ids) &&
                     all(ids %in% names(masses)), "ERR_SHIPMENT_IDS")
        loaded_km <- .q_nonnegative(leg$loaded_km)
        empty_km <- .q_nonnegative(leg$empty_km)
        .scm_require(loaded_km[1]>0 || empty_km[1]==0, "ERR_UNLINKED_EMPTY_TRAVEL")
        manifest <- Reduce(.q_plus,masses[ids],init=.q(0))
        payload <- .fr_payload(leg,manifest)
        loaded <- .q_mul(loaded_km, .fr_factor(leg$loaded_factor,loaded_km,boundary,empty_km[1]>0))
        empty <- .q_mul(empty_km, .fr_factor(leg$empty_factor,empty_km,boundary,empty_km[1]>0))
        for (factor in list(leg$loaded_factor,leg$empty_factor)) {
            if (is.null(factor)) next
            .scm_require(is.null(factor$gwp_basis) || identical(factor$gwp_basis,gwp),"ERR_FACTOR_BOUNDARY")
            record <- list(value=.q_text(.q_nonnegative(factor$value)),unit=factor$unit,boundary=boundary,
                           gwp_basis=gwp,includes_empty_running=isTRUE(factor$includes_empty_running))
            for (field in intersect(c("source","version","quality"),names(factor))) record[[field]] <- .p_id(factor[[field]])
            id <- factor$id
            .scm_require(is.null(factors[[id]]) || identical(factors[[id]],record),"ERR_FACTOR_ID_CONFLICT")
            factors[[id]] <- record
        }
        gross <- .q_plus(loaded,empty)
        allocated <- .q_mul(gross,.q_div(manifest,payload))
        tonne_km_per_kg <- .q_div(loaded_km,.q(1000))
        numbers <- list(kg_co2e=gross, allocated_kg_co2e=allocated,
                        unallocated_kg_co2e=.q_plus(gross,allocated,-1),
                        tonne_km=.q_mul(payload,tonne_km_per_kg), shipment_tonne_km=.q_mul(manifest,tonne_km_per_kg))
        totals <- Map(.q_plus,totals,numbers)
        allocations <- stats::setNames(list(),character())
        for (ship in ids) {
            broken[ship] <- broken[ship] || position[[ship]]!=origin
            carried[ship] <- TRUE
            position[[ship]] <- dest
            share <- .q_div(masses[[ship]],payload)
            activity <- .q_mul(masses[[ship]],tonne_km_per_kg)
            emissions <- .q_mul(gross,share)
            by_ship[[ship]]$tonne_km <- .q_plus(by_ship[[ship]]$tonne_km,activity)
            by_ship[[ship]]$kg_co2e <- .q_plus(by_ship[[ship]]$kg_co2e,emissions)
            allocations[[ship]] <- list(cargo_mass_kg=.q_text(masses[[ship]]),share=.q_text(share),
                                        tonne_km=.q_text(activity),kg_co2e=.q_text(emissions))
        }
        legs[[leg$id]] <- c(lapply(numbers,.q_text),
            list(movement_id=movement, allocations=allocations,unallocated_share=.q_text(.q_div(.q_plus(payload,manifest,-1),payload)),
                 payload_kg=.q_text(payload), manifest_kg=.q_text(manifest),
                 unassigned_cargo_kg=.q_text(.q_plus(payload,manifest,-1)),
                 loaded_kg_co2e=.q_text(loaded), empty_kg_co2e=.q_text(empty),
                 loaded_factor_id=leg$loaded_factor$id, empty_factor_id=leg$empty_factor$id))
    }
    incomplete <- names(shipments)[broken | !carried | vapply(names(shipments),function(k)
        position[[k]] != shipments[[k]]$destination, FALSE)]
    public <- c(lapply(totals,.q_text), list(legs=legs, factors=factors, shipments=lapply(by_ship,function(s) lapply(s,.q_text)),
                boundary=boundary,gwp_basis=gwp,incomplete_shipments=as.list(.p_sort(incomplete))))
    list(public=public,totals=totals)
}

.fr_services <- function(shipments, services, baseline) {
    manifest <- .fr_rows(shipments)
    services <- .fr_rows(services)
    .scm_require(is.character(baseline) && length(baseline)==1L && baseline %in% names(services), "ERR_BASELINE_SERVICE")
    masses <- lapply(manifest,.fr_mass)
    for (r in manifest) {
        .p_id(r$origin)
        .p_id(r$destination)
    }
    entries <- lapply(services,.fr_service, shipments=manifest, masses=masses)
    base <- entries[[baseline]]
    compared <- excluded <- stats::setNames(list(), character())
    for (k in names(entries)) {
        service <- entries[[k]]
        if (length(base$public$incomplete_shipments) || length(service$public$incomplete_shipments)) {
            excluded[[k]] <- "INCOMPLETE_SERVICE"
        } else if (service$public$boundary != base$public$boundary || service$public$gwp_basis != base$public$gwp_basis) {
            excluded[[k]] <- "INCOMPARABLE_FACTOR_BASIS"
        } else {
            delta <- function(field) .q_text(.q_plus(service$totals[[field]],base$totals[[field]],-1))
            compared[[k]] <- list(delta_allocated_kg_co2e=delta("allocated_kg_co2e"),
                                  delta_shipment_tonne_km=delta("shipment_tonne_km"))
        }
    }
    list(status=if (length(excluded)) "REVIEW" else "OK", baseline=baseline,
         services=lapply(entries,function(r) r$public), comparisons=compared, excluded=excluded)
}
