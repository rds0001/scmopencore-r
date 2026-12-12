# Scale the denominator before reusing the 40-significant-digit decimal divider.
.cvar_ratio <- function(numerator,denominator) {
    shift <- 0L
    while (.tariff_cmp(numerator,denominator)>0) {
        denominator$d <- c(0L,denominator$d)
        shift <- shift+1L
    }
    value <- .tariff_decimal(.service_fraction(numerator,denominator))
    if (value$s<shift) value$d <- c(integer(shift-value$s),value$d)
    value$s <- max(0L,value$s-shift)
    .tariff_text(value)
}

scenarios_cvar <- function(alpha, losses, detail = FALSE) {
    .scm_calculate("scenarios.cvar", as.list(environment()), {
        if ((is.numeric(alpha) && alpha<0) || (is.character(alpha) && startsWith(alpha,"-") &&
            !grepl("^-0+([.]0+)?$",alpha))) .scm_fail("ERR_ALPHA")
        zero <- .tariff_decimal(0)
        one <- .tariff_decimal(1)
        a <- .tariff_decimal(alpha)
        .scm_require(.tariff_cmp(a,one)<0,"ERR_ALPHA")
        .scm_require(is.logical(detail) && length(detail)==1L && !is.na(detail))
        probs <- lapply(losses,function(row) .tariff_decimal(row$prob))
        .scm_require(.tariff_cmp(Reduce(.tariff_sum,probs,init=zero),one)==0,"ERR_PROBABILITIES")
        # A padded decimal key orders by actual magnitude even above double precision.
        amounts <- lapply(losses,function(row) {
            v <- row$loss
            .scm_require(length(v)==1L && (is.numeric(v)||is.character(v)) && !is.na(v))
            neg <- if (is.numeric(v)) v<0 else startsWith(v,"-")
            mag <- .tariff_decimal(if (is.numeric(v)) abs(v) else sub("^[+-]","",v))
            list(neg=neg && any(mag$d!=0L),mag=mag)
        })
        keep <- vapply(probs,function(p) any(p$d!=0L),TRUE)
        amounts <- amounts[keep]
        probs <- probs[keep]
        negative <- vapply(amounts,"[[",TRUE,"neg")
        mag <- lapply(amounts,"[[","mag")
        scale <- max(vapply(mag,"[[",0L,"s"))
        size <- max(vapply(mag,function(x) length(x$d)+scale-x$s,0L))
        keys <- vapply(mag,function(x) paste0(rev(.tariff_align(x,scale,size)),collapse=""),"")
        ordered <- c(which(negative)[order(keys[negative],decreasing=TRUE,method="radix")],
                     which(!negative)[order(keys[!negative],method="radix")])
        cumulative <- zero
        for (i in ordered) {
            cumulative <- .tariff_sum(cumulative,probs[[i]])
            if (.tariff_cmp(cumulative,a)>=0) break
        }
        at <- i
        threshold <- .tariff_text(mag[[at]])
        if (negative[at]) threshold <- paste0("-",threshold)
        above <- zero
        positive_sum <- negative_sum <- zero
        for (i in rev(ordered)) {
            if (negative[i]==negative[at] && keys[i]==keys[at]) break
            above <- .tariff_sum(above,probs[[i]])
            term <- .tariff_product(probs[[i]],mag[[i]])
            if (negative[i]) negative_sum <- .tariff_sum(negative_sum,term) else
                positive_sum <- .tariff_sum(positive_sum,term)
        }
        tail <- .tariff_difference(one,a)
        at_mass <- .tariff_difference(tail,above)
        term <- .tariff_product(at_mass,mag[[at]])
        if (negative[at]) negative_sum <- .tariff_sum(negative_sum,term) else
            positive_sum <- .tariff_sum(positive_sum,term)
        sign <- .tariff_cmp(positive_sum,negative_sum)
        num <- if (sign<0) .tariff_difference(negative_sum,positive_sum) else
            .tariff_difference(positive_sum,negative_sum)
        cv <- .cvar_ratio(num,tail)
        result <- list(var=threshold,cvar=if(sign<0) paste0("-",cv) else cv)
        if (detail) {
            result$tail_mass <- .tariff_text(tail)
            result$mass_at_var_used <- .tariff_text(at_mass)
        }
        result
    })
}

sourcing_concentration <- function(volumes,owners=NULL,upstream=NULL,volume_uom=NULL,target_uom=NULL) {
    .scm_calculate("sourcing.concentration", as.list(environment()), {
        if (!is.null(volume_uom) || !is.null(target_uom)) {
            .scm_require(!is.null(volume_uom) && setequal(names(volume_uom),names(volumes)),"ERR_UNIT_SCOPE")
            .p_id(target_uom)
            for(k in names(volumes)) {
                src <- .p_id(volume_uom[[k]])
                if(identical(src,target_uom)) next
                converted <- data_unit_convert(volumes[[k]],src,target_uom)
                .scm_require(converted$status=="OK","ERR_INCOMPATIBLE_BASIS")
                volumes[[k]] <- converted$value$qty
            }
        }
        volumes <- .p_map(volumes,.tariff_decimal)
        if (!is.null(owners)) {
            .scm_require(setequal(names(owners),names(volumes)))
            owner_routes <- .p_map(owners,function(k) stats::setNames(list(.tariff_decimal(1)),.p_id(k)))
        }
        if (!is.null(upstream)) {
            .scm_require(setequal(names(upstream),names(volumes)))
            upstream_routes <- .p_map(upstream,function(weights) {
                shares <- .p_map(weights,.tariff_decimal)
                .scm_require(.tariff_cmp(Reduce(.tariff_sum,shares,init=.tariff_decimal(0)),.tariff_decimal(1))==0,"ERR_UPSTREAM_WEIGHTS")
                shares
            })
        }
        total <- Reduce(.tariff_sum,volumes,init=.tariff_decimal(0))
        if (!any(total$d)) {
            list(status="UNDETERMINED",code="ZERO_VOLUME",shares=.p_map(NULL,identity),hhi=NULL)
        } else {
            concentration <- function(amounts) {
                shares <- lapply(amounts[.p_sort(names(amounts))],function(q) .service_fraction(q,total))
                squares <- lapply(amounts,function(q) .tariff_product(q,q))
                numerator <- Reduce(.tariff_sum,squares,init=.tariff_decimal(0))
                list(shares=shares,hhi=.service_fraction(numerator,.tariff_product(total,total)))
            }
            groups <- function(routes) {
                sums <- list()
                for (id in names(volumes)) {
                    for (node in names(routes[[id]])) {
                        q <- .tariff_product(volumes[[id]],routes[[id]][[node]])
                        sums[[node]] <- if(is.null(sums[[node]])) q else .tariff_sum(sums[[node]],q)
                    }
                }
                concentration(sums)
            }
            result <- concentration(volumes)
            if (!is.null(target_uom)) {
                result$basis <- target_uom
                result$total_volume <- .tariff_text(total)
            }
            if (!is.null(owners)) result$owner <- groups(owner_routes)
            if (!is.null(upstream)) result$upstream <- groups(upstream_routes)
            result
        }
    }, "fraction")
}

emissions_transport <- function(qty=NULL, unit_mass_kg=NULL, distance_km=NULL,
                                factor_kg_co2e_per_tkm=NULL, factor_id=NULL,
                                shipments=NULL, services=NULL, baseline=NULL) {
    inputs <- as.list(environment())
    vehicle <- !is.null(shipments) || !is.null(services) || !is.null(baseline)
    if (!vehicle) inputs <- inputs[c("qty","unit_mass_kg","distance_km","factor_kg_co2e_per_tkm","factor_id")]
    compute <- function() {
        if (!is.null(shipments) || !is.null(services) || !is.null(baseline)) {
            .scm_require(all(vapply(list(qty,unit_mass_kg,distance_km,factor_kg_co2e_per_tkm,factor_id),is.null,FALSE)),
                         "ERR_MIXED_TRANSPORT_BASIS")
            return(.fr_services(shipments,services,baseline))
        }
        .scm_require(!is.null(factor_kg_co2e_per_tkm) && is.character(factor_id) &&
                     length(factor_id) == 1 && nzchar(trimws(factor_id)), "ERR_MISSING_EMISSION_FACTOR")
        tkm <- .scm_nonnegative(qty) * .scm_nonnegative(unit_mass_kg) * .scm_nonnegative(distance_km)/1000
        factor <- factor_kg_co2e_per_tkm
        provenance <- list()
        if (is.list(factor)) {
            .scm_require(identical(factor$unit,"kgCO2e/tkm"), "ERR_FREIGHT_FACTOR_UNIT")
            fields <- c("source","version","quality","boundary","gwp_basis")
            record <- lapply(stats::setNames(fields,fields),function(k) .p_id(factor[[k]]))
            record$id <- factor_id
            record$unit <- factor$unit
            record$value <- .scm_text(.scm_nonnegative(factor$value))
            provenance <- list(factor=record, assessment_basis="supplied_factor_estimate")
            factor <- factor$value
        }
        c(list(tonne_km=.scm_text(tkm), kg_co2e=.scm_text(tkm*.scm_nonnegative(factor))),provenance)
    }
    .scm_calculate("emissions.transport", inputs, compute(),
                   list(tonne_km = "t.km", kg_co2e = "kg CO2e"),
                   if(vehicle) "The supplied factors and cargo measurements define the emissions boundary and service shares."
                   else "Single loaded leg; factor boundary supplied by the caller.")
}

service_repair_availability <- function(mtbf_hours, mttr_hours, model = "alternating_renewal", downtime_components = NULL, detail = FALSE, declared_system_boundary = NULL) {
    .scm_calculate("service.repair_availability", as.list(environment()), {
        .scm_require(identical(model, "alternating_renewal"), "ERR_ASSUMPTIONS")
        up <- .scm_nonnegative(mtbf_hours)
        down <- .scm_nonnegative(mttr_hours)
        .scm_require(.ec_bool(detail))
        extra <- if(detail) list(availability_basis="single_entity_stationary_time_fraction",network_sla_established=FALSE) else list()
        if(!is.null(downtime_components)) {
            .scm_require(is.list(downtime_components) || is.numeric(downtime_components))
            if(length(downtime_components))
                .scm_require(!is.null(names(downtime_components)) && all(nzchar(names(downtime_components))) && !anyDuplicated(names(downtime_components)))
            hours <- vapply(downtime_components,.scm_nonnegative,0.0)
            down <- down+sum(hours)
            extra <- c(extra,list(total_downtime_hours=.scm_text(down),
                          downtime_components=stats::setNames(lapply(hours,.scm_text),as.character(names(hours)))))
        }
        if(!is.null(declared_system_boundary)) {
            b <- declared_system_boundary
            .scm_require(is.list(b) && identical(b$scope,"single_entity") &&
                         all(c("included_in_mttr","excluded_effects") %in% names(b)), "ERR_AVAILABILITY_BOUNDARY")
            labels <- function(x) {
                .scm_require(is.list(x) || is.character(x),"ERR_AVAILABILITY_BOUNDARY")
                .p_sort(unname(vapply(x,.p_id,"")))
            }
            inc <- labels(b$included_in_mttr)
            exc <- labels(b$excluded_effects)
            added <- .p_sort(names(downtime_components))
            .scm_require(!anyDuplicated(c(inc,exc,added)),"ERR_DOWNTIME_OVERLAP")
            extra$entity_id <- .p_id(b$entity_id)
            extra$included_in_mttr <- as.list(inc)
            extra$excluded_effects <- as.list(exc)
            extra$additional_effects <- as.list(added)
            extra$network_sla_established <- FALSE
            extra$availability_basis <- "single_entity_stationary_time_fraction"
        }
        .scm_require(up+down > 0)
        c(list(availability = .scm_text(up/(up+down)), unavailability = .scm_text(down/(up+down))),extra)
    }, "fraction", "Stationary alternating up/down cycles.")
}

trade_evaluate_rules <- function(profile, sanction_hit = NULL, classification_known = NULL,
                                 license_required = NULL, license_valid = NULL, transaction = NULL,
                                 as_of = NULL, known_at = NULL) {
    if (is.list(profile)) return(.rule_calc("trade.evaluate_rules",as.list(environment()),
                               function() .trade_evidence(transaction,profile,as_of,known_at)))
    .scm_calculate("trade.evaluate_rules", as.list(environment()), {
        .scm_require(identical(profile, "SYNTHETIC_TRADE_1"), "ERR_UNSUPPORTED_PROFILE")
        facts <- list(sanction_hit, classification_known, license_required, license_valid)
        .scm_require(all(vapply(facts, function(x) is.null(x) ||
                                 (is.logical(x) && length(x) == 1 && !is.na(x)), FALSE)))
        outcome <- function(status, rule) list(status = status, triggered_rules = list(rule))
        if (isTRUE(sanction_hit)) outcome("BLOCK", "SYN-SANCTION")
        else if (is.null(sanction_hit)) outcome("UNDETERMINED", "SYN-SANCTION-UNKNOWN")
        else if (!isTRUE(classification_known)) outcome("UNDETERMINED", "SYN-CLASSIFICATION-UNKNOWN")
        else if (is.null(license_required)) outcome("UNDETERMINED", "SYN-LICENSE-SCOPE-UNKNOWN")
        else if (isTRUE(license_required) && !isTRUE(license_valid))
            outcome(if (is.null(license_valid)) "UNDETERMINED" else "BLOCK", "SYN-LICENSE")
        else outcome("PASS", "SYN-PASS")
    }, limits = "Synthetic test rules.")
}

emissions_product_footprint <- function(activities,required_segments,functional_units,profile=NULL,as_of=NULL,known_at=NULL) {
    inputs <- as.list(environment())
    compute <- function() {
        if (!is.null(profile)) {
            if (!.car_profile(profile,as_of,known_at)) return(.car_status())
            return(tryCatch(.car_product(activities,required_segments,functional_units,profile,as_of,known_at),
                            scm_carbon_block=function(e) list(status="BLOCK",code=e$code)))
        }
        units <- .scm_positive(functional_units)
        required <- unlist(required_segments,use.names=FALSE)
        .scm_require(length(required)>0 && !anyDuplicated(required))
        seen <- character()
        amounts <- list()
        for (r in .ec_named(activities)) {
            seg <- r$segment
            .scm_require(seg %in% required,"ERR_BOUNDARY")
            if (seg %in% seen) return(list(status="BLOCK",code="OVERLAPPING_BOUNDARY"))
            seen <- c(seen,seg)
            share <- .scm_nonnegative(r$allocation)
            .scm_require(share<=1)
            if (!is.null(r$activity) && !is.null(r$factor))
                amounts[[seg]] <- .scm_nonnegative(r$activity)*.scm_nonnegative(r$factor)*share
        }
        missing <- sort(setdiff(required,names(amounts)),method="radix")
        total <- sum(unlist(amounts))
        list(status=if(length(missing)) "PARTIAL" else "OK", kg_co2e=.scm_text(total),
             per_unit=if(!length(missing)) .scm_text(total/units),missing_segments=as.list(missing),
             segments=lapply(amounts,.scm_text))
    }
    .scm_calculate("emissions.product_footprint",inputs,compute(),"kg CO2e")
}

emissions_scope_allocate <- function(activities,rules=NULL,profile=NULL,as_of=NULL,known_at=NULL) {
    inputs <- as.list(environment())
    if(!is.null(profile)) return(.scm_calculate("emissions.scope_allocate",inputs,{
        if(!.car_profile(profile,as_of,known_at)) .car_status() else {
            .p_check(!length(rules),"ERR_SCOPING_RULES")
            .car_corporate(activities,profile,as_of,known_at)
        }
    },"kg CO2e"))
    .scm_calculate("emissions.scope_allocate",inputs,{
        totals <- unknown <- list()
        for (r in .ec_named(activities)) {
            cat <- rules[[r$kind]]
            if (is.null(cat) || !is.character(cat) || !nzchar(cat) || is.null(r$kg_co2e)) {
                unknown <- c(unknown,list(r$id))
                next
            }
            old <- totals[[cat]]
            totals[[cat]] <- (if(is.null(old)) 0 else old)+.scm_nonnegative(r$kg_co2e)
        }
        list(status=if(length(unknown)) "REVIEW" else "OK",categories=lapply(totals,.scm_text),unknown=unknown)
    },"kg CO2e")
}

emissions_scenario_compare <- function(plans,baseline,shadow_price_per_tonne,profile=NULL,as_of=NULL,known_at=NULL) {
    inputs <- as.list(environment())
    if(!is.null(profile)) return(.scm_calculate("emissions.scenario_compare",inputs,{
        if(!.car_profile(profile,as_of,known_at)) .car_status() else .car_compare(plans,baseline,shadow_price_per_tonne,profile)
    }))
    .scm_calculate("emissions.scenario_compare",inputs,{
        rows <- .ec_named(plans)
        .scm_require(baseline %in% names(rows))
        b <- rows[[baseline]]
        price <- .scm_nonnegative(shadow_price_per_tonne)
        comparisons <- excluded <- list()
        for (r in rows) {
            if (!identical(r$functional_unit,b$functional_unit) || !isTRUE(r$complete) || !isTRUE(b$complete)) {
                excluded <- c(excluded,list(r$id))
                next
            }
            delta <- function(k) .scm_nonnegative(r[[k]])-.scm_nonnegative(b[[k]])
            emissions <- delta("kg_co2e")
            comparisons[[r$id]] <- list(kg_co2e_delta=.scm_text(emissions),cost_delta=.scm_text(delta("cost")),
                     actual_carbon_cost_delta=.scm_text(delta("actual_carbon_cost_included")),
                     shadow_cost_delta=.scm_text(emissions*price/1000))
        }
        list(status=if(length(excluded)) "PARTIAL" else "OK",comparisons=comparisons,excluded=excluded)
    })
}

emissions_transport_chain <- function(elements, reporting=NULL) {
    inputs <- as.list(environment())
    compute <- function(elements,raw=FALSE) {
        rows <- .ec_named(elements)
        .scm_require(length(rows)>0)
        seen <- missing <- character()
        details <- structure(list(),names=character())
        upstream <- operation <- .q(0)
        fields <- list(vehicle=c("loaded_km","empty_km","loaded_energy_per_km","empty_energy_per_km",
                                 "shipment_tkm","total_tkm"),hub=c("energy","shipment_t","total_t"),
                       intensity="shipment_tkm")
        for (key in names(rows)) {
            r <- rows[[key]]
            .scm_require(is.character(r$activity_id) && length(r$activity_id)==1L && nzchar(r$activity_id))
            if (r$activity_id %in% seen) return(list(status="BLOCK",code="OVERLAPPING_ACTIVITY"))
            seen <- c(seen,r$activity_id)
            kind <- r$kind
            .scm_require(length(kind)==1L && kind %in% names(fields))
            needed <- c(fields[[kind]],"unit","factor_unit","wtt_factor","ttw_factor","factor_id")
            if(any(vapply(r[needed],is.null,FALSE))) {missing <- c(missing,key); next}
            .scm_require(is.character(r$factor_id) && length(r$factor_id)==1L && nzchar(r$factor_id))
            if(!identical(r$unit,r$factor_unit) ||
               !(r$unit %in% (if(kind=="intensity") "TKM" else c("L","KWH"))))
                return(list(status="BLOCK",code="FACTOR_UNIT_MISMATCH"))
            x <- lapply(r[fields[[kind]]],.q_nonnegative)
            if(kind=="vehicle") {
                energy <- .q_plus(.q_mul(x$loaded_km,x$loaded_energy_per_km),
                                  .q_mul(x$empty_km,x$empty_energy_per_km))
                share <- .q_div(x$shipment_tkm,x$total_tkm)
            } else if(kind=="hub") {
                energy <- x$energy
                share <- .q_div(x$shipment_t,x$total_t)
            } else {
                energy <- x$shipment_tkm
                share <- .q(1)
            }
            .scm_require(.q_cmp(share,.q(1))<=0,"ERR_ALLOCATION")
            allocated <- .q_mul(energy,share)
            wtt <- .q_mul(allocated,.q_nonnegative(r$wtt_factor))
            ttw <- .q_mul(allocated,.q_nonnegative(r$ttw_factor))
            upstream <- .q_plus(upstream,wtt)
            operation <- .q_plus(operation,ttw)
            details[[key]] <- list(factor_id=r$factor_id,allocated_activity=.q_text(allocated),unit=r$unit,
                                   kg_wtt=.q_text(wtt),kg_ttw=.q_text(ttw),kg_wtw=.q_text(.q_plus(wtt,ttw)))
        }
        subtotal <- .q_plus(upstream,operation)
        if(raw) return(list(subtotal=subtotal,missing=as.list(missing),elements=details))
        total <- .q_text(subtotal)
        list(status=if(length(missing)) "PARTIAL" else "OK",known_kg_wtw=total,
             kg_wtt=if(!length(missing)) .q_text(upstream),kg_ttw=if(!length(missing)) .q_text(operation),
             kg_wtw=if(!length(missing)) total,missing=as.list(missing),elements=details)
    }
    .scm_calculate("emissions.transport_chain",inputs,
        if(is.null(reporting)) compute(elements) else .freight_output(elements,reporting,compute),"kg CO2e",
        c("Factors must cover disjoint upstream energy and operational emissions on the same GWP basis.",
          "The activity inventory, factor representativeness and service boundary are supplied externally."))
}
