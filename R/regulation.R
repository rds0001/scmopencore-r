trade_cbam <- function(quantity, specific_emissions, free_allocation, annual_reference_price, credits,
                       in_scope, evidence_complete, import_year, known_at, cash_price = NULL, unit = "T", annual_scope = NULL) {
    inputs <- as.list(environment())
    compute <- function() {
        date <- .scm_day(known_at)
        .scm_require(.ec_day(import_year) == import_year && unit %in% c("T","MWH"))
        .scm_require(all(vapply(list(in_scope,evidence_complete), function(x) is.null(x) || .ec_bool(x), FALSE)))
        if (import_year < 2026 || identical(in_scope,FALSE)) return(list(status="NOT_APPLICABLE"))
        if (date < as.Date("2026-11-19") || import_year > as.integer(format(date,"%Y")) ||
            is.null(in_scope) || !isTRUE(evidence_complete))
            return(list(status="UNDETERMINED",code="EVIDENCE_OR_VERSION_MISSING"))
        if (!is.null(annual_scope)) {
            a <- do.call(trade_cbam_scope,c(annual_scope,list(import_year=import_year,known_at=known_at)))
            selected <- a$value$import_entry
            if (!is.null(selected) && (!identical(unit,selected$unit) ||
                (!is.null(quantity) && .q_cmp(.q_nonnegative(quantity),.q_nonnegative(selected$qty))!=0)))
                return(list(status="BLOCK",code="IMPORT_ENTRY_MISMATCH"))
            if(!is.null(selected) && is.list(free_allocation)) {
                good <- free_allocation$good
                if(isTRUE(good$verified) && !is.null(good$known_from) && .scm_day(good$known_from)<=date) {
                    if(!.cbam_matches_entry(selected,good$commodity_code))
                        return(list(status="BLOCK",code="IMPORT_ENTRY_MISMATCH"))
                }
            }
            if (a$status!="IN_SCOPE") return(list(status=a$status,annual_scope=a$value))
        }
        allocation_trace <- NULL
        if (is.list(free_allocation) && !is.null(free_allocation)) {
            tx <- free_allocation
            if (!isTRUE(tx$import_year==import_year) || !identical(tx$unit,unit) ||
                (!is.null(quantity) && .q_cmp(.q_nonnegative(quantity),.q_nonnegative(tx$quantity))!=0) ||
                (!is.null(annual_scope) && !identical(tx$transaction_id,annual_scope$transaction_id)))
                return(list(status="BLOCK",code="IMPORT_ENTRY_MISMATCH"))
            assessment <- trade_cbam_free_allocation(tx,known_at)
            if (assessment$status!="OK") return(list(status=assessment$status,code=assessment$value$code))
            allocation_trace <- assessment$value$trace
            free_allocation <- assessment$value$free_allocation
            if (identical(allocation_trace$mode,"default")) {
                good <- tx$good
                emission <- trade_cbam_default(good$country_table,good$commodity_code,import_year,known_at)
                published <- emission$value$specific_emissions
                if (!is.null(specific_emissions) &&
                    .q_cmp(.q_nonnegative(specific_emissions),.q_nonnegative(published))!=0)
                    return(list(status="BLOCK",code="DEFAULT_INTENSITY_MISMATCH"))
                specific_emissions <- published
            }
        }
        if (any(vapply(list(quantity,specific_emissions,free_allocation,credits),is.null,FALSE)))
            return(list(status="UNDETERMINED",code="PARAMETER_MISSING"))
        amount <- .q_nonnegative(quantity)
        intensity <- .q_nonnegative(specific_emissions)
        free <- .q_nonnegative(free_allocation)
        credit_trace <- NULL
        if (is.list(credits) && !is.null(names(credits)) && any(c("claims","origin","emissions_basis") %in% names(credits))) {
            verified <- tryCatch(.cr_qualified(credits,unit,date,import_year,if(!is.null(allocation_trace)) tx$good),
                                 scm_credit_evidence=function(e) list(status=e$status,code=e$code))
            if (!is.null(verified$status)) return(verified)
            credits <- verified$rows
            credit_trace <- verified$trace
            if(!is.null(annual_scope) && !is.null(selected) && !.cbam_matches_entry(selected,credit_trace$commodity_code))
                return(list(status="BLOCK",code="IMPORT_ENTRY_MISMATCH"))
        }
        gross <- .q_mul(amount,intensity)
        scopes <- character()
        numerator <- part_intensity <- .q(0)
        for (r in .ec_named(credits)) {
            scope <- r$scope
            .scm_require(is.character(scope) && length(scope) == 1L && nzchar(scope) &&
                         r$mode %in% c("actual","default"))
            if (scope %in% scopes || "total" %in% scopes || (scope == "total" && length(scopes)))
                return(list(status="BLOCK",code="OVERLAPPING_CREDIT_SCOPE"))
            scopes <- c(scopes,scope)
            if (is.null(r$price)) return(list(status="UNDETERMINED",code="CREDIT_PRICE_MISSING"))
            price <- .q_nonnegative(r$price)
            if (r$mode == "default") {
                if (is.null(r$specific_emissions))
                    return(list(status="UNDETERMINED",code="CREDIT_INTENSITY_MISSING"))
                part <- .q_nonnegative(r$specific_emissions)
                if (scope == "total" && .q_cmp(part,intensity) != 0)
                    return(list(status="BLOCK",code="CREDIT_INTENSITY_CONFLICT"))
                part_intensity <- .q_plus(part_intensity,part)
                price <- .q_mul(price,part)
            }
            numerator <- .q_plus(numerator,.q_mul(amount,price))
        }
        if (.q_cmp(part_intensity,intensity) > 0) return(list(status="BLOCK",code="CREDIT_INTENSITY_CONFLICT"))
        if (length(scopes) && is.null(annual_reference_price))
            return(list(status="UNDETERMINED",code="REFERENCE_PRICE_MISSING"))
        credit <- .q(0)
        if (length(scopes)) {
            ref <- .q_nonnegative(annual_reference_price)
            .scm_require(ref[1] > 0)
            credit <- .q_div(numerator,ref)
        }
        net <- .q_plus(.q_plus(gross,free,-1),credit,-1)
        if (net[1] < 0) net <- .q(0)
        cash <- if (!is.null(cash_price)) .q_text(.q_mul(net,.q_nonnegative(cash_price)))
        result <- list(gross_certificates=.q_text(gross),credit_certificates=.q_text(credit),
             free_allocation=.q_text(free),net_certificates=.q_text(net),cash_cost=cash)
        if (!is.null(credit_trace)) result$credit_trace <- credit_trace
        if (!is.null(allocation_trace)) result$allocation_trace <- allocation_trace
        result
    }
    .scm_calculate("trade.cbam",inputs,compute(),
       list(gross_certificates="tCO2e",credit_certificates="certificates",net_certificates="certificates",cash_cost="EUR"),
       c("Qualified classifications and evidence are supplied by the caller.",
         "EU 2026/2498 Article 7, as published on 2026-11-16; cash uses a separate scenario price."))
}

.rule_gate <- function(transaction, profile, as_of, known_at) {
    needed <- c("id","version","source","valid_from","known_from","scope")
    if (!all(vapply(profile[needed], function(x) length(x)>0 && !identical(x,""),FALSE)))
        return(list(status="UNDETERMINED",code="PROFILE_INCOMPLETE"))
    for (period in list(c(as_of,"valid_from","valid_to"),c(known_at,"known_from","known_to"))) {
        day <- .scm_day(period[1])
        lo <- .scm_day(profile[[period[2]]])
        hi <- profile[[period[3]]]
        if (!is.null(hi)) {hi <- .scm_day(hi); .scm_require(hi>lo,"ERR_INTERVAL")}
        if (day<lo || (!is.null(hi) && day>=hi))
            return(list(status="UNDETERMINED",code="PROFILE_OUTSIDE_WINDOW"))
    }
    for (k in names(profile$scope)) {
        if (is.null(transaction[[k]])) return(list(status="UNDETERMINED",code="SCOPE_UNKNOWN"))
        if (!identical(transaction[[k]],profile$scope[[k]])) return(list(status="NOT_APPLICABLE",code="SCOPE_MISMATCH"))
    }
    NULL
}

.rule_calc <- function(id,inputs,fn,limits=character()) {
    gate <- function() {
        verdict <- .rule_gate(inputs$transaction,inputs$profile,inputs$as_of,inputs$known_at)
        if (!is.null(verdict)) verdict else fn()
    }
    .scm_calculate(id,inputs,gate(),limits=limits)
}

.customs_valuation <- function(transaction) {
    valuation <- transaction$valuation
    currency <- .p_id(transaction$currency)
    base <- invoice <- .tariff_decimal(valuation$invoice_value)
    embedded <- .tariff_decimal(0)
    rows <- .p_named(valuation$components)
    trace <- stats::setNames(list(),character())
    for (id in .p_sort(names(rows))) {
        row <- rows[[id]]
        treatment <- row$treatment
        if (!is.character(treatment) || length(treatment)!=1L ||
            !treatment %in% c("embedded","addition","excluded"))
            return(list(status="UNDETERMINED",code="VALUATION_TREATMENT_UNKNOWN"))
        if ("currency" %in% names(row) && !identical(row$currency,currency))
            return(list(status="UNDETERMINED",code="VALUATION_CURRENCY_MISMATCH"))
        amount <- .tariff_decimal(row$amount)
        if (treatment=="embedded") embedded <- .tariff_sum(embedded,amount)
        added <- if (treatment=="addition") amount else .tariff_decimal(0)
        base <- .tariff_sum(base,added)
        trace[[id]] <- list(treatment=treatment,value_added=.tariff_text(added))
    }
    .scm_require(.tariff_cmp(embedded,invoice)<=0,"ERR_EMBEDDED_VALUATION")
    if ("customs_value" %in% names(transaction) &&
        .tariff_cmp(.tariff_decimal(transaction$customs_value),base)!=0)
        return(list(status="REVIEW",code="CUSTOMS_VALUE_MISMATCH"))
    list(customs_value=.tariff_text(base),valuation_components=trace)
}

trade_customs_cost <- function(transaction,profile,as_of,known_at) {
    .rule_calc("trade.customs_cost",as.list(environment()),function() {
        if ("measure_type" %in% names(profile)) {
            kinds <- list(ad_valorem="ad_valorem",specific="specific_per_unit",
                          compound=c("ad_valorem","specific_per_unit"))
            kind <- profile$measure_type
            if (!is.character(kind) || length(kind)!=1L || !kind %in% names(kinds))
                return(list(status="UNDETERMINED",code="UNSUPPORTED_TARIFF_MEASURE"))
            .scm_require(setequal(kinds[[kind]],intersect(names(profile),kinds$compound)),"ERR_TARIFF_RATE")
        }
        .scm_require(!is.null(profile$ad_valorem)||!is.null(profile$specific_per_unit),"ERR_TARIFF_RATE")
        trace <- list()
        declared <- transaction$customs_value
        if ("valuation" %in% names(transaction)) {
            trace <- .customs_valuation(transaction)
            if (!is.null(trace$status)) return(trace)
            declared <- trace$customs_value
        }
        threshold <- profile$value_threshold
        if (!is.null(threshold)) {
            currency <- threshold$currency
            op <- threshold$comparison
            .scm_require(is.character(currency) && length(currency)==1L && grepl("^[A-Z]{3}$",currency) &&
                         is.character(op) && length(op)==1L && op %in% c("lt","le","ge","gt"),"ERR_TARIFF_THRESHOLD")
            bound <- .tariff_decimal(threshold$amount)
            if (!identical(transaction$currency,currency) || is.null(declared))
                return(list(status="UNDETERMINED",code="THRESHOLD_VALUE_OR_CURRENCY_MISSING"))
            base <- .tariff_decimal(declared)
            delta <- .tariff_cmp(base,bound)
            met <- switch(op,lt=delta<0,le=delta<=0,ge=delta>=0,gt=delta>0)
            trace$value_threshold <- list(amount=.tariff_text(bound),currency=currency,comparison=op,
                                          customs_value=.tariff_text(base),met=met)
            if (!met) return(c(list(status="NOT_APPLICABLE",code="OUTSIDE_VALUE_THRESHOLD",profile_id=profile$id),trace))
        }
        q0 <- function(x) if(is.null(x)) .tariff_decimal("0") else .tariff_decimal(x)
        rate <- q0(profile$ad_valorem)
        specific <- q0(profile$specific_per_unit)
        if (any(specific$d!=0L) && (is.null(profile$unit)||!identical(profile$unit,transaction$unit)))
            return(list(status="UNDETERMINED",code="TARIFF_UNIT_MISSING"))
        status <- "OK"
        if (!is.null(profile$preferential_rate)) {
            if (isTRUE(transaction$preference_proven)) rate <- .tariff_decimal(profile$preferential_rate)
            else if (!identical(transaction$preference_proven,FALSE)) status <- "REVIEW"
        }
        ad <- .tariff_product(.tariff_decimal(declared),rate)
        fixed <- .tariff_product(specific,.tariff_decimal(transaction$quantity))
        low <- q0(profile$min_duty)
        duty <- .tariff_sum(ad,fixed)
        if (.tariff_cmp(duty,low)<0) duty <- low
        if (!is.null(profile$max_duty)) {
            high <- .tariff_decimal(profile$max_duty)
            .scm_require(.tariff_cmp(low,high)<=0)
            if (.tariff_cmp(duty,high)>0) duty <- high
        }
        if (any(c("payment_profile","recoverable_tax") %in% names(transaction)) && status=="OK") {
            settlement <- .settle_import(transaction,declared,.q(.tariff_text(duty)))
            if (!is.null(settlement$status)) return(settlement)
            trace$settlement <- settlement
        }
        c(list(status=status,ad_valorem_duty=.tariff_text(ad),specific_duty=.tariff_text(fixed),duty=.tariff_text(duty),profile_id=profile$id),trace)
    },"Cost for a supplied, qualified tariff measure and valuation basis.")
}

trade_origin <- function(transaction,profile,as_of,known_at) {
    if (identical(profile,"EU_UK_TCA_ELECTRICAL_2025")) {
        return(.scm_calculate("trade.origin",as.list(environment()),
                              .origin_electrical(transaction,as_of,known_at)))
    }
    .rule_calc("trade.origin",as.list(environment()),function() {
        extra <- list()
        if (profile$kind=="max_nonorigin_share") {
            if (is.null(transaction$nonorigin_value)||is.null(transaction$ex_works_price))
                return(list(status="UNDETERMINED",code="VALUE_BASIS_MISSING"))
            base <- .q_nonnegative(transaction$ex_works_price)
            share <- .q_div(.q_nonnegative(transaction$nonorigin_value),base)
            limit <- .q_nonnegative(profile$limit)
            .scm_require(.q_cmp(limit,.q(1))<=0)
            ok <- .q_cmp(share,limit)<=0
            extra$nonorigin_share <- .q_text(share)
        } else if (profile$kind=="tariff_change") {
            digits <- profile$digits
            .scm_require(digits %in% c(2,4,6))
            input <- transaction$nonorigin_codes
            out <- transaction$output_code
            if (is.null(input)||is.null(out)) return(list(status="UNDETERMINED",code="CLASSIFICATION_MISSING"))
            codes <- c(list(out),input)
            .scm_require(all(vapply(codes,function(x) is.character(x) && grepl("^[0-9]+$",x) &&
                                    nchar(x)>=digits,FALSE)))
            ok <- !any(substr(unlist(input),1,digits)==substr(out,1,digits))
        } else if (profile$kind=="processing") {
            if (is.null(transaction$completed_steps)) return(list(status="UNDETERMINED",code="PROCESS_EVIDENCE_MISSING"))
            ok <- all(unlist(profile$required_steps) %in% unlist(transaction$completed_steps))
        } else return(list(status="UNDETERMINED",code="UNSUPPORTED_ORIGIN_RULE"))
        c(list(status=if(ok) "PASS" else "FAIL",qualifies=ok),extra)
    })
}

trade_due_diligence <- function(transaction,profile,as_of,known_at) {
    .rule_calc("trade.due_diligence",as.list(environment()),function() {
        if (identical(profile$kind,"corrective_actions"))
            return(.remediation_assess(transaction,profile,as_of,known_at))
        .scm_require(profile$kind %in% c("records","plots"),"ERR_PROFILE_KIND")
        required <- unlist(profile$required_records)
        .scm_require(length(required)>0 && !anyDuplicated(required))
        missing <- failed <- character()
        for (k in required) {
            v <- transaction$records[[k]]
            .scm_require(is.null(v)||.ec_bool(v))
            if (is.null(v)) missing <- c(missing,k)
            if (identical(v,FALSE)) failed <- c(failed,k)
        }
        geometry <- structure(list(),names=character())
        if (profile$kind=="plots") {
            if (!is.null(profile$geometry_detail)) .scm_require(.ec_bool(profile$geometry_detail))
            linked <- unlist(transaction$required_plot_ids)
            if (!length(linked)) missing <- c(missing,"lot_plot_links")
            plots <- .ec_named(transaction$plots)
            for (k in linked) {
                r <- plots[[k]]
                geometry[[k]] <- "UNDETERMINED"
                if (!length(r$coordinates) || (!is.null(r$known_from) &&
                    .scm_day(r$known_from)>.scm_day(known_at))) {missing <- c(missing,k); next}
                p <- lapply(r$coordinates,function(point) vapply(point,.scm_num,0.0))
                valid <- all(lengths(p)==2) && all(vapply(p,function(z) abs(z[1])<=180 && abs(z[2])<=90,FALSE))
                if (is.null(r$geometry)) {
                    missing <- c(missing,paste0(k,".geometry_type"))
                    if (!valid) {
                        failed <- c(failed,k)
                        geometry[[k]] <- "BLOCK"
                    }
                    next
                }
                if (identical(r$geometry,"Polygon")) {
                    valid <- valid && length(p)>=4 && identical(p[[1]],p[[length(p)]])
                    if (valid) {
                        ring <- do.call(rbind,p)
                        if(any(abs(diff(ring[,1]))>180)) {
                            missing <- c(missing,paste0(k,".antimeridian_review"))
                            next
                        }
                        valid <- .eudr_simple_ring(ring)
                    }
                } else if (identical(r$geometry,"Point")) {
                    valid <- valid && length(p)==1L
                    if (is.null(r$polygon_required)) missing <- c(missing,paste0(k,".geometry_requirement"))
                    else valid <- valid && identical(r$polygon_required,FALSE)
                } else valid <- FALSE
                if (!valid) {
                    failed <- c(failed,k)
                    geometry[[k]] <- "BLOCK"
                } else if (!(paste0(k,".geometry_requirement") %in% missing)) geometry[[k]] <- "PASS"
            }
        }
        result <- list(status=if(length(failed)) "BLOCK" else if(length(missing)) "UNDETERMINED" else "PASS",
             failed=as.list(sort(unique(failed),method="radix")),missing=as.list(sort(unique(missing),method="radix")))
        if(profile$kind=="plots" && isTRUE(profile$geometry_detail)) result$plot_geometry <- geometry
        result
    })
}

trade_product_restrictions <- function(transaction,profile,as_of,known_at) {
    .rule_calc("trade.product_restrictions",as.list(environment()),function() {
        kind <- profile$kind
        if (kind=="reach_article_33_recipient") return(.reach_recipient_screen(transaction,as_of,known_at))
        if (kind=="ppwr_packaging_metals") return(.ppwr_metals(transaction,as_of,known_at))
        if (kind=="ppwr_food_contact_pfas") return(.ppwr_pfas(transaction,as_of,known_at))
        if (kind=="rohs_annex_ii") return(.rohs_screen(transaction,as_of,known_at))
        if (kind=="forced_labour_decision") {
            at <- .scm_day(as_of)
            cut <- .scm_day(known_at)
            if (at<as.Date("2027-12-14")) return(list(status="NOT_APPLICABLE",code="PRODUCT_PROHIBITION_NOT_YET_APPLICABLE"))
            if (!isTRUE(transaction$market_action %in% c("place_eu","make_available_eu","export_eu")))
                return(list(status="UNDETERMINED",code="MARKET_ACTION_REVIEW"))
            if (!.eudr_text(transaction$product_id)) return(list(status="UNDETERMINED",code="PRODUCT_ID_MISSING"))
            active <- withdrawn <- uncertain <- character()
            rows <- if (is.null(transaction$authority_decisions)) list() else .p_named(transaction$authority_decisions)
            for (key in .p_sort(names(rows))) {
                r <- rows[[key]]
                if (.scm_day(r$known_from)>cut || .scm_day(r$effective_from)>at ||
                    !identical(r$product_id,transaction$product_id)) next
                .scm_require(is.null(r$scope_match) || .ec_bool(r$scope_match))
                if (identical(r$scope_match,FALSE)) next
                if (!isTRUE(r$scope_match) || !isTRUE(r$verified) || !.eudr_text(r$authority) || !.eudr_text(r$source_ref)) {
                    uncertain <- c(uncertain,key)
                    next
                }
                w <- r$withdrawal
                if (!is.null(w) && .scm_day(w$known_from)<=cut && .scm_day(w$effective_from)<=at) {
                    .scm_require(.scm_day(w$effective_from)>=.scm_day(r$effective_from))
                    if (isTRUE(w$verified) && .eudr_text(w$source_ref) && identical(w$authority,r$authority)) {
                        withdrawn <- c(withdrawn,key)
                        next
                    }
                }
                active <- c(active,key)
            }
            if (length(active)) return(list(status="BLOCK",code="ACTIVE_AUTHORITY_DECISION",decisions=as.list(active)))
            if (length(uncertain)) return(list(status="UNDETERMINED",code="AUTHORITY_EVIDENCE_INCOMPLETE",decisions=as.list(uncertain)))
            if (length(withdrawn)) return(list(status="REVIEW",code="DECISION_WITHDRAWN_CHECK_ARTICLE_3",decisions=as.list(withdrawn)))
            return(list(status="UNDETERMINED",code="NO_MATCHING_AUTHORITY_DECISION"))
        }
        if (kind %in% c("espr_passport","battery_passport")) return(.passport_assess(transaction,profile,as_of,known_at))
        if (kind %in% c("material_limit","article_disclosure")) {
            basis <- if(kind=="material_limit") "homogeneous_material" else "article"
            if (!identical(profile$reference_basis,basis) || !identical(transaction$reference_basis,basis) ||
                !identical(transaction$substance,profile$substance))
                return(list(status="UNDETERMINED",code="MATERIAL_BASIS_MISMATCH"))
            if (is.null(transaction$substance_mass)||is.null(transaction$basis_mass))
                return(list(status="UNDETERMINED",code="MASS_EVIDENCE_MISSING"))
            conc <- .q_div(.q_nonnegative(transaction$substance_mass),.q_nonnegative(transaction$basis_mass))
            limit <- .q_nonnegative(profile$limit_fraction)
            .scm_require(.q_cmp(conc,.q(1))<=0 && .q_cmp(limit,.q(1))<=0)
            above <- .q_cmp(conc,limit)>0
            status <- "PASS"
            if (above && kind=="material_limit") {
                valid <- if(isTRUE(transaction$exemption)) transaction$exemption_valid else transaction$exemption
                .scm_require(is.null(valid)||.ec_bool(valid))
                status <- if(isTRUE(valid)) "PASS" else if(identical(valid,FALSE)) "BLOCK" else "UNDETERMINED"
            } else if(above && !isTRUE(transaction$information_delivered)) status <- "REVIEW"
            return(list(status=status,concentration=.q_text(conc),above_limit=above))
        }
        if (kind=="passport") {
            required <- unlist(profile$required_fields)
            .scm_require(is.character(required) && length(required)>0 && all(nzchar(required)) && !anyDuplicated(required) &&
                         !is.null(profile$product_specific_act) && nzchar(profile$product_specific_act))
            types <- profile$field_types
            .scm_require((is.null(transaction$fields) || is.list(transaction$fields) || !is.null(names(transaction$fields))) &&
                (is.null(types) || (is.list(types) && (!length(types) || !is.null(names(types))) &&
                 all(names(types) %in% required) && all(vapply(types,function(t)
                     is.character(t) && length(t)==1L && t %in% c("string","number","integer","boolean"),FALSE)))),"ERR_PASSPORT_SCHEMA")
            missing <- required[vapply(required,function(k) is.null(transaction$fields[[k]])||
                                      identical(transaction$fields[[k]],""),FALSE)]
            invalid <- Filter(function(k) {
                v <- transaction$fields[[k]]
                numeric_value <- is.numeric(v) && length(v)==1L && is.finite(v)
                !switch(types[[k]], boolean=.ec_bool(v),string=is.character(v) && length(v)==1L && !is.na(v),
                        number=numeric_value,integer=numeric_value && v==trunc(v))
            },setdiff(names(types),missing))
            return(list(status=if(length(invalid)) "BLOCK" else if(length(missing)) "UNDETERMINED" else "PASS",
                assessment_scope="passport_fields",product_conformity="NOT_ASSESSED",
                missing_fields=as.list(sort(missing,method="radix")),invalid_fields=as.list(sort(invalid,method="radix"))))
        }
        if(kind=="eee_weight") return(.eee_weight(transaction,as_of,known_at))
        if(kind=="epr_mass") {
            total <- .q(0)
            for (r in .ec_named(transaction$events)) {
                .scm_require(r$kind %in% c("placed","return") && identical(r$unit,"KG"))
                total <- .q_plus(total,.q_nonnegative(r$qty),if(r$kind=="placed") 1 else -1)
            }
            .scm_require(total[1]>=0,"ERR_NEGATIVE_NET_MASS")
            return(list(net_mass_kg=.q_text(total),fee=.q_text(.q_mul(total,.q_nonnegative(profile$fee_per_kg)))))
        }
        list(status="UNDETERMINED",code="UNSUPPORTED_PRODUCT_RULE")
    })
}

.trade_evidence <- function(transaction,profile,as_of,known_at) {
    if (identical(profile$kind,"screening_table")) return(.screen_rules(transaction,profile))
    required <- unlist(profile$required_facts)
    .scm_require(length(required)>0 && !anyDuplicated(required))
    facts <- transaction$facts[required]
    names(facts) <- required
    .scm_require(all(vapply(facts,function(x) is.null(x)||.ec_bool(x),FALSE)))
    failed <- required[vapply(facts,identical,FALSE,y=FALSE)]
    missing <- required[vapply(facts,is.null,FALSE)]
    verdict <- function() list(status=if(length(failed)) "BLOCK" else if(length(missing)) "UNDETERMINED" else "PASS",
                               failed=as.list(sort(unique(failed),method="radix")),missing=as.list(sort(unique(missing),method="radix")))
    if(profile$kind=="sanctions_evidence") return(verdict())
    .scm_require(profile$kind=="licence_evidence","ERR_PROFILE_KIND")
    available <- NULL
    licence <- transaction$licence
    if(is.null(transaction$licence_required)) missing <- c(missing,"licence_requirement")
    else if(isTRUE(transaction$licence_required)) {
        if(is.null(licence)) missing <- c(missing,"licence")
        else if(is.null(licence$known_from) || .scm_day(licence$known_from)>.scm_day(known_at))
            missing <- c(missing,"licence_visibility")
        else {
            .scm_require(nzchar(licence$id) && length(licence$scope)>0)
            if(isTRUE(licence$revoked)) failed <- c(failed,"revocation")
            else if(!identical(licence$revoked,FALSE)) missing <- c(missing,"revocation")
            if(.scm_day(as_of)<.scm_day(licence$valid_from)||.scm_day(as_of)>=.scm_day(licence$valid_to))
                failed <- c(failed,"licence_date")
            for (k in names(licence$scope)) {
                if(is.null(transaction[[k]])) missing <- c(missing,k)
                else if(!identical(transaction[[k]],licence$scope[[k]])) failed <- c(failed,k)
            }
            if(is.null(licence$quantity_limit)||is.null(transaction$prior_usage)) missing <- c(missing,"quantity_scope")
            else {
                used <- .q(0)
                for(r in .ec_named(transaction$prior_usage)) {
                    if (identical(r$licence_id,licence$id) && .scm_day(r$day)<=.scm_day(as_of) &&
                        .scm_day(r$known_from)<=.scm_day(known_at)) used <- .q_plus(used,.q_nonnegative(r$qty))
                }
                available <- .q_plus(.q_nonnegative(licence$quantity_limit),used,-1)
                if(available[1]<0) failed <- c(failed,"licence_quantity")
                else if(is.null(transaction$qty)) missing <- c(missing,"request_quantity")
                else if(.q_cmp(.q_nonnegative(transaction$qty),available)>0) failed <- c(failed,"licence_quantity")
            }
        }
    } else .scm_require(identical(transaction$licence_required,FALSE))
    c(verdict(),list(remaining_before_request=if(!is.null(available)) .q_text(available)))
}

trade_cbam_scope <- function(importer,transaction_id,entries,annual_complete,import_year,known_at) {
    inputs <- as.list(environment())
    compute <- function() {
        known <- .scm_day(known_at)
        if (import_year!=2026) return(list(status="UNDETERMINED",code="UNSUPPORTED_THRESHOLD_YEAR"))
        .scm_require(.ec_bool(annual_complete) && is.character(importer) && nzchar(importer))
        visible <- .ec_named(Filter(function(r) identical(r$importer,importer) &&
            .scm_day(r$known_from)<=known && .scm_day(r$import_date)<=known &&
            as.integer(format(.scm_day(r$import_date),"%Y"))==import_year,entries))
        if (!(transaction_id %in% names(visible)))
            return(list(status="UNDETERMINED",code="IMPORT_NOT_VISIBLE"))
        ordinary <- c("cement","iron_steel","aluminium","fertilisers")
        benchmarks <- NULL
        mass <- .q(0)
        for (r in visible) {
            .scm_require(r$sector %in% c(ordinary,"electricity","hydrogen"),"ERR_UNQUALIFIED_SECTOR")
            .scm_require(identical(r$unit,if(r$sector=="electricity") "MWH" else "T"),"ERR_UNIT")
            if("commodity_code" %in% names(r)) {
                if(is.null(benchmarks)) benchmarks <- .cbam_benchmark_table()
                sector <- .cbam_benchmark_sector(r$commodity_code,benchmarks)
                if(is.null(sector)) return(list(status="UNDETERMINED",code="CN_SECTOR_UNQUALIFIED",entry_id=r$id))
                if(!identical(r$sector,sector)) return(list(status="BLOCK",code="IMPORT_ENTRY_MISMATCH",entry_id=r$id))
            }
            q <- .q_nonnegative(r$qty)
            if(r$sector %in% ordinary) mass <- .q_plus(mass,q)
        }
        above <- .q_cmp(mass,.q(50))>0
        state <- if (!(visible[[transaction_id]]$sector %in% ordinary)||above) "IN_SCOPE" else
            if (annual_complete && known>=as.Date("2026-12-31")) "NOT_APPLICABLE" else "UNDETERMINED"
        list(status=state,eligible_mass_t=.q_text(mass),threshold_t="50",entire_year_above_threshold=above,
             import_entry=visible[[transaction_id]][intersect(c("id","importer","sector","qty","unit","commodity_code"),names(visible[[transaction_id]]))])
    }
    .scm_calculate("trade.cbam_scope",inputs,compute(),list(eligible_mass_t="T"),
                   "EU 2026 import year. Goods scope and importer identity must already be qualified.")
}
