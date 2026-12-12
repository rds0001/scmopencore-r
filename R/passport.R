# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.pass_text <- function(x) is.character(x)&&length(x)==1L&&!is.na(x)&&nzchar(trimws(x))
.pass_map <- function(x) { .scm_require(is.null(x)||is.list(x)); if(is.null(x)) list() else x }
.pass_ids <- function(x) {
    .scm_require(is.null(x)||is.list(x)||is.character(x))
    v <- vapply(x,function(z) {.scm_require(.pass_text(z));z},"")
    .scm_require(!anyDuplicated(v))
    unname(sort(v,method="radix"))
}
.pass_records <- function(rows) {
    if(is.null(rows)) return(list())
    .scm_require(is.list(rows)&&all(vapply(rows,is.list,FALSE)))
    .ec_named(rows)
}
.pass_current <- function(r,day,known) {
    if(is.null(r$known_from)||is.null(r$valid_from)) return(FALSE)
    inside <- function(start,end,at) {
        lo <- .scm_day(start)
        if(is.null(end)) return(at>=lo)
        hi <- .scm_day(end)
        .scm_require(lo<hi,"ERR_INTERVAL")
        lo<=at&&at<hi
    }
    inside(r$valid_from,r$valid_to,day)&&inside(r$known_from,r$known_to,known)
}
.pass_days <- function(x) {
    .scm_require(is.numeric(x)&&length(x)==1L&&is.finite(x)&&x>=0&&x==floor(x))
    x
}
.passport_assess <- function(transaction,profile,as_of,known_at) {
    t <- transaction
    day <- .scm_day(as_of)
    known <- .scm_day(known_at)
    e <- new.env(parent=emptyenv())
    e$t <- t
    e$p <- profile
    e$day <- day
    e$known <- known
    e$out <- list(regime=profile$kind,product_id=t$product_id,act_ids=list(),
                  assessment_scope="passport_obligations",product_conformity="NOT_ASSESSED")
    e$failed <- e$missing <- e$ids <- character()
    e$miss <- function(k) e$missing<-c(e$missing,k)
    e$fail <- function(k) e$failed<-c(e$failed,k)
    e$id <- function(k) e$ids<-c(e$ids,k)
    e$check <- function(k,flag) {
        .scm_require(is.null(flag)||.ec_bool(flag))
        if(is.null(flag)) e$miss(k) else if(!flag) e$fail(k)
    }
    e$match <- function(k,actual,expected) e$check(k,if(.pass_text(actual)&&.pass_text(expected)) actual==expected else NULL)
    e$fact <- function(k,subject) {
        r <- .pass_map(.pass_map(t$facts)[[k]])
        if(!.pass_text(r$id)||!.pass_text(subject)||!identical(r$subject_id,subject)||!.pass_current(r,day,known)) {
            e$miss(k);return()
        }
        e$id(r$id)
        e$check(k,r$value)
    }
    e$finish <- function(status="PASS",code=NULL) {
        ordered <- function(x) as.list(sort(unique(as.character(x)),method="radix"))
        out <- c(e$out,list(status=if(length(e$failed)) "BLOCK" else if(length(e$missing)) "UNDETERMINED" else status,
                    missing=ordered(e$missing),failed=ordered(e$failed),evidence_ids=ordered(e$ids)))
        if(!is.null(code)) out$code <- code
        out
    }
    battery <- profile$kind=="battery_passport"
    if(known<as.Date(if(battery) "2026-08-13" else "2024-06-28")) {e$miss("legal_version");return(e$finish())}
    jurisdiction <- t$jurisdiction
    if(!.pass_text(jurisdiction)) {e$miss("market_jurisdiction");return(e$finish())}
    if(!jurisdiction %in% strsplit("EU AT BE BG HR CY CZ DK EE FI FR DE GR HU IE IT LV LT LU MT NL PL PT RO SK SI ES SE"," ",fixed=TRUE)[[1]])
        return(e$finish("NOT_APPLICABLE","OUTSIDE_UNION_MARKET"))
    if(!battery && day<as.Date("2024-07-18")) return(e$finish("NOT_APPLICABLE","BEFORE_ESPR_FRAMEWORK"))
    for(k in c("product_id","product_group")) if(!.pass_text(t[[k]])) e$miss(k)
    if(!.pass_text(t$event)||!t$event %in% c("place_on_market","put_into_service","resale","waste","recycled")) e$miss("transaction_event")
    if(length(e$missing)) return(e$finish())
    if(battery) .pass_battery(e) else .pass_espr(e)
}

.pass_record <- function(e,level) {
    t <- e$t
    p <- .pass_map(t$passport)
    if(length(intersect(names(p),c("valid_from","known_from","valid_to","known_to"))) && !.pass_current(p,e$day,e$known)) {
        e$miss("current_passport_record");return(NULL)
    }
    e$check("passport.available",p$available)
    if(!isTRUE(p$available)) return(NULL)
    if(!.pass_text(p$id)||!.pass_current(p,e$day,e$known)) {e$miss("current_passport_record");return(NULL)}
    e$out$passport_id <- p$id
    e$id(p$id)
    e$match("passport.level",p$level,level)
    e$match("passport.subject_id",p$subject_id,t[[paste0(level,"_id")]])
    carrier <- .pass_map(p$carrier)
    e$match("carrier.link",carrier$linked_identifier,p$unique_identifier)
    for(k in c("data_quality","carrier_standard","interoperability","free_role_access","authorised_storage_and_writes",
               "integrity_security","continuity")) e$fact(k,p$id)
    p
}

.pass_links <- function(e,p,required) {
    if(is.null(e$t$original_passport_ids)||is.null(p$previous_ids)) {e$miss("original_passport_links");return()}
    prior <- .pass_ids(e$t$original_passport_ids)
    actual <- .pass_ids(p$previous_ids)
    if(required&&!length(prior)) e$miss("original_passport_population")
    e$check("original_passport_links",identical(actual,prior)&&!p$id %in% c(actual,prior))
    if(length(prior)) e$fact("originals_complete",e$t$product_id)
}

.pass_fields <- function(e,p,requirements) {
    entries <- .pass_map(p$fields)
    for(k in names(requirements)) {
        field <- entries[[k]]
        label <- paste0("field.",k)
        if(is.null(field)) {e$miss(label);next}
        field <- .pass_map(field)
        value <- field$value
        if(!length(value)||(is.character(value)&&length(value)==1L&&!.pass_text(value))) e$miss(label)
        e$match(paste0(label,".access"),field$access,requirements[[k]])
    }
}

.pass_espr <- function(e) {
    t <- e$t
    profile <- e$p
    group <- t$product_group
    review <- .pass_map(profile$scope_review)
    if(!.pass_text(review$id)||!.pass_text(review$source)||!identical(review$product_group,group)||!.pass_current(review,e$day,e$known)) {
        e$miss("current_product_scope_review");return(e$finish())
    }
    e$id(review$id)
    if(!"act_ids" %in% names(review)) {e$miss("review.act_ids");return(e$finish())}
    expected <- .pass_ids(review$act_ids)
    records <- .pass_records(profile$acts)
    matching <- names(Filter(function(r) group %in% .pass_ids(r$product_groups)&&.pass_current(r,e$day,e$known),records))
    if(identical(review$conclusion,"no_applicable_act")&&!length(expected)&&!length(matching))
        return(e$finish("NOT_APPLICABLE","QUALIFIED_NEGATIVE_ACT_REVIEW"))
    if(!identical(review$conclusion,"act_identified")||!length(expected)||!setequal(expected,matching)) {
        e$miss("qualified_delegated_act");return(e$finish())
    }
    acts <- list()
    for(k in expected) {
        r <- records[[k]]
        if(!.pass_text(r$version)||!.pass_text(r$source)||!identical(r$basis,"ESPR_ARTICLE_4")||is.null(r$applies_from)) {
            e$miss("qualified_delegated_act");return(e$finish())
        }
        applies <- .scm_day(r$applies_from)
        .scm_require(applies>=.scm_day(r$valid_from))
        if(applies<=e$day) acts[[k]] <- r
        e$id(k)
    }
    e$out$act_ids <- as.list(as.character(names(acts)))
    if(!length(acts)) return(e$finish("NOT_APPLICABLE","BEFORE_DELEGATED_APPLICATION"))
    if(length(acts)>1&&any(vapply(acts,function(r) identical(r$effect,"exemption"),FALSE))) {
        e$miss("interaction_of_delegated_acts");return(e$finish())
    }
    first <- acts[[1L]]
    if(identical(first$effect,"exemption")) {
        if(.pass_text(first$exemption_basis)&&first$exemption_basis %in% c("technical_specifications_unavailable","equivalent_union_system"))
            return(e$finish("NOT_APPLICABLE","DELEGATED_ARTICLE_9_4_EXEMPTION"))
        e$miss("delegated_exemption_basis");return(e$finish())
    }
    if(!t$event %in% c("place_on_market","put_into_service")) return(e$finish("NOT_APPLICABLE","NO_NEW_MARKET_ACTION"))
    for(act in acts) {
        level <- act$level
        fields <- act$required_fields
        if(!identical(act$effect,"requires_passport")||!.pass_text(level)||!level %in% c("item","batch","model")||
           !length(fields)||is.null(names(fields))||!all(vapply(fields,.pass_text,FALSE))||
           !length(act$carriers)||!length(act$positions)||is.null(act$retention_days)) {
            e$miss(paste("act",act$id,"specification",sep="."));next
        }
        p <- .pass_record(e,level)
        if(is.null(p)) next
        carrier <- .pass_map(p$carrier)
        for(f in c("kind","position")) {
            allowed <- .pass_ids(if(f=="kind") act$carriers else act$positions)
            e$check(paste0("carrier.",f),if(!.pass_text(carrier[[f]])) NULL else carrier[[f]] %in% allowed)
        }
        .pass_fields(e,p,fields)
        .pass_links(e,p,FALSE)
        e$match("responsible_operator",p$responsible_operator_id,t$operator_id)
        e$fact("precontract_access",p$id)
        if(t$event=="place_on_market") e$fact("backup_copy",p$id)
        flag <- t$customer_personal_data
        .scm_require(is.null(flag)||.ec_bool(flag))
        if(is.null(flag)) e$miss("customer_personal_data") else if(flag) e$fact("explicit_consent",p$id)
        if(is.null(t$expected_life_days)||is.null(p$available_through)) e$miss("retention") else {
            period <- max(.pass_days(t$expected_life_days),.pass_days(act$retention_days))
            e$check("retention",as.integer(.scm_day(p$available_through)-e$day)>=period)
        }
    }
    if(!is.null(e$out$passport_id)) .pass_requests(e)
    e$finish()
}

.pass_requests <- function(e) {
    cal <- e$p$calendar
    for(r in .pass_records(e$t$copy_requests)) {
        k <- r$id
        received <- .scm_day(r$received_on)
        if(received>min(e$day,e$known)) next
        if(!.pass_text(cal$source)||!.pass_current(cal,received,e$known)||!"holidays" %in% names(cal)) {e$miss(paste0(k,".calendar"));next}
        holiday_text <- .pass_ids(cal$holidays)
        for(h in holiday_text) .scm_day(h)
        deadline <- received
        counted <- 0L
        while(counted<5L) {
            deadline <- deadline+1
            if(as.integer(format(deadline,"%u"))<6L && !as.character(deadline) %in% holiday_text) counted <- counted+1L
        }
        if(!.pass_current(cal,deadline,e$known)) {e$miss(paste0(k,".calendar"));next}
        supplied <- if(is.null(r$provided_on)) NULL else .scm_day(r$provided_on)
        .scm_require(is.null(supplied)||supplied>=received)
        if(!is.null(supplied)&&supplied<=min(e$day,e$known)) {
            e$check(paste0(k,".five_working_days"),supplied<=deadline)
            e$check(paste0(k,".free"),r$free)
            e$check(paste0(k,".prompt"),r$prompt)
        } else if(e$day>=deadline) e$check(paste0(k,".five_working_days"),if(isTRUE(r$open)) FALSE else NULL)
        else e$out$pending_requests <- c(e$out$pending_requests,list(k))
    }
}

.pass_above_threshold <- function(x,threshold) {
    if(is.numeric(x)) {
        amount <- .scm_positive(x)
        return(amount>threshold)
    }
    .scm_require(.pass_text(x)&&grepl("^[+]?[0-9]+([.][0-9]+)?$",x))
    parts <- strsplit(sub("^[+]","",x),"[.]")[[1L]]
    whole <- sub("^0+","",parts[1L])
    fractional <- length(parts)==2L&&grepl("[1-9]",parts[2L])
    .scm_require(nzchar(whole)||fractional)
    limit <- as.character(threshold)
    if(nchar(whole)!=nchar(limit)) return(nchar(whole)>nchar(limit))
    as.integer(whole)>threshold || (identical(whole,limit)&&fractional)
}

.pass_design_category <- function(design) {
    purpose <- design$purpose
    if(identical(purpose,"sli")) return("sli")
    if(.pass_text(purpose) && purpose %in% c("industrial","industrial_after_repurposing")) return("industrial")
    if(!.pass_text(purpose)||!purpose %in% c("traction","other")) return(NULL)
    vehicle <- design$vehicle_class
    if(purpose=="traction") {
        if(.pass_text(vehicle)&&vehicle %in% c("M","N","O")) return("ev")
        if(!.pass_text(vehicle)||!vehicle %in% c("L","other_wheeled")) return(NULL)
    }
    if(is.null(design$weight_kg)) return(NULL)
    over25 <- .pass_above_threshold(design$weight_kg,25)
    sealed <- design$sealed
    .scm_require(is.null(sealed)||.ec_bool(sealed))
    if(purpose=="traction") {
        if(vehicle=="L"&&over25) return("ev")
        if(!over25&&is.null(sealed)) return(NULL)
        if(!over25&&sealed) return("lmt")
    }
    if(.pass_above_threshold(design$weight_kg,5)) return("industrial")
    if(isTRUE(sealed)) "portable" else NULL
}

.pass_battery <- function(e) {
    t <- e$t
    start <- as.Date("2027-02-18")
    if(e$day<start) return(e$finish("NOT_APPLICABLE","BEFORE_ARTICLE_77"))
    b <- .pass_map(t$battery)
    e$fact("battery_classification",t$product_id)
    if("battery_classification" %in% e$failed) {
        e$failed <- setdiff(e$failed,"battery_classification")
        e$miss("qualified_battery_classification")
    }
    if(length(e$failed)||length(e$missing)) return(e$finish())
    ex <- b$exclusion
    if(.pass_text(ex)&&ex %in% c("military_specific","space","nuclear_safety"))
        return(e$finish("NOT_APPLICABLE","BATTERY_SCOPE_EXCLUSION"))
    category <- b$category
    if("design" %in% names(b)) {
        derived <- .pass_design_category(.pass_map(b$design))
        if(is.null(derived)||(!is.null(category)&&!identical(category,derived))) {
            e$miss("consistent_battery_design_classification");return(e$finish())
        }
        category <- derived
    }
    if(!identical(ex,"none")||!.pass_text(category)||!category %in% c("industrial","lmt","ev","portable","sli")) {
        e$miss("battery_scope");return(e$finish())
    }
    if(category %in% c("portable","sli")) return(e$finish("NOT_APPLICABLE","BATTERY_CATEGORY_OUTSIDE_77"))
    if(category=="industrial") {
        unit <- b$capacity_unit
        if(!.pass_text(unit)||!unit %in% c("kWh","Wh")||is.null(b$capacity)) {e$miss("industrial_energy_capacity");return(e$finish())}
        if(!.pass_above_threshold(b$capacity,if(unit=="kWh") 2 else 2000)) return(e$finish("NOT_APPLICABLE","INDUSTRIAL_AT_OR_BELOW_2_KWH"))
    }
    event <- t$event
    life <- b$lifecycle
    operations <- c("preparation_for_reuse","preparation_for_repurposing","repurposing","remanufacturing")
    if(event=="resale") {
        if(identical(life,"original")) return(e$finish("NOT_APPLICABLE","NO_NEW_MARKET_ACTION"))
        e$miss("second_life_market_action");return(e$finish())
    }
    if(event %in% c("waste","recycled")) {
        if(is.null(b$original_market_date)) {e$miss("original_market_date");return(e$finish())}
        placement <- .scm_day(b$original_market_date)
        .scm_require(placement<=e$day)
        if(placement<start) {e$miss("pre_application_battery_history");return(e$finish())}
    }
    if(event=="recycled") {
        e$fact("recycling_completed",t$product_id)
        e$fact("passport_ceased",t$product_id)
        if(!.pass_text(t$retired_passport_id)) e$miss("retired_passport_id")
        if(isTRUE(t$passport$available)) e$fail("passport_ceased")
        return(e$finish())
    }
    if(!.pass_text(life)||!life %in% c(operations,"original")) e$miss("battery_lifecycle")
    p <- .pass_record(e,"item")
    if(is.null(p)) return(e$finish())
    e$match("carrier.kind",p$carrier$kind,"QR")
    for(k in c("qr_placement","annex_xiii_coverage","article77_access")) e$fact(k,p$id)
    registry <- .pass_map(p$registry)
    e$match("registry.identifier",registry$identifier,p$unique_identifier)
    if(!.pass_text(registry$receipt_id)||is.null(registry$uploaded_on)||.scm_day(registry$uploaded_on)>min(e$day,e$known))
        e$miss("registry.receipt")
    else e$id(registry$receipt_id)
    if(event=="waste") {
        if(!.pass_text(b$waste_responsibility_role)||!b$waste_responsibility_role %in% c("producer","producer_responsibility_organisation","selected_waste_operator"))
            e$miss("waste_responsibility_role")
        e$fact("waste_responsibility",t$product_id)
        responsible <- b$waste_responsible_id
    } else responsible <- t$operator_id
    e$match("responsible_operator",p$responsible_operator_id,responsible)
    .pass_links(e,p,.pass_text(life)&&life %in% operations)
    fields <- as.list(stats::setNames(rep("public",19),paste0("1",letters[1:19])))
    if(category!="ev") fields[["1k"]] <- NULL
    for(k in letters[1:4]) fields[[paste0("2",k)]] <- "restricted_model"
    fields[["3"]] <- "authorities"
    for(k in letters[1:4]) fields[[paste0("4",k)]] <- "legitimate_interest"
    for(r in .pass_records(e$p$annex_exclusions)) {
        key <- r$id
        .scm_require(key %in% names(fields))
        if(!.pass_text(r$source)||!.pass_text(r$legal_basis)||!identical(r$category,category)||!.pass_current(r,e$day,e$known))
            e$miss(paste0("annex_exclusion.",key))
        else if(key %in% c("1c","1d","1e")) fields[[key]] <- NULL
        else e$miss(paste0("unsupported_annex_exclusion.",key))
    }
    .pass_fields(e,p,fields)
    values <- c(original="original",remanufacturing="remanufactured",repurposing="repurposed",preparation_for_reuse="re-used",preparation_for_repurposing="repurposed")
    expected <- if(event=="waste") "waste" else if(.pass_text(life)&&life %in% names(values)) unname(values[life]) else NULL
    if(event!="waste" && .pass_text(life) && life %in% c("preparation_for_reuse","preparation_for_repurposing")) {
        expected <- b$post_preparation_status
        if(!.pass_text(expected)||!expected %in% c("original","re-used","repurposed","remanufactured","waste")) {
            e$miss("qualified_post_preparation_status");expected <- NULL
        }
    }
    e$match("battery.status",p$fields[["4c"]]$value,expected)
    e$finish()
}
