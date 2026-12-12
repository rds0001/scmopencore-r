.eudr_coordinate_range <- function(coords) {
    limits <- lapply(c("180","90"),.tariff_decimal)
    all(vapply(coords,function(point) {
        all(vapply(1:2,function(i) {
            magnitude <- .tariff_decimal(sub("^[+-]","",point[[i]]))
            .tariff_cmp(magnitude,limits[[i]])<=0
        },logical(1)))
    },logical(1)))
}

.eudr_simple_ring <- function(p) {
    n <- nrow(p)
    if (n<4 || !all(p[1,]==p[n,]) || anyDuplicated(p[-n,,drop=FALSE],MARGIN=1)) return(FALSE)
    turn <- function(a,b,c) sign((b[1]-a[1])*(c[2]-a[2])-(b[2]-a[2])*(c[1]-a[1]))
    for (i in seq_len(n-3L)) {
        a <- p[i,]
        b <- p[i+1L,]
        for (j in seq.int(i+2L,n-1L)) {
            if (i==1L && j==n-1L) next
            c <- p[j,]
            d <- p[j+1L,]
            if (any(pmax(a,b)<pmin(c,d)) || any(pmax(c,d)<pmin(a,b))) next
            if (turn(a,b,c)*turn(a,b,d)<=0 && turn(c,d,a)*turn(c,d,b)<=0) return(FALSE)
        }
    }
    x <- p[,1]-p[1,1]
    y <- p[,2]-p[1,2]
    sum(x[-n]*y[-1L]-x[-1L]*y[-n])!=0
}

.eudr_country_benchmark <- function(country,day,known) {
    base <- list(source="32025R1093",branch="country_benchmark",country=country)
    if (day<as.Date("2025-05-26") || known<as.Date("2025-05-23"))
        return(c(base,list(status="UNDETERMINED",code="RULE_VERSION_UNAVAILABLE")))
    if (.eudr_text(country) && grepl("^[A-Z]{2}$",country)) {
        file <- system.file("extdata","eudr_country_benchmark.json",package="scmopencore",mustWork=TRUE)
        risk <- jsonlite::read_json(file)[[country]]
        if (!is.null(risk)) return(c(base,list(status="OK",risk_class=risk)))
    }
    c(base,list(status="UNDETERMINED",code="COUNTRY_CODE_UNRESOLVED"))
}

trade_eudr <- function(transaction, as_of, known_at) {
    inputs <- as.list(environment())
    compute <- function() {
        t <- transaction
        day <- .scm_day(as_of)
        known <- .scm_day(known_at)
        if (identical(t$assessment,"country_benchmark")) return(.eudr_country_benchmark(t$country,day,known))
        base <- list(transaction_id=t$id,application_date=NULL,branch="scope")
        stop_at <- function(status,code) c(base,list(status=status,code=code))
        if (identical(t$assessment,"annex_i") || "product" %in% names(t)) {
            standalone <- identical(t$assessment,"annex_i")
            cut <- known
            if (!standalone && !is.null(t$review_at)) cut <- min(known,.scm_day(substr(t$review_at,1,10)))
            scope <- .eua_annex(if("product" %in% names(t)) t$product else list(),day,cut)
            if (standalone) return(scope)
            base$annex <- scope
            .scm_require(is.null(t$annex_in_scope)||.ec_bool(t$annex_in_scope))
            if ((!is.null(scope$annex_in_scope) && !is.null(t$annex_in_scope) && scope$annex_in_scope!=t$annex_in_scope) ||
                (!is.null(scope$commodity) && !is.null(t$commodity) && t$commodity!=scope$commodity))
                return(stop_at("UNDETERMINED","ANNEX_SCOPE_CONFLICT"))
            if (scope$status!="OK") return(stop_at(scope$status,scope$code))
            if (day<as.Date("2026-09-18")) return(stop_at("UNDETERMINED","RULE_VERSION_UNAVAILABLE"))
            applies <- if(is.null(scope$entry_applies_from)) scope$legal_version else scope$entry_applies_from
            if(!is.null(t$annex_applies_from)) {
                role_date <- if(identical(t$role,"operator") && isTRUE(t$qualifies_small_at_2024_cutoff) &&
                    identical(t$eutr_annex,FALSE)) "2027-06-30" else "2026-12-30"
                if(.scm_day(t$annex_applies_from)>max(.scm_day(applies),.scm_day(role_date)))
                    return(stop_at("UNDETERMINED","ANNEX_SCOPE_CONFLICT"))
            }
            t$annex_applies_from <- applies
            t$annex_in_scope <- TRUE
            t$commodity <- scope$commodity
            if(is.null(t$facts$annex_classification)) t$facts$annex_classification <- list(id=t$product$classification_id,
                value=TRUE,valid_from=t$product$valid_from,known_from=t$product$known_from)
        }
        if (known<as.Date("2026-09-18")) return(stop_at("UNDETERMINED","RULE_VERSION_UNAVAILABLE"))
        .scm_require(is.character(t$id) && length(t$id)==1L && nzchar(t$id))
        for (k in c("annex_in_scope","qualifies_small_at_2024_cutoff","eutr_annex","special_primary"))
            .scm_require(is.null(t[[k]]) || .ec_bool(t[[k]]))
        if (identical(t$annex_in_scope,FALSE)) return(stop_at("NOT_APPLICABLE","OUTSIDE_ANNEX"))
        if (is.null(t$annex_in_scope)||is.null(t$annex_applies_from))
            return(stop_at("UNDETERMINED","ANNEX_SCOPE_MISSING"))
        if (is.null(t$role) || !(t$role %in% c("operator","downstream_operator","trader"))) return(stop_at("UNDETERMINED","ROLE_REVIEW"))
        if (is.null(t$commodity) || !(t$commodity %in% c("cattle","cocoa","coffee","oil_palm","rubber","soya","wood")))
            return(stop_at("UNDETERMINED","COMMODITY_REVIEW"))
        if (is.null(t$produced_from)) return(stop_at("UNDETERMINED","PRODUCTION_DATE_MISSING"))
        if (.scm_day(t$produced_from)<as.Date("2023-06-29")) {
            if (t$commodity=="wood" && !identical(t$eutr_annex,FALSE)) {
                if(isTRUE(t$eutr_annex)&&!is.null(t$first_placed_on)&&!is.null(t$produced_to)) {
                    first <- .scm_day(t$first_placed_on)
                    last <- .scm_day(t$produced_to)
                    .scm_require(.scm_day(t$produced_from)<=last&&last<=first&&first<=day)
                    if(last<as.Date("2023-06-29")&&first>=as.Date("2029-12-31"))
                        return(stop_at("UNDETERMINED","LEGACY_TIMBER_ARTICLE_3_REQUIRED"))
                }
                return(stop_at("UNDETERMINED","LEGACY_TIMBER_REVIEW"))
            }
            if (!is.null(t$produced_to) && .scm_day(t$produced_to)<as.Date("2023-06-29")) {
                .scm_require(.scm_day(t$produced_to)>=.scm_day(t$produced_from))
                return(stop_at("NOT_APPLICABLE","PRE_EXISTING_PRODUCTION"))
            }
            return(stop_at("UNDETERMINED","PRODUCTION_PERIOD_REVIEW"))
        }
        small <- t$qualifies_small_at_2024_cutoff
        if (!identical(t$role,"operator")) small <- FALSE
        timber <- t$eutr_annex
        if (!identical(small,FALSE) && !isTRUE(timber) && (is.null(small)||is.null(timber)))
            return(stop_at("UNDETERMINED","OPERATOR_DATE_REVIEW"))
        start <- if (isTRUE(small) && !isTRUE(timber)) "2027-06-30" else "2026-12-30"
        base$application_date <- as.character(max(.scm_day(start),.scm_day(t$annex_applies_from)))
        if (day<.scm_day(base$application_date)) return(stop_at("NOT_APPLICABLE","BEFORE_APPLICATION"))
        if (t$role != "operator" || isTRUE(t$special_primary)) return(.eudr_role(t,base,day,known))
        if (!identical(t$special_primary,FALSE)) return(stop_at("UNDETERMINED","PRIMARY_DECLARATION_REVIEW"))
        base$branch <- "ordinary_operator"
        cutoff <- if (is.null(t$review_at)) known else min(known,.scm_day(substr(t$review_at,1,10)))
        within_dates <- function(at,from,to) {
            start <- .scm_day(from)
            end <- if (is.null(to)) NULL else .scm_day(to)
            .scm_require(is.null(end) || start<end)
            start<=at && (is.null(end) || at<end)
        }
        failed <- missing <- evidence <- character()
        check <- function(field,records,prefix="") {
            r <- records[[field]]
            name <- paste0(prefix,field)
            if (is.null(r$id)||is.null(r$known_from)||is.null(r$valid_from)||
                !within_dates(cutoff,r$known_from,r$known_to)||
                !within_dates(day,r$valid_from,r$valid_to)) {
                missing <<- c(missing,name)
                return()
            }
            .scm_require(is.null(r$value)||.ec_bool(r$value))
            evidence <<- c(evidence,r$id)
            if (is.null(r$value)) missing <<- c(missing,name)
            else if (!r$value) failed <<- c(failed,name)
        }
        for (field in c("annex_classification","lot_trace_complete","article9_information","negligible_residual_risk",
                        "due_diligence_completed","statement_submitted_before_placement")) check(field,t$facts)
        ids <- unlist(t$required_plot_ids)
        .scm_require(!anyDuplicated(ids))
        if (!length(ids)) missing <- c(missing,"lot_plot_links")
        plots <- if (is.null(t$plots)) list() else .ec_named(t$plots)
        for (key in ids) {
            plot <- plots[[key]]
            prefix <- paste0(key,".")
            if (is.null(plot$known_from)||!within_dates(cutoff,plot$known_from,plot$known_to)) {
                missing <- c(missing,paste0(prefix,"record"))
                next
            }
            for (field in c("deforestation_free_after_2020","legal_production","geolocation_verified"))
                check(field,plot$facts,prefix)
            if (identical(t$commodity,"wood")) check("degradation_free_after_2020",plot$facts,prefix)
            if (is.null(plot$country)||!nzchar(plot$country)) missing <- c(missing,paste0(prefix,"country"))
            coords <- plot$coordinates
            if (!length(coords)) {missing <- c(missing,paste0(prefix,"coordinates")); next}
            valid <- all(vapply(coords,function(p) length(p)==2L && all(vapply(p,function(v)
                is.character(v) && length(v)==1L && grepl("^[+-]?[0-9]+[.][0-9]{6,}$",v),FALSE)),FALSE))
            if (valid) {
                p <- do.call(rbind,lapply(coords,function(pair) as.numeric(unlist(pair))))
                valid <- .eudr_coordinate_range(coords)
                if (identical(plot$geometry,"Point")) {
                    valid <- valid && nrow(p)==1L
                    if (t$commodity!="cattle") {
                        if (is.null(plot$area_ha)) missing <- c(missing,paste0(prefix,"area_ha"))
                        else {
                            area <- .q(plot$area_ha)
                            .scm_require(area[1]>0)
                            valid <- valid && .q_cmp(area,.q(4))<=0
                        }
                    }
                } else if (identical(plot$geometry,"Polygon")) {
                    n <- nrow(p)
                    if (any(abs(diff(p[,1]))>180)) missing <- c(missing,paste0(prefix,"antimeridian_review"))
                    else valid <- valid && .eudr_simple_ring(p)
                } else valid <- FALSE
            }
            if (!valid) failed <- c(failed,paste0(prefix,"geometry"))
        }
        ordered <- function(values) as.list(sort(unique(values),method="radix"))
        c(base,list(status=if(length(failed)) "BLOCK" else if(length(missing)) "UNDETERMINED" else "PASS",
                    failed=ordered(failed),missing=ordered(missing),evidence_ids=ordered(evidence)))
    }
    .scm_calculate("trade.eudr",inputs,compute(),limits=c(
        "Dated operator, simplified primary, downstream and trader evidence profiles based on the consolidated EU text of 18 September 2026.",
        "Annex classification, land-use history, legal production, full plot topology, risk assessment and filing are externally qualified."))
}

.eudr_text <- function(x) is.character(x) && length(x)==1L && !is.na(x) && nzchar(trimws(x))
.eudr_time <- function(x) {
    fmt <- "%Y-%m-%dT%H:%M:%SZ"
    .scm_require(.eudr_text(x) && grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z$",x))
    parsed <- as.POSIXct(x,format=fmt,tz="UTC")
    .scm_require(!is.na(parsed) && format(parsed,format=fmt,tz="UTC")==x)
    x
}
.eudr_ids <- function(rows) {
    if(is.null(rows)) return(list())
    .scm_require(is.list(rows))
    .ec_named(rows)
}
.eudr_vec <- function(values) as.list(sort(unique(as.character(values)),method="radix"))
.eudr_strs <- function(values) {
    .scm_require(is.list(values)||is.character(values))
    v <- vapply(values,function(x) {.scm_require(.eudr_text(x));x},"")
    .scm_require(!anyDuplicated(v))
    unname(v)
}

.eudr_role <- function(t,base,day,known) {
    primary <- t$role=="operator"
    base$branch <- if(primary) "article_4a" else "article_5"
    if(is.null(t$market_at)||is.null(t$review_at))
        return(c(base,list(status="UNDETERMINED",code="EVENT_TIME_MISSING")))
    market <- .eudr_time(t$market_at)
    review <- .eudr_time(t$review_at)
    .scm_require(.scm_day(substr(market,1,10))==day && .scm_day(substr(review,1,10))<=known)
    e <- new.env(parent=emptyenv())
    e$base <- base
    e$base$phase <- if(review<market) "before" else "after"
    e$market <- market
    e$review <- review
    e$known <- known
    e$day <- day
    e$failed <- e$missing <- e$ids <- character()
    e$miss <- function(k) e$missing <- c(e$missing,k)
    e$fail <- function(k) e$failed <- c(e$failed,k)
    e$id <- function(id) e$ids <- c(e$ids,id)
    e$test <- function(k,value) {
        .scm_require(is.null(value)||.ec_bool(value))
        if(is.null(value)) e$miss(k) else if(!value) e$fail(k)
    }
    e$fact <- function(k) {
        row <- t$facts[[k]]
        if(!.eudr_text(row$id)||is.null(row$known_from)||is.null(row$valid_from)) {e$miss(k);return()}
        start <- .scm_day(row$valid_from)
        end <- if(is.null(row$valid_to)) NULL else .scm_day(row$valid_to)
        cutoff <- min(known,.scm_day(substr(review,1,10)))
        recorded <- .scm_day(row$known_from)
        withdrawn <- if(is.null(row$known_to)) NULL else .scm_day(row$known_to)
        .scm_require((is.null(end)||start<end) && (is.null(withdrawn)||recorded<withdrawn))
        if(recorded>cutoff||(!is.null(withdrawn)&&cutoff>=withdrawn)||start>day||(!is.null(end)&&day>=end)) {e$miss(k);return()}
        e$id(row$id)
        e$test(k,row$value)
    }
    e$previous <- function(k,time,strict=FALSE) {
        if(is.null(time)) {e$miss(k);return(FALSE)}
        time <- .eudr_time(time)
        if(time>review) {e$miss(k);return(FALSE)}
        valid <- if(strict) time<market else time<=market
        e$test(k,valid)
        valid
    }
    actions <- switch(t$role,trader="supply",c("place","export"))
    if(is.null(t$action)||!t$action %in% actions) e$test("role_action",if(is.null(t$action)) NULL else FALSE)
    e$fact("annex_classification")
    e$fact("lot_trace_complete")
    exempt <- FALSE
    if(primary) .eudr_primary(t,e) else exempt <- .eudr_downstream(t,e)
    if(!exempt) .eudr_risks(t,e,primary)
    status <- if(length(e$failed)) "BLOCK" else if(length(e$missing)) "UNDETERMINED" else if(exempt) "NOT_APPLICABLE" else "PASS"
    c(e$base,list(status=status,failed=.eudr_vec(e$failed),missing=.eudr_vec(e$missing),evidence_ids=.eudr_vec(e$ids)))
}

.eudr_parties <- function(rows,e,customer=FALSE) {
    parties <- .eudr_ids(rows)
    roles <- if(customer) c("downstream_operator","trader") else c("downstream_operator","trader","operator","not_known_as_operator")
    for(k in names(parties)) {
        row <- parties[[k]]
        for(f in c("name","postal_address","email"))
            if(!.eudr_text(row[[f]])) e$miss(paste(k,f,sep="."))
        if(.eudr_text(row$email) && !grepl("^[^[:space:]@]+@[^[:space:]@]+$",row$email)) e$fail(paste0(k,".email"))
        if(isTRUE(row$web_available) && !.eudr_text(row$web_address)) e$miss(paste0(k,".web_address"))
        if(is.null(row$role)||!row$role %in% roles) e$test(paste0(k,".role"),if(is.null(row$role)) NULL else FALSE)
        e$previous(paste0(k,".obtained_at"),row$obtained_at)
    }
    parties
}

.eudr_transition <- function(part,e) {
    claim <- part$transition
    if(is.null(claim)) return(FALSE)
    label <- paste0(part$id,".transition.")
    for(f in c("first_placed_on","proof_id","known_from")) if(!.eudr_text(claim[[f]])) {
        e$miss(paste0(label,f));return(NULL)
    }
    if(.scm_day(claim$known_from)>min(e$known,.scm_day(substr(e$review,1,10)))) {e$miss(paste0(label,"proof"));return(NULL)}
    small <- claim$qualifies_small_at_2024_cutoff
    timber <- claim$eutr_annex
    .scm_require((is.null(small)||.ec_bool(small)) && (is.null(timber)||.ec_bool(timber)))
    if(!identical(timber,FALSE)) {e$miss(paste0(label,"timber_review"));return(NULL)}
    when <- .scm_day(claim$first_placed_on)
    .scm_require(when<=e$day)
    start <- as.Date(if(isTRUE(small)) "2027-06-30" else "2026-12-30")
    if(is.null(small)&&when>=as.Date("2026-12-30")&&when<as.Date("2027-06-30")) {e$miss(paste0(label,"upstream_size"));return(NULL)}
    if(when>=start) return(FALSE)
    e$test(paste0(label,"proof"),claim$verified)
    e$id(claim$proof_id)
    TRUE
}

.eudr_downstream <- function(t,e) {
    parts <- .eudr_ids(t$incoming)
    if(!length(parts)) e$miss("incoming")
    transitional <- regular <- character()
    for(k in names(parts)) {
        claim <- parts[[k]]$transition
        if(!is.null(claim) && !identical(t$eutr_annex,FALSE)) {e$miss(paste0(k,".transition.timber_review"));next}
        if(!is.null(claim$first_placed_on)) .scm_require(.scm_day(claim$first_placed_on)>=.scm_day(t$produced_from))
        status <- .eudr_transition(parts[[k]],e)
        if(isTRUE(status)) transitional <- c(transitional,k) else if(identical(status,FALSE)) regular <- c(regular,k)
    }
    e$base$transition_parts <- .eudr_vec(transitional)
    e$base$regular_parts <- .eudr_vec(regular)
    if(length(parts) && length(transitional)==length(parts)) return(TRUE)
    small <- t$is_sme
    .scm_require(is.null(small)||.ec_bool(small))
    if(is.null(small)) e$miss("is_sme") else if(!small) {
        e$previous("registration",t$registered_at,TRUE)
        if(!.eudr_text(t$registration_id)) e$miss("registration_id")
    }
    suppliers <- .eudr_parties(t$suppliers,e)
    customers <- .eudr_parties(t$customers,e,TRUE)
    for(k in intersect(names(suppliers),names(customers))) .scm_require(identical(suppliers[[k]]$name,customers[[k]]$name))
    for(k in regular) {
        part <- parts[[k]]
        who <- if(.eudr_text(part$supplier_id)) suppliers[[part$supplier_id]] else NULL
        if(is.null(who)) e$miss(paste0(k,".supplier")) else if(identical(who$role,"operator")) {
            refs <- part$references
            if(!is.null(refs)) refs <- .eudr_strs(refs)
            e$test(paste0(k,".references"),if(is.null(refs)) NULL else length(refs)>0)
            if(length(refs)) {
                e$previous(paste0(k,".references_obtained_at"),part$references_obtained_at)
                e$id(refs)
            }
        }
    }
    if(!"customers" %in% names(t)) e$miss("customers")
    e$fact("customer_list_complete")
    year <- as.integer(format(e$day,"%Y"))+5L
    md <- format(e$day,"%m-%d")
    due <- if(md=="02-29") as.Date(sprintf("%04d-02-28",year)) else as.Date(paste(year,md,sep="-"))
    e$base$retention_until <- as.character(due)
    e$test("retention",if(is.null(t$retained_through)) NULL else .scm_day(t$retained_through)>=due)
    for(r in .eudr_ids(t$authority_requests))
        if(.eudr_time(r$requested_at)<=e$review) e$test(paste0(r$id,".assistance"),r$fulfilled)
    FALSE
}

.eudr_risks <- function(t,e,primary) {
    if(is.null(t$risk_events)) {e$miss("risk_events");return()}
    for(r in .eudr_ids(t$risk_events)) {
        key <- r$id
        at <- .eudr_time(r$aware_at)
        knowledge <- if(is.null(r$known_from)) substr(at,1,10) else r$known_from
        if(at>e$review || .scm_day(knowledge)>min(e$known,.scm_day(substr(e$review,1,10)))) next
        kind <- r$kind
        .scm_require(!is.null(kind)&&kind %in% c("risk","noncompliance_information","substantiated","confirmed_noncompliance"))
        e$id(key)
        before <- at<e$market
        non_sme <- identical(t$is_sme,FALSE)
        if(before&&kind=="confirmed_noncompliance") e$fail(paste0(key,".article_3"))
        if(before && (primary || (non_sme&&kind=="substantiated"))) {
            check <- r$verification
            if(!.eudr_text(check$id)||is.null(check$verified_at)) e$miss(paste0(key,".verification"))
            else if(e$previous(paste0(key,".verification"),check$verified_at,TRUE)) {
                .scm_require(check$verified_at>=at)
                e$id(check$id)
                fields <- c("due_diligence_exercised","negligible_risk")
                if(primary) fields <- c(fields,"article_10_assessment","article_11_mitigation")
                for(f in fields) e$test(paste(key,f,sep="."),check[[f]])
            }
        }
        primary13 <- primary&&identical(t$primary$diligence_route,"simplified")
        if(before&&((primary&&!primary13)||(!primary&&(!non_sme||kind=="risk")))) next
        if(identical(t$action,"export")) {
            s <- if(before) t$export_state else t$production_member_state
            states <- if(.eudr_text(s)) s else character()
        } else states <- if(is.null(t$market_states)) character() else .eudr_strs(t$market_states)
        member_states <- strsplit("AT BE BG HR CY CZ DK EE FI FR DE GR HU IE IT LV LT LU MT NL PL PT RO SK SI ES SE"," ",fixed=TRUE)[[1]]
        if(!length(states)||any(!states %in% member_states)) e$miss(paste0(key,".member_states"))
        targets <- if(length(states)) paste0("authority:",states) else character()
        if(!before && !identical(t$action,"export")) {
            e$fact("customer_list_complete")
            ids <- names(.eudr_ids(t$customers))
            if(length(ids)) targets <- c(targets,paste0("customer:",ids))
        }
        notes <- r$notifications
        by_target <- list()
        for(n in notes) {
            .scm_require(.eudr_text(n$to)&&!n$to %in% names(by_target))
            by_target[[n$to]] <- n
        }
        for(target in targets) {
            n <- by_target[[target]]
            label <- paste(key,target,sep=".")
            if(is.null(n)) {e$test(label,if(is.null(notes)) NULL else FALSE);next}
            sent <- .eudr_time(n$sent_at)
            .scm_require(sent>=at)
            if(sent>e$review) e$miss(label) else if(before&&sent>=e$market) e$fail(label) else {
                e$test(label,n$immediate)
                if(!.eudr_text(n$id)) e$miss(paste0(label,".receipt")) else e$id(n$id)
            }
        }
    }
}

.eudr_primary <- function(t,e) {
    p <- t$primary
    diligence <- p$diligence_route
    if(identical(diligence,"simplified")) e$fact("negligible_mixing_circumvention")
    else if(identical(diligence,"full")) e$fact("article_10_11_completed")
    else e$test("diligence_route",if(is.null(diligence)) NULL else FALSE)
    for(k in c("size_qualification","self_produced","low_risk_country","article9_information","due_diligence_completed",
               "deforestation_free","legal_production","negligible_residual_risk")) e$fact(k)
    classification <- t$facts$low_risk_country
    if(!.eudr_text(classification$source)) e$miss("low_risk_country.source")
    if(!.eudr_text(classification$country)) e$miss("low_risk_country.country")
    else if(.eudr_text(p$establishment_country)) e$test("low_risk_country.country",classification$country==p$establishment_country)
    if (identical(classification$source,"32025R1093")) {
        b <- .eudr_country_benchmark(classification$country,e$day,e$known)
        e$test("low_risk_country.annex",if(is.null(b$risk_class)) NULL else identical(b$risk_class,"LOW"))
    }
    if(t$commodity=="wood") e$fact("degradation_free_after_2020")
    if(is.null(p$size_basis)||!p$size_basis %in% c("natural_person","micro_or_small","commodity_portion"))
        e$test("size_basis",if(is.null(p$size_basis)) NULL else FALSE)
    for(k in c("establishment_country","production_country")) if(!.eudr_text(p[[k]])) e$miss(k)
    if(.eudr_text(p$production_country)&&.eudr_text(p$establishment_country))
        e$test("same_country",p$production_country==p$establishment_country)
    d <- p$declaration
    route <- d$route
    if(is.null(route)||!route %in% c("information_system","legal_database"))
        e$test("declaration.route",if(is.null(route)) NULL else FALSE)
    else if(route=="information_system") e$previous("declaration.submission",d$submitted_at,TRUE)
    else {
        for(f in c("legal_basis","database_id")) if(!.eudr_text(d[[f]])) e$miss(paste0("declaration.",f))
        e$fact("database_annex_iii_complete")
    }
    if(.eudr_text(d$identifier)) e$id(d$identifier) else e$miss("declaration.identifier")
    e$previous("declaration.assignment",d$assigned_at,TRUE)
    if(identical(route,"information_system")&&!is.null(d$assigned_at)&&!is.null(d$submitted_at))
        .scm_require(d$assigned_at>=d$submitted_at)
    for(f in c("name","postal_address","country")) if(!.eudr_text(d[[f]])) e$miss(paste0("declaration.",f))
    if(.eudr_text(d$country)&&.eudr_text(p$production_country)) e$test("declaration.country",d$country==p$production_country)
    e$test("declaration.annex_iii_attestation",d$annex_iii_attestation)
    cross <- p$enters_or_leaves_union
    .scm_require(is.null(cross)||.ec_bool(cross))
    if(is.null(cross)) e$miss("enters_or_leaves_union")
    if(identical(t$action,"export")) e$test("export_external",cross)
    if(isTRUE(cross)&&!.eudr_text(d$eori)) e$miss("declaration.eori")
    product <- d$product
    for(f in c("hs_code","description","trade_name")) if(!.eudr_text(product[[f]])) e$miss(paste0("product.",f))
    if(!.eudr_text(t$hs_code)) e$miss("hs_code") else if(.eudr_text(product$hs_code))
        e$test("product.hs_code",grepl("^[0-9]{4}([0-9]{2}){0,3}$",product$hs_code) && t$hs_code==product$hs_code)
    if(is.null(product$annual_quantity)) e$miss("product.annual_quantity") else .scm_require(.q(product$annual_quantity)[1]>0)
    unit <- product$unit
    e$test("product.unit",if(is.null(unit)) NULL else if(isTRUE(cross)) unit=="kg" else unit %in% c("kg","m3","items"))
    if(isTRUE(cross)) {
        required <- product$supplementary_required
        .scm_require(is.null(required)||.ec_bool(required))
        if(is.null(required)) e$miss("supplementary_required") else if(required) {
            if(!.eudr_text(product$supplementary_unit)||is.null(product$supplementary_quantity)) e$miss("supplementary_quantity")
            else .scm_require(.q(product$supplementary_quantity)[1]>0)
        }
    } else if(identical(cross,FALSE)&&identical(unit,"kg")) {
        if(is.null(product$deviation_percent)) e$miss("deviation_percent") else .scm_require(.q(product$deviation_percent)[1]>=0)
    }
    ids <- if(is.null(t$required_plot_ids)) character() else .eudr_strs(t$required_plot_ids)
    if(!length(ids)) e$miss("lot_plot_links")
    locations <- .eudr_ids(d$locations)
    for(k in ids) {
        loc <- locations[[k]]
        if(!.eudr_text(loc$postal_address)&&!length(loc$coordinates)) e$miss(paste0(k,".location"))
        else if(!.eudr_text(loc$postal_address)) {
            coords <- loc$coordinates
            ok <- all(vapply(coords,function(point) length(point)==2L&&all(vapply(point,function(v)
                .eudr_text(v)&&grepl("^[+-]?[0-9]+[.][0-9]{6,}$",v),FALSE)),FALSE))
            pts <- if(ok) do.call(rbind,lapply(coords,function(pair) as.numeric(unlist(pair)))) else matrix(numeric(),0,2)
            ok <- ok&&.eudr_coordinate_range(coords)
            if(nrow(pts)==1&&t$commodity!="cattle") {
                if(is.null(loc$area_ha)) e$miss(paste0(k,".area_ha"))
                else {
                    area <- .q(loc$area_ha)
                    .scm_require(area[1]>0)
                    ok <- ok&&.q_cmp(area,.q(4))<=0
                }
            } else if(nrow(pts)!=1) {
                if(any(abs(diff(pts[,1]))>180)) e$miss(paste0(k,".antimeridian_review"))
                else ok <- ok&&.eudr_simple_ring(pts)
            }
            e$test(paste0(k,".geometry"),ok)
        }
        if(!.eudr_text(loc$country)) e$miss(paste0(k,".country"))
        else if(.eudr_text(p$production_country)) e$test(paste0(k,".country"),loc$country==p$production_country)
    }
    if(e$review>=e$market) {
        if(!"customers" %in% names(t)) e$miss("customers")
        e$fact("customer_list_complete")
        by_recipient <- .eudr_ids(t$reference_communications)
        for(cust in names(.eudr_ids(t$customers))) {
            r <- by_recipient[[cust]]
            if(is.null(r)) e$test(paste0(cust,".identifier_shared"),if(!"reference_communications" %in% names(t)) NULL else FALSE)
            else if(is.null(r$sent_at)||.eudr_time(r$sent_at)>e$review) e$miss(paste0(cust,".identifier_shared"))
            else {
                e$test(paste0(cust,".identifier_shared"),.eudr_text(d$identifier)&&identical(r$identifier,d$identifier))
                if(!is.null(d$assigned_at)) .scm_require(r$sent_at>=d$assigned_at)
            }
        }
    }
}
