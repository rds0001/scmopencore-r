.bid_interval <- function(r) {
    bounds <- c(.ec_day(r$start), .ec_day(r$end))
    .scm_require(bounds[1] < bounds[2], "ERR_CALENDAR_INTERVAL")
    bounds
}

.bid_slot <- function(earliest, duration, windows, occupied) {
    for (window in windows) {
        start <- max(earliest, window[1])
        for (booking in occupied) {
            if (booking[2] <= start) next
            if (booking[1] >= start + duration) break
            start <- booking[2]
        }
        if (start + duration <= window[2]) return(start)
    }
    NULL
}

bid_example <- function() {
    jsonlite::fromJSON(system.file("extdata","electrical_distribution_bid.json",
                                  package = "scmopencore", mustWork = TRUE), simplifyVector = FALSE)
}

evaluate_bid <- function(inputs) {
    award_day <- if (is.null(inputs$award_day)) 0 else .ec_day(inputs$award_day)
    required <- unlist(inputs$required_evidence, use.names = FALSE)
    .scm_require(!anyDuplicated(required))
    facts <- inputs$evidence[required]
    names(facts) <- required
    .scm_require(all(vapply(facts,function(x) is.null(x) || .ec_bool(x),FALSE)))
    missing <- sort(names(facts)[vapply(facts,is.null,FALSE)], method = "radix")
    blocked <- sort(names(facts)[vapply(facts,identical,FALSE,y = FALSE)], method = "radix")
    if (length(missing) || length(blocked))
        return(list(status = if (length(blocked)) "BLOCK" else "UNDETERMINED", best_option = NULL,
                    blocked = as.list(blocked), missing = as.list(missing),
                    options = stats::setNames(list(), character())))
    horizon <- .ec_day(inputs$horizon_day)
    due <- .ec_day(inputs$due_day)
    fat <- .ec_day(inputs$fat_days)
    install <- .ec_day(inputs$install_days)
    transit <- .ec_day(inputs$transport_days)
    .scm_require(fat > 0 && install > 0)
    ordered <- function(rows) {
        intervals <- lapply(rows,.bid_interval)
        intervals[order(vapply(intervals, function(x) x[1], 0.0))]
    }
    windows <- ordered(inputs$site_windows)
    .scm_require(all(vapply(windows,function(x) x[2] <= horizon,FALSE)))
    bookings <- inputs$bookings
    .scm_require(all(vapply(bookings,function(x) x$resource %in% c("FAT","INSTALL"),FALSE)))
    occupied <- function(resource) ordered(Filter(function(r) identical(r$resource,resource),bookings))
    test_calendar <- occupied("FAT")
    site_calendar <- occupied("INSTALL")
    installments <- inputs$installments
    shares <- lapply(installments, function(r) .q_nonnegative(r$share))
    .scm_require(.q_cmp(Reduce(.q_plus, shares, init=.q(0)),.q(1)) == 0 &&
                 all(vapply(installments, function(r) r$event %in% c("award","fat_finish","install_finish"), FALSE)),
                 "ERR_PAYMENT_SCHEDULE")
    price <- .q_nonnegative(inputs$offer_price)
    target <- .q_nonnegative(inputs$target_contribution_rate)
    .scm_require(.q_cmp(target,.q(1)) < 0)
    fraction <- .q_plus(.q(1),target,-1)
    cost <- lapply(inputs$costs[c("material","fat","installation")],.q_nonnegative)
    direct <- Reduce(.q_plus,cost)
    penalty_rate <- .q_nonnegative(inputs$damages_per_day)
    cap <- if (!is.null(inputs$damages_cap)) .q_nonnegative(inputs$damages_cap)
    options <- list()
    margins <- list()
    rows <- .ec_named(inputs$options)
    base <- inputs$base_option
    .scm_require(base %in% names(rows))
    for (k in names(rows)) {
        row <- rows[[k]]
        material <- max(award_day,.ec_day(row$material_day))
        extra <- .q_nonnegative(row$expedite_cost)
        t <- .bid_slot(material,fat,list(c(0,horizon)),test_calendar)
        site <- if (!is.null(t)) .bid_slot(t+fat+transit,install,windows,site_calendar)
        if (is.null(site)) {
            options[[k]] <- list(status="INFEASIBLE",reason=if (is.null(t)) "NO_FAT_SLOT" else "NO_INSTALL_SLOT")
            next
        }
        finish <- site + install
        penalty <- .q_mul(.q(max(0,finish-due)),penalty_rate)
        if (!is.null(cap) && .q_cmp(penalty,cap) > 0) penalty <- cap
        total <- .q_plus(direct,.q_plus(extra,penalty))
        margin <- .q_plus(price,total,-1)
        milestone <- c(award=award_day, fat_finish=t+fat, install_finish=finish)
        payment <- function(id,day,amount) list(id=id,day=unname(day),amount=.q_text(amount))
        pay <- lapply(seq_along(installments),function(i) {
            r <- installments[[i]]
            payment(paste0("sale-",i),milestone[r$event]+.ec_day(r$lag),.q_mul(price,shares[[i]]))
        })
        neg <- function(x) .q_mul(.q(-1),x)
        pay <- c(pay,list(payment("material",material,neg(.q_plus(cost$material,extra))),
                          payment("fat",t+fat,neg(cost$fat)),
                          payment("installation",finish,neg(.q_plus(cost$installation,penalty)))))
        currency <- if (is.null(inputs$currency)) "currency units" else inputs$currency
        cash <- economics_cashflow(inputs$initial_cash,pay,currency)
        .scm_require(cash$status == "OK","ERR_CASHFLOW")
        cents <- .q_mul(.q(100),.q_div(total,fraction))
        rounded <- cents[1] %/% cents[2] + as.integer(cents[1] %% cents[2] > 0)
        margins[[k]] <- margin
        options[[k]] <- list(status="OK",fat_start=t,fat_finish=t+fat,install_start=site,
                             install_finish=finish,damages=.q_text(penalty),contribution=.q_text(margin),
                             min_offer_price=.q_text(.q_reduce(rounded,100)),peak_funding=cash$value$peak_funding,
                             cash_trace=cash$value$trace)
    }
    best <- NULL
    for (k in names(margins)) {
        if (is.null(best) || .q_cmp(margins[[k]],margins[[best]]) > 0 ||
            (.q_cmp(margins[[k]],margins[[best]]) == 0 && k == base)) best <- k
        improve <- if (!is.null(margins[[base]])) .q_plus(margins[[k]],margins[[base]],-1)
        options[[k]]["net_improvement"] <- list(if (!is.null(improve)) .q_text(improve))
        options[[k]]["break_even_expedite_cost"] <- list(if (!is.null(improve))
            .q_text(.q_plus(improve,.q(rows[[k]]$expedite_cost))))
    }
    list(status=if (length(margins)) "OK" else "INFEASIBLE",best_option=best,options=options)
}

.bid_material <- function(stock, need, horizon, knowledge) {
    visible <- function(rows) {
        keep <- Filter(function(r) .ec_day(r$known_day)<=knowledge && .ec_day(r$day)<=horizon, rows)
        unname(lapply(.ec_named(keep),function(r) list(day=r$day,qty=r$qty)))
    }
    profile <- promise_atp(stock$initial_free_qty,stock$protected_qty,0L,horizon,
                           visible(stock$receipts),visible(stock$commitments))
    if (profile$status!="OK") return(NULL)
    target <- .q_plus(need,.q_nonnegative(stock$protected_qty))
    earliest <- NULL
    for (r in rev(profile$value$balances)) {
        if (.q_cmp(.q(r$qty),target)<0) break
        earliest <- r$day
    }
    earliest
}

quote_customer_solution <- function(inputs) {
    as_of <- inputs$as_of
    known_at <- inputs$known_at
    .scm_day(as_of)
    .scm_day(known_at)
    knowledge <- .ec_day(inputs$known_day)
    effective <- if (is.null(inputs$effective_day)) knowledge else .ec_day(inputs$effective_day)
    terms <- inputs$terms
    horizon <- .ec_day(terms$horizon_day)
    rows <- .ec_named(inputs$variants)
    start <- if (is.null(terms$valid_from_day)) 0 else .ec_day(terms$valid_from_day)
    award <- max(knowledge,start,if (is.null(terms$award_day)) knowledge else .ec_day(terms$award_day))
    if ("valid_until_day" %in% names(terms)) {
        expiry <- .ec_day(terms$valid_until_day)
        .scm_require(start<=expiry,"ERR_QUOTE_VALIDITY")
        if (award>expiry)
            return(list(workflow_id="W01",status="BLOCK",best_variant=NULL,pareto_front=list(),
                        variants=lapply(rows,function(r) list(status="BLOCK",blocked=list("quote_validity"),missing=list()))))
    }
    .scm_require(length(rows)>0)
    effective <- if(is.null(inputs$effective_day)) knowledge else .ec_day(inputs$effective_day)
    award_date <- .scm_day(as_of)+(award-effective)
    variants <- points <- eligible <- list()
    for (key in names(rows)) {
        v <- rows[[key]]
        from <- if (!is.null(v$valid_from)) .scm_day(v$valid_from)
        until <- if (!is.null(v$valid_to)) .scm_day(v$valid_to)
        .scm_require(is.null(from) || is.null(until) || from<until,"ERR_QUOTE_VALIDITY")
        if ((!is.null(from) && award_date<from) || (!is.null(until) && award_date>=until)) {
            variants[[key]] <- list(status="BLOCK",blocked=list("variant_validity"),missing=list())
            next
        }
        .scm_require(is.null(v$qualified)||.ec_bool(v$qualified))
        evidence <- terms$evidence
        for (name in names(v$evidence)) {
            flag <- v$evidence[[name]]
            .scm_require(is.null(flag)||.ec_bool(flag))
            if (name %in% names(evidence)) {
                pair <- list(evidence[[name]],flag)
                flag <- if (any(vapply(pair,identical,FALSE,y=FALSE))) FALSE else
                    if(any(vapply(pair,is.null,FALSE))) NULL else TRUE
            }
            evidence[name] <- list(flag)
        }
        evidence["technical_qualification"] <- list(v$qualified)
        mandatory <- sort(unique(c(unlist(terms$required_evidence),unlist(v$required_evidence),
                                   "technical_qualification")),method="radix")
        for (check in v$material_profile_checks) {
            name <- paste0("rule:",check$profile$id)
            .scm_require(!(name %in% names(evidence)),"ERR_DUPLICATE_CHECK")
            rule <- trade_product_restrictions(check$transaction,check$profile,as_of,known_at)
            evidence[name] <- list(switch(rule$status,PASS=TRUE,BLOCK=FALSE,NULL))
            mandatory <- c(mandatory,name)
        }
        facts <- evidence[mandatory]
        names(facts) <- mandatory
        .scm_require(all(vapply(facts,function(v) is.null(v)||.ec_bool(v),FALSE)))
        blocked <- names(facts)[vapply(facts,identical,FALSE,y=FALSE)]
        missing <- names(facts)[vapply(facts,is.null,FALSE)]
        if (length(blocked)||length(missing)) {
            variants[[key]] <- list(status=if(length(blocked)) "BLOCK" else "UNDETERMINED",
                blocked=as.list(sort(blocked,method="radix")),missing=as.list(sort(missing,method="radix")))
            next
        }
        bill <- bom_explode(v$root,v$qty,v$edges,as_of=effective,known_at=knowledge)
        if (bill$status!="OK") {
            variants[[key]] <- list(status="ERROR",reason=bill$value$code)
            next
        }
        req <- bill$value$leaf_requirements
        parts <- short <- unknown <- list()
        cost <- .q(0)
        for (m in names(req)) {
            stock <- v$materials[[m]]
            if (is.null(stock)||is.null(stock$unit_price)) {unknown <- c(unknown,list(m));next}
            need <- .q_nonnegative(req[[m]])
            t <- .bid_material(stock,need,horizon,knowledge)
            if(is.null(t)) {short <- c(short,list(m));next}
            parts[[m]] <- t
            cost <- .q_plus(cost,.q_mul(need,.q_nonnegative(stock$unit_price)))
        }
        if(length(short)||length(unknown)) {
            variants[[key]] <- list(status=if(length(short)) "INFEASIBLE" else "UNDETERMINED",
                                    short_materials=short,missing_materials=unknown,requirements=req)
            next
        }
        ready <- max(knowledge,unlist(parts))
        local <- terms
        local$award_day <- award
        local$costs$material <- .q_text(cost)
        local$required_evidence <- mandatory
        local$evidence <- evidence
        local$base_option <- key
        local$options <- list(list(id=key,material_day=ready,expedite_cost=v$expedite_cost))
        offer <- evaluate_bid(local)$options[[key]]
        freight <- if(!is.null(v$freight)) do.call(emissions_transport,v$freight)
        kg <- if(!is.null(freight)&&freight$status=="OK") freight$value$kg_co2e
        variants[[key]] <- list(status=offer$status,material_ready_day=ready,requirements=req,
                 material_days=parts,landed_material_cost=.q_text(cost),offer=offer,transport_kg_co2e=kg)
        if (offer$status=="OK") {
            eligible[[key]] <- .q(offer$contribution)
            if(!is.null(kg)) points <- c(points,list(list(id=key,feasible=TRUE,
                objectives=list(finish=offer$install_finish,contribution=offer$contribution,transport=kg))))
        }
    }
    base <- inputs$base_variant
    .scm_require(is.null(base)||base %in% names(rows))
    best <- NULL
    for (key in names(eligible)) {
        improve <- if(!is.null(base) && base %in% names(eligible)) .q_plus(eligible[[key]],eligible[[base]],-1)
        variants[[key]]$offer["net_improvement"] <- list(if (!is.null(improve)) .q_text(improve))
        variants[[key]]$offer["break_even_expedite_cost"] <- list(if(!is.null(improve))
            .q_text(.q_plus(improve,.q_nonnegative(rows[[key]]$expedite_cost))))
        if (is.null(best)||.q_cmp(eligible[[key]],eligible[[best]])>0||
            (.q_cmp(eligible[[key]],eligible[[best]])==0 && variants[[key]]$offer$install_finish <
             variants[[best]]$offer$install_finish)) best <- key
    }
    front <- scenarios_pareto(points,list(finish="min",contribution="max",transport="min"))$value$front
    states <- unique(vapply(variants,function(r) r$status,""))
    state <- if (!is.null(best)) "OK" else if("UNDETERMINED" %in% states) "UNDETERMINED" else
        if("ERROR" %in% states) "ERROR" else if(identical(unname(states),"BLOCK")) "BLOCK" else "INFEASIBLE"
    list(workflow_id="W01",status=state,best_variant=best,variants=variants,pareto_front=front)
}
