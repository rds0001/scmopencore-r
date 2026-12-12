.ec_named <- function(rows) {
    ids <- vapply(rows, function(x) {
        .scm_require(is.character(x$id) && length(x$id) == 1 && nzchar(x$id))
        x$id
    }, "")
    .scm_require(!anyDuplicated(ids))
    stats::setNames(rows, ids)[order(ids, method = "radix")]
}
.ec_day <- function(x) {
    .scm_require(is.numeric(x) && length(x) == 1 && is.finite(x) && x >= 0 &&
                 x == floor(x) && x < .Machine$integer.max)
    as.integer(x)
}
.ec_bool <- function(x) is.logical(x) && length(x) == 1L && !is.na(x)

.ec_discount <- function(d, units, price) {
    uom <- .p_id(d$basis_uom)
    ratio <- .q_nonnegative(d$basis_per_purchase_unit)
    eligible <- .q_nonnegative(d$eligible_unit_price)
    .scm_require(ratio[1]>0 && .q_cmp(eligible,price)<=0 &&
        length(d$method)==1L && d$method %in% c("all_units","incremental"),"ERR_DISCOUNT_BASIS")
    prior <- .q_nonnegative(if(is.null(d$prior_basis_qty)) 0 else d$prior_basis_qty)
    basis <- .q_mul(units,ratio)
    end <- .q_plus(prior,basis)
    tiers <- lapply(d$tiers,function(x) list(lo=.q_nonnegative(x$from_qty),rate=.q_nonnegative(x$rate)))
    breaks <- vapply(tiers,function(x) .q_value(x$lo),0)
    tiers <- tiers[order(breaks)]
    .scm_require(length(breaks)>0 && min(breaks)==0 && !anyDuplicated(breaks) &&
        all(vapply(tiers,function(x) .q_cmp(x$rate,.q(1))<=0,FALSE)),"ERR_DISCOUNT_TIERS")
    weighted <- .q(0)
    for (i in seq_along(tiers)) {
        t <- tiers[[i]]
        if (.q_cmp(t$lo,end)>0) break
        if (d$method=="all_units") weighted <- .q_mul(t$rate,basis)
        else {
            lower <- if (.q_cmp(t$lo,prior)<0) prior else t$lo
            upper <- end
            if (i<length(tiers) && .q_cmp(tiers[[i+1L]]$lo,end)<0) upper <- tiers[[i+1L]]$lo
            if (.q_cmp(upper,lower)>0)
                weighted <- .q_plus(weighted,.q_mul(.q_plus(upper,lower,-1),t$rate))
        }
    }
    list(amount=.q_mul(eligible,.q_div(weighted,ratio)),
         basis=list(uom=uom,basis_qty=.q_text(basis),prior_qty=.q_text(prior),closing_qty=.q_text(end)))
}

economics_landed_cost <- function(qty=NULL, unit_price=NULL, charges=NULL, currency=NULL, discount=NULL,
                                  delivery_terms=NULL, lines=NULL, settlement_quantum=NULL) {
    if (!is.null(lines)) return(.scm_calculate("economics.landed_cost",as.list(environment()),{
        .scm_require(is.null(qty) && is.null(unit_price) && is.null(discount) && !is.null(settlement_quantum),"ERR_SHIPMENT_PROFILE")
        .ec_landed_lines(lines,charges,currency,settlement_quantum,delivery_terms)
    },limits="Single shipment, explicit buyer responsibility and FX per cost."))
    .scm_calculate("economics.landed_cost", as.list(environment()), {
        .scm_require(is.null(settlement_quantum),"ERR_SHIPMENT_PROFILE")
        units <- .q_nonnegative(qty)
        .scm_require(units[1] > 0)
        price <- .q_nonnegative(unit_price)
        base <- .q_mul(units,price)
        extra <- list()
        if (!is.null(delivery_terms))
            extra$delivery_terms <- lapply(delivery_terms[c("incoterm","named_place","edition")],.p_id)
        if (!is.null(discount)) {
            d <- .ec_discount(discount,units,price)
            extra$gross_purchase <- .q_text(base)
            extra$discount_amount <- .q_text(d$amount)
            extra$discount_basis <- d$basis
            base <- .q_plus(base,d$amount,-1)
        }
        embedded <- .q(0)
        cost <- cash <- base
        components <- list()
        entries <- .ec_named(charges)
        for (k in names(entries)) {
            row <- entries[[k]]
            .scm_require(all(vapply(row[c("buyer_pays","included_in_price","recoverable")], .ec_bool, FALSE)))
            fx <- .q_nonnegative(row$fx_to_currency)
            .scm_require(fx[1] > 0)
            amount <- .q_mul(.q_nonnegative(row$amount), fx)
            paid <- if (row$buyer_pays && !row$included_in_price) amount else .q(0)
            retained <- if (row$recoverable) .q(0) else paid
            if (row$recoverable && row$buyer_pays && row$included_in_price) {
                embedded <- .q_plus(embedded,amount)
                retained <- .q_mul(.q(-1),amount)
            }
            cash <- .q_plus(cash, paid)
            cost <- .q_plus(cost, retained)
            components[[k]] <- list(cash = .q_text(paid), cost = .q_text(retained))
        }
        .scm_require(.q_cmp(embedded,base)<=0,"ERR_EMBEDDED_RECOVERY")
        c(extra,list(currency = currency, purchase = .q_text(base), components = components,
             cash_out = .q_text(cash), landed_cost = .q_text(cost), unit_cost = .q_text(.q_div(cost,units)),
             recoverable = .q_text(.q_plus(cash,cost,-1))))
    }, limits = "Single shipment, explicit buyer responsibility and FX per cost.")
}

economics_contribution <- function(baseline, candidate, currency, valuation_horizon = NULL, contracts = NULL) {
    .scm_calculate("economics.contribution", as.list(environment()), {
        if (!is.null(valuation_horizon))
            .scm_require(length(valuation_horizon)==2L &&
                .ec_day(valuation_horizon[[1L]])<=.ec_day(valuation_horizon[[2L]]))
        signs <- c(revenue=1,variable_cost=-1,penalty=-1,opportunity_cost=-1,fixed_cost=-1,
                   write_down=-1,sunk_cost=0,inventory_release=0)
        account <- function(events) {
            perf <- stats::setNames(list(),character())
            charged <- character()
            total <- stats::setNames(lapply(seq_len(5),function(i) .q(0)),names(signs)[1:5])
            for (r in .ec_named(events)) {
                .scm_require(length(r$kind)==1L && r$kind %in% names(signs))
                if (!is.null(valuation_horizon)) {
                    day <- .ec_day(r$day)
                    if (day<valuation_horizon[[1L]] || day>valuation_horizon[[2L]]) next
                }
                .scm_require(!"currency" %in% names(r) || identical(r$currency,currency),"ERR_CURRENCY_MISMATCH")
                if ("contract_id" %in% names(r)) {
                    .scm_require(!is.null(contracts) && !r$contract_id %in% charged,"ERR_CONTRACT_PENALTY")
                    charged <- c(charged,r$contract_id)
                    derived <- .settle_penalty(r,contracts)
                    if (!is.null(derived$status)) return(derived)
                    amount <- derived$amount
                    perf[[r$id]] <- derived$trace
                } else {
                    amount <- .q_nonnegative(r$amount)
                    if ("cap" %in% names(r)) {
                        .scm_require(identical(r$kind,"penalty"),"ERR_PENALTY_CAP")
                        cap <- .q_nonnegative(r$cap)
                        if (.q_cmp(cap,amount)<0) amount <- cap
                    }
                }
                if (!is.null(r$allocation)) {
                    shares <- .p_map(r$allocation$shares,.q_nonnegative)
                    beneficiary <- .p_id(r$allocation$beneficiary)
                    .scm_require(beneficiary %in% names(shares) &&
                        .q_cmp(Reduce(.q_plus,shares,init=.q(0)),.q(1))==0,"ERR_ALLOCATION_POLICY")
                    amount <- .q_mul(amount,shares[[beneficiary]])
                }
                old <- total[[r$kind]]
                total[[r$kind]] <- if(is.null(old)) amount else .q_plus(old,amount)
            }
            margin <- Reduce(.q_plus,lapply(names(total),function(k) .q_mul(.q(signs[[k]]),total[[k]])))
            display <- list(components=lapply(total,.q_text),net=.q_text(margin))
            if (!is.null(contracts)) display$performance <- perf
            list(total=total,display=display)
        }
        a <- account(baseline)
        b <- if (is.null(a$status)) account(candidate) else a
        if (!is.null(b$status)) b else {
        keys <- names(signs)[names(signs) %in% union(names(a$total),names(b$total))]
        component <- function(x,k) if(is.null(x[[k]])) .q(0) else x[[k]]
        bridge <- stats::setNames(lapply(keys,function(k)
            .q_mul(.q(signs[[k]]),.q_plus(component(b$total,k),component(a$total,k),-1))),keys)
        list(currency=currency,baseline=a$display,candidate=b$display,
             delta=.q_text(Reduce(.q_plus,bridge)),component_bridge=lapply(bridge,.q_text))
        }
    })
}

economics_cashflow <- function(initial_cash, payments, currency, milestones = NULL, discount = NULL) {
    .scm_calculate("economics.cashflow", as.list(environment()), {
        opening <- balance <- minimum <- .q(initial_cash)
        flows <- list()
        trace <- deferred <- list()
        rows <- .ec_named(payments)
        for (id in names(rows)) {
            row <- rows[[id]]
            source <- .settle_or(row$currency,currency)
            fx <- row$fx_to_currency
            if (!identical(source,currency) || !is.null(fx))
                .scm_require(!is.null(fx) && .q_nonnegative(fx)[1L]>0 &&
                    (!identical(source,currency) || .q_cmp(.q(fx),.q(1))==0),"ERR_CURRENCY_MISMATCH")
            t <- .ec_day(row$day)
            amount <- .q_mul(.q(row$amount),.q(.settle_or(fx,1)))
            lag <- .ec_day(.settle_or(row$payment_lag,0))
            .scm_require(!"payment_lag" %in% names(row) || !is.null(row$milestone),"ERR_PAYMENT_TRIGGER")
            if (!is.null(row$milestone)) {
                met <- milestones[[row$milestone]]
                if (is.null(met)) {
                    deferred <- c(deferred, list(id))
                    next
                }
                t <- max(t, .ec_day(met)+lag)
            }
            key <- as.character(t)
            old <- flows[[key]]
            flows[[key]] <- if (is.null(old)) amount else .q_plus(old,amount)
        }
        for (t in sort(as.integer(names(flows)))) {
            amount <- flows[[as.character(t)]]
            balance <- .q_plus(balance, amount)
            if (.q_cmp(balance,minimum) < 0) minimum <- balance
            trace <- c(trace,list(list(day = t, flow = .q_text(amount), balance = .q_text(balance))))
        }
        out <- list(currency = currency, opening = .q_text(opening), closing = .q_text(balance),
             peak_funding = if (minimum[1] < 0) .q_text(.q_mul(.q(-1),minimum)) else "0",
             trace = trace, deferred = deferred)
        if (!is.null(discount)) out$discounted <- .settle_pv(trace,discount,opening)
        out
    })
}

.ec_flow_fx <- function(flow,currency) {
    foreign <- !is.null(flow$currency) && !identical(flow$currency,currency)
    factor <- flow$fx_to_currency
    .scm_require(!foreign || !is.null(factor),"ERR_FLOW_FX")
    if (is.null(factor)) factor <- 1
    .scm_require(.scm_num(factor)>0 && (foreign || .scm_num(factor)==1),"ERR_FLOW_FX")
    factor
}

economics_lifecycle_tco <- function(alternatives, functional_unit, discount_rate, horizon_years, currency,
                                    price_basis=NULL,usage_profile=NULL) {
    if (!is.null(usage_profile)) return(.scm_calculate("economics.lifecycle_tco",as.list(environment()),
        .ec_usage_tco(alternatives,functional_unit,discount_rate,horizon_years,currency,price_basis,usage_profile)))
    .scm_calculate("economics.lifecycle_tco",as.list(environment()),{
        rate <- .scm_num(discount_rate)
        horizon <- .ec_day(horizon_years)
        .scm_require(rate > -1 && (is.null(price_basis)||price_basis %in% c("real","nominal")))
        totals <- components <- reasons <- stats::setNames(list(),character())
        excluded <- list()
        rows <- .ec_named(alternatives)
        .scm_require(!any(vapply(rows,function(a) any(vapply(a$flows,function(f) "cost_per_usage_unit" %in% names(f),FALSE)),FALSE)),
                     "ERR_USAGE_PROFILE")
        declared <- unique(unlist(lapply(rows,function(a) if(isTRUE(a$qualified) && identical(a$functional_unit,functional_unit)) a$price_basis)))
        .scm_require(all(declared %in% c("real","nominal")),"ERR_PRICE_BASIS")
        mixed <- is.null(price_basis) && length(declared)>1
        if(is.null(price_basis) && length(declared)==1) price_basis <- unname(declared)
        if (mixed) list(status="UNDETERMINED",code="MIXED_PRICE_BASES",lowest_cost=NULL) else {
        base <- .ec_signed_add(.ec_signed(1),.ec_signed(discount_rate))
        divisor <- .ec_compound(base,horizon)
        zero <- .ec_signed(0)
        best <- NULL
        for (k in names(rows)) {
            option <- rows[[k]]
            reason <- NULL
            if(!identical(option$functional_unit,functional_unit)||!isTRUE(option$qualified))
                reason <- "FUNCTION_OR_QUALIFICATION"
            else if(!is.null(price_basis) && !identical(option$price_basis,price_basis))
                reason <- "PRICE_BASIS"
            life <- option$service_life_years
            if(!is.null(life)) {
                life <- .ec_day(life)
                .scm_require(life>0)
                if(life<horizon && !isTRUE(option$repeatable)) reason <- "REPLACEMENT_UNQUALIFIED"
            }
            if(!is.null(reason)) {
                excluded <- c(excluded,list(k)); reasons[[k]] <- reason
                next
            }
            by_kind <- stats::setNames(list(),character())
            cycles <- if(is.null(life)) 0 else seq(0,max(horizon-1,0),by=life)
            for(r in .ec_named(option$flows)) {
                year <- .ec_day(r$year)
                .scm_require(is.null(life)||year<=life,"ERR_CYCLE_FLOW")
                cat <- if(is.null(r$kind)) "cost" else r$kind
                .scm_require(is.character(cat) && length(cat)==1L && nzchar(cat))
                cost <- .ec_signed_mul(.ec_signed(r$cost),.ec_signed(.ec_flow_fx(r,currency)))
                for(start in cycles) {
                    if(start+year<=horizon) {
                        contribution <- .ec_signed_mul(cost,.ec_compound(base,horizon-start-year))
                        previous <- by_kind[[cat]]
                        by_kind[[cat]] <- if(is.null(previous)) contribution else .ec_signed_add(previous,contribution)
                    }
                }
            }
            if(!is.null(option$terminal_residual)) {
                .scm_require(!is.null(life) && horizon%%life!=0,"ERR_RESIDUAL_BOUNDARY")
                residual <- .ec_signed(option$terminal_residual)
                .scm_require(residual$sign>=0)
                previous <- by_kind[["terminal_residual"]]
                by_kind[["terminal_residual"]] <- .ec_signed_add(if(is.null(previous)) zero else previous,residual,-1)
            }
            totals[[k]] <- Reduce(.ec_signed_add,by_kind,init=zero)
            if(is.null(best) || .ec_signed_add(totals[[k]],totals[[best]],-1)$sign<0) best <- k
            components[[k]] <- lapply(by_kind,.ec_signed_ratio,divisor)
        }
        list(status=if(length(totals)) "OK" else "UNDETERMINED",currency=currency,
             present_cost=lapply(totals,.ec_signed_ratio,divisor),excluded=excluded,excluded_reasons=reasons,
             present_cost_by_component=components,
             lowest_cost=best)
        }
    })
}
