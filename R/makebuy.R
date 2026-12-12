# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.mb_text <- function(v) is.character(v)&&length(v)==1L&&!is.na(v)&&nzchar(trimws(v))
.mb_integer <- function(v) {
    .scm_require(is.numeric(v)&&length(v)==1L&&is.finite(v)&&v>=0&&v==floor(v))
    as.numeric(v)
}
.mb_value <- function(x,default) if(is.null(x)) default else x
.mb_vec <- function(x,n,parse) {
    if(is.list(x)||length(x)>1L) {
        .scm_require(length(x)==n)
        return(unname(vapply(x,parse,0.0)))
    }
    rep(parse(x),n)
}
.mb_starts <- function(x,n) {
    if(is.null(x)) return(seq_len(n)-1L)
    values <- sort(unname(vapply(x,.mb_integer,0.0)))
    .scm_require(!anyDuplicated(values)&&all(values<n))
    values
}
.mb_empty <- function() stats::setNames(list(),character())
.mb_crossing <- function(make_cap,buy_cap,qualified,fixed_diff,slope_diff) {
    capacity <- min(make_cap,buy_cap)
    if(!qualified) status <- "NO_QUALIFIED_BUY"
    else if(capacity==0) status <- "NO_COMMON_CAPACITY"
    else if(slope_diff==0) status <- if(fixed_diff==0) "COINCIDENT" else "PARALLEL"
    else {
        qty <- fixed_diff/slope_diff
        if(qty<=0) status <- "NONPOSITIVE"
        else if(qty>capacity) status <- "OUTSIDE_CAPACITY"
        else if(abs(fixed_diff) %% abs(slope_diff)!=0) status <- "BETWEEN_INTEGER_QUANTITIES"
        else status <- "FEASIBLE"
    }
    list(status=status,common_capacity=capacity)
}
.mb_inventory <- function(spec,demand) {
    if(is.null(spec)) return(NULL)
    .scm_require(is.list(spec))
    n <- length(demand)
    opening <- .mb_integer(.mb_value(spec$opening_stock,0))
    arrivals <- numeric(n)
    firm <- list()
    rows <- .robust_records(.mb_value(spec$firm_receipts,list()))
    for(key in sort(names(rows))) {
        r <- rows[[key]]
        day <- .mb_integer(r$arrival_period)
        qty <- .mb_integer(r$qty)
        .scm_require(day<n && qty>0)
        firm[[length(firm)+1L]] <- list(id=key,arrival_period=day,qty=qty,
            payment_period=.mb_integer(r$payment_period),unit_cost=.scm_nonnegative(r$unit_cost))
        arrivals[day+1L] <- arrivals[day+1L]+qty
    }
    terminal <- opening
    for(i in seq_len(n)) terminal <- max(0,terminal+arrivals[i]-demand[i])
    maximum <- sum(demand)+terminal
    list(opening=opening,arrivals=arrivals,firm=firm,terminal=terminal,
         capacity=pmin(maximum,.mb_vec(.mb_value(spec$capacity,maximum),n,.mb_integer)),
         holding=.mb_vec(.mb_value(spec$holding_cost,0),n,.scm_nonnegative))
}
.mb_eligible <- function(r,req) {
    q <- r$qualified
    .scm_require(is.null(q)||.ec_bool(q))
    lead <- if(is.null(r$lead_periods)) NULL else .mb_integer(r$lead_periods)
    fields <- c("functional_unit","service_class")
    .scm_require(all(vapply(fields,function(f) .mb_text(req[[f]]),FALSE)))
    mismatch <- any(vapply(fields,function(f) !is.null(r[[f]])&&!identical(r[[f]],req[[f]]),FALSE))
    if(identical(q,FALSE)||(!is.null(lead)&&lead>req$max_lead_periods)||mismatch) return("INELIGIBLE")
    if(is.null(q)||is.null(lead)||any(!vapply(fields,function(f) .mb_text(r[[f]]),FALSE))) return("UNDETERMINED")
    "ELIGIBLE"
}
.mb_input <- function(m) {
    .scm_require(is.list(m)&&.mb_text(m$currency)&&length(m$demand)>0&&is.list(m$requirements))
    n <- length(m$demand)
    req <- m$requirements
    .mb_integer(req$max_lead_periods)
    rate <- .scm_num(m$discount_rate)
    .scm_require(rate> -1)
    source <- function(r,internal=FALSE) {
        .scm_require(is.list(r))
        status <- .mb_eligible(r,req)
        if(status!="ELIGIBLE") {
            for(k in c("capacity","unit_cost","free_capacity","opportunity_per_unit")) if(is.null(r[[k]])) r[[k]] <- 0
            if(is.null(r$min_term)) r$min_term <- 1
        }
        a <- list(status=status,lead=.mb_value(r$lead_periods,0),lag=.mb_integer(.mb_value(r$payment_lag,0)),
                  capacity=.mb_vec(r$capacity,n,.mb_integer),unit_cost=.mb_vec(r$unit_cost,n,.scm_nonnegative),
                  working_capital_per_unit=.mb_vec(.mb_value(r$working_capital_per_unit,0),n,.scm_nonnegative))
        if(internal) {
            a$free_capacity <- .mb_vec(r$free_capacity,n,.mb_integer)
            a$opportunity_per_unit <- .mb_vec(r$opportunity_per_unit,n,.scm_nonnegative)
            a$fixed_cost <- .mb_vec(.mb_value(r$fixed_cost,0),n,.scm_nonnegative)
            .scm_require(all(a$free_capacity<=a$capacity))
        } else {
            for(k in c("quality_unit_cost","transport_unit_cost","retainer")) a[[k]] <- .mb_vec(.mb_value(r[[k]],0),n,.scm_nonnegative)
            a$starts <- .mb_starts(r$start_periods,n)
            a$term <- .mb_integer(r$min_term)
            .scm_require(a$term>=1)
            a$fee <- .scm_nonnegative(.mb_value(r$start_fee,0))
        }
        a
    }
    make <- source(m$make,TRUE)
    offers <- lapply(.robust_records(.mb_value(m$offers,list())),source)
    projects <- lapply(.robust_records(.mb_value(m$investments,list())),function(r) {
        .scm_require(is.null(r$exclusive_group)||.mb_text(r$exclusive_group))
        list(starts=.mb_starts(r$start_periods,n),lag=.mb_integer(r$commission_lag),group=r$exclusive_group,
             capacity=.mb_vec(r$capacity,n,.mb_integer),capex=.scm_nonnegative(r$capex),residual=.scm_nonnegative(r$residual_value),
             unit_extra=.mb_vec(.mb_value(r$unit_extra,0),n,.scm_nonnegative),running=.mb_vec(.mb_value(r$fixed_operating_cost,0),n,.scm_nonnegative))
    })
    demand <- .mb_vec(m$demand,n,.mb_integer)
    list(n=n,demand=demand,inventory=.mb_inventory(m$inventory,demand),make=make,offers=offers,projects=projects,rate=rate,
         initial=.scm_num(.mb_value(m$initial_cash,0)),receipts=.mb_vec(.mb_value(m$receipts,0),n,.scm_nonnegative))
}
.mb_flow <- function(time,category,value) list(time=time,category=category,value=value)
.mb_terms <- function(indices,values=1) {
    if(!length(indices)) return(numeric())
    stats::setNames(rep_len(values,length(indices)),as.character(indices))
}
.mb_range <- function(a,b) if(a>b) integer() else seq.int(a,b)
.mb_plan <- function(d) {
    p <- new.env(parent=emptyenv())
    p$d <- d
    p$upper <- numeric()
    p$effects <- p$tags <- p$constraints <- list()
    p$balance <- rep(list(integer()),d$n)
    p$var <- function(ub,kind,id,j,flows=list()) {
        i <- length(p$upper)+1L
        p$upper[i] <- ub
        p$tags[[i]] <- list(kind=kind,id=id,j=j)
        p$effects[[i]] <- flows
        i
    }
    p$row <- function(terms,sense,rhs) {
        p$constraints[[length(p$constraints)+1L]] <- list(terms=terms,sense=sense,rhs=rhs)
    }
    p$order <- function(src,j,cap,kind,id,extra=0,external=FALSE) {
        delivery <- j+src$lead
        i <- p$var(if(delivery<d$n) cap else 0,kind,id,j)
        if(delivery<d$n) {
            p$balance[[delivery+1L]] <- c(p$balance[[delivery+1L]],i)
            t <- j+1L+src$lag
            flows <- list(.mb_flow(t,if(external) "buy_variable" else "make_variable",-src$unit_cost[j+1L]))
            if(extra!=0) flows <- c(flows,list(.mb_flow(t,"investment_unit_extra",-extra)))
            if(external) flows <- c(flows,list(.mb_flow(t,"quality",-src$quality_unit_cost[j+1L]),.mb_flow(t,"transport",-src$transport_unit_cost[j+1L])))
            wc <- src$working_capital_per_unit[j+1L]
            if(wc!=0) flows <- c(flows,list(.mb_flow(j,"working_capital",-wc),.mb_flow(delivery+1L,"working_capital",wc)))
            p$effects[[i]] <- flows
        }
        i
    }
    p
}

.mb_internal <- function(p,enabled) {
    d <- p$d
    n <- d$n
    src <- d$make
    make <- list()
    for(i in seq_len(n)) {
        j <- i-1L
        cap <- if(enabled) src$capacity[i] else 0
        base <- p$order(src,j,cap,"base","")
        make[[i]] <- base
        displaced <- p$var(max(0,cap-src$free_capacity[i]),"displaced","",j,list(.mb_flow(i,"opportunity",src$opportunity_per_unit[i])))
        p$row(.mb_terms(c(base,displaced),c(1,-1)),"<=",src$free_capacity[i])
    }
    exclusivity <- list()
    for(k in names(d$projects)) {
        project <- d$projects[[k]]
        starts <- integer()
        for(s in project$starts) {
            ready <- s+project$lag
            flows <- list(.mb_flow(s,"capex",-project$capex),.mb_flow(n,"residual",project$residual))
            for(j in .mb_range(ready,n-1L)) flows <- c(flows,list(.mb_flow(j+1L,"investment_running",-project$running[j+1L])))
            starts <- c(starts,p$var(as.integer(enabled&&ready<n),"investment",k,s,flows))
        }
        p$row(.mb_terms(starts),"<=",1)
        if(!is.null(project$group)) exclusivity[[project$group]] <- c(exclusivity[[project$group]],starts)
        used <- integer()
        for(i in seq_len(n)) {
            j <- i-1L
            cap <- if(enabled) project$capacity[i] else 0
            qty <- p$order(src,j,cap,"asset",k,project$unit_extra[i])
            make[[i]] <- c(make[[i]],qty)
            active <- starts[project$starts+project$lag<=j]
            p$row(c(.mb_terms(qty),.mb_terms(active,-cap)),"<=",0)
            used <- c(used,qty)
        }
        p$row(c(.mb_terms(starts),.mb_terms(used,-1)),"<=",0)
    }
    for(group in exclusivity) p$row(.mb_terms(group),"<=",1)
    for(i in seq_len(n)) {
        ids <- make[[i]]
        maxqty <- sum(p$upper[ids])
        y <- p$var(as.integer(maxqty>0),"make_open","",i-1L,list(.mb_flow(i,"make_fixed",-src$fixed_cost[i])))
        p$row(c(.mb_terms(ids),.mb_terms(y,-maxqty)),"<=",0)
        p$row(c(.mb_terms(ids,-1),.mb_terms(y)),"<=",0)
    }
}

.mb_external <- function(p,enabled) {
    n <- p$d$n
    for(k in names(p$d$offers)) {
        src <- p$d$offers[[k]]
        allowed <- enabled&&src$status=="ELIGIBLE"
        starts <- opens <- orders <- integer()
        for(i in seq_len(n)) {
            j <- i-1L
            flows <- list(.mb_flow(j,"transition",-src$fee))
            for(h in .mb_range(n,j+src$term-1)) flows <- c(flows,list(.mb_flow(h+1,"retainer",-src$retainer[n])))
            start <- p$var(as.integer(allowed&&j %in% src$starts),"contract_start",k,j,flows)
            active <- p$var(as.integer(allowed),"contract_active",k,j,list(.mb_flow(i,"retainer",-src$retainer[i])))
            cap <- if(allowed) src$capacity[i] else 0
            q <- p$order(src,j,cap,"offer",k,external=TRUE)
            p$row(.mb_terms(c(q,active),c(1,-cap)),"<=",0)
            prev <- if(length(opens)) opens[length(opens)] else integer()
            p$row(c(.mb_terms(active),.mb_terms(c(start,prev),-1)),"<=",0)
            p$row(.mb_terms(c(start,active),c(1,-1)),"<=",0)
            if(length(prev)) p$row(.mb_terms(c(start,prev)),"<=",1)
            starts <- c(starts,start)
            opens <- c(opens,active)
            orders <- c(orders,q)
            compulsory <- starts[seq.int(max(1,i-src$term+1L),i)]
            p$row(c(.mb_terms(compulsory),.mb_terms(active,-1)),"<=",0)
        }
        p$row(.mb_terms(starts),"<=",1)
        p$row(c(.mb_terms(starts),.mb_terms(orders,-1)),"<=",0)
    }
}

.mb_ledger <- function(d,internal,displaced,assets,buys,investments,contracts,closing) {
    n <- d$n
    ledger <- c(list(.mb_empty()),lapply(d$receipts,function(v) list(receipts=v)))
    book <- function(t,cat,amount) {
        if(amount==0) return()
        i <- t+1L
        if(i>length(ledger)) length(ledger) <<- i
        entry <- .mb_value(ledger[[i]],.mb_empty())
        entry[[cat]] <- .mb_value(entry[[cat]],0)+amount
        ledger[[i]] <<- entry
    }
    working <- function(j,lead,q,deposit) {
        book(j,"working_capital",-q*deposit)
        book(j+lead+1L,"working_capital",q*deposit)
    }
    if(!is.null(d$inventory)) {
        for(r in d$inventory$firm) book(r$payment_period,"firm_supply",-r$qty*r$unit_cost)
        for(i in seq_len(n)) book(i,"inventory_holding",-closing[i]*d$inventory$holding[i])
    }
    for(k in names(investments)) {
        project <- d$projects[[k]];s <- investments[[k]]
        book(s,"capex",-project$capex)
        book(n,"residual",project$residual)
        for(j in .mb_range(s+project$lag,n-1L)) book(j+1L,"investment_running",-project$running[j+1L])
    }
    for(k in names(contracts)) {
        contract <- contracts[[k]];src <- d$offers[[k]]
        book(contract$start,"transition",-src$fee)
        for(j in seq.int(contract$start,contract$end)) book(j+1L,"retainer",-src$retainer[min(n,j+1L)])
    }
    src <- d$make
    for(i in seq_len(n)) {
        j <- i-1L
        made <- internal[i]+sum(vapply(assets,function(a) a[i],0.0))
        date <- i+src$lag
        if(made>0) {
            book(date,"make_variable",-made*src$unit_cost[i])
            book(i,"make_fixed",-src$fixed_cost[i])
            book(i,"opportunity",displaced[i]*src$opportunity_per_unit[i])
            working(j,src$lead,made,src$working_capital_per_unit[i])
        }
        for(k in names(assets)) book(date,"investment_unit_extra",-assets[[k]][i]*d$projects[[k]]$unit_extra[i])
        for(k in names(buys)) {
            q <- buys[[k]][i]
            if(q==0) next
            offer <- d$offers[[k]]
            due <- i+offer$lag
            book(due,"buy_variable",-q*offer$unit_cost[i])
            book(due,"quality",-q*offer$quality_unit_cost[i])
            book(due,"transport",-q*offer$transport_unit_cost[i])
            working(j,offer$lead,q,offer$working_capital_per_unit[i])
        }
    }
    ledger
}

.mb_variant <- function(d,mode) {
    n <- d$n
    p <- .mb_plan(d)
    .mb_internal(p,mode!="BUY" && d$make$status=="ELIGIBLE")
    .mb_external(p,mode!="MAKE")
    inv <- d$inventory
    stock <- integer()
    for(i in seq_len(n)) {
        terms <- .mb_terms(p$balance[[i]])
        rhs <- d$demand[i]
        if(!is.null(inv)) {
            stock[i] <- p$var(inv$capacity[i],"stock","",i-1L,list(.mb_flow(i,"inventory_holding",-inv$holding[i])))
            terms <- c(terms,.mb_terms(stock[i],-1))
            rhs <- rhs-inv$arrivals[i]
            if(i==1L) rhs <- rhs-inv$opening
            else terms <- c(terms,.mb_terms(stock[i-1L]))
        }
        p$row(terms,"<=",rhs)
        p$row(terms,">=",rhs)
    }
    if(length(stock)) p$row(.mb_terms(stock[n]),"<=",inv$terminal)
    keys <- sprintf("v%08d",seq_along(p$upper)-1L)
    discount <- function(t) (1+d$rate)^(-t)
    cost <- vapply(p$effects,function(effects) sum(vapply(effects,function(f) {
        (if(f$category=="opportunity") f$value else -f$value)*discount(f$time)
    },0.0)),0.0)
    .scm_require(all(is.finite(cost)))
    rows <- lapply(p$constraints,function(r) {
        a <- stats::setNames(numeric(length(keys)),keys)
        if(length(r$terms)) a[as.integer(names(r$terms))] <- r$terms
        list(sign=if(r$sense=="<=") 1 else -1,rhs=r$rhs,nominal=a,widths=list(),groups=list())
    })
    names(rows) <- paste0("c",seq_along(rows)-1L)
    model <- list(keys=keys,lower=stats::setNames(numeric(length(keys)),keys),upper=p$upper,integer=seq_along(keys),
                  cost=stats::setNames(cost,keys),sense="min",rows=rows)
    fit <- .robust_optimise(model)
    if(!is.null(fit$status)) return(list(status=fit$status,solver_status=fit$solver_status))
    units <- unname(unlist(fit$decision))
    failed <- list(status="NOT_SOLVED",solver_status="VERIFICATION_FAILED")
    for(r in p$constraints) {
        activity <- sum(units[as.integer(names(r$terms))]*r$terms)
        if((r$sense=="<=" && activity>r$rhs)||(r$sense==">=" && activity<r$rhs)) return(failed)
    }
    make <- buy <- internal <- displaced <- numeric(n)
    settled <- 0
    investments <- contracts <- .mb_empty()
    buys <- lapply(d$offers,function(x) numeric(n))
    assets <- lapply(d$projects,function(x) numeric(n))
    for(idx in which(units!=0)) {
        q <- units[idx]
        tag <- p$tags[[idx]]
        kind <- tag$kind;k <- tag$id;j <- tag$j;i <- j+1L
        if(kind %in% c("asset","base")) {
            at <- i+d$make$lead
            make[at] <- make[at]+q
            if(kind=="asset") assets[[k]][i] <- assets[[k]][i]+q else internal[i] <- internal[i]+q
        } else if(kind=="displaced") displaced[i] <- q
        else if(kind=="investment") investments[[k]] <- j
        else if(kind=="offer") {
            src <- d$offers[[k]]
            at <- i+src$lead
            buy[at] <- buy[at]+q
            buys[[k]][i] <- buys[[k]][i]+q
            settled <- settled+q*discount(i+src$lag)
        } else if(kind=="contract_start") contracts[[k]] <- list(start=j,end=j+d$offers[[k]]$term-1)
        else if(kind=="contract_active") contracts[[k]]$end <- max(contracts[[k]]$end,j)
    }
    closing <- units[stock]
    journal <- list()
    opening <- .mb_value(inv$opening,0)
    for(i in seq_len(n)) {
        firm <- if(is.null(inv)) 0 else inv$arrivals[i]
        end <- opening+firm+make[i]+buy[i]-d$demand[i]
        if(end!=(if(is.null(inv)) 0 else closing[i])) return(failed)
        if(!is.null(inv)) journal[[i]] <- list(period=i-1L,opening=opening,firm_receipts=firm,
            make_receipts=make[i],buy_receipts=buy[i],demand=d$demand[i],closing=end)
        opening <- end
    }
    if(any(displaced!=pmax(0,internal-d$make$free_capacity))) return(failed)
    ledger <- .mb_ledger(d,internal,displaced,assets,buys,investments,contracts,closing)
    cashpv <- opppv <- peak <- wc <- peakwc <- 0
    balance <- d$initial
    trace <- list()
    for(i in seq_along(ledger)) {
        flows <- .mb_value(ledger[[i]],.mb_empty())
        t <- i-1L
        opp <- .mb_value(flows$opportunity,0)
        cash <- sum(unlist(flows[names(flows)!="opportunity"]))
        balance <- balance+cash;peak <- max(peak,-balance)
        wc <- wc-.mb_value(flows$working_capital,0);peakwc <- max(peakwc,wc)
        cashpv <- cashpv+cash*discount(t);opppv <- opppv+opp*discount(t)
        trace[[i]] <- list(time=t,components=flows,cash=cash,opportunity_cost=opp,closing_cash=balance)
    }
    value <- cashpv-opppv
    receipts_pv <- sum(d$receipts*discount(seq_len(n)))
    if(!is.null(inv)) for(r in inv$firm) receipts_pv <- receipts_pv-r$qty*r$unit_cost*discount(r$payment_period)
    if(abs(receipts_pv-value-fit$objective_value)>1e-8*max(1,abs(receipts_pv),abs(value),abs(fit$objective_value))) return(failed)
    arraymap <- function(xs) if(length(xs)) lapply(xs,as.list) else .mb_empty()
    answer <- list(status="OK",solver_status="OPTIMAL",verified=TRUE,make=as.list(make),buy=as.list(buy),base_orders=as.list(internal),
         displaced=as.list(displaced),asset_orders=arraymap(assets),offer_orders=arraymap(buys),investments=investments,contracts=contracts,
         cash_npv=cashpv,economic_npv=value,opportunity_pv=opppv,buy_pv_units=settled,peak_funding=peak,
         peak_working_capital=peakwc,cashflows=trace)
    if(!is.null(inv)) {
        answer$inventory_trace <- journal
        answer$firm_receipts <- inv$firm
    }
    answer
}

.mb_solve <- function(m) {
    d <- .mb_input(m)
    modes <- c("MAKE","BUY","MIX")
    variants <- stats::setNames(lapply(modes,function(mode) .mb_variant(d,mode)),modes)
    feasible <- names(Filter(function(r) r$status=="OK",variants))
    best <- NULL
    for(k in feasible) {
        if(is.null(best)) {best <- k;next}
        v <- variants[[k]]$economic_npv
        old <- variants[[best]]$economic_npv
        if(v>old+1e-8*max(1,abs(v),abs(old))) best <- k
    }
    oe <- if(length(d$offers)) lapply(d$offers,"[[","status") else .mb_empty()
    eligibility <- list(make=d$make$status,offers=oe)
    unknown <- d$make$status=="UNDETERMINED"||"UNDETERMINED" %in% unlist(oe)
    status <- if(any(vapply(variants,function(r) r$status=="NOT_SOLVED",FALSE))) "NOT_SOLVED" else if(unknown) "UNDETERMINED" else if(!is.null(best)) "OK" else "INFEASIBLE"
    crossing <- NULL
    if(all(c("MAKE","BUY") %in% feasible)&&variants$BUY$buy_pv_units>0)
        crossing <- (variants$BUY$economic_npv-variants$MAKE$economic_npv)/variants$BUY$buy_pv_units
    list(status=status,best=best,variants=variants,eligibility=eligibility,fixed_plan_buy_price_crossing_delta=crossing)
}
.mb_compare <- function(model) {
    result <- .mb_solve(model)
    result$currency <- model$currency
    sunk <- .robust_records(.mb_value(model$sunk_costs,list()))
    result$sunk_cost_total <- sum(vapply(sunk,function(r) .scm_nonnegative(r$amount),0.0))
    sensitivities <- .mb_empty()
    for(r in .robust_records(.mb_value(model$sensitivities,list()))) {
        .scm_require(all(names(r) %in% c("id","demand","capacity","free_capacity","receipts")))
        scenario <- model
        if(!is.null(r$demand)) {
            .scm_require(length(r$demand)==length(model$demand))
            scenario$demand <- r$demand
        }
        if(!is.null(r$receipts)) scenario$receipts <- r$receipts
        for(k in c("capacity","free_capacity")) if(!is.null(r[[k]])) scenario$make[[k]] <- r[[k]]
        alt <- .mb_solve(scenario)
        best <- alt$best
        sensitivities[[r$id]] <- list(status=alt$status,best=best,economic_npv=if(!is.null(best)) alt$variants[[best]]$economic_npv)
    }
    result$sensitivities <- sensitivities
    result
}
