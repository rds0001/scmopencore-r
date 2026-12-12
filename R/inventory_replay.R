# A fixed target and a forecast target operate separate physical stock accounts.
.ir_target <- function(history,method,window,seasonal_period,protection,vintages,offset=0L) {
    .scm_require(all(vapply(history,.scm_num,0)>=0),"ERR_INVENTORY_REPLAY")
    n <- length(history)
    if (method=="moving_average") {
        periods <- seq.int(n-window,n-1L)
        weights <- rep(list(.q_div(.q(protection),.q(window))),length(periods))
    } else if (method=="seasonal_naive") {
        periods <- seq.int(n-seasonal_period,n-1L)
        weights <- lapply(seq_along(periods),function(i) .q(protection%/%seasonal_period+(i<=protection%%seasonal_period)))
    } else {
        periods <- n-1L
        weights <- list(.q(protection))
    }
    inputs <- list()
    total <- .q(0)
    for (i in seq_along(periods)) {
        w <- weights[[i]]
        if (w[1]==0) next
        p <- periods[i]
        value <- .q_nonnegative(history[[p+1L]])
        p <- p + offset
        known <- p
        if (!is.null(vintages)) {
            days <- as.integer(names(vintages[[p+1L]]))
            known <- max(days[days<n+offset])
        }
        total <- .q_plus(total,.q_mul(value,w))
        inputs[[length(inputs)+1L]] <- list(period=p,known_at=known,value=.q_text(value),weight=.q_text(w))
    }
    list(total=total,trace=list(inputs=inputs,protection_forecast=.q_text(total)))
}

.ir_events <- function(rows,first) {
    changes <- arrivals <- list()
    for (r in .p_named(rows)) {
        arrival <- Inf
        if (!is.null(r$arrival_day)) {
            arrival <- .p_day(r$arrival_day)
            .scm_require(arrival>first,"ERR_OPENING_ORDER")
            date <- as.character(arrival)
            arrivals[[date]][[r$id]] <- .q_nonnegative(r$received_qty)
        } else .scm_require(is.null(r$received_qty),"ERR_OPENING_ORDER")
        known <- vapply(r$plan,function(p) .p_day(p$known_at),0L)
        .scm_require(!anyDuplicated(known),"ERR_ORDER_REVISION")
        .scm_require(any(known<=first),"ERR_OPENING_ORDER_VINTAGE")
        latest <- max(known[known<=first])
        for (i in seq_along(known)) {
            p <- r$plan[[i]]
            due <- .p_day(p$due_day)
            qty <- .q_nonnegative(p$qty)
            if (known[i]==latest || (known[i]>first && known[i]<arrival)) {
                date <- as.character(max(first,known[i]))
                changes[[date]][[r$id]] <- list(due=due,qty=qty,known=known[i])
            }
        }
    }
    list(changes=changes,arrivals=arrivals)
}

.ir_rule <- function(y,first,end,targets,p,events,control,realized_start) {
    zero <- .q(0)
    cost_fields <- c("holding_cost","finance_cost","shortage_cost","ordering_cost")
    names_total <- c("ordered_qty","demand_qty","on_time_qty","lost_qty","backlog_fulfilled",cost_fields)
    totals <- stats::setNames(lapply(names_total,function(k) zero),names_total)
    stock <- p$opening_stock
    backlog <- p$opening_backlog
    calendar <- open <- stats::setNames(list(),character())
    count <- 0L
    capital_periods <- zero
    periods <- vector("list",end-first+1L)
    for (t in seq.int(first,end)) {
        date <- as.character(t)
        before <- stock
        changes <- events$changes[[date]]
        for (k in names(changes)) open[[k]] <- changes[[k]]
        arrived <- calendar[[date]]
        if (is.null(arrived)) arrived <- zero
        calendar[[date]] <- NULL
        receipts <- stats::setNames(list(),character())
        physical <- events$arrivals[[date]]
        for (k in names(physical)) {
            arrived <- .q_plus(arrived,physical[[k]])
            receipts[[k]] <- .q_text(physical[[k]])
            open[[k]] <- NULL
        }
        demand <- if(t==first) zero else y[[t-realized_start+1L]]
        stock <- .q_plus(stock,arrived)
        release <- if(t==first) zero else if(.q_cmp(backlog,stock)<=0) backlog else stock
        stock <- .q_plus(stock,release,-1)
        backlog <- .q_plus(backlog,release,-1)
        filled <- if (.q_cmp(demand,stock)<=0) demand else stock
        stock <- .q_plus(stock,filled,-1)
        unmet <- .q_plus(demand,filled,-1)
        lost <- if(p$shortage_mode=="lost_sales") unmet else zero
        backlog <- .q_plus(backlog,.q_plus(unmet,lost,-1))
        order <- zero
        position <- eligible <- goal <- known_orders <- due <- NULL
        if (!is.null(targets[[date]]) && t<end) {
            until <- t+as.double(p$protection_periods)
            eligible <- zero
            for (record in open) if(record$due>t && record$due<=until) eligible <- .q_plus(eligible,record$qty)
            for (k in names(calendar)) if(as.double(k)<=until) eligible <- .q_plus(eligible,calendar[[k]])
            position <- .q_plus(.q_plus(stock,backlog,-1),eligible)
            goal <- if(control) p$control_target else .q_plus(targets[[date]],p$safety_stock)
            gap <- .q_plus(goal,position,-1)
            if (gap[1]>0) {
                desired <- if(.q_cmp(gap,p$minimum_order)>=0) gap else p$minimum_order
                lots <- .q_div(desired,p$lot_multiple)
                rounded <- lots[1]%/%lots[2] + as.integer(lots[1]%%lots[2]!=0)
                order <- .q_mul(.q(rounded),p$lot_multiple)
                due <- t+as.double(p$lead_time)
                key <- as.character(due)
                calendar[[key]] <- if(is.null(calendar[[key]])) order else .q_plus(calendar[[key]],order)
                count <- count+1L
            }
            known_orders <- lapply(open[.p_sort(names(open))],function(r) list(due_day=r$due,qty=.q_text(r$qty),known_at=r$known))
            if (!length(known_orders)) known_orders <- stats::setNames(list(),character())
        }
        carry <- if(t==first) zero else stock
        penalty_qty <- if(t==first) zero else if(p$shortage_mode=="lost_sales") lost else backlog
        costs <- list(holding_cost=.q_mul(carry,p$holding_cost),
                      finance_cost=.q_mul(.q_mul(carry,p$unit_cost),p$finance_rate),
                      shortage_cost=.q_mul(penalty_qty,p$shortage_cost),
                      ordering_cost=if(order[1]>0) p$order_cost else zero)
        flows <- c(list(ordered_qty=order,demand_qty=demand,on_time_qty=filled,lost_qty=lost,backlog_fulfilled=release),costs)
        totals <- Map(.q_plus,totals,flows)
        capital_periods <- .q_plus(capital_periods,.q_mul(carry,p$unit_cost))
        amounts <- c(list(capital_employed=.q_mul(stock,p$unit_cost),opening_stock=before,receipts=arrived,demand=demand,on_time_qty=filled,
                          backlog_fulfilled=release,lost_qty=lost,closing_stock=stock,closing_backlog=backlog,
                          order_qty=order,inventory_position=position,target=goal,eligible_pipeline=eligible),costs)
        periods[[t-first+1L]] <- c(list(period=t),lapply(amounts,function(v) if(!is.null(v)) .q_text(v)),
                                   list(order_due_day=due,known_opening_orders=known_orders,opening_order_receipts=receipts))
    }
    pending <- Reduce(.q_plus,c(lapply(open,function(r) r$qty),calendar),init=zero)
    total_cost <- Reduce(.q_plus,totals[cost_fields],init=zero)
    full <- c(totals,list(total_cost=total_cost,capital_periods=capital_periods,ending_stock=stock,ending_backlog=backlog,ending_pipeline=pending))
    result <- c(lapply(full,.q_text),list(order_count=count,fill_rate=if(totals$demand_qty[1]>0)
                    .q_text(.q_div(totals$on_time_qty,totals$demand_qty)),periods=periods))
    list(public=result,cost=total_cost)
}

.ir_run <- function(settings,series,origins,targets,realized_start=0L) {
    fields <- c("opening_stock","safety_stock","control_target","unit_cost","holding_cost",
                "finance_rate","shortage_cost","order_cost","minimum_order","lot_multiple")
    .scm_require(all(fields %in% names(settings)),"ERR_INVENTORY_REPLAY")
    p <- lapply(settings[fields],.q_nonnegative)
    first <- origins[1L]
    end <- if(is.null(settings$end_period)) realized_start+length(series)-1L else .p_day(settings$end_period)
    .scm_require(realized_start<=first+1L && first<end && end<realized_start+length(series) && all(origins<=end),"ERR_INVENTORY_REPLAY_HORIZON")
    for (k in c("lead_time","protection_periods")) {
        p[[k]] <- .p_day(settings[[k]])
        .scm_require(p[[k]]>0L,"ERR_INVENTORY_REPLAY")
    }
    p$opening_backlog <- if(is.null(settings$opening_backlog)) .q(0) else .q_nonnegative(settings$opening_backlog)
    p$shortage_mode <- settings$shortage_mode
    .scm_require(p$lot_multiple[1]>0 && length(p$shortage_mode)==1L && p$shortage_mode %in% c("lost_sales","backorder") &&
                 (p$opening_backlog[1]==0 || (p$shortage_mode=="backorder" && p$opening_stock[1]==0)),
                 "ERR_INVENTORY_REPLAY")
    .scm_require(!is.null(settings$opening_orders) && is.list(settings$opening_orders),"ERR_OPENING_ORDER")
    events <- .ir_events(settings$opening_orders,first)
    y <- lapply(series,.q_nonnegative)
    a <- .ir_rule(y,first,end,targets,p,events,FALSE,realized_start)
    b <- .ir_rule(y,first,end,targets,p,events,TRUE,realized_start)
    list(forecast=a$public,control=b$public,delta_cost=.q_text(.q_plus(a$cost,b$cost,-1)))
}
