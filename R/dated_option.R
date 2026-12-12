.d_dated_option <- function(scenarios,base,extra,fee,strike,terms) {
    zero <- .q(0)
    one <- .q(1)
    qmin <- function(x,y) if(.q_cmp(x,y)<=0) x else y
    qmax <- function(x,y) if(.q_cmp(x,y)>=0) x else y
    reserve <- .p_day(terms$reservation_day)
    cancel <- .p_day(terms$cancellation_day)
    exercise <- .p_day(terms$exercise_day)
    expiry <- .p_day(terms$expiry_day)
    .p_check(reserve<=cancel && cancel<=exercise && reserve<=expiry,"ERR_OPTION_CALENDAR")
    can_cancel <- cancel<=min(expiry,.p_day(terms$last_cancel_day))
    refund <- .q_nonnegative(terms$refund_fraction)
    charge <- if(is.null(terms$cancellation_charge)) zero else .q_nonnegative(terms$cancellation_charge)
    .p_check(.q_cmp(refund,one)<=0,"ERR_REFUND_FRACTION")
    raw <- .p_named(scenarios)
    rows <- groups <- parents <- list()
    weight <- zero
    for(k in .p_sort(names(raw))) {
        r <- raw[[k]]
        .p_check(!any(c("reservation_fee","option_capacity","baseline_capacity","existing_reservations","terms") %in% names(r)),
                 "ERR_ANTICIPATIVE_RESERVATION")
        cgroup <- .p_id(r$cancel_info)
        g <- .p_id(r$exercise_info)
        .p_check(is.null(parents[[g]]) || identical(parents[[g]],cgroup),"ERR_INFORMATION_REFINEMENT")
        parents[[g]] <- cgroup
        p <- .q_nonnegative(r$weight)
        gap <- qmax(zero,.q_plus(.q_nonnegative(r$demand),base,-1))
        if(.p_day(r$demand_day)<exercise) gap <- zero
        .p_check(is.null(r$exercise_qualified) || .ec_bool(r$exercise_qualified))
        margin <- qmax(zero,.q(r$unit_margin))
        cost <- .q_plus(strike,.q_nonnegative(r$displacement_per_unit))
        rows[[k]] <- list(p=p,gap=gap,margin=margin,cost=cost,qualified=r$exercise_qualified,c=cgroup,g=g)
        groups[[g]] <- c(groups[[g]],k)
        weight <- .q_plus(weight,p)
    }
    .p_check(.q_cmp(weight,one)==0,"ERR_SCENARIO_WEIGHTS")
    if(any(vapply(rows,function(r) is.null(r$qualified),FALSE))) {
        resolve <- function(flag) {
            filled <- lapply(scenarios,function(r) {
                if(is.null(r$exercise_qualified)) r$exercise_qualified <- flag
                r
            })
            .d_dated_option(filled,base,extra,fee,strike,terms)
        }
        low <- resolve(FALSE)
        high <- resolve(TRUE)
        if(!identical(low$scenarios,high$scenarios))
            return(list(status="UNDETERMINED",code="OPTION_QUALIFICATION_UNKNOWN",
                        expected_net_benefit_bounds=list(low$expected_net_benefit,high$expected_net_benefit)))
        for(g in names(low$exercise_if_held))
            if(!identical(low$exercise_if_held[[g]],high$exercise_if_held[[g]]))
                low$exercise_if_held[g] <- list(NULL)
        if(!identical(low$break_even_fee,high$break_even_fee) ||
           !identical(low$break_even_status,high$break_even_status)) {
            low$break_even_bounds <- list(low$break_even_fee,high$break_even_fee)
            low$break_even_status <- "UNDETERMINED"
            low["break_even_fee"] <- list(NULL)
        }
        return(low)
    }
    gain <- function(q,r) .q_plus(.q_mul(qmin(q,r$gap),r$margin),.q_mul(q,r$cost),-1)
    policies <- hold <- mass <- list()
    add <- function(x,y) .q_plus(if(is.null(x)) zero else x,y)
    for(g in names(groups)) {
        rr <- rows[groups[[g]]]
        sizes <- list(zero)
        if(exercise<=expiry && all(vapply(rr,function(r) !identical(r$qualified,FALSE),FALSE)))
            sizes <- c(sizes,lapply(rr,function(r) qmin(extra,r$gap)))
        best <- qbest <- zero
        for(q in sizes) {
            v <- Reduce(.q_plus,lapply(rr,function(r) .q_mul(r$p,gain(q,r))),init=zero)
            cmp <- .q_cmp(v,best)
            if(cmp>0 || (cmp==0 && .q_cmp(q,qbest)<0)) {best <- v; qbest <- q}
        }
        policies[[g]] <- qbest
        cgroup <- parents[[g]]
        hold[[cgroup]] <- add(hold[[cgroup]],best)
        mass[[cgroup]] <- add(mass[[cgroup]],Reduce(.q_plus,lapply(rr,"[[","p"),init=zero))
    }
    cash <- .q_plus(.q_mul(refund,fee),charge,-1)
    cancel_policy <- lapply(names(mass),function(k) can_cancel && .q_cmp(.q_mul(mass[[k]],cash),hold[[k]])>0)
    names(cancel_policy) <- names(mass)
    thresholds <- list()
    if(can_cancel && refund[1]>0) for(k in names(mass)) if(mass[[k]][1]>0)
        thresholds[[k]] <- .q_div(.q_plus(.q_div(hold[[k]],mass[[k]]),charge),refund)
    intercept <- Reduce(.q_plus,hold,init=zero)
    slope <- one
    while(length(thresholds)) {
        k <- Reduce(function(a,b) if(.q_cmp(thresholds[[a]],thresholds[[b]])<=0) a else b,names(thresholds))
        if(slope[1]>0 && .q_cmp(intercept,.q_mul(slope,thresholds[[k]]))<0) break
        intercept <- .q_plus(intercept,.q_plus(hold[[k]],.q_mul(mass[[k]],charge)),-1)
        slope <- .q_plus(slope,.q_mul(mass[[k]],refund),-1)
        thresholds[[k]] <- NULL
    }
    expected <- zero
    result <- lapply(names(rows),function(k) {
        r <- rows[[k]]
        cancelled <- cancel_policy[[r$c]]
        q <- if(cancelled) zero else policies[[r$g]]
        delivered <- if(r$margin[1]>0) qmin(q,r$gap) else zero
        gross <- if(cancelled) cash else gain(q,r)
        net <- .q_plus(gross,fee,-1)
        expected <<- .q_plus(expected,.q_mul(r$p,net))
        list(id=k,cancelled=cancelled,exercised=.q_text(q),fulfilled=.q_text(delivered),
             gross_benefit=.q_text(gross),net_benefit=.q_text(net))
    })
    list(scenarios=result,cancel_by_information=cancel_policy,exercise_if_held=lapply(policies,.q_text),
         remaining_option_capacity=.q_text(extra),expected_net_benefit=.q_text(expected),
         break_even_fee=if(slope[1]>0) .q_text(.q_div(intercept,slope)) else NULL,
         break_even_status=if(slope[1]>0) "FINITE" else "UNBOUNDED")
}
