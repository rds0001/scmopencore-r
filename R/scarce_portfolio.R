# Whole-order awards use the same material, resource and monetary ledger for every priority.
.scarce_portfolio <- function(world,available_day=0L,opening_limits=list()) {
    .p_check(!"currency" %in% names(world) || identical(world$currency,"EUR"),"ERR_PORTFOLIO_CURRENCY")
    if ("recovery_options" %in% names(world)) return(.scarce_recovery(world))
    resources <- .p_named(world$scarce_resources)
    supply <- .p_map(world$stock,.q_nonnegative)
    .p_check(!length(intersect(names(resources),names(supply))),"ERR_RESOURCE_COLLISION")
    for (id in names(resources)) supply[[id]] <- .q_nonnegative(resources[[id]]$capacity)
    physical <- names(supply)
    early <- list()
    for (m in names(opening_limits)) {
        key <- paste0("before:",m)
        while (key %in% names(supply)) key <- paste0("before:",key)
        supply[[key]] <- opening_limits[[m]]
        early[[m]] <- key
    }
    rows <- .p_named(world$orders)
    ids <- .p_sort(names(rows))
    req <- margins <- damages <- candidates <- excluded <- list()
    for (id in ids) {
        row <- rows[[id]]
        .p_check(!"currency" %in% names(row) || identical(row$currency,"EUR"),"ERR_PORTFOLIO_CURRENCY")
        cell <- .p_id(row$bottleneck)
        .p_check(cell %in% names(resources) && all(names(row$kit) %in% names(world$stock)),"ERR_UNKNOWN_RESOURCE")
        .p_check(identical(row$mandatory,TRUE) || identical(row$mandatory,FALSE),"ERR_ORDER_OBLIGATION")
        .p_day(row$due)
        req[[id]] <- .p_map(row$kit,.q_nonnegative)
        req[[id]][[cell]] <- .q_nonnegative(row$hours)
        if (row$due<available_day) {
            for (m in intersect(names(early),names(req[[id]])))
                req[[id]][[early[[m]]]] <- req[[id]][[m]]
        }
        margins[[id]] <- .q(row$full_order_margin)
        damages[[id]] <- .q_nonnegative(row$full_order_penalty)
        qualified <- if ("qualified" %in% names(row)) row[["qualified"]] else TRUE
        .p_check(is.null(qualified) || .ec_bool(qualified),"ERR_ORDER_QUALIFICATION")
        if (!isTRUE(qualified)) {
            excluded[[id]] <- if (identical(qualified,FALSE)) "BLOCK" else "UNDETERMINED"
            next
        }
        candidates[[id]] <- list(id=id,tier=.p_day(row$tier),mandatory=row$mandatory,
                                 requirements=lapply(req[[id]],.q_text),
                                 margin=.q_text(.q_plus(margins[[id]],damages[[id]])))
    }
    remaining_after <- function(remaining,id) {
        for (m in names(req[[id]])) remaining[[m]] <- .q_plus(remaining[[m]],req[[id]][[m]],-1L)
        remaining
    }
    evaluate <- function(selected) {
        selected <- .p_sort(selected)
        remaining <- supply
        counts <- stats::setNames(list(),character())
        for (id in selected) {
            remaining <- remaining_after(remaining,id)
            key <- as.character(rows[[id]]$tier)
            counts[[key]] <- if (is.null(counts[[key]])) 1L else counts[[key]]+1L
        }
        .p_check(all(vapply(remaining,function(q) q[1]>=0,FALSE)) &&
                 all(vapply(rows[setdiff(ids,selected)],function(r) !r$mandatory,FALSE)),"ERR_SOLUTION_CHECK")
        gross <- Reduce(.q_plus,margins[selected],init=.q(0))
        penalty <- Reduce(.q_plus,damages[setdiff(ids,selected)],init=.q(0))
        list(status="OK",selected=as.list(selected),complete_orders=length(selected),by_tier=counts,
             gross_margin_eur=.q_text(gross),unfulfilled_penalties_eur=.q_text(penalty),
             net_contribution_eur=.q_text(.q_plus(gross,penalty,-1L)),remaining=lapply(remaining[physical],.q_text))
    }
    mandatory_holds <- excluded[vapply(rows[names(excluded)],function(r) r$mandatory,FALSE)]
    if (length(mandatory_holds))
        return(list(status=if ("BLOCK" %in% unlist(mandatory_holds)) "BLOCK" else "UNDETERMINED",
                    code="ERR_MANDATORY_QUALIFICATION",excluded=excluded))
    after_mandatory <- supply
    for (id in ids) if (rows[[id]]$mandatory) after_mandatory <- remaining_after(after_mandatory,id)
    if (any(vapply(after_mandatory,function(q) q[1]<0,FALSE)))
        return(list(status="INFEASIBLE",code="ERR_MANDATORY_RESOURCE_SHORTAGE"))
    optimal <- if (!length(candidates)) list(selected=list()) else .wf_value(allocation_optimize(lapply(supply,.q_text),unname(candidates)))
    # Exact comparisons order rational amounts safely even when two prices are close.
    descending_rank <- function(values) vapply(values,function(x)
        sum(vapply(values,function(y) .q_cmp(y,x)>0,FALSE)),0L)
    eligible <- setdiff(ids,names(excluded))
    must <- vapply(rows[eligible],function(r) r$mandatory,FALSE)
    tiers <- vapply(rows[eligible],function(r) .p_day(r$tier),0L)
    margin_rank <- descending_rank(margins[eligible])
    preceding <- list(earliest_due=order(!must,vapply(rows[eligible],function(r) .p_day(r$due),0L)),
                      highest_margin=order(!must,margin_rank),
                      tier_then_margin=order(!must,tiers,margin_rank),
                      highest_unfulfilled_penalty=order(!must,descending_rank(damages[eligible])))
    baselines <- list()
    known <- world$known_at
    at <- world$valid_at
    if (!is.null(known)) .p_day(known)
    if (!is.null(at)) .p_day(at)
    visible <- function(r) {
        if (is.null(r$arrival_day)) return(FALSE)
        arrival <- .p_day(r$arrival_day)
        known_day <- if (is.null(r$arrival_known_day)) arrival else .p_day(r$arrival_known_day)
        (is.null(at) || arrival<=at) && (is.null(known) || known_day<=known)
    }
    if (all(vapply(rows[eligible],visible,FALSE))) {
        preceding$fifo <- order(!must,vapply(rows[eligible],function(r) .p_day(r$arrival_day),0L))
    } else {
        baselines$fifo <- list(status="UNDETERMINED",code="ERR_ARRIVAL_EVIDENCE_MISSING")
    }
    for (rule in names(preceding)) {
        remaining <- supply
        selected <- character()
        for (id in eligible[preceding[[rule]]]) {
            if (all(vapply(names(req[[id]]),function(m) .q_cmp(remaining[[m]],req[[id]][[m]])>=0,FALSE))) {
                remaining <- remaining_after(remaining,id)
                selected <- c(selected,id)
            }
        }
        baselines[[rule]] <- evaluate(selected)
    }
    result <- list(optimized=evaluate(unlist(optimal$selected,use.names=FALSE)),baselines=baselines)
    if (length(excluded)) result$excluded <- excluded
    result
}


.scarce_recovery <- function(world) {
    options <- .p_named(world$recovery_options)
    .p_check(!"NONE" %in% names(options),"ERR_RECOVERY_ID")
    world$recovery_options <- NULL
    baseline <- .scarce_portfolio(world)
    tiers <- as.character(sort(unique(vapply(world$orders,function(o) .p_day(o$tier),0L))))
    outcomes <- list()
    best <- NULL
    best_counts <- best_net <- NULL
    record <- function(id,result,cost) {
        if (is.null(result$optimized)) {
            outcomes[[id]] <<- result
            return(invisible(NULL))
        }
        award <- result$optimized
        counts <- vapply(tiers,function(t) if(is.null(award$by_tier[[t]])) 0 else award$by_tier[[t]],0)
        net <- .q_plus(.q(award$net_contribution_eur),cost,-1)
        outcomes[[id]] <<- list(status="OK",award=award,action_cost_eur=.q_text(cost),
                                 net_after_action_eur=.q_text(net))
        delta <- which(counts!=best_counts)
        if (is.null(best) || (length(delta) && counts[delta[1]]>best_counts[delta[1]]) ||
            (!length(delta) && .q_cmp(net,best_net)>0)) {
            best <<- id
            best_counts <<- counts
            best_net <<- net
        }
    }
    record("NONE",baseline,.q(0))
    for (id in .p_sort(names(options))) {
        opt <- options[[id]]
        .p_check("qualified" %in% names(opt),"ERR_INVALID_INPUT")
        flag <- opt$qualified
        .p_check(is.null(flag) || .ec_bool(flag),"ERR_RECOVERY_QUALIFICATION")
        if ("known_day" %in% names(opt)) {
            .p_check(!is.null(world$known_at),"ERR_KNOWLEDGE_CUTOFF")
            if (.p_day(opt$known_day)>.p_day(world$known_at)) flag <- NULL
        }
        if (!isTRUE(flag)) {
            outcomes[[id]] <- list(status=if(is.null(flag)) "UNDETERMINED" else "BLOCK")
            next
        }
        .p_check(!"currency" %in% names(opt) || identical(opt$currency,"EUR"),"ERR_PORTFOLIO_CURRENCY")
        cost <- .q_nonnegative(opt$cost_eur)
        trial <- world
        caps <- .p_named(trial$scarce_resources)
        amounts <- .p_map(opt$additions,.q_nonnegative)
        .p_check(length(amounts)>0,"ERR_RECOVERY_RESOURCE")
        available <- if ("available_day" %in% names(opt)) .p_day(opt$available_day) else 0L
        within_horizon <- is.null(world$horizon) || available<=.p_day(world$horizon)
        opening <- list()
        for (resource in names(amounts)) {
            q <- amounts[[resource]]
            if (resource %in% names(caps)) {
                opening[[resource]] <- .q_nonnegative(caps[[resource]]$capacity)
                if (within_horizon) caps[[resource]]$capacity <- .q_text(.q_plus(opening[[resource]],q))
            } else {
                .p_check(resource %in% names(trial$stock),"ERR_RECOVERY_RESOURCE")
                opening[[resource]] <- .q_nonnegative(trial$stock[[resource]])
                if (within_horizon) trial$stock[[resource]] <- .q_text(.q_plus(opening[[resource]],q))
            }
        }
        trial$scarce_resources <- unname(caps)
        record(id,.scarce_portfolio(trial,available,if (available>0 && within_horizon) opening else list()),cost)
    }
    status <- if(is.null(baseline$status)) "OK" else baseline$status
    c(baseline[setdiff(names(baseline),c("status","code"))],
      list(status=if(is.null(best)) status else "OK", baseline_status=status,
           recovery=list(best_known=best,options=outcomes)))
}
