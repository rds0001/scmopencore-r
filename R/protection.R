# Finite joint demand and lead-time scenarios; arithmetic stays rational through selection.
.path_stock <- function(paths, review_days, service_probability, fill_rate_target, stock_levels) {
    review <- .ec_day(review_days)
    cycle <- !is.null(service_probability)
    .scm_require(cycle != !is.null(fill_rate_target), "ERR_SERVICE_TARGET")
    target <- .q_nonnegative(if (cycle) service_probability else fill_rate_target)
    one <- .q(1)
    zero <- .q(0)
    .scm_require(.q_cmp(target, one) <= 0L && (!cycle || target[1L] > 0), "ERR_SERVICE_TARGET")
    .scm_require(cycle || !is.null(stock_levels), "ERR_STOCK_LEVELS_REQUIRED")
    rows <- .ec_named(paths)
    qty <- lapply(rows, function(row) {
        periods <- as.double(.ec_day(row$lead_days)) + review
        series <- row$daily_demand
        .scm_require(!is.null(series) && length(series) >= periods &&
                     (is.list(series) || is.atomic(series)), "ERR_PROTECTION_HORIZON")
        observed <- lapply(series, .q_nonnegative)
        Reduce(.q_plus, observed[seq_len(periods)], init=zero)
    })
    weights <- lapply(rows, function(row) .q_nonnegative(row$prob))
    .scm_require(.q_cmp(Reduce(.q_plus,weights,init=zero),one) == 0, "ERR_PROBABILITIES")
    mean <- Reduce(.q_plus, Map(.q_mul, qty, weights), init=zero)
    variance <- Reduce(.q_plus, Map(function(d,p) {
        diff <- .q_plus(d,mean,-1)
        .q_mul(p,.q_mul(diff,diff))
    }, qty, weights), init=zero)
    evaluate <- function(stock) {
        covered <- missing <- zero
        for (i in seq_along(qty)) {
            delta <- .q_plus(qty[[i]], stock, -1)
            if (delta[1L] <= 0) covered <- .q_plus(covered, weights[[i]])
            else missing <- .q_plus(missing, .q_mul(delta,weights[[i]]))
        }
        list(covered=covered, shortage=missing)
    }
    if (is.null(stock_levels)) {
        levels <- qty[vapply(weights,function(x) x[1L]>0,FALSE)]
    } else {
        .scm_require(length(stock_levels)>0L, "ERR_STOCK_LEVELS_REQUIRED")
        levels <- lapply(stock_levels,.q_nonnegative)
    }
    if (!cycle && mean[1L]==0)
        return(list(status="UNDETERMINED",code="FILL_RATE_ZERO_DEMAND"))
    limit <- .q_mul(mean,.q_plus(one,target,-1))
    # Binary search by numerical order. Resolve equal floating keys using rational comparisons.
    keys <- vapply(levels,.q_value,0.0)
    grid <- sort(unique(keys))
    low <- 1
    high <- length(grid)+1
    acceptable <- function(value) {
        service <- evaluate(value)
        if (cycle) .q_cmp(service$covered,target)>=0 else .q_cmp(service$shortage,limit)<=0
    }
    while (low < high) {
        middle <- floor((low+high)/2)
        group <- levels[keys==grid[middle]]
        if (any(vapply(group,acceptable,FALSE))) high <- middle else low <- middle+1
    }
    if (low>length(grid)) return(list(status="INFEASIBLE",code="ERR_STOCK_LEVEL_TARGET"))
    choices <- levels[keys==grid[low]]
    choices <- Filter(acceptable, choices)
    stock <- Reduce(function(a,b) if (.q_cmp(a,b)<=0) a else b,choices)
    score <- evaluate(stock)
    fill <- if (mean[1L]>0) .q_text(.q_plus(one,.q_div(score$shortage,mean),-1)) else NULL
    list(mean=.q_text(mean), variance=.q_text(variance), reorder_point=.q_text(stock),
         safety_stock=.q_text(.q_plus(stock,mean,-1)), cycle_service_probability=.q_text(score$covered),
         expected_shortage=.q_text(score$shortage), immediate_fill_rate=fill, path_demand=lapply(qty,.q_text))
}
