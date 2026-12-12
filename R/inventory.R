.lot_basis <- function(annual_demand, order_cost, annual_holding_cost, production_rate = NULL) {
    h <- .scm_num(annual_holding_cost)
    d <- .scm_num(annual_demand)
    k <- .scm_num(order_cost)
    .scm_require(h > 0, "ERR_HOLDING_COST_NONPOSITIVE")
    .scm_require(d > 0 && k > 0, "ERR_NO_POSITIVE_OPTIMUM")
    if (!is.null(production_rate)) {
        rate <- .scm_num(production_rate)
        .scm_require(rate > d, "ERR_PRODUCTION_RATE")
        h <- h * (1 - d/rate)
    }
    c(d * k, h)
}

inventory_eoq <- function(annual_demand, order_cost, annual_holding_cost, production_rate = NULL, detail=FALSE) {
    .scm_calculate("inventory.eoq", as.list(environment()), {
        .scm_require(.ec_bool(detail))
        basis <- .lot_basis(annual_demand, order_cost, annual_holding_cost, production_rate)
        qty <- sqrt(2 * basis[1] / basis[2])
        out <- list(qty = .scm_text(qty), annual_relevant_cost = .scm_text(qty * basis[2]))
        if (detail) {
            peak <- qty*basis[2]/.scm_positive(annual_holding_cost)
            out <- c(out,lapply(list(peak_cycle_stock=peak,average_cycle_stock=peak/2,
                cycle_years=qty/.scm_positive(annual_demand),annual_ordering_cost=basis[1]/qty,
                annual_holding_charge=qty*basis[2]/2),.scm_text))
        }
        out
    }, list(qty = "demand units", annual_relevant_cost = "currency/year"))
}

inventory_feasible_lot <- function(annual_demand, order_cost, annual_holding_cost, moq,
                                   multiple, max_qty, production_rate = NULL, detail=FALSE) {
    .scm_calculate("inventory.feasible_lot", as.list(environment()), {
        basis <- .lot_basis(annual_demand, order_cost, annual_holding_cost, production_rate)
        step <- .scm_positive(multiple)
        lo <- max(1, ceiling(.scm_nonnegative(moq)/step))
        hi <- floor(.scm_nonnegative(max_qty)/step)
        .scm_require(lo <= hi, "ERR_NO_FEASIBLE_LOT")
        k <- floor(sqrt(2*basis[1]/basis[2])/step)
        fixed <- .q_mul(.q(annual_demand), .q(order_cost))
        holding <- .q(annual_holding_cost)
        if (!is.null(production_rate)) holding <- .q_mul(holding,.q_plus(.q(1),.q_div(.q(annual_demand),.q(production_rate)),-1))
        step_cost <- .q_mul(holding, .q_mul(.q(multiple), .q(multiple)))
        if (.q_cmp(.q_mul(step_cost, .q_mul(.q(k), .q(k+1))), .q_mul(.q(2), fixed)) < 0)
            k <- k + 1
        qty <- min(hi, max(lo, k)) * step
        .scm_require(.ec_bool(detail))
        cost <- function(q) .scm_text(basis[1]/q + basis[2]*q/2)
        result <- list(qty=.scm_text(qty),annual_relevant_cost=cost(qty))
        if (detail) {
            floor_optimum <- floor(sqrt(2*basis[1]/basis[2])/step)
            points <- sort(unique(c(lo,hi,max(lo,min(hi,floor_optimum)),max(lo,min(hi,floor_optimum+1)))))
            result$candidates <- lapply(points*step,function(q) list(qty=.scm_text(q),annual_relevant_cost=cost(q)))
            unconstrained <- sqrt(2*basis[1]/basis[2])/step
            result$binding <- if (lo==hi) "single_feasible_lot" else if (unconstrained<lo) "lower_bound" else
                if (unconstrained>hi) "upper_bound" else "lot_grid"
        }
        result
    })
}

inventory_safety_stock <- function(mean_daily_demand = NULL, sd_daily_demand = NULL, mean_lead_days = NULL,
                                   sd_lead_days = NULL, z = NULL, iid_demand = NULL, independent_lead = NULL,
                                   review_days = 0, protection_distribution = NULL, service_probability = NULL,
                                   protection_paths = NULL, fill_rate_target = NULL, stock_levels = NULL,
                                   time_profile="integer_periods",calendar_hours=NULL,detail=FALSE) {
    .scm_calculate("inventory.safety_stock", as.list(environment()), {
        .scm_require(.ec_bool(detail))
        .scm_require(time_profile %in% c("integer_periods","continuous_increments"),"ERR_PROTECTION_PROFILE")
        if (!is.null(protection_paths) || !is.null(protection_distribution))
          .scm_require(is.null(calendar_hours) && time_profile=="integer_periods","ERR_PROTECTION_PROFILE")
        .scm_require(!is.null(protection_paths) || (is.null(fill_rate_target) && is.null(stock_levels)),
                     "ERR_PROTECTION_PROFILE")
        if (!is.null(protection_paths)) {
            .scm_require(all(vapply(list(mean_daily_demand, sd_daily_demand, mean_lead_days,
                sd_lead_days, z, iid_demand, independent_lead, protection_distribution), is.null, FALSE)),
                "ERR_PROTECTION_PROFILE")
            .path_stock(protection_paths, review_days, service_probability, fill_rate_target, stock_levels)
        } else if (is.null(protection_distribution)) {
            if (!is.null(service_probability)) {
                p <- .tariff_decimal(service_probability)
                one <- .tariff_decimal("1")
                .scm_require(is.null(z) && any(p$d) && .tariff_cmp(p,one)<0,"ERR_NORMAL_SERVICE_TARGET")
                upper <- .tariff_cmp(p,.tariff_decimal("0.5"))>0
                tail <- as.numeric(.tariff_text(if(upper) .tariff_difference(one,p) else p))
                .scm_require(tail>0,"ERR_NORMAL_SERVICE_TARGET")
                z <- stats::qnorm(tail,lower.tail=!upper)
            }
            .scm_require(isTRUE(iid_demand) && isTRUE(independent_lead), "ERR_ASSUMPTIONS")
            mu <- .scm_nonnegative(mean_daily_demand)
            if (!is.null(calendar_hours)) {
              .scm_require(setequal(names(calendar_hours),c("period_hours","mean_lead_hours","sd_lead_hours","review_hours")) &&
                 is.null(mean_lead_days) && is.null(sd_lead_days) && .scm_nonnegative(review_days)==0,"ERR_CALENDAR_HOURS")
              base <- .q_nonnegative(calendar_hours$period_hours)
              .scm_require(base[1]>0,"ERR_CALENDAR_HOURS")
              scaled <- function(k) .q_div(.q_nonnegative(calendar_hours[[k]]),base)
              lead <- scaled("mean_lead_hours"); sigma <- scaled("sd_lead_hours"); review <- scaled("review_hours")
            } else {
              lead <- .q_nonnegative(mean_lead_days); sigma <- .q_nonnegative(sd_lead_days); review <- .q_nonnegative(review_days)
            }
            if (time_profile=="integer_periods") {
              f <- .q_reduce(lead[1]%%lead[2],lead[2])
              .scm_require(review[2]==1 && .q_cmp(.q_mul(sigma,sigma),.q_mul(f,.q_plus(.q(1),f,-1)))>=0,"ERR_FRACTIONAL_PERIOD")
            }
            .scm_require(lead[1]>0 || sigma[1]==0,"ERR_LEAD_MOMENTS")
            periods <- .q_plus(lead,review)
            days <- .q_value(periods)
            variance <- days * .scm_nonnegative(sd_daily_demand)^2 + (mu * .q_value(sigma))^2
            buffer <- .scm_num(z) * sqrt(variance)
            out <- list(variance=.scm_text(variance),safety_stock=.scm_text(buffer),reorder_point=.scm_text(mu*days+buffer))
            if (detail || !is.null(service_probability) || !is.null(calendar_hours) || time_profile!="integer_periods" || review[1]!=0) out$mean <- .scm_text(mu*days)
            if (!is.null(service_probability)) {
                out$quantile_model <- "normal_approximation"
                out$normal_quantile <- .scm_text(signif(z,14))
                out$safety_stock <- .scm_text(signif(buffer,14))
                out$reorder_point <- .scm_text(signif(mu*days+buffer,14))
            }
            if(!is.null(calendar_hours) || time_profile!="integer_periods") out<-c(out,list(time_profile=time_profile,mean_protection_periods=.q_text(periods)))
            out
        } else {
            .scm_require(all(vapply(list(mean_daily_demand,sd_daily_demand,mean_lead_days,sd_lead_days,
                                         z,iid_demand,independent_lead),is.null,TRUE)) && review_days==0)
            .scm_require(length(protection_distribution)>0L,"ERR_PROBABILITIES")
            target <- .q_nonnegative(service_probability)
            .scm_require(target[1L]>0 && .q_cmp(target,.q(1))<=0)
            q <- lapply(protection_distribution,function(r) .q_nonnegative(r$qty))
            weights <- lapply(protection_distribution,function(r) .q_nonnegative(r$prob))
            ix <- .weighted_quantile_index(vapply(q,.q_value,0),weights,target)
            mu <- Reduce(.q_plus,Map(.q_mul,q,weights),init=.q(0))
            deviations <- lapply(q,function(d) .q_plus(d,mu,-1))
            var <- Reduce(.q_plus,Map(function(w,d) .q_mul(w,.q_mul(d,d)),weights,deviations),init=.q(0))
            list(mean=.q_text(mu),variance=.q_text(var),reorder_point=.q_text(q[[ix]]),
                 safety_stock=.q_text(deviations[[ix]]))
        }
    })
}

inventory_newsvendor <- function(demand, underage_cost, overage_cost, feasible_quantities=NULL, detail=FALSE) {
    .scm_calculate("inventory.newsvendor", as.list(environment()), {
        under <- .q_nonnegative(underage_cost)
        over <- .q_nonnegative(overage_cost)
        .scm_require((under[1L]>0 || over[1L]>0) && is.logical(detail) && length(detail)==1L && !is.na(detail))
        if ("family" %in% names(demand) && !is.list(demand[["family"]])) {
            .nv_continuous(demand,under,over,feasible_quantities,detail)
        } else {
        target <- .q_div(under,.q_plus(under,over))
        support <- lapply(demand,function(r) .q_nonnegative(r$qty))
        probs <- lapply(demand,function(r) .q_nonnegative(r$prob))
        ix <- .weighted_quantile_index(vapply(support,.q_value,0),probs,target)
        quantity <- if(under[1L]>0) support[[ix]] else .q(0)
        evaluate <- function(candidate) {
            shortage <- excess <- .q(0)
            for (i in seq_along(support)) {
                delta <- .q_mul(probs[[i]],.q_plus(support[[i]],candidate,-1))
                if(delta[1L]>0) shortage <- .q_plus(shortage,delta) else excess <- .q_plus(excess,delta,-1)
            }
            list(shortage=shortage,excess=excess,cost=.q_plus(.q_mul(under,shortage),.q_mul(over,excess)))
        }
        if (is.null(feasible_quantities)) result <- evaluate(quantity) else {
            .scm_require(length(feasible_quantities)>0L,"ERR_NO_FEASIBLE_LOT")
            result <- NULL
            for (value in feasible_quantities) {
                trial <- .q_nonnegative(value)
                stats <- evaluate(trial)
                if(is.null(result) || .q_cmp(stats$cost,result$cost)<0 ||
                   (.q_cmp(stats$cost,result$cost)==0 && .q_cmp(trial,quantity)<0)) {
                    result <- stats
                    quantity <- trial
                }
            }
        }
        out <- list(qty=.q_text(quantity),critical_fractile=.q_text(target),expected_cost=.q_text(result$cost))
        if(detail) out <- c(out,list(expected_shortage=.q_text(result$shortage),expected_excess=.q_text(result$excess)))
        out
        }
    }, units = list(qty="demand_unit",expected_demand="demand_unit",expected_shortage="demand_unit",
                    expected_excess="demand_unit",critical_fractile="1",cycle_service_probability="1",
                    fill_rate="1",expected_cost="currency",expected_shortage_cost="currency",
                    expected_excess_cost="currency",cost_infimum="currency"),
       limits = c("Single period with no replenishment, nonnegative demand and constant marginal costs.",
                  "Smallest cost minimizer on the supplied grid or nonnegative quantity domain.",
                  "Exponential tails and quantiles use floating-point arithmetic and report 14 significant digits."))
}

.weighted_quantile_index <- function(values, probabilities, target) {
    total <- Reduce(.q_plus, probabilities, init = .q(0))
    .scm_require(.q_cmp(total, .q(1)) == 0, "ERR_PROBABILITIES")
    cumulative <- .q(0)
    for (i in order(values)) {
        cumulative <- .q_plus(cumulative, probabilities[[i]])
        if (.q_cmp(cumulative, target) >= 0) return(i)
    }
    .scm_fail("ERR_PROBABILITIES")
}
