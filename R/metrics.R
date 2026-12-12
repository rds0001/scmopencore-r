metrics_service <- function(lines, deliveries, observation_day, date_basis = "original_due_day", quantity_tolerance = "0", denominator_detail = FALSE, kit_detail = FALSE) {
    .scm_calculate("metrics.service", as.list(environment()), {
        .scm_require(is.logical(denominator_detail) && length(denominator_detail)==1L && !is.na(denominator_detail))
        .scm_require(.ec_bool(kit_detail))
        cutoff <- .ec_day(observation_day)
        .scm_require(date_basis %in% c("original_due_day","promised_day","revised_day"))
        records <- .ec_named(lines)
        amount_value <- function(x) {
            if (is.numeric(x) && length(x)==1L && is.finite(x) && abs(x)>=2^53) x <- sprintf("%.0f",x)
            .tariff_decimal(x)
        }
        tolerance <- amount_value(quantity_tolerance)
        arrivals <- .ec_named(Filter(function(r) .ec_day(r$day)<=cutoff &&
            .ec_day(if(is.null(r$known_day)) r$day else r$known_day)<=cutoff,deliveries))
        cancelled <- character()
        for (r in arrivals) {
            if (identical(r$kind,"cancel_delivery")) {
                id <- r$reverses
                .scm_require(length(id)==1L && id %in% names(arrivals) && !(id %in% cancelled),
                             "ERR_REVERSAL_REFERENCE")
                old <- arrivals[[id]]
                .scm_require((is.null(old$kind)||identical(old$kind,"delivery")) && r$day>=old$day &&
                    (is.null(r$line_id)||identical(r$line_id,old$line_id)) &&
                    (is.null(r$qty)||.tariff_cmp(amount_value(r$qty),amount_value(old$qty))==0),
                    "ERR_REVERSAL_REFERENCE")
                cancelled <- c(cancelled,id)
            }
        }
        kept <- Filter(function(r) !identical(r$kind,"cancel_delivery") && !(r$id %in% cancelled),arrivals)
        .scm_require(all(vapply(kept,function(r) r$line_id %in% names(records) &&
                     (is.null(r$kind)||r$kind %in% c("delivery","return")),FALSE)))
        events <- split(kept,vapply(kept,function(r) r$line_id,""))
        detail <- orders <- structure(list(),names=character())
        kits <- structure(list(),names=character())
        missing_dates <- character()
        complete <- count <- 0
        zero <- total <- ontime <- .tariff_decimal("0")
        for (k in names(records)) {
            row <- records[[k]]
            due <- if(is.null(row[[date_basis]])) NULL else .ec_day(row[[date_basis]])
            qty <- amount_value(row$qty)
            .scm_require(.tariff_cmp(tolerance,qty)<0)
            receipts <- events[[k]]
            times <- vapply(receipts,function(r) .ec_day(r$day),0L)
            daily <- split(as.list(receipts), times)
            supplied <- returned <- early <- actual <- zero
            for (event_day in sort(unique(times))) {
                for (event in daily[[as.character(event_day)]]) {
                    amount <- amount_value(event$qty)
                    if (identical(event$kind,"return")) returned <- .tariff_sum(returned,amount)
                    else supplied <- .tariff_sum(supplied,amount)
                }
                actual <- .tariff_difference(supplied,returned)
                if (!is.null(due) && event_day<=due) early <- actual
            }
            closed <- !is.null(row$cancelled_day) && .ec_day(row$cancelled_day)<=cutoff &&
                (is.null(row$cancel_known_day)||.ec_day(row$cancel_known_day)<=cutoff)
            if (kit_detail) kits[[row$order_id]][[k]] <- .tariff_cmp(actual,qty)>=0
            if (is.null(due)) {
                missing_dates <- c(missing_dates,k)
                orders[[row$order_id]] <- c(orders[[row$order_id]],NA)
                short <- !closed && .tariff_cmp(actual,qty)<0
                detail[[k]] <- list(on_time=NULL,censored=FALSE,unknown_due=TRUE,
                    open_qty=if(short) .tariff_text(.tariff_difference(qty,actual)) else "0",backlog_age_days=NULL)
                next
            }
            if (closed && row$cancelled_day<=due) {
                detail[[k]] <- list(on_time=NULL,censored=FALSE,cancelled=TRUE,open_qty="0",backlog_age_days=0)
                next
            }
            censored <- due > cutoff
            flag <- if (censored) NA else .tariff_cmp(.tariff_sum(early,tolerance),qty)>=0
            short <- !closed && .tariff_cmp(actual,qty)<0
            detail[[k]] <- list(on_time=if(censored) NULL else flag,censored=censored,
                                 open_qty=if(short) .tariff_text(.tariff_difference(qty,actual)) else "0",
                                 backlog_age_days=if(short) max(0,cutoff-due) else 0)
            id <- row$order_id
            orders[[id]] <- c(orders[[id]],flag)
            if (!censored) {
                complete <- complete + flag
                total <- .tariff_sum(total,qty)
                ontime <- .tariff_sum(ontime,if(.tariff_cmp(qty,early)<0) qty else early)
                count <- count + 1
            }
        }
        observed <- Filter(function(flags) !anyNA(flags),orders)
        ratio <- function(a,b) if(b>0) .q_text(.q_div(.q(a),.q(b))) else NULL
        result <- list(status=if(count) "OK" else "UNDEFINED",lines=detail,observed_lines=count,
             observed_orders=length(observed),line_otif=ratio(complete,count),
             order_otif=ratio(sum(vapply(observed,all,FALSE)),length(observed)),
             on_time_quantity_rate=.service_fraction(ontime,total))
        if (kit_detail) {
            result$kit_complete <- lapply(kits,function(parts) all(unlist(parts)))
            result$missing_kit_lines <- lapply(kits,function(parts) as.list(.p_sort(names(parts)[!unlist(parts)])))
        }
        if (length(missing_dates)) result$unknown_due_lines <- as.list(.p_sort(missing_dates))
        if (!count) result$reason <- "NO_ELIGIBLE_DUE_LINES"
        if (denominator_detail) {
            result$denominators <- list(date_basis=date_basis,observation_day=cutoff,
                cancelled_lines=sum(vapply(detail,function(x) isTRUE(x$cancelled),FALSE)),
                right_censored_lines=sum(vapply(detail,function(x) isTRUE(x$censored),FALSE)),
                orders_awaiting_due_lines=length(orders)-length(observed),
                line_otif=list(numerator=complete,denominator=count,reason=if(!count) "NO_ELIGIBLE_DUE_LINES"),
                order_otif=list(numerator=sum(vapply(observed,all,FALSE)),denominator=length(observed),
                                reason=if(!length(observed)) "NO_FULLY_OBSERVABLE_ORDERS"),
                on_time_quantity_rate=list(numerator=.tariff_text(ontime),denominator=.tariff_text(total),
                                reason=if(!count) "NO_ELIGIBLE_DUE_QUANTITY"))
        }
        result
    }, "fraction")
}

metrics_working_capital <- function(start_day,end_day,balances,sales,cogs,purchases,
                                    valuation_basis=NULL,dpo_basis="purchases") {
    .scm_calculate("metrics.working_capital",as.list(environment()),{
        start <- .ec_day(start_day)
        end <- .ec_day(end_day)
        .scm_require(start<end && dpo_basis %in% c("purchases","cogs_proxy"))
        days <- vapply(balances,function(r) .ec_day(r$day),0L)
        .scm_require(!anyDuplicated(days))
        .scm_require(any(days<=start),"ERR_OPENING_BALANCE")
        ix <- c(which(days==max(days[days<=start])),which(days>start & days<end))
        active <- balances[ix[order(days[ix])]]
        flows <- list(dio=cogs,dso=sales,dpo=if(dpo_basis=="purchases") purchases else cogs)
        typed <- function(x) is.list(x) && "valuation_basis" %in% names(x)
        qualified <- !is.null(valuation_basis) || any(vapply(active,typed,FALSE)) || any(vapply(flows,is.list,FALSE))
        basis <- c(lapply(active,function(x) x$valuation_basis),
                   lapply(flows,function(x) if(is.list(x)) x$valuation_basis))
        stated <- unique(unlist(c(list(valuation_basis),basis)))
        if(qualified && length(stated)>1) list(status="BLOCK",code="VALUATION_BASIS_CONFLICT")
        else if(qualified && any(vapply(basis,is.null,FALSE))) list(status="UNDETERMINED",code="VALUATION_BASIS_MISSING")
        else {
            if(qualified) .scm_require(is.character(stated) && length(stated)==1L && nzchar(stated))
            fields <- c("inventory","receivables","payables")
            integral <- stats::setNames(lapply(fields,function(k) .q(0)),fields)
            cuts <- c(start,sort(days[days>start & days<end]),end)
            for(i in seq_along(active)) {
                span <- .q(cuts[i+1L]-cuts[i])
                for(k in fields)
                    integral[[k]] <- .q_plus(integral[[k]],.q_mul(span,.q_nonnegative(active[[i]][[k]])))
            }
            denom <- lapply(flows,function(x) .q_nonnegative(if(is.list(x)) x$amount else x))
            ratios <- Map(function(n,d) if(d[1]!=0) .q_div(n,d),unname(integral),unname(denom))
            complete <- !any(vapply(ratios,is.null,FALSE))
            value <- function(n) if(!is.null(n)) .q_text(n)
            average <- lapply(integral,function(v) .q_div(v,.q(end-start)))
            list(status=if(complete) "OK" else "UNDEFINED",average=lapply(average,.q_text),
                 inventory_turnover=if(average$inventory[1]!=0) .q_text(.q_div(denom$dio,average$inventory)),
                 dpo_basis=dpo_basis,flow_denominators=lapply(denom,.q_text),
                 dio=value(ratios[[1]]),dso=value(ratios[[2]]),dpo=value(ratios[[3]]),
                 ccc=if(complete) .q_text(.q_plus(.q_plus(ratios[[1]],ratios[[2]]),ratios[[3]],-1)))
        }
    },"days")
}
