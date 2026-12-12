# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.settle_or <- function(x, default) if (is.null(x)) default else x

.settle_import <- function(t, value, duty) {
    tax <- t$recoverable_tax
    terms <- t$payment_profile
    currency <- .p_id(t$currency)
    prefix <- .p_id(.settle_or(terms$id, "import"))
    start <- .ec_day(terms$import_day)
    due <- .ec_day(terms$duty_due_day)
    tax_day <- .ec_day(.settle_or(terms$tax_due_day, due))
    .scm_require(min(due, tax_day)>=start, "ERR_TAX_DATES")
    .scm_require(identical(.settle_or(tax$currency,currency),currency), "ERR_CURRENCY_MISMATCH")
    basis <- .q_plus(.q_plus(.q(value),duty),.q_nonnegative(.settle_or(tax$taxable_additions,0)))
    .scm_require(!length(tax) || sum(c("amount","rate") %in% names(tax))==1L, "ERR_TAX_BASIS")
    gross <- if ("amount" %in% names(tax)) .q_nonnegative(tax$amount) else
        .q_mul(basis,.q_nonnegative(.settle_or(tax$rate,0)))
    if ("recoverable_fraction" %in% names(tax)) {
        share <- .q_nonnegative(tax$recoverable_fraction)
        .scm_require(.q_cmp(share,.q(1))<=0 && !"recoverable" %in% names(tax),"ERR_TAX_RECOVERY")
    } else {
        if (length(tax) && is.null(tax$recoverable))
            return(list(status="UNDETERMINED",code="TAX_RECOVERABILITY_UNKNOWN"))
        eligible <- .settle_or(tax$recoverable,FALSE)
        .scm_require(.ec_bool(eligible),"ERR_TAX_RECOVERY")
        share <- .q(as.integer(eligible))
    }
    credit <- .q_mul(gross,share)
    cost <- .q_plus(.q_plus(duty,gross),credit,-1)
    post <- function(id,day,amount) {
        if (amount[1L]==0) return(list())
        list(list(id=paste(prefix,id,sep="."),day=day,currency=currency,amount=.q_text(amount)))
    }
    payments <- c(post("duty",due,.q_mul(.q(-1),duty)), post("tax",tax_day,.q_mul(.q(-1),gross)))
    refund <- terms$refund_day
    if (!is.null(refund)) {
        refund <- .ec_day(refund)
        .scm_require(refund>=tax_day,"ERR_TAX_DATES")
        payments <- c(payments,post("refund",refund,credit))
    }
    expense <- list(id=paste0(prefix,".expense"),kind="variable_cost",day=start,
                    currency=currency,amount=.q_text(cost))
    list(currency=currency,taxable_basis=.q_text(basis),tax=.q_text(gross),recoverable_tax=.q_text(credit),
         economic_cost=.q_text(cost),pending_refund=if(is.null(refund)) .q_text(credit) else "0",
         payments=payments,contribution_events=list(expense))
}

.settle_penalty <- function(r,contracts) {
    key <- .p_id(r$contract_id)
    c <- contracts[[key]]
    .scm_require(!is.null(c) && identical(r$kind,"penalty") && !"cap" %in% names(r),"ERR_CONTRACT_PENALTY")
    thru <- .ec_day(r$day)
    due <- .ec_day(c$due_day)
    target <- .q_nonnegative(c$required_qty)
    .scm_require(target[1L]>0)
    firm <- possible <- .q(0)
    earliest <- guaranteed <- NULL
    .scm_require(is.list(r$performance),"ERR_CONTRACT_PENALTY")
    parts <- .p_named(r$performance)
    parts <- parts[.p_sort(names(parts))]
    dates <- unname(vapply(parts,function(e) .ec_day(e$day),0L))
    for (n in order(dates,method="radix")) {
        e <- parts[[n]]
        if (dates[n]>thru) next
        .scm_require(is.null(e$accepted) || .ec_bool(e$accepted),"ERR_ACCEPTANCE_TYPE")
        units <- .q_nonnegative(e$qty)
        if (isTRUE(e$accepted)) firm <- .q_plus(firm,units)
        if (!identical(e$accepted,FALSE)) possible <- .q_plus(possible,units)
        if (is.null(earliest) && .q_cmp(possible,target)>=0) earliest <- dates[n]
        if (is.null(guaranteed) && .q_cmp(firm,target)>=0) guaranteed <- dates[n]
    }
    late <- pmax(0,c(.settle_or(earliest,thru), .settle_or(guaranteed,thru))-due)
    rate <- .q_nonnegative(c$late_day_rate)
    gross <- lapply(late,function(n) .q_mul(.q(n),rate))
    net <- gross
    if (!is.null(c$cap)) {
        cap <- .q_nonnegative(c$cap)
        net <- lapply(gross,function(v) if (.q_cmp(v,cap)>0) cap else v)
    }
    if ("amount" %in% names(r)) {
        amount <- .q_nonnegative(r$amount)
        .scm_require(.q_cmp(amount,net[[1L]])>=0 && .q_cmp(amount,net[[2L]])<=0,
                     "ERR_PENALTY_RECONCILIATION")
    }
    known <- .q_cmp(net[[1L]],net[[2L]])==0
    exact_qty <- .q_cmp(firm,possible)==0
    out <- list(contract_id=key,through_day=thru,
                accepted_qty=if(exact_qty) .q_text(firm),
                complete_day=if(identical(earliest,guaranteed)) earliest,
                late_days=if(late[1L]==late[2L]) late[1L],
                gross=if(.q_cmp(gross[[1L]],gross[[2L]])==0) .q_text(gross[[1L]]),
                recognized=if(known) .q_text(net[[1L]]))
    if (!exact_qty) out$bounds <- list(accepted_qty=list(.q_text(firm),.q_text(possible)),
        complete_day=list(earliest,guaranteed),late_days=as.list(late),
        gross=lapply(gross,.q_text),recognized=lapply(net,.q_text))
    if (!known) return(list(status="UNDETERMINED",code="ERR_ACCEPTANCE_UNKNOWN",performance=out))
    list(amount=net[[1L]],trace=out)
}

.settle_pv <- function(trace,policy,opening) {
    rate <- .scm_num(policy$rate_per_period)
    period <- .ec_day(policy$days_per_period)
    base <- .ec_day(policy$base_day)
    .scm_require(rate > -1 && period>0 && all(vapply(trace,function(x)x$day>=base,TRUE)),"ERR_DISCOUNT_BASIS")
    value <- sum(vapply(trace,function(x) .scm_num(x$flow)/(1+rate)^((x$day-base)/period),0))
    .scm_require(is.finite(value),"ERR_DISCOUNT_BASIS")
    list(base_day=base,days_per_period=period,net_present_value=value,
         opening_plus_present_value=.q_value(opening)+value)
}
