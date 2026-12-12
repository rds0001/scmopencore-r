.ec_landed_lines <- function(lines,charges,currency,quantum,terms) {
    .p_id(currency)
    unit <- .q_nonnegative(quantum)
    .scm_require(unit[1]>0)
    rows <- .ec_named(lines)
    ids <- .p_sort(names(rows))
    .scm_require(length(ids)>0,"ERR_PURCHASE_LINE")
    ticks <- function(q) {
        q <- .q_div(q,unit)
        whole <- floor(q[1]/q[2])
        rem <- q[1]%%q[2]
        whole + as.integer(rem>q[2]-rem || (rem==q[2]-rem && whole%%2L==1L))
    }
    money <- function(n) .q_text(.q_mul(.q(n),unit))
    bases <- output <- parts <- stats::setNames(list(),character())
    purchase <- cash <- cost <- embedded <- stats::setNames(numeric(length(ids)),ids)
    for (id in ids) {
        r <- rows[[id]]
        v <- economics_landed_cost(r$qty,r$unit_price,list(),currency,discount=r$discount,delivery_terms=terms)
        .scm_require(v$status=="OK","ERR_PURCHASE_LINE")
        basis <- .q(v$value$purchase)
        purchase[id] <- ticks(basis)
        bases[[id]] <- list(value=basis)
        for (f in c("weight","volume")) if (!is.null(r[[f]])) bases[[id]][[f]] <- .q_nonnegative(r[[f]])
    }
    cash <- cost <- purchase
    for (c in .ec_named(charges)) {
        .scm_require(all(vapply(c[c("buyer_pays","included_in_price","recoverable")],.ec_bool,FALSE)))
        f <- c$allocate_by
        .scm_require(length(f)==1L && f %in% c("value","weight","volume") && all(vapply(bases,function(b) !is.null(b[[f]]),FALSE)),"ERR_ALLOCATION_BASIS")
        fx <- .q_nonnegative(c$fx_to_currency)
        .scm_require(fx[1]>0)
        n <- ticks(.q_mul(.q_nonnegative(c$amount),fx))
        weights <- lapply(bases,"[[",f)
        total <- Reduce(.q_plus,weights)
        .scm_require(total[1]>0 || n==0,"ERR_ALLOCATION_BASIS")
        shares <- lapply(weights,function(w) if(n==0) .q(0) else .q_mul(.q(n),.q_div(w,total)))
        whole <- vapply(shares,function(q) floor(q[1]/q[2]),0)
        fractions <- lapply(shares,function(q) .q_reduce(q[1]%%q[2],q[2]))
        left <- n-sum(whole)
        for (i in seq_len(left)) {
            # IDs are already in lexical order, so ties use a stable line identity.
            best <- names(fractions)[1L]
            for (id in names(fractions)) if (.q_cmp(fractions[[id]],fractions[[best]])>0) best <- id
            whole[best] <- whole[best]+1
            fractions[[best]] <- NULL
        }
        split <- list()
        for (id in ids) {
            v <- unname(whole[id])
            paid <- if (c$buyer_pays && !c$included_in_price) v else 0
            net <- if (c$buyer_pays && c$included_in_price && c$recoverable) -v else if (c$recoverable) 0 else paid
            if (net<0) embedded[id] <- embedded[id]-net
            cash[id] <- cash[id]+paid
            cost[id] <- cost[id]+net
            split[[id]] <- list(cash=money(paid),cost=money(net))
        }
        parts[[c$id]] <- split
    }
    .scm_require(all(embedded<=purchase),"ERR_EMBEDDED_RECOVERY")
    for (id in ids) output[[id]] <- list(purchase=money(purchase[id]),cash_out=money(cash[id]),landed_cost=money(cost[id]),
        recoverable=money(cash[id]-cost[id]),unit_cost=.q_text(.q_div(.q_mul(.q(cost[id]),unit),.q(rows[[id]]$qty))))
    out <- list(currency=currency,settlement_quantum=.q_text(unit),lines=output,components=parts,
        purchase=money(sum(purchase)),cash_out=money(sum(cash)),landed_cost=money(sum(cost)),recoverable=money(sum(cash-cost)))
    if (!is.null(terms)) out$delivery_terms <- terms
    out
}
