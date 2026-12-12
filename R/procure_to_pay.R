# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.p2p_date <- function(x) {
    .scm_require(is.numeric(x) && length(x)==1 && is.finite(x) && x==floor(x) &&
                 abs(x)<.Machine$integer.max,"ERR_DOCUMENT_DATE")
    as.integer(x)
}
.p2p_visible <- function(row, at, knowledge, dated="day") {
    t <- .p2p_date(row[[dated]])
    t<=at && .p2p_date(.settle_or(row$known_day,t))<=knowledge
}
.p2p_fact <- function(facts,kind,series,at,cut) {
    hit <- Filter(function(r)identical(r$kind,kind) && identical(r$series,series) &&
                    .p2p_visible(r,at,cut),facts)
    if (!length(hit)) return(NULL)
    days <- vapply(hit,function(r).p2p_date(r$day),0L)
    hit <- hit[days==max(days)]
    known <- vapply(hit,function(r).p2p_date(.settle_or(r$known_day,r$day)),0L)
    hit <- hit[known==max(known)]
    .scm_require(length(hit)==1L,"ERR_AMBIGUOUS_FINANCIAL_FACT")
    hit[[1L]]
}
.p2p_quote <- function(o,po,w,facts,at,cut) {
    key <- .p_id(.settle_or(o$offer_id,o$supplier))
    out <- list(id=key,supplier=.p_id(o$supplier),status="UNDETERMINED",unit_price=NULL)
    fail <- function(code)c(out,list(code=code))
    if ((!is.null(o$known_from) && .p2p_date(o$known_from)>cut) ||
        (!is.null(o$valid_from) && .p2p_date(o$valid_from)>at) ||
        (!is.null(o$valid_to) && at>=.p2p_date(o$valid_to))) return(fail("OFFER_OUTSIDE_WINDOW"))
    cur <- .settle_or(o$currency,po$currency)
    fx <- .q(1)
    if (cur!=w$currency) {
        rec <- .p2p_fact(facts,"fx",o$fx_series,at,cut)
        if (is.null(rec) || !identical(rec$basis,paste0(cur,"/",w$currency))) return(fail("FX_BASIS_MISSING"))
        fx <- .q_nonnegative(rec$value);.scm_require(fx[1]>0);out$fx_id <- rec$id
    }
    fixed <- .q(1); terms <- list()
    if (!is.null(o$index_series)) {
        fixed <- .q_nonnegative(o$fixed_weight);.scm_require(.q_cmp(fixed,.q(1))<=0)
        if (.q_cmp(fixed,.q(1))<0) {
            rec <- .p2p_fact(facts,"index",o$index_series,at,cut)
            if (is.null(rec)) return(fail("INDEX_MISSING"))
            base <- .q_nonnegative(o$base_index)
            if (!identical(o$index_basis,rec$basis)) {
                b <- o$rebase
                if (is.null(b) || !identical(b$from_basis,o$index_basis) || !identical(b$to_basis,rec$basis) ||
                    .p2p_date(b$known_day)>cut) return(fail("INDEX_BASIS_CHANGE"))
                base <- .q_mul(base,.q_nonnegative(b$factor));out$rebase_id <- .p_id(b$id)
            }
            out$index_id <- rec$id
            terms <- list(list(weight=.q_text(.q_plus(.q(1),fixed,-1)),base=.q_text(base),current=rec$value))
        }
    }
    calc <- procurement_indexed_price(o$unit_price,.q_text(fixed),terms,.settle_or(o$freight,0),.settle_or(o$duty,0))
    if (calc$status!="OK") return(fail(.settle_or(calc$value$code,"PRICE_UNDETERMINED")))
    qual <- o$qualified;.scm_require(is.null(qual) || .ec_bool(qual))
    out$status <- if(isTRUE(qual)) "PASS" else if(identical(qual,FALSE)) "BLOCK" else "UNDETERMINED"
    out$unit_price <- .q_text(.q_mul(.q(calc$value$landed_price),fx))
    out$fx <- .q_text(fx);out$quote_currency <- cur
    out
}
.p2p_best <- function(rows) {
    best <- NULL
    for (row in rows[.p_sort(names(rows))]) {
        if (is.null(row$unit_price)) next
        if (is.null(best) || .q_cmp(.q(row$unit_price),.q(best$unit_price))<0) best <- row
    }
    best
}
.p2p_screen <- function(po,cut) {
    facts <- list(sanction_hit=FALSE,classification_known=TRUE,license_required=TRUE,license_valid=NULL)
    observations <- c(sanction_hit="sanction_known_day",classification_known="classification_known_day",
                      license_required="license_scope_known_day",license_valid="license_known_day")
    for (key in names(facts)) {
        if (key %in% names(po)) facts[key] <- po[key]
        stamp <- observations[[key]]
        if (!is.null(po[[stamp]]) && .p2p_date(po[[stamp]])>cut) facts[key] <- list(NULL)
    }
    res <- do.call(trade_evaluate_rules,c(list(profile=po$rule_profile),facts))
    .scm_require(res$status!="ERROR",.settle_or(res$value$code,"ERR_SCREENING"))
    rules <- res$value$triggered_rules
    status <- res$status
    if (isTRUE(facts$license_required) && identical(facts$license_valid,FALSE)) {
        status <- "BLOCK"
        if (!"SYN-LICENSE" %in% unlist(rules)) rules <- c(rules,list("SYN-LICENSE"))
    }
    list(gate=status,rules=rules)
}
.p2p_attach <- function(world,e) {
    allow <- c("scenario_id","description","order_terms","financial_facts","receipts","extra_invoices","payments")
    .scm_require(all(names(e) %in% allow),"ERR_P2P_EVIDENCE")
    orders <- .p_named(world$purchase_orders)
    for (r in .p_named(.settle_or(e$order_terms,list()))) {
        .scm_require(r$id %in% names(orders) && all(names(r) %in% c("id","order_day","known_day","offer_id","offers","license_known_day","sanction_hit","classification_known","license_required","license_valid",
            "sanction_known_day","classification_known_day","license_scope_known_day")),
                     "ERR_BOOKED_ORDER_REFERENCE")
        orders[[r$id]][names(r)] <- r
    }
    world$purchase_orders <- unname(orders)
    world$scenario_id <- .p_id(e$scenario_id)
    world$invoices <- c(world$invoices,e$extra_invoices)
    for (key in intersect(c("financial_facts","receipts","payments"),names(e))) {
        .scm_require(!key %in% names(world),"ERR_DUPLICATE_EVIDENCE")
        world[key] <- e[key]
    }
    world
}

.p2p_match <- function(po,lines,rr,explicit,gate,actual,booked,fx,cur,ordered) {
    empty <- function()stats::setNames(list(),character())
    rows <- credits <- docs <- reserved <- empty()
    matched <- individual <- single <- .q(0)
    result <- function()list(rows=rows,credits=credits,matched=matched,individual=individual,single=single)
    if (!length(lines)) return(result())
    if (!explicit) {
        first <- lines[[1L]]$posting_day
        rr <- list(list(id=po$receipt_id,day=first,known_day=first,qty=po$received))
    }
    dates <- integer()
    if (length(rr)) {
        ids <- vapply(rr,function(r)r$id,"")
        physical_days <- vapply(rr,function(r).p2p_date(r$day),0L)
        rr <- rr[order(-physical_days,ids,method="radix")]
        names(rr) <- vapply(rr,function(r)r$id,"")
        dates <- vapply(rr,function(r) max(r$day,.settle_or(r$known_day,r$day)),0)
    }
    pools <- lapply(rr,function(r).q_nonnegative(r$qty))
    smaller <- function(x,y) if(.q_cmp(x,y)<=0L) x else y
    for (inv in lines) {
        id <- inv$id;t <- inv$posting_day;q <- .q_nonnegative(inv$qty);price <- .q_nonnegative(inv$unit_price)
        credit <- inv$credit_against;state <- gate;reason <- "ORDER_NOT_CLEARED"
        if (state!="BLOCK" && !is.null(po$order_day) && t<po$order_day) {
            state <- "REVIEW";reason <- "INVOICE_BEFORE_ORDER"
        }
        if (inv$currency!=cur) {
            if (identical(inv$currency,actual$quote_currency)) price <- .q_mul(price,fx)
            else if (state!="BLOCK") {state <- "UNDETERMINED";reason <- "INVOICE_CURRENCY_UNKNOWN"}
        }
        physical <- Reduce(.q_plus,lapply(Filter(function(r)r$day<=t,rr),function(r).q_nonnegative(r$qty)),init=.q(0))
        first <- max(t,.settle_or(inv$known_day,t),.settle_or(po$known_day,.settle_or(po$order_day,t)))
        dates <- c(dates,first)
        docs[[id]] <- list(state=state,first=first,day=t,qty=q,price=price,credit=credit,kind=inv$credit_kind)
        rows[[id]] <- list(po_id=po$id,day=t,status=state,code=reason,amount=NULL,approval_day=NULL,
                           reference_invoice=credit,effective_received_qty=.q_text(physical))
        if (state=="PASS" && is.null(credit) && .q_cmp(q,smaller(ordered,physical))<=0 && .q_cmp(price,booked)<=0) {
            individual <- .q_plus(individual,.q_mul(q,price));single <- .q_plus(single,q)
        }
    }
    for (observation in sort(unique(dates))) {
        again <- TRUE
        while (again) {
            again <- FALSE
            for (id in names(docs)) {
                d <- docs[[id]];row <- rows[[id]]
                if (d$state!="PASS" || d$first>observation || !is.null(row$approval_day)) next
                eligible <- names(Filter(function(r) r$day<=d$day && max(r$day,.settle_or(r$known_day,r$day))<=observation &&
                                         pools[[r$id]][1]>0,rr))
                free <- Reduce(.q_plus,pools[eligible],init=.q(0))
                args <- list(contract_unit_price=.q_text(booked),price_tolerance=0,qty_tolerance=0,
                    received_qty=.q_text(smaller(ordered,.q_plus(matched,free))),previously_invoiced_qty=.q_text(matched),
                    invoice_qty=.q_text(d$qty),invoice_unit_price=.q_text(d$price))
                cr <- d$credit
                if (!is.null(cr)) {
                    link <- credits[[cr]]
                    if (is.null(link) || rows[[cr]]$day>d$day) {
                        row$status <- "REVIEW";row$code <- "CREDIT_REFERENCE_UNAVAILABLE";rows[[id]] <- row
                        next
                    }
                    args$credit_against <- list(invoice_id=cr,kind=d$kind,remaining_qty=.q_text(link$qty),
                                                remaining_amount=.q_text(link$amount),original_unit_price=.q_text(link$price))
                }
                check <- do.call(procurement_match_documents,args)
                row$status <- check$status;row$code <- check$value$code;rows[[id]] <- row
                if (check$status!="APPROVE") next
                amount <- .q(check$value$invoice_amount);matched <- .q(check$value$cumulative_invoiced_qty)
                changes <- empty();remain <- d$qty
                if (is.null(cr)) {
                    for (key in eligible) {
                        used <- smaller(pools[[key]],remain)
                        if (used[1]>0) {
                            changes[[key]] <- used;pools[[key]] <- .q_plus(pools[[key]],used,-1);remain <- .q_plus(remain,used,-1)
                        }
                    }
                    .scm_require(remain[1]==0,"ERR_RECEIPT_ALLOCATION")
                    reserved[[id]] <- changes
                    credits[[id]] <- list(po=po$id,qty=d$qty,amount=amount,price=d$price)
                } else {
                    credits[[cr]]$amount <- .q_plus(credits[[cr]]$amount,amount);individual <- .q_plus(individual,amount)
                    if (d$kind=="quantity") {
                        single <- .q_plus(single,d$qty,-1);credits[[cr]]$qty <- .q_plus(credits[[cr]]$qty,d$qty,-1)
                        for (key in names(reserved[[cr]])) {
                            release <- smaller(reserved[[cr]][[key]],remain)
                            if (release[1]>0) {
                                changes[[key]] <- .q_mul(release,.q(-1));pools[[key]] <- .q_plus(pools[[key]],release)
                                reserved[[cr]][[key]] <- .q_plus(reserved[[cr]][[key]],release,-1);remain <- .q_plus(remain,release,-1)
                            }
                        }
                        .scm_require(remain[1]==0,"ERR_CREDIT_ALLOCATION")
                    }
                }
                row$approval_day <- observation;row$amount <- .q_text(amount)
                row$receipt_allocations <- lapply(changes,.q_text)
                rows[[id]] <- row;again <- TRUE
            }
        }
    }
    result()
}

.p2p_run <- function(w) {
    cur <- .p_id(w$currency);at <- .p2p_date(w$valid_at);cut <- .p2p_date(w$known_at)
    named <- function(x).p_named(.settle_or(x,list()))
    hmap <- function()stats::setNames(list(),character())
    .scm_require(is.null(w$cost_context) || identical(w$cost_context$currency,cur),"ERR_COST_CONTEXT")
    facts <- named(w$financial_facts);orders <- named(w$purchase_orders);invoices <- named(w$invoices)
    explicit <- "receipts" %in% names(w);receipts <- groups <- list()
    for (r in named(w$receipts)) {
        .scm_require(r$po_id %in% names(orders),"ERR_RECEIPT_ORDER")
        if (.p2p_visible(r,at,cut)) receipts[[r$po_id]] <- c(receipts[[r$po_id]],list(r))
    }
    for (inv in invoices) {
        .scm_require(inv$po_id %in% names(orders),"ERR_INVOICE_ORDER")
        if (.p2p_visible(inv,at,cut,"posting_day")) groups[[inv$po_id]] <- c(groups[[inv$po_id]],list(inv))
    }
    sums <- function(vals)Reduce(.q_plus,vals,init=.q(0))
    report <- posted <- credits <- hmap()
    total <- list(cheap=.q(0),best=.q(0),individual=.q(0),approved=.q(0))
    qty_review <- unknown <- over <- unqualified <- missing_best <- missing_cheap <- 0L
    used_receipts <- character()
    chron <- function(rows,f) {
        rows[order(vapply(rows,function(r) .p2p_date(r[[f]]),0L),vapply(rows,function(r) r$id,""),method="radix")]
    }
    for (k in .p_sort(names(orders))) {
        po <- orders[[k]]
        if (!is.null(po$order_day) && !.p2p_visible(po,at,cut,"order_day")) next
        t <- .p2p_date(.settle_or(po$order_day,at))
        stamp <- if (is.null(po$order_day)) cut else min(cut,t)
        opts <- named(lapply(po$offers,.p2p_quote,po,w,facts,t,stamp))
        cheap <- .p2p_best(opts); best <- .p2p_best(Filter(function(v)v$status=="PASS",opts))
        ordered <- .q_nonnegative(po$qty)
        if (!is.null(cheap)) {
            total$cheap <- .q_plus(total$cheap,.q_mul(ordered,.q(cheap$unit_price)))
            unqualified <- unqualified+as.integer(cheap$status!="PASS")
        } else missing_cheap <- missing_cheap+1L
        if (!is.null(best)) total$best <- .q_plus(total$best,.q_mul(ordered,.q(best$unit_price))) else missing_best<-missing_best+1L
        chosen <- Filter(function(v) if(!is.null(po$offer_id)) v$id==po$offer_id else v$supplier==po$supplier,opts)
        .scm_require(length(chosen)==1L && identical(chosen[[1L]]$supplier,po$supplier),"ERR_BOOKED_OFFER")
        actual <- chosen[[1L]];screen <- .p2p_screen(po,stamp);gate <- screen$gate
        signed_offer <- Filter(function(o) .settle_or(o$offer_id,o$supplier)==actual$id,po$offers)[[1L]]
        if (actual$status=="BLOCK" || (!identical(actual$code,"OFFER_OUTSIDE_WINDOW") && identical(signed_offer$qualified,FALSE))) gate <- "BLOCK" else if(actual$status!="PASS" && gate=="PASS") gate <- "UNDETERMINED"
        fx <- .q(.settle_or(actual[["fx"]],1));booked <- .q_nonnegative(po$unit_price)
        if (identical(po$currency,actual$quote_currency)) booked <- .q_mul(booked,fx)
        if (gate!="BLOCK" && !po$currency %in% c(actual$quote_currency,cur)) gate <- "UNDETERMINED"
        if (gate=="PASS" && .q_cmp(booked,.q(actual$unit_price))!=0) gate <- "REVIEW"
        rr <- receipts[[k]]
        if (!explicit) {
            .scm_require(!po$receipt_id %in% used_receipts,"ERR_DUPLICATE_RECEIPT")
            used_receipts <- c(used_receipts,po$receipt_id)
        }
        receipt_sum <- function(rows)sums(lapply(rows,function(r).q_nonnegative(r$qty)))
        received <- if(explicit)receipt_sum(rr) else .q_nonnegative(po$received)
        x <- .p2p_match(po,chron(groups[[k]],"posting_day"),rr,explicit,gate,actual,booked,fx,cur,ordered)
        posted[names(x$rows)] <- x$rows;credits[names(x$credits)] <- x$credits
        matched <- x$matched;single <- x$single;total$individual <- .q_plus(total$individual,x$individual)
        for (row in x$rows) {
            if (row$status=="APPROVE") total$approved <- .q_plus(total$approved,.q(row$amount))
            if (row$status=="UNDETERMINED") unknown <- unknown+1L
            if (identical(row$code,"QTY_TOLERANCE_EXCEEDED")) qty_review <- qty_review+1L
        }
        over <- over+as.integer(.q_cmp(single,received)>0)
        report[[k]] <- list(gate=gate,screening_rules=screen$rules,booked_offer=actual$id,qualified_offer=best$id,cheapest_offer=cheap$id,offers=opts,
            ordered_qty=.q_text(ordered),received_qty=.q_text(received),net_matched_qty=.q_text(matched),
            receipt_ids=if(explicit) as.list(.p_sort(vapply(rr,function(r)r$id,""))) else list(po$receipt_id))
    }
    bank <- alloc <- hmap();paid <- .q(0)
    for (r in chron(named(w$payments),"day")) {
        if (!.p2p_visible(r,at,cut)) next
        conf <- r$confirmed;.scm_require(is.null(conf) || .ec_bool(conf))
        .scm_require(identical(r$currency,cur),"ERR_PAYMENT_CURRENCY")
        amt <- .q_nonnegative(r$amount);direction <- .settle_or(r$direction,"outflow")
        .scm_require(direction %in% c("outflow","refund"))
        if (direction=="refund") amt <- .q_mul(amt,.q(-1))
        row <- posted[[r$invoice_id]];status <- if(is.null(conf)) "UNDETERMINED" else "NOT_POSTED"
        if (isTRUE(conf)) {
            paid <- .q_plus(paid,amt)
            if (is.null(row) || row$status!="APPROVE" || row$approval_day>r$day) status <- "REVIEW"
            else {
                id <- .settle_or(row$reference_invoice,r$invoice_id)
                prior <- .settle_or(alloc[[id]],.q(0))
                due <- .q_mul(.q(-1),prior)
                for (i in names(posted)) {
                    part <- posted[[i]]
                    if (part$status=="APPROVE" && part$approval_day<=r$day && identical(.settle_or(part$reference_invoice,i),id))
                        due <- .q_plus(due,.q(part$amount))
                }
                valid_payment <- if(direction=="outflow") .q_cmp(amt,due)<=0 else .q_cmp(amt,due)>=0
                alloc[[id]] <- .q_plus(prior,amt)
                status <- if(valid_payment) "POSTED" else "REVIEW"
            }
        }
        bank[[r$id]] <- list(invoice_id=r$invoice_id,day=r$day,status=status,amount=if(isTRUE(conf)) .q_text(amt))
    }
    rights <- lapply(credits,function(v) .q_text(v$amount))
    for (id in names(rights)) rights[[id]] <- .q_text(.q_plus(credits[[id]]$amount,.settle_or(alloc[[id]],.q(0)),-1))
    list(scenario_id=.settle_or(w$scenario_id,.settle_or(w$world_id,"P2P")),currency=cur,cost_context=w$cost_context,
         receipt_basis=if(explicit)"dated_records" else "snapshot_control",orders=report,documents=posted,payment_records=bank,
         approved_net=.q_text(total$approved),posted_outflow=if("payments"%in%names(w)) .q_text(paid),
         bank_evidence=if("payments"%in%names(w)) "supplied" else "missing",open_by_invoice=if("payments"%in%names(w)) rights,
         quantity_reviews=qty_review,unknown_documents=unknown,baselines=list(
             lowest_quote=list(total=.q_text(total$cheap),unqualified=unqualified,unpriced=missing_cheap),
             lowest_qualified_quote=list(total=.q_text(total$best),unqualified=0L,unpriced=missing_best),
             individual_match=list(approved_net=.q_text(total$individual),above_received=over)))
}
