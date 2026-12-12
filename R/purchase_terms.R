# Dated contract components and documented purchase authority.
.pc_failure <- function(result) {
    out <- result$value
    out$status <- result$status
    out
}
.pc_at <- function(rows,on,cutoff) {
    history <- .p_named(rows)
    chosen <- data_asof(rows,on,cutoff)
    if(chosen$status=="OK") return(c(chosen$value,list(source=history[[chosen$value$record_id]]$source)))
    code <- chosen$value$code
    list(status=if(code %in% c("ERR_NO_VERSION","ERR_AMBIGUOUS_VERSION")) "UNDETERMINED" else "ERROR",code=code)
}
.pc_fx <- function(term,src,dst) {
    .p_id(src);.p_id(dst);.scm_day(term$as_of);.scm_day(term$known_at)
    if(identical(src,dst)) {
        .scm_require(is.null(term$fx),"ERR_FX_PAIR")
        return(list(rate="1",record_id=NULL))
    }
    fx <- term$fx
    if(is.null(fx)||!identical(fx$from_currency,src)||!identical(fx$to_currency,dst)) return(list(status="UNDETERMINED",code="ERR_FX_PAIR"))
    value <- .pc_at(fx$records,term$as_of,term$known_at)
    if(!is.null(value$status)) return(value)
    rate <- .q(value$value);.scm_require(rate[1]>0)
    list(rate=.q_text(rate),record_id=value$record_id,source=value$source)
}
.pc_round <- function(value,digits) {
    scale <- .q(10^digits)
    ticks <- .q_mul(value,scale)
    whole <- ticks[1] %/% ticks[2]; rem <- ticks[1] %% ticks[2]
    .q_div(.q(whole+as.integer(rem>=ticks[2]-rem)),scale)
}
.pc_price <- function(base_price,fixed_weight,indices,freight,duty,contract) {
    fx <- .pc_fx(contract,contract$base_currency,contract$currency)
    if(!is.null(fx$status)) return(fx)
    p <- .q_nonnegative(base_price); weight <- .q_nonnegative(fixed_weight)
    total <- fixed <- .q_mul(p,weight); trace <- .mb_empty()
    for(row in .p_named(indices)) {
        k <- row$id
        lag <- .p_day(.mb_value(row$lag_days,.mb_value(contract$lag_days,0)))
        fixing <- format(.scm_day(contract$as_of)-lag,"%Y-%m-%d")
        cur <- .pc_at(row$records,fixing,contract$known_at)
        if(!is.null(cur$status)) return(c(cur,list(series=k,fixing_date=fixing)))
        old_id <- NULL
        if(!is.null(row[["base"]])) {
            .scm_require(is.null(row$base_date),"ERR_INDEX_BASE")
            old <- .q(row[["base"]])
        } else {
            dt <- .mb_value(row$base_date,contract$base_date)
            sel <- .pc_at(row$records,dt,contract$known_at)
            if(!is.null(sel$status)) return(c(sel,list(series=k,fixing_date=dt)))
            old_id <- sel$record_id;old <- .q(sel$value)
        }
        current <- .q_nonnegative(cur$value);w <- .q_nonnegative(row$weight);.scm_require(old[1]>0)
        value <- .q_mul(.q_mul(p,w),.q_div(current,old));weight <- .q_plus(weight,w);total <- .q_plus(total,value)
        trace[[k]] <- list(fixing_date=fixing,base_record_id=old_id,current_record_id=cur$record_id,current_source=cur$source,base=.q_text(old),current=.q_text(current),contribution=.q_text(value))
    }
    .scm_require(.q_cmp(weight,.q(1))==0,"ERR_INDEX_WEIGHTS")
    lower <- .q_nonnegative(.mb_value(contract$floor,0));capped <- if(.q_cmp(total,lower)<0) lower else total
    if(!is.null(contract$cap)) {
        upper <- .q_nonnegative(contract$cap);.scm_require(.q_cmp(upper,lower)>=0,"ERR_PRICE_BOUNDS")
        if(.q_cmp(capped,upper)>0) capped <- upper
    }
    payable <- .q_mul(capped,.q(fx$rate));digit <- contract$decimal_places;stage <- .mb_value(contract$round_at,"total")
    .scm_require(stage %in% c("indexed","total")&&(!is.null(digit)||is.null(contract$round_at)),"ERR_ROUNDING")
    if(!is.null(digit)) {
        digit <- .p_day(digit);.scm_require(digit<=12L,"ERR_PRECISION")
        if(stage=="indexed") payable <- .pc_round(payable,digit)
    }
    charges <- list(freight=freight,duty=duty);unresolved <- character()
    for(k in names(charges)) {
        term <- charges[[k]]
        if(is.list(term)) {
            amount <- .q_nonnegative(term$amount);flag <- term$included_in_base
            .scm_require(is.null(flag)||.ec_bool(flag))
            if(is.null(flag)&&amount[1]>0) unresolved <- c(unresolved,k)
            charges[[k]] <- if(isTRUE(flag)) .q(0) else amount
        } else charges[[k]] <- .q_nonnegative(term)
    }
    if(length(unresolved)) return(list(status="UNDETERMINED",code="ERR_PRICE_INCLUSION",unresolved=as.list(unresolved)))
    gross <- Reduce(.q_plus,charges,init=payable)
    if(!is.null(digit)&&stage=="total") gross <- .pc_round(gross,digit)
    list(currency=contract$currency,base_currency=contract$base_currency,known_at=contract$known_at,fixed_contribution=.q_text(fixed),indices=trace,unbounded_base=.q_text(total),bounded_base=.q_text(capped),fx=fx,indexed_base=.q_text(payable),additional_charges=lapply(charges,.q_text),landed_price=.q_text(gross))
}
.pc_match <- function(args,basis) {
    ct <- basis[["contract"]];inv <- basis$invoice;policy <- .mb_value(basis$contract_required,TRUE)
    .scm_require(.ec_bool(policy))
    if(is.null(ct)) {
        if(policy) return(list(status="REVIEW",code="CONTRACT_REQUIRED"))
        ct <- basis$purchase_order
        if(is.null(ct)) return(list(status="REVIEW",code="PURCHASE_ORDER_REQUIRED"))
    }
    for(k in c("line_id","supplier","incoterm","named_place","service","uom")) if(k %in% union(names(ct),names(inv))) {
        if(is.null(ct[[k]])||!identical(ct[[k]],inv[[k]])) return(list(status="REVIEW",code="DOCUMENT_BASIS_MISMATCH",field=k))
    }
    on <- .scm_day(basis$as_of);cutoff <- .scm_day(basis$known_at)
    if((!is.null(ct$valid_from)&&on<.scm_day(ct$valid_from))||(!is.null(ct$valid_to)&&on>=.scm_day(ct$valid_to))) return(list(status="REVIEW",code="CONTRACT_OUT_OF_PERIOD"))
    fx <- .pc_fx(basis,inv$currency,ct$currency)
    if(!is.null(fx$status)) return(fx)
    received <- .q_nonnegative(args$received_qty);previous <- .q_nonnegative(args$previously_invoiced_qty)
    visible <- Filter(function(r) .scm_day(r$known_at)<=cutoff && .scm_day(r$date)<=on, .mb_value(basis$events,list()))
    event_ids <- character()
    selected <- Filter(function(r) identical(r$line_id,.p_id(ct$line_id)),.p_named(visible))
    dates <- vapply(selected,function(r) r$date,"")
    for(dt in sort(unique(dates))) {
        rows <- selected[dates==dt];has_sequence <- vapply(rows,function(r) "sequence" %in% names(r),FALSE)
        .scm_require(all(has_sequence)||!any(has_sequence),"ERR_DOCUMENT_SEQUENCE")
        seqs <- vapply(rows,function(r) .p_day(.mb_value(r$sequence,0)),0L)
        for(s in sort(unique(seqs))) {
            for(r in rows[seqs==s]) {
                qty <- .q_nonnegative(r$qty);kind <- r$kind;.scm_require(kind %in% c("receipt","return","invoice","quantity_credit","price_credit"),"ERR_DOCUMENT_KIND")
                if(kind %in% c("receipt","return")) received <- .q_plus(received,qty,if(kind=="receipt") 1 else -1)
                if(kind %in% c("invoice","quantity_credit")) previous <- .q_plus(previous,qty,if(kind=="invoice") 1 else -1)
                event_ids <- c(event_ids,r$id)
            }
            .scm_require(received[1]>=0 && previous[1]>=0,"ERR_DOCUMENT_BALANCE")
        }
    }
    caps <- Filter(Negate(is.null),list(args$ordered_qty,ct$ordered_qty))
    po <- basis$purchase_order
    if(!is.null(basis[["contract"]])&&!is.null(po$ordered_qty)) {
        .scm_require(!is.null(ct$line_id)&&identical(po$line_id,ct$line_id),"ERR_ORDER_LINE")
        caps <- c(caps,list(po$ordered_qty))
    }
    if(length(caps)) {
        cap <- Reduce(function(a,b) if(.q_cmp(a,b)<0) a else b,lapply(caps,.q_nonnegative))
        args$ordered_qty <- .q_text(cap)
    }
    args$received_qty <- .q_text(received);args$previously_invoiced_qty <- .q_text(previous)
    args$invoice_unit_price <- .q_text(.q_mul(.q_nonnegative(args$invoice_unit_price),.q(fx$rate)))
    out <- .pc_failure(do.call(procurement_match_documents,args))
    if(length(caps)) out$ordered_qty <- args$ordered_qty
    if(out$status=="REVIEW" && out$code %in% c("QTY_TOLERANCE_EXCEEDED","ORDER_QTY_EXCEEDED","PRICE_TOLERANCE_EXCEEDED")) {
        action <- .mb_value(basis$variance_action,"REVIEW");.scm_require(action %in% c("REVIEW","ADJUST","REJECT"),"ERR_VARIANCE_ACTION")
        out$status <- action
    }
    c(out,list(currency=ct$currency,fx=fx,event_ids=as.list(sort(event_ids)),net_received_qty=args$received_qty,prior_invoiced_qty=args$previously_invoiced_qty,matched_unit_price=args$invoice_unit_price))
}
.pc_corridor <- function(args,scenarios) {
    base <- do.call(.pc_point,c(args,list(exact=TRUE)))
    if(!is.null(base$status)) return(base)
    nominal <- base$.exact_price;base$.exact_price <- NULL
    report <- .mb_empty();low <- high <- nominal;unknown <- character()
    for(row in .p_named(scenarios)) {
        .scm_require(all(names(row) %in% c(names(args),"id","process_time_factors")),"ERR_SCENARIO_FIELD")
        inp <- args;for(k in intersect(names(args),names(row))) inp[k] <- row[k]
        factors <- row$process_time_factors
        procs <- .p_named(inp$processes)
        .scm_require(is.null(factors)||(!is.null(names(factors))||!length(factors))&&all(names(factors) %in% names(procs)),"ERR_SCENARIO_PROCESS")
        for(k in names(factors)) {
            fac <- .q_nonnegative(factors[[k]]);.scm_require(fac[1]>0)
            procs[[k]]$time <- .m_text(.m_mul(.q_nonnegative(procs[[k]]$time),fac))
        }
        inp$processes <- unname(procs);out <- do.call(.pc_point,c(inp,list(exact=TRUE)));value <- out$.exact_price;out$.exact_price <- NULL;out$status <- .mb_value(out$status,"OK")
        
        if(out$status!="OK") unknown <- c(unknown,row$id) else {
            val <- value;if(.m_cmp(val,low)<0) low <- val
            if(.m_cmp(val,high)>0) high <- val
            out$delta_from_base <- .m_text(.m_plus(val,nominal,-1))
        }
        report[[row$id]] <- out
    }
    c(base,list(scenarios=report,corridor=if(!length(unknown)) list(low=.m_text(low),high=.m_text(high))),if(length(unknown)) list(status="UNDETERMINED",unresolved=as.list(sort(unknown))))
}
.pc_authority <- function(action,a) {
    q <- .q_nonnegative(a$quantity);.scm_require(q[1]>0);limit <- .q_nonnegative(a$aggregate_limit)
    extras <- .q_plus(.q_nonnegative(.mb_value(a$committed_amount,0)),.q_nonnegative(.mb_value(a$other_charges,0)))
    flags <- .mb_value(a$terms,list());.scm_require(is.list(flags) && (!length(flags)||!is.null(names(flags))) && all(vapply(flags,function(x) is.null(x)||.ec_bool(x),FALSE)))
    if(!is.null(action$proposal) && action$action %in% c("ACCEPT","COUNTER","ESCALATE")) {
        amount <- .q_plus(.q_mul(q,.q_nonnegative(action$proposal)),extras);action$aggregate_exposure <- .q_text(amount)
        blocked <- any(!vapply(flags,isTRUE,FALSE));over <- .q_cmp(amount,limit)>0 && action$action!="ESCALATE"
        if(blocked || over) {
            counter <- action$action=="COUNTER"
            if(counter) action$next_round <- action$next_round-1L
            if(blocked || counter) action["proposal"] <- list(NULL)
            action$reason <- if(blocked) "terms_require_review" else "aggregate_approval_limit";action$action <- "ESCALATE"
        }
    }
    action
}
