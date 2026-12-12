.custody_replay <- function(opening,events,cutoff,known_at,detail=FALSE) {
    accounts <- balances <- meta <- amounts <- free <- list()
    total <- available <- stats::setNames(lapply(opening,function(x) .q(0)),names(opening))
    for (loc in names(opening)) {
        .p_id(loc)
        record <- opening[[loc]]
        .scm_require(is.list(record) && identical(names(record),"pools") && length(record$pools)>0,
                     "ERR_POOL_SCHEMA")
        for (pool in names(record$pools)) {
            .p_id(pool)
            b <- record$pools[[pool]]
            owner <- .p_id(b$owner)
            usable <- b$withdrawable
            .scm_require(.ec_bool(usable),"ERR_POOL_RIGHT")
            account <- as.character(length(meta)+1L)
            accounts[[loc]][[pool]] <- account
            meta[[account]] <- list(location=loc,pool=pool,owner=owner,withdrawable=usable)
            balances[[account]] <- b
            on <- .q_nonnegative(b$on_hand)
            held <- Reduce(.q_plus,lapply(b$commitments,.q_nonnegative),init=.q(0))
            .scm_require(usable || held[1]==0,"ERR_POOL_RIGHT")
            block <- if (is.null(b$blocked)) .q(0) else .q_nonnegative(b$blocked)
            f <- if(usable) .q_plus(.q_plus(on,held,-1),block,-1) else .q(0)
            amounts[[account]] <- on
            free[[account]] <- f
            total[[loc]] <- .q_plus(total[[loc]],on)
            available[[loc]] <- .q_plus(available[[loc]],f)
        }
    }
    get_account <- function(loc,pool) {
        .scm_require(is.character(loc) && length(loc)==1L && is.character(pool) && length(pool)==1L,
                     "ERR_POOL_REFERENCE")
        a <- accounts[[loc]][[pool]]
        .scm_require(!is.null(a),"ERR_POOL_REFERENCE")
        a
    }
    visible <- .ec_named(Filter(function(r) .ec_day(r$known_day)<=known_at &&
                                             .ec_day(r$day)<=cutoff,events))
    ix <- order(vapply(visible,function(r) .ec_day(r$day),0L),
                vapply(visible,function(r) .ec_day(r$sequence),0L),names(visible),method="radix")
    mapped <- postings <- list()
    for (r in visible[ix]) {
        if (identical(r$kind,"reverse")) {
            .scm_require(!is.null(r$reverses) && r$reverses %in% names(postings),"ERR_REVERSAL_REFERENCE")
            a <- postings[[r$reverses]]
            m <- meta[[a]]
            .scm_require((is.null(r$location) || identical(r$location,m$location)) &&
                         (is.null(r$pool) || identical(r$pool,m$pool)) &&
                         (is.null(r$owner) || identical(r$owner,m$owner)),"ERR_REVERSAL_CONFLICT")
        } else {
            a <- get_account(r$location,r$pool)
            m <- meta[[a]]
            .scm_require(is.null(r$owner)||identical(r$owner,m$owner),"ERR_POOL_OWNER")
            if (r$kind %in% c("reserve","release","issue")) .scm_require(m$withdrawable,"ERR_POOL_RIGHT")
            if (r$kind=="return_to_owner") {
                .scm_require(!m$withdrawable && is.null(r$commitment_id),"ERR_POOL_RIGHT")
                r$kind <- "issue"
            }
            if (r$kind=="dispatch") {
                dest <- get_account(r$destination,if(is.null(r$destination_pool)) r$pool else r$destination_pool)
                .scm_require(r$destination!=r$location,"ERR_POOL_REFERENCE")
                .scm_require(identical(meta[[dest]]$owner,m$owner) &&
                             identical(meta[[dest]]$withdrawable,m$withdrawable),"ERR_POOL_OWNER")
                .scm_require(m$withdrawable || isTRUE(r$custody_transfer_authorized),"ERR_POOL_RIGHT")
                r$destination <- dest
            }
            postings[[r$id]] <- a
        }
        r$location <- a
        mapped[[length(mapped)+1L]] <- r
    }
    result <- data_replay_inventory(balances,mapped,cutoff,known_at,detail=detail)
    if (result$status!="OK") return(list(status=result$status,code=result$value$code))
    trace <- list()
    for (r in result$value$trace) {
        a <- r$location
        m <- meta[[a]]
        loc <- m$location
        on <- .q_nonnegative(r$on_hand)
        f <- if (m$withdrawable) .q_nonnegative(r$free) else .q(0)
        total[[loc]] <- .q_plus(total[[loc]],.q_plus(on,amounts[[a]],-1))
        available[[loc]] <- .q_plus(available[[loc]],.q_plus(f,free[[a]],-1))
        amounts[[a]] <- on
        free[[a]] <- f
        trace[[length(trace)+1L]] <- list(event=r$event,location=loc,pool=m$pool,owner=m$owner,
                                         on_hand=.q_text(total[[loc]]),free=.q_text(available[[loc]]))
        if(detail) trace[[length(trace)]] <- c(trace[[length(trace)]],list(day=r$day,pool_blocked=r$blocked,pool_reserved=r$reserved))
    }
    pools <- list()
    for (a in names(meta)) {
        m <- meta[[a]]
        pools[[m$location]][[m$pool]] <- list(owner=m$owner,withdrawable=m$withdrawable,
                                             on_hand=.q_text(amounts[[a]]),free=.q_text(free[[a]]))
        if(detail) pools[[m$location]][[m$pool]] <- c(pools[[m$location]][[m$pool]],
            list(blocked=result$value$blocked[[a]],reserved=result$value$reserved[[a]]))
    }
    out <- list(on_hand=lapply(total,.q_text),free=lapply(available,.q_text),
         in_transit=result$value$in_transit,pools=pools,trace=trace)
    if(detail) for(k in c("blocked","reserved"))
        out[[k]] <- lapply(pools,function(ps) .q_text(Reduce(.q_plus,lapply(ps,function(p) .q(p[[k]])),init=.q(0))))
    out
}
