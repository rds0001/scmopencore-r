# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.dr_cents <- function(x) {
  n <- .p_dec(x)
  .p_check(n %% 10000 == 0, "ERR_CENT_GRID")
  n / 10000
}

.dr_money <- function(x) {
  .p_limit(x)
  whole <- format(floor(x/100), scientific=FALSE, trim=TRUE)
  tail <- sub("0+$", "", sprintf("%02d",as.integer(x %% 100)))
  paste0(whole,if(nzchar(tail)) paste0(".",tail) else "")
}

.dr_compare <- function(x) {
  w <- x$world
  h <- .p_day(w$horizon)
  .p_check(h>0 && (is.null(w$known_at) || w$known_at==0) &&
             (is.null(w$currency) || identical(w$currency,"EUR")) &&
             (is.null(w$time_unit) || identical(w$time_unit,"day")) &&
             (is.null(w$quantity_unit) || identical(w$quantity_unit,"PCS")))
  mats <- .p_named(w$materials); sites <- .p_named(w$sites)
  ms <- .p_sort(names(mats));ss <- .p_sort(names(sites))
  .p_check(length(ms)>0 && length(ss)>0)
  m <- rep(ms,each=length(ss));s <- rep(ss,length(ms));n <- length(m)
  pair <- function(material,site) {
    a <- match(.p_id(material),ms);b <- match(.p_id(site),ss)
    .p_check(!is.na(a) && !is.na(b))
    (as.double(a)-1)*length(ss)+b
  }
  pool <- function(row) pair(row$material,row$site)
  .p_check(all(vapply(mats,function(v) is.null(v$uom) || identical(v$uom,"PCS"),TRUE)))
  prices <- vapply(mats[ms],function(v) .dr_cents(v$unit_cost_eur),0)
  price <- unname(prices[m])
  stockkeys <- vapply(w$stock,pool,0)
  .p_check(length(stockkeys)==n && !anyDuplicated(stockkeys))
  opening <- numeric(n);rights <- logical(n);excluded <- 0
  for(i in seq_along(w$stock)) {
    r <- w$stock[[i]];k <- stockkeys[i]
    .p_check(is.logical(r$disposition) && length(r$disposition)==1 && !is.na(r$disposition))
    q <- as.double(.p_day(r$physical));rights[k] <- r$disposition
    if(rights[k]) opening[k] <- q else excluded <- excluded+q
  }
  terms <- w$replenishment
  names(terms) <- vapply(terms,function(r) .p_id(r$material),"")
  .p_check(!anyDuplicated(names(terms)) && setequal(names(terms),ms))
  rule <- function(f) unname(vapply(terms,function(r) as.double(.p_day(r[[f]])),0)[m])
  moq <- rule("moq");grid <- rule("multiple");lag <- rule("lead_days")
  .p_check(all(moq>0 & grid>0 & lag>0))
  book <- .p_named(w$orders)
  ids <- .p_sort(names(book));book <- book[ids]
  key <- vapply(book,pool,0); qty <- vapply(book,function(r) as.double(.p_day(r$qty)),0)
  due0 <- vapply(book,function(r) as.double(.p_day(r$due)),0)
  known <- vapply(book,function(r) if(is.null(r$known_day)) 0 else as.double(.p_day(r$known_day)),0)
  .p_check(all(qty>0 & due0<h & known<h))
  revs <- if(is.null(x$event_history)) list() else .p_named(x$event_history)
  ed <- function(name) vapply(revs,function(r) as.double(.p_day(r[[name]])),0)
  valid <- ed("valid_from");stamps <- ed("known_from");newdue <- ed("value")
  ids_rev <- vapply(revs,function(r) {
    i <- match(.p_id(r$entity),ids)
    .p_check(!is.na(i) && identical(r$field,"due"));i
  },0L)
  .p_check(all(newdue<h) && !anyDuplicated(data.frame(i=ids_rev,v=valid,t=stamps)))
  rev_order <- order(valid,stamps,ids_rev,method="radix")
  realised <- x$realized_periods
  days <- vapply(realised,function(r) as.double(.p_day(r$period)),0)
  .p_check(length(days)==h && setequal(days,seq_len(h)-1L))
  realised <- realised[order(days)]
  events <- function(f) vapply(realised,function(r) as.double(.p_day(r[[f]])),0)
  published <- events("known_from");spotqty <- events("customer_spot_pcs");duration <- events("receipt_transit_days")
  .p_check(all(published>seq_len(h)-1L) && all(duration>0))
  cycle <- vapply(x$spot_cycle,pool,0)
  .p_check(length(cycle)>0)
  loc <- rep(cycle,length.out=h)
  fc <- x$forecast
  fk <- vapply(fc,pool,0)
  field <- function(f) vapply(fc,function(r) as.double(.p_day(r[[f]])),0)
  fd <- field("day");ft <- field("known_day");fq <- field("qty")
  .p_check(all(fd<h) && !anyDuplicated(data.frame(k=fk,d=fd,t=ft)))
  fkey <- (fk-1)*h+fd;fo <- order(ft,method="radix")
  donors <- vector("list",n)
  lane_keys <- list()
  for(r in x$transfer_lanes) {
    a <- .p_id(r$from);b <- .p_id(r$to);ld <- as.double(.p_day(r$lead_days))
    .p_check(a %in% ss && b %in% ss && a!=b && ld>0)
    id <- as.character((match(a,ss)-1)*length(ss)+match(b,ss))
    .p_check(is.null(lane_keys[[id]]));lane_keys[[id]] <- TRUE
    for(mat in ms) {
      src <- pair(mat,a);dest <- pair(mat,b)
      if(rights[src]) donors[[dest]] <- rbind(donors[[dest]],c(ld,src))
    }
  }
  donors <- lapply(donors,function(d) if(is.null(d)) matrix(0,0,2) else d[order(d[,1],d[,2]),,drop=FALSE])
  inbound <- matrix(0,0,5)
  for(r in if(is.null(x$open_receipts)) list() else .p_named(x$open_receipts)) {
    k <- pool(r)
    vals <- vapply(c("qty","expected_day","arrival_day","known_day"),function(f) as.double(.p_day(r[[f]])),0)
    .p_check(rights[k] && vals[1]>0)
    inbound <- rbind(inbound,unname(c(k,vals)))
  }
  terms <- x$terms
  fee <- function(k) .dr_cents(terms[[k]])
  order_fee <- fee("purchase_order_eur");hold <- fee("annual_holding_eur_per_unit")
  move <- fee("transfer_eur_per_unit");late <- fee("late_firm_eur_per_unit_day");lost <- fee("unserved_spot_eur_per_unit")
  bps <- as.double(.p_day(terms$annual_capital_bps));base <- as.double(.p_day(terms$reference_transit_days))
  review <- as.double(.p_day(terms$review_days))
  .p_check(base>0 && review>0 && all(hold*10000+price*bps>0))
  detail <- if(is.null(x$include_events)) FALSE else x$include_events
  .p_check(is.logical(detail) && length(detail)==1 && !is.na(detail))
  group <- function(k,v) {
    out <- numeric(n)
    if(length(k)) {
      sums <- rowsum(v,k,reorder=FALSE)
      out[as.integer(rownames(sums))] <- sums[,1]
    }
    out
  }
  replay <- function(policy) {
    stock <- opening;pending <- inbound;done <- rep(FALSE,length(ids))
    reported <- numeric(n);daily <- vector("list",h);dispatches <- fills <- list()
    total_names <- c("completed_orders","on_time_orders","firm_units","spot_units","spot_lost","purchased_units",
                     "transferred_units","purchase_orders","on_hand_unit_days","transit_unit_days","late_firm_unit_days")
    totals <- stats::setNames(numeric(length(total_names)),total_names)
    capital_days <- peak <- cash <- 0
    for(t in seq_len(h)-1L) {
      observations <- which(published==t)
      reported <- reported+group(loc[observations],spotqty[observations])
      due <- due0
      for(i in rev_order[valid[rev_order]<=t & stamps[rev_order]<=t]) due[ids_rev[i]] <- newdue[i]
      arrived <- which(pending[,4]==t)
      received <- sum(pending[arrived,2]);stock <- stock+group(pending[arrived,1],pending[arrived,2])
      if(length(arrived)) pending <- pending[-arrived,,drop=FALSE]
      seen <- which(known<=t)
      demand <- group(key[seen],qty[seen])
      f <- fo[ft[fo]<=t & fd[fo]>=t]
      f <- f[!duplicated(fkey[f],fromLast=TRUE)]
      gross <- fq[f];residual <- gross
      if(length(f) && length(seen)) {
        matches <- match((key[seen]-1)*h+due[seen],fkey[f])
        used <- which(!is.na(matches))
        if(length(used)) {
          usage <- rowsum(qty[seen[used]],matches[used],reorder=FALSE)
          ix <- as.integer(rownames(usage))
          residual[ix] <- pmax(0,residual[ix]-usage[,1])
        }
      }
      forecast_total <- group(fk[f],residual)
      near <- which(fd[f]<=t+lag[fk[f]]+review-1)
      forecast_window <- group(fk[f[near]],residual[near])
      due_now <- which(!done & known<=t & due<=t)
      due_now <- due_now[order(due[due_now],due_now,method="radix")]
      blocked <- logical(n);issued <- complete <- ontime <- 0
      for(i in due_now) {
        k <- key[i];q <- qty[i]
        if(!blocked[k] && stock[k]>=q) {
          stock[k] <- stock[k]-q;issued <- issued+q;complete <- complete+1;done[i] <- TRUE
          ontime <- ontime+as.numeric(t<=due[i])
          if(detail) fills[[length(fills)+1L]] <- list(order=ids[i],day=t,due=unname(due[i]),qty=unname(q))
        } else blocked[k] <- TRUE
      }
      unpaid <- which(!done & known<=t)
      subset_sum <- function(ix) group(key[ix],qty[ix])
      firm <- subset_sum(unpaid[due[unpaid]<=t])
      fut <- unpaid[due[unpaid]<=t+lag[key[unpaid]]+review-1]
      future <- subset_sum(fut);first <- rep(h,n)
      if(length(fut)) {
        earliest <- tapply(due[fut],key[fut],min);first[as.integer(names(earliest))] <- as.vector(earliest)
      }
      protect <- subset_sum(unpaid[due[unpaid]<=t+lag[key[unpaid]]])
      total_in <- group(pending[,1],pending[,2])
      eta <- ifelse(pending[,5]<=t,pending[,4],pmax(t+1,pending[,3]))
      eligible <- which(eta<=t+lag[pending[,1]]+review-1)
      due_in <- group(pending[eligible,1],pending[eligible,2])
      free <- pmax(0,stock-future)
      buy <- shift <- po <- 0;new <- list()
      elapsed <- max(1,t)
      use_forecast <- forecast_total*elapsed>reported*(h-t)
      spot_num <- ifelse(use_forecast,forecast_total,reported)
      spot_den <- ifelse(use_forecast,h-t,elapsed)
      numerator <- demand*spot_den+spot_num*h
      denom <- h*spot_den
      trigger <- ceiling(numerator*lag/denom)
      if(policy=="coordinated") {
        target <- future+pmax(forecast_window,ceiling(reported*pmin(h-t,lag+review-1)/elapsed))
        free <- pmax(0,stock-target)
        sequence <- which(rights & target>stock+due_in)
        sequence <- sequence[order(first[sequence],sequence,method="radix")]
      } else {
        position <- stock+total_in-firm
        sequence <- if(policy=="fifo") integer() else which(rights & numerator>0 & position<=trigger)
      }
      for(k in sequence) {
        if(policy=="coordinated") {
          amount <- max(0,target[k]-stock[k]-due_in[k])
          ds <- donors[[k]]
          for(j in seq_len(nrow(ds))) {
            ld <- ds[j,1];src <- ds[j,2]
            if(amount==0 || ld>lag[k] || t+ld>=h) next
            q <- min(amount,free[src])
            if(q>0) {
              free[src] <- free[src]-q;stock[src] <- stock[src]-q;amount <- amount-q;shift <- shift+q
              new[[length(new)+1L]] <- c(k,q,t+ld,t+ld,t)
              due_in[k] <- due_in[k]+q;total_in[k] <- total_in[k]+q
              if(detail) dispatches[[length(dispatches)+1L]] <- list(day=t,kind="transfer",material=m[k],site=s[k],source=s[src],qty=q,expected_day=t+ld)
            }
          }
        } else if(policy=="local_eoq") {
          a <- .p_limit(2*numerator[k]*365*order_fee*10000)
          b <- .p_limit(denom[k]*(hold*10000+price[k]*bps))
          amount <- max(1,ceiling(sqrt(ceiling(a/b))))
        } else amount <- max(1,2*trigger[k]-position[k])
        if(amount<=0 || t+lag[k]>=h) next
        q <- ceiling(max(amount,moq[k])/grid[k])*grid[k]
        new[[length(new)+1L]] <- c(k,q,t+lag[k],t+max(1,lag[k]+duration[t+1L]-base),published[t+1L])
        buy <- buy+q;po <- po+1;cash <- cash+price[k]*q
        if(detail) dispatches[[length(dispatches)+1L]] <- list(day=t,kind="purchase",material=m[k],site=s[k],source=NULL,qty=q,expected_day=t+lag[k])
      }
      if(length(new)) pending <- rbind(pending,do.call(rbind,new))
      k <- loc[t+1L];spot <- spotqty[t+1L];served <- min(spot,max(0,stock[k]-protect[k]));stock[k] <- stock[k]-served
      travelling <- sum(pending[,2]);capital <- .p_limit(sum(stock*price)+sum(pending[,2]*price[pending[,1]]))
      capital_days <- .p_limit(capital_days+capital);peak <- max(peak,capital)
      totals <- totals+c(complete,ontime,issued,served,spot-served,buy,shift,po,sum(stock),travelling,sum(firm))
      daily[[t+1L]] <- list(day=t,gross_forecast_remaining=sum(gross),unconsumed_forecast_remaining=sum(residual),received_units=received,firm_units=issued,completed_orders=complete,firm_backlog=sum(firm),
                             spot_units=served,spot_lost=spot-served,purchased_units=buy,transferred_units=shift,on_hand=sum(stock),
                             in_transit=travelling,principal_eur=.dr_money(capital))
    }
    .p_check(sum(opening)+sum(inbound[,2])+totals[["purchased_units"]]==sum(stock)+travelling+totals[["firm_units"]]+totals[["spot_units"]],"ERR_SOLUTION_CHECK")
    annual <- function(num,den) floor(.p_limit(2*num+den)/(2*den))
    charges <- c(ordering=order_fee*totals[["purchase_orders"]],transfers=move*totals[["transferred_units"]],
                 holding=annual(hold*totals[["on_hand_unit_days"]],365),finance=annual(capital_days*bps,3650000),
                 firm_delay=late*totals[["late_firm_unit_days"]],unserved_spot=lost*totals[["spot_lost"]])
    ans <- c(as.list(totals),list(open_orders=length(ids)-sum(done),ending_on_hand=sum(stock),ending_transit=travelling,
               capital_eur_days=.dr_money(capital_days),peak_capital_eur=.dr_money(peak),purchase_cash_eur=.dr_money(cash),
               costs_eur=lapply(as.list(charges),.dr_money),operating_cost_eur=.dr_money(sum(charges)),daily=daily))
    if(detail) {ans$dispatches <- dispatches;ans$fulfillments <- fills}
    ans
  }
  policies <- c("fifo","local_eoq","local_reorder_point","coordinated")
  list(periods=h,pool_count=n,firm_orders=length(ids),opening_available=sum(opening),opening_transit=sum(inbound[,2]),
       excluded_stock=excluded,policies=stats::setNames(lapply(policies,replay),policies))
}
