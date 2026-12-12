# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.dm_mrp <- function(demand,scheduled_receipts,initial_stock,lead_time,minimum_lot,lot_multiple,
                    safety_stock,working_days,edges,known_at,firm_orders,freeze_through_day,require_bom_coverage) {
  multi <- !is.null(names(demand))
  items <- if(multi) .p_sort(names(demand)) else "item"
  .p_check(length(items)>0 && !anyDuplicated(items))
  required <- unname(unlist(require_bom_coverage))
  .p_check(all(required %in% items),"ERR_BOM_REFERENCE")
  setting <- function(x,k) if (multi && !is.null(names(x))) x[[k]] else x
  n <- length(setting(demand,items[1L]))
  days <- if(is.null(working_days)) seq_len(n)-1L else vapply(working_days,.p_day,integer(1),USE.NAMES=FALSE)
  .p_check(n>0 && length(days)==n && !is.unsorted(days,strictly=TRUE))
  cut <- if(is.null(known_at)) days[1L] else .p_day(known_at)
  freeze <- if(is.null(freeze_through_day)) NULL else .p_day(freeze_through_day)
  if (multi) .p_check(all(vapply(list(scheduled_receipts,initial_stock,lead_time),function(x) setequal(names(x),items),TRUE)))
  by_item <- function(x,f) stats::setNames(lapply(items,function(k) f(setting(x,k))),items)
  vector_qty <- function(v) {.p_check(length(v)==n); lapply(v,.q_nonnegative)}
  gross <- by_item(demand,vector_qty)
  arrivals <- by_item(scheduled_receipts,vector_qty)
  projected <- by_item(initial_stock,.q_nonnegative)
  lead <- by_item(lead_time,.p_day)
  grid <- by_item(lot_multiple,.q_nonnegative)
  moq <- by_item(minimum_lot,.q_nonnegative)
  protected <- by_item(safety_stock,.q_nonnegative)
  .p_check(all(vapply(grid,function(q) q[1L]>0,TRUE)) && (multi || !length(edges)))
  records <- list()
  for (r in edges) {
    p <- .p_id(r$parent)
    ch <- .p_id(r$child)
    .p_check(p %in% items && ch %in% items,"ERR_BOM_REFERENCE")
    c <- .q_nonnegative(r$coefficient)
    scrap <- .q_nonnegative(r$scrap)
    .p_check(c[1]>0 && r$scrap_mode %in% c("loss","additive") && (r$scrap_mode!="loss" || scrap[1]<scrap[2]))
    r$factor <- if(r$scrap_mode=="loss") .q_div(c,.q_plus(.q(1),scrap,-1)) else .q_mul(c,.q_plus(.q(1),scrap))
    records[[p]] <- c(records[[p]],list(r))
  }
  bill <- function(k,t,rev=NULL) {
    regs <- records[[k]]
    if (is.null(rev)) active <- .p_effective(regs,days[t],cut) else {
      .p_id(rev)
      active <- Filter(function(e) {
        if(!identical(e$revision,rev)) return(FALSE)
        knowledge <- e[intersect(names(e),c("known_from","known_to"))]
        length(.p_effective(list(knowledge),days[t],cut))>0L
      },regs)
      .p_check(length(active)>0,"ERR_FIRM_REVISION")
    }
    .p_check(!anyDuplicated(vapply(active,"[[","","child")),"ERR_BOM_REVISION_OVERLAP")
    active
  }
  bills <- lapply(stats::setNames(items,items),function(k) lapply(seq_len(n),function(t) bill(k,t)))
  zero <- .q(0)
  quantities <- function() rep(list(zero),n)
  fields <- c("gross_requirements","net_requirements","planned_receipts","ending_inventory","planned_releases",
              "firm_receipts","firm_releases","backlog")
  state <- lapply(stats::setNames(items,items),function(k) stats::setNames(lapply(fields,function(f) quantities()),fields))
  frozen <- exceptions <- stats::setNames(lapply(items,function(k) list()),items)
  issues <- overdue <- list()
  issue <- function(k,t,qty,rows,source,order=NULL,past=NULL) {
    for (r in rows) {
      amount <- .q_mul(qty,r$factor)
      ch <- r$child
      gross[[ch]][[t]] <<- .q_plus(gross[[ch]][[t]],amount)
      line <- list(parent=k,component=ch,day=days[t],qty=.q_text(amount),revision=r$revision,source=source)
      if(!is.null(order)) line$order_id <- order
      issues[[length(issues)+1L]] <<- line
      if(!is.null(past)) overdue[[length(overdue)+1L]] <<- list(parent=k,material=ch,qty=.q_text(amount),parent_receipt_day=past)
    }
  }
  firm <- if(is.null(firm_orders)) list() else .p_named(firm_orders)
  trace <- list()
  gap <- function(k,t) list(status="UNDETERMINED",code="ERR_BOM_REVISION_GAP",material=k,release_day=days[t])
  for (id in .p_sort(names(firm))) {
    r <- firm[[id]]
    k <- if(multi) .p_id(r$material) else items[1L]
    .p_check(k %in% items,"ERR_FIRM_ORDER")
    release <- .p_day(r$release_day)
    receipt <- .p_day(r$receipt_day)
    qty <- .q_nonnegative(r$qty)
    issued <- if("components_issued" %in% names(r)) r$components_issued else FALSE
    .p_check((identical(issued,TRUE)||identical(issued,FALSE)) && release<=receipt && receipt>=days[1L] && qty[1]>0,"ERR_FIRM_ORDER")
    .p_check(all(vapply(c(release,receipt),function(d) d %in% days || d<days[1L] || d>days[n],TRUE)),"ERR_FIRM_CALENDAR")
    .p_check(release>=days[1L] || issued,"ERR_FIRM_ISSUE_HISTORY")
    trace[[length(trace)+1L]] <- list(id=id,material=k,release_day=release,receipt_day=receipt,qty=.q_text(qty),components_issued=issued,bom_revision=r$bom_revision)
    i <- match(receipt,days)
    if(!is.na(i)) state[[k]]$firm_receipts[[i]] <- .q_plus(state[[k]]$firm_receipts[[i]],qty)
    t <- match(release,days)
    if(!is.na(t)) {
      state[[k]]$firm_releases[[t]] <- .q_plus(state[[k]]$firm_releases[[t]],qty)
      if(!issued) {
        rows <- bill(k,t,r$bom_revision)
        if(k %in% required && !length(rows)) return(gap(k,t))
        issue(k,t,qty,rows,"firm",id)
      }
    }
  }
  positions <- stats::setNames(seq_along(items)-1L,items)
  ix <- function(k,t) positions[[k]]*n+t
  size <- length(items)*n
  successors <- vector("list",size)
  degree <- numeric(size)
  arc <- function(src,dst) {
    successors[[src]] <<- c(successors[[src]],dst)
    degree[dst] <<- degree[dst]+1L
  }
  for(k in items) for(i in seq_len(n)) {
    if(i>1L) arc(ix(k,i-1L),ix(k,i))
    t <- max(1L,i-lead[[k]])
    if(is.null(freeze) || (i>lead[[k]] && days[t]>freeze))
      for(r in bills[[k]][[t]]) arc(ix(k,i),ix(r$child,t))
  }
  ready <- integer(size)
  roots <- which(degree==0)
  tail <- length(roots)
  ready[seq_along(roots)] <- roots
  head <- 1L
  while(head<=tail) {
    node <- ready[head]
    head <- head+1L
    for (next_node in successors[[node]]) {
      degree[next_node] <- degree[next_node]-1L
      if(degree[next_node]==0L) {tail <- tail+1L; ready[tail] <- next_node}
    }
  }
  .p_check(tail==size,"ERR_MRP_DEPENDENCY_CYCLE")
  for (node in ready) {
    k <- items[(node-1L)%/%n+1L]
    i <- (node-1L)%%n+1L
    s <- state[[k]]
    balance <- .q_plus(.q_plus(projected[[k]],arrivals[[k]][[i]]),s$firm_receipts[[i]])
    balance <- .q_plus(balance,gross[[k]][[i]],-1)
    deficit <- .q_plus(protected[[k]],balance,-1)
    if(deficit[1]<0) deficit <- zero
    s$gross_requirements[[i]] <- gross[[k]][[i]]
    s$net_requirements[[i]] <- deficit
    t <- max(1L,i-lead[[k]])
    if(deficit[1]>0) {
      if(!is.null(freeze) && (i<=lead[[k]] || days[t]<=freeze)) {
        frozen[[k]][[length(frozen[[k]])+1L]] <- list(receipt_day=days[i],qty=.q_text(deficit))
      } else {
        units <- if(.q_cmp(deficit,moq[[k]])>0) deficit else moq[[k]]
        count <- .q_div(units,grid[[k]])
        rounded <- count[1L]%/%count[2L]+as.numeric(count[1L]%%count[2L]!=0)
        lot <- .q_mul(grid[[k]],.q(rounded))
        s$planned_receipts[[i]] <- lot
        balance <- .q_plus(balance,lot)
        if(i>lead[[k]]) s$planned_releases[[t]] <- .q_plus(s$planned_releases[[t]],lot) else
          exceptions[[k]][[length(exceptions[[k]])+1L]] <- list(receipt_day=days[i],qty=.q_text(lot),lead_time=lead[[k]])
        if(k %in% required && !length(bills[[k]][[t]])) return(gap(k,t))
        issue(k,t,lot,bills[[k]][[t]],"planned",past=if(i<=lead[[k]]) days[i])
      }
    }
    projected[[k]] <- balance
    if(balance[1]>0) s$ending_inventory[[i]] <- balance
    if(balance[1]<0) s$backlog[[i]] <- .q_plus(zero,balance,-1)
    state[[k]] <- s
  }
  plans <- lapply(stats::setNames(items,items),function(k) c(lapply(state[[k]],function(v) lapply(v,.q_text)),
       list(past_due=exceptions[[k]],frozen_shortages=frozen[[k]])))
  if(!multi) return(c(plans[[1L]],list(firm_orders=trace)))
  if(length(issues)) issues <- issues[order(vapply(issues,"[[",0,"day"),vapply(issues,"[[","","parent"),
      vapply(issues,"[[","","component"),vapply(issues,"[[","","source"),
      vapply(issues,function(r) if(is.null(r$order_id)) "" else r$order_id,""),method="radix")]
  if(length(overdue)) overdue <- overdue[order(vapply(overdue,"[[",0,"parent_receipt_day"),vapply(overdue,"[[","","parent"),
      vapply(overdue,"[[","","material"),method="radix")]
  list(items=plans,past_due_component_requirements=overdue,component_issues=issues,firm_orders=trace)
}
