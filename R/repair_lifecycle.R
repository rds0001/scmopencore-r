# Dated fleet engineering changes and local replenishment, shared by repair policies.
.repair_lifecycle <- function(config, assets, parts, depots, allowed, pool, horizon) {
  .p_check(is.list(config) && all(names(config) %in% c('asset_revisions','withdrawals','stock_targets','economics')))
  e <- new.env(parent = emptyenv())
  e$revision <- lapply(assets, `[[`, 'revision')
  e$mounted <- structure(list(), names = character())
  for (asset in assets) if ('mounted_spare' %in% names(asset)) {
    .p_check(asset$mounted_spare %in% names(parts))
    e$mounted[[asset$id]] <- asset$mounted_spare
  }
  e$withdrawn <- character(); e$changes <- list(); ids <- stamps <- character()
  for (kind in c('asset_revisions','withdrawals')) for (r in config[[kind]]) {
    id <- .p_id(r$id); valid <- .p_day(r$valid_day); known <- .p_day(r$known_day)
    if (kind == 'asset_revisions') {
      subject <- .p_id(r$asset); .p_check(subject %in% names(assets) && r$revision %in% names(allowed))
    } else {subject <- .p_id(r$spare); .p_check(subject %in% names(parts))}
    stamp <- paste(kind, subject, valid, known, sep='\r')
    .p_check(!id %in% ids && !stamp %in% stamps, 'ERR_DUPLICATE_ID')
    ids <- c(ids,id); stamps <- c(stamps,stamp)
    e$changes[[length(e$changes)+1L]] <- list(day=max(valid,known),kind=kind,subject=subject,valid=valid,known=known,row=r)
  }
  if (length(e$changes)) {
    ix <- order(vapply(e$changes, `[[`, '', 'kind'), vapply(e$changes, `[[`, '', 'subject'),
                vapply(e$changes, `[[`, 0L, 'valid'), vapply(e$changes, `[[`, 0L, 'known'),method='radix')
    e$changes <- split(e$changes[ix], vapply(e$changes[ix], `[[`, 0L,'day'))
  }
  e$latest <- list(); e$targets <- list(); pools <- integer()
  for (r in config$stock_targets) {
    key <- pool(r$depot,r$spare); .p_check(!key %in% pools); pools <- c(pools,key)
    row <- list(key=key,depot=r$depot,spare=r$spare,target=.p_day(r$target),lead=.p_day(r$lead_days),interval=.p_day(r$review_interval),
      lot=.p_day(.repair_default(r$lot_multiple,1L)),minimum=.p_day(.repair_default(r$minimum_order,1L)),
      unit=.p_dec(.repair_default(r$unit_cost_eur,0)),fixed=.p_dec(.repair_default(r$order_cost_eur,0)))
    .p_check(min(row$lead,row$interval,row$lot)>0L)
    e$targets[[length(e$targets)+1L]] <- row
  }
  if (length(e$targets)) e$targets <- e$targets[order(vapply(e$targets,`[[`,'','depot'),vapply(e$targets,`[[`,'','spare'),method='radix')]
  e$orders <- e$receipts <- e$movements <- list()
  review_count <- sum(vapply(e$targets,function(r) 1+floor((horizon-1)/r$interval),numeric(1L)))
  e$reviews <- vector('list',review_count)
  e$review_index <- 0L
  e$calendar <- vector('list',horizon);e$on_order <- e$repairing <- numeric(length(parts)*length(depots));e$received <- e$cost <- 0
  .p_check(all(names(config$economics) %in% c('holding_eur_per_unit_day','missed_due_eur_per_job')))
  e$holding_cost <- e$missed_cost <- 0
  e$holding_rate <- .p_dec(.repair_default(config$economics$holding_eur_per_unit_day,0)); e$missed_rate <- .p_dec(.repair_default(config$economics$missed_due_eur_per_job,0))
  e$depots <- sort(names(depots),method='radix'); e
}

.repair_start_day <- function(life,t,good,held,pool) {
  for (change in life$changes[[as.character(t)]]) {
    who <- change$subject
    if (change$kind=='asset_revisions') {
      prior <- life$latest[[who]]
      if (!is.null(prior) && (prior[1L]>change$valid || (prior[1L]==change$valid && prior[2L]>=change$known))) next
      life$latest[[who]] <- c(change$valid,change$known); life$revision[[who]] <- change$row$revision
    } else {
      life$withdrawn <- union(life$withdrawn,who)
      for (depot in life$depots) {
        k <- pool(depot,who); q <- good[k]
        if (q>0) {
          good[k] <- 0;held[k] <- held[k]+q
          life$movements[[length(life$movements)+1L]] <- list(day=t,depot=depot,spare=who,quantity=q,kind='WITHDRAWN',event_id=change$row$id)
        }
      }
    }
  }
  for (o in life$calendar[[t+1L]]) {
    k <- pool(o$depot,o$spare);q <- o$quantity;life$on_order[k] <- life$on_order[k]-q;life$received <- life$received+q
    blocked <- o$spare %in% life$withdrawn
    if (blocked) held[k] <- held[k]+q else good[k] <- good[k]+q
    life$receipts[[length(life$receipts)+1L]] <- list(day=t,order_id=o$id,depot=o$depot,spare=o$spare,quantity=q,disposition=if(blocked) 'HELD' else 'SERVICEABLE')
  }
  list(good=good,held=held)
}

.repair_review <- function(life,t,good,backlog,horizon,missed) {
  life$holding_cost <- .p_limit(life$holding_cost+sum(good)*life$holding_rate)
  life$missed_cost <- .p_limit(life$missed_cost+missed*life$missed_rate)
  for (r in life$targets) {
    if (t %% r$interval != 0) next
    k <- r$key;free <- good[k]; ordered <- life$on_order[k];repair <- life$repairing[k]; waiting <- backlog[k]
    position <- free+ordered+repair-waiting; short <- r$target-position; blocked <- r$spare %in% life$withdrawn
    q <- if (short>0 && !blocked) ceiling(max(short,r$minimum)/r$lot)*r$lot else 0
    life$review_index <- life$review_index+1L
    life$reviews[[life$review_index]] <- list(day=t,depot=r$depot,spare=r$spare,target=r$target,serviceable=free,on_order=ordered,in_repair=repair,backlog=waiting,position=position,ordered=q,withdrawn=blocked)
    if (q>0) {
      cost <- .p_limit(r$fixed+r$unit*q)
      order <- list(id=sprintf('PO-%06d',length(life$orders)+1L),day=t,due_day=t+r$lead,depot=r$depot,spare=r$spare,quantity=q,cost_eur=.p_txt(cost))
      life$orders[[length(life$orders)+1L]] <- order
      if (order$due_day<horizon) life$calendar[[order$due_day+1L]] <- c(life$calendar[[order$due_day+1L]],list(order))
      life$on_order[k] <- life$on_order[k]+q;life$cost <- .p_limit(life$cost+cost)
    }
  }
}
