# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

service_spares <- function(failures,initial_spares,repair_capacity,repair_days,cycle=NULL,
                           pool_options=NULL,acquisition_cost=NULL,unserved_unit_cost=NULL,target_fill=NULL) {
  inp <- as.list(environment())
  .p_seed("service.spares",inp,function() {
    if (!is.null(pool_options)) {
      sizes <- sort(vapply(pool_options,.p_day,0L))
      .p_check(length(sizes)>0 && !anyDuplicated(sizes))
      price <- .p_dec(acquisition_cost)
      penalty <- .p_dec(unserved_unit_cost)
      target <- if (!is.null(target_fill)) .p_dec(target_fill)
      .p_check(is.null(target) || target<=1e6)
      options <- list()
      best <- NULL
      lowest <- Inf
      for (size in sizes) {
        run <- service_spares(failures,size,repair_capacity,repair_days,cycle)
        if (run$status!="OK") return(c(list(status=run$status),run$value))
        total <- missed <- prior <- 0
        for (row in run$value$trace) {
          total <- total+row$failures
          immediate <- .mb_value(row$immediate,max(0,row$served-prior))
          missed <- missed+row$failures-immediate
          prior <- row$backlog
        }
        cost <- .p_limit(price*size+penalty*missed)
        ok <- is.null(target) || (total>0 && (total-missed)*1e6>=target*total)
        options[[as.character(size)]] <- c(list(cost=.p_txt(cost),missed=missed,eligible=ok),run$value)
        if (ok && cost<lowest) {best <- size; lowest <- cost}
      }
      if (is.null(best)) return(list(status=if (total==0) "UNDETERMINED" else "INFEASIBLE",options=options))
      return(list(best_pool=best,total_cost=.p_txt(lowest),options=options))
    }
    .p_check(is.null(acquisition_cost) && is.null(unserved_unit_cost) && is.null(target_fill))
    if(!is.null(cycle)) return(.service_circulation(failures,initial_spares,repair_capacity,repair_days,cycle))
    counts <- .c_vec(failures,parse=.p_day)
    n <- length(counts)
    cap <- .c_vec(repair_capacity,n,TRUE,.p_day)
    good <- .p_day(initial_spares)
    lead <- .p_day(repair_days)
    .p_check(lead>0L)
    returning <- numeric(n)
    trace <- list()
    backlog <- queue <- wip <- 0
    for (i in seq_len(n)) {
      complete <- returning[i]
      good <- good+complete
      wip <- wip-complete
      backlog <- .p_limit(backlog+counts[i])
      swap <- min(backlog,good)
      good <- good-swap
      backlog <- backlog-swap
      queue <- queue+swap
      launches <- min(queue,cap[i])
      wip <- wip+launches
      queue <- queue-launches
      if (as.double(i)+lead<=n) returning[i+lead] <- launches
      .p_check(good+queue+wip==initial_spares,"ERR_SPARES_BALANCE")
      trace[[i]] <- list(day=i-1L,failures=counts[i],served=swap,backlog=backlog,
                         serviceable=good,awaiting_repair=queue,in_repair=wip,completed=complete,started=launches)
    }
    list(trace=trace,ending_backlog=backlog,ending_serviceable=good)
  })
}

service_dispatch <- function(jobs,teams,travel_time,distance) {
  inp <- as.list(environment())
  .p_seed("service.dispatch",inp,function() {
    tasks <- .p_named(jobs)
    fleet <- .p_named(teams)
    crew_fields <- c("crew_size","roles","fixed_technicians","shutdown","fixed_start")
    if(any(vapply(tasks,function(r) any(crew_fields %in% names(r)),FALSE)))
      return(.crew_dispatch(tasks,fleet,travel_time,distance))
    vehicles <- lapply(fleet,function(r) {
      r$capacity <- r$initial_load <- 0
      r$stores <- r$spares
      r
    })
    stops <- list()
    for (id in names(tasks)) {
      r <- tasks[[id]]
      .p_check(is.null(r$fixed_team) || r$fixed_team %in% names(fleet))
      permitted <- names(Filter(function(team) (is.null(r$fixed_team)||team$id==r$fixed_team) &&
                                        all(unlist(r$skills,use.names=FALSE) %in% unlist(team$skills,use.names=FALSE)), fleet))
      last <- min(.p_day(r$latest),.p_day(r$sla_finish)-.p_day(r$duration))
      if (last<.p_day(r$earliest) || !length(permitted)) return(list(status="INFEASIBLE",code="ERR_NO_SERVICE_ROUTE"))
      r$latest <- last
      r$load_change <- 0
      r$eligible_vehicles <- permitted
      r$consumables <- r$spares_required
      stops[[id]] <- r
    }
    fit <- network_vehicle_routes(unname(stops),unname(vehicles),travel_time,distance)
    if (fit$status!="OK") return(list(status=fit$status,code=fit$value$code))
    finish <- stats::setNames(list(),character())
    for (k in names(fit$value$routes)) {
      at <- fleet[[k]]$shift_start
      loc <- fleet[[k]]$depot
      for (id in fit$value$routes[[k]]) {
        j <- tasks[[id]]
        at <- max(at+.p_day(travel_time[[loc]][[j$location]]),j$earliest)+j$duration
        loc <- j$location
        finish[[id]] <- at
      }
    }
    c(fit$value,list(finish_days=finish))
  })
}

service_return_disposition <- function(items,options,as_of=NULL) {
  inp <- as.list(environment())
  .p_seed("service.return_disposition",inp,function() {
    if(!is.null(as_of)) return(.service_assess(items,options,as_of))
    rows <- .p_named(items)
    choices <- .p_named(options)
    opts <- list()
    scores <- list()
    for (k in .p_sort(names(choices))) {
      route <- choices[[k]]
      .p_check(route$item %in% names(rows))
      id <- route$item
      qty <- .p_dec(rows[[id]]$qty)
      y <- .p_dec(route$yield)
      cap <- .p_dec(route$capacity)
      value <- .p_dec(route$unit_value)
      cost <- .p_dec(route$unit_cost)
      .p_check(y<=1e6)
      if (!isTRUE(route$qualified) || qty>cap) next
      produced <- .p_ratio(qty,y,1e6)
      gain <- .p_limit(.p_ratio(produced,value,1e6)-.p_ratio(qty,cost,1e6))
      if (is.null(scores[[id]]) || gain>scores[[id]]) {
        scores[[id]] <- gain
        opts[[id]] <- list(status="OK",option=k,disposition=.p_id(route$disposition),
                            expected_output=.p_txt(produced),net_value=.p_txt(gain))
      }
    }
    decisions <- lapply(rows,function(r) {
      .p_dec(r$qty)
      if (identical(r$owner_ok,FALSE)) list(status="BLOCK",reason="ownership")
      else if (!isTRUE(r$owner_ok) || !isTRUE(r$condition_known)) list(status="REVIEW",reason="missing_evidence")
      else if (is.null(opts[[r$id]])) list(status="INFEASIBLE",reason="no_eligible_route")
      else opts[[r$id]]
    })
    list(items=decisions)
  })
}

service_last_time_buy <- function(scenarios=NULL,opening_stock=NULL,quantities=NULL,
                                  unit_cost=NULL,shortage_cost=NULL,holding_cost=NULL,
                                  salvage_value=NULL,expiry_day=NULL,shelf=NULL,
                                  retrofit=NULL,portfolio=NULL) {
  inp <- as.list(environment())
  .p_seed("service.last_time_buy",inp,function() {
    base <- list(scenarios,opening_stock,quantities,unit_cost,shortage_cost,holding_cost,salvage_value)
    if (!is.null(portfolio)) {
      .p_check(is.list(portfolio) && all(vapply(c(base,list(expiry_day,shelf,retrofit)),
                                              is.null,logical(1))),"ERR_PORTFOLIO_PROFILE")
      return(.obsolescence_portfolio(portfolio))
    }
    .p_check(!any(vapply(base,is.null,logical(1))))
    if(!is.null(retrofit))
      return(.service_retrofit_buy(retrofit,scenarios,.service_last_buy_paths,opening_stock,quantities,unit_cost,
                                   shortage_cost,holding_cost,salvage_value,expiry_day,shelf))
    .service_last_buy_paths(scenarios,opening_stock,quantities,unit_cost,shortage_cost,holding_cost,
                            salvage_value,expiry_day,shelf)
  })
}

.service_last_buy_paths <- function(scenarios,opening_stock,quantities,unit_cost,shortage_cost,
                                    holding_cost,salvage_value,expiry_day,shelf) {
    if(!is.null(shelf)) return(.service_final_buy(scenarios,opening_stock,quantities,unit_cost,shortage_cost,
                                                 holding_cost,salvage_value,expiry_day,shelf))
    stock0 <- .p_day(opening_stock)
    grid <- sort(vapply(quantities,.p_day,0L))
    .p_check(length(grid)>0L && !anyDuplicated(grid))
    unit <- .p_dec(unit_cost)
    loss <- .p_dec(shortage_cost)
    hold <- .p_dec(holding_cost)
    salvage <- .p_dec(salvage_value)
    exp <- if(is.null(expiry_day)) Inf else .p_day(expiry_day)
    paths <- lapply(.p_named(scenarios),function(r) list(p=.p_dec(r$weight),demand=.c_vec(r$demand,parse=.p_day),
                                                          returns=.c_vec(r$returns,length(r$demand),parse=.p_day)))
    n <- unique(vapply(paths,function(r) length(r$demand),0L))
    .p_check(length(n)==1L && n>0 && sum(vapply(paths,"[[",0,"p"))==1e6)
    best <- Inf
    trials <- list()
    for (q in grid) {
      expected <- 0
      outcomes <- lapply(paths,function(p) {
        bought <- q
        stock <- stock0
        missed <- discarded <- 0
        cost <- .p_limit(q*unit)
        for (i in seq_len(n)) {
          if (i-1L>=exp) {
            discarded <- discarded+bought
            bought <- 0
          }
          stock <- .p_limit(stock+p$returns[i])
          served <- min(bought,p$demand[i])
          bought <- bought-served
          take <- min(stock,p$demand[i]-served)
          stock <- stock-take
          unmet <- p$demand[i]-served-take
          missed <- .p_limit(missed+unmet)
          cost <- .p_limit(cost+unmet*loss+(stock+bought)*hold)
        }
        cost <- .p_limit(cost-salvage*bought)
        expected <<- .p_limit(expected+.p_ratio(cost,p$p,1e6))
        list(unmet=missed,ending_stock=stock+bought,expired=discarded,cost=.p_txt(cost))
      })
      trials[[length(trials)+1L]] <- list(qty=q,expected_cost=.p_txt(expected))
      if (expected<best) {
        best <- expected
        answer <- list(qty=q,expected_cost=.p_txt(expected),scenarios=outcomes)
      }
    }
    c(answer,list(alternatives=trials))
}

service_trace_recall <- function(events,affected,as_of,known_at,detail=FALSE) {
  inp <- as.list(environment())
  .p_seed("service.trace_recall",inp,function() {
    .p_check(is.logical(detail) && length(detail)==1L && !is.na(detail))
    report_paths <- detail
    at <- .p_day(as_of)
    known <- .p_day(known_at)
    registry <- new.env(parent=emptyenv())
    identity <- function(x) {
      if (is.character(x)) {
        id <- .p_id(x)
        generation <- ""
      } else {
        .p_check(is.list(x) && identical(sort(names(x)),c("generation","id")))
        id <- .p_id(x$id)
        generation <- .p_id(x$generation)
      }
      key <- paste0(nchar(id,type="bytes"),":",id,generation)
      registry[[key]] <- list(id=id,generation=generation)
      key
    }
    render <- function(keys) {
      records <- lapply(keys,function(k) registry[[k]])
      perm <- order(vapply(records,"[[","","id"),vapply(records,"[[","","generation"),method="radix")
      unname(lapply(records[perm],function(r) if(nzchar(r$generation)) r else r$id))
    }
    tokens <- function(items) unique(unname(vapply(items,identity,"")))
    reached <- tokens(affected)
    lot_ids <- reached
    asset_ids <- assets <- touched <- gaps <- character()
    visible <- list()
    rows <- .p_named(events)
    days <- vapply(rows,function(r) .p_day(r$day),0L)
    seqno <- vapply(rows,function(r) if (is.null(r$sequence)) 0L else .p_day(r$sequence),0L)
    for (i in order(days,seqno,names(rows),method="radix")) {
      r <- rows[[i]]
      if (r$day>at || .p_day(r$known_day)>known) next
      ins <- tokens(r$inputs)
      outs <- tokens(r$outputs)
      installed <- tokens(r$assets)
      .p_check(is.logical(r$complete) && length(r$complete)==1 && !is.na(r$complete))
      lot_ids <- union(lot_ids,union(ins,outs))
      asset_ids <- union(asset_ids,installed)
      paths <- list(list(ins=ins,outs=outs,installed=installed))
      if ("lines" %in% names(r)) {
        report_paths <- TRUE
        .p_check(is.list(r$lines) && length(r$lines)>0L && is.null(names(r$lines)))
        paths <- lapply(r$lines,function(line) {
          .p_check(is.list(line) && all(c("inputs","outputs") %in% names(line)))
          sources <- tokens(line$inputs)
          .p_check(length(sources)>0L)
          list(ins=sources,outs=tokens(line$outputs),installed=tokens(line$assets))
        })
        for (field in c("ins","outs","installed")) {
          combined <- Reduce(union,lapply(paths,"[[",field),init=character())
          .p_check(setequal(combined,switch(field,ins=ins,outs=outs,installed=installed)))
        }
      }
      visible[[r$id]] <- list(paths=paths,complete=r$complete)
    }
    for (keys in list(lot_ids,asset_ids)) {
      ids <- vapply(keys,function(k) registry[[k]]$id,"")
      qualified <- vapply(keys,function(k) nzchar(registry[[k]]$generation),logical(1))
      ambiguous <- intersect(ids[qualified],ids[!qualified])
      if (length(ambiguous)) return(list(status="UNDETERMINED",code="ERR_AMBIGUOUS_GENERATION",
                                          ambiguous_ids=as.list(.p_sort(ambiguous))))
    }
    lot_paths <- stats::setNames(rep(list(character()),length(reached)),reached)
    asset_paths <- list()
    shorter <- function(old,candidate) {
      if (is.null(old) || length(candidate)<length(old)) return(candidate)
      if (length(old)<length(candidate)) return(old)
      different <- which(old!=candidate)
      if (length(different)) {
        j <- different[1L]
        if (order(c(candidate[j],old[j]),method="radix")[1L]==1L) return(candidate)
      }
      old
    }
    for (k in names(visible)) {
      r <- visible[[k]]
      hits <- Filter(function(path) length(intersect(path$ins,reached))>0L,r$paths)
      if (length(hits)) {
        if (report_paths) {
          # All lines read the incoming event state before any outgoing path is updated.
          witnesses <- lapply(hits,function(path) {
            keys <- intersect(path$ins,reached)
            c(Reduce(shorter,lot_paths[keys]),k)
          })
          for (j in seq_along(hits)) {
            for (key in hits[[j]]$outs)
              lot_paths[[key]] <- shorter(lot_paths[[key]],witnesses[[j]])
            for (key in hits[[j]]$installed)
              asset_paths[[key]] <- shorter(asset_paths[[key]],witnesses[[j]])
          }
        }
        for (path in hits) {
          reached <- union(reached,path$outs)
          assets <- union(assets,path$installed)
        }
        touched <- c(touched,k)
        if (!r$complete) gaps <- c(gaps,k)
      }
    }
    result <- list(lots=render(reached),assets=render(assets),events=as.list(.p_sort(touched)),
                   coverage_gaps=as.list(.p_sort(gaps)))
    if (report_paths) {
      result$asset_paths <- lapply(result$assets,function(asset) {
        list(asset=asset,events=as.list(asset_paths[[identity(asset)]]))
      })
    }
    result
  })
}
