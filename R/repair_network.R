.repair_default <- function(value, default) if (is.null(value)) default else value

.repair_calendar <- function(x, horizon) {
  if (is.list(x) || length(x) > 1L) {
    .p_check(length(x) == horizon)
    return(vapply(x, .p_day, integer(1L)))
  }
  rep(.p_day(x), horizon)
}

plan_repair_network <- function(inputs) {
  w <- inputs$world
  horizon <- .p_day(w$horizon)
  .p_check(horizon > 0L && .p_day(.repair_default(w$valid_at, 0L)) == 0L)
  days <- seq_len(horizon)
  policy <- .repair_default(inputs$policy, "finite")
  shortage <- .repair_default(inputs$shortage, "miss")
  .p_check(policy %in% c("finite", "unlimited") && shortage %in% c("miss", "backorder"))
  depots <- .p_named(w$depots)
  parts <- .p_named(w$spare_types)
  assets <- .p_named(w$installed_assets)
  centers <- .p_named(w$repair_centers)
  capacities <- lapply(centers, function(r) .repair_calendar(r$inspection_slots_per_day, horizon))
  durations <- vapply(centers, function(r) .p_day(r$repair_days), integer(1L))
  .p_check(all(durations > 0L))
  technicians <- lapply(inputs$technician_slots, .repair_calendar, horizon = horizon)
  .p_check(all(names(technicians) %in% names(depots)))
  for (asset in assets) {
    .p_check(asset$site %in% names(depots))
    .p_id(asset$revision)
  }
  allowed <- list()
  for (r in w$qualification) {
    revision <- .p_id(r$revision)
    approved <- vapply(r$approved_spares, .p_id, "")
    .p_check(!revision %in% names(allowed) && !anyDuplicated(approved) && all(approved %in% names(parts)))
    allowed[revision] <- list(approved)
  }

  pool <- function(depot, part) {
    d <- match(.p_id(depot), names(depots))
    p <- match(.p_id(part), names(parts))
    .p_check(!is.na(d) && !is.na(p))
    (d-1L)*length(parts) + p
  }
  keys <- vapply(w$stock, function(r) pool(r$depot, r$spare), numeric(1L))
  .p_check(!anyDuplicated(keys) && length(keys) == length(depots)*length(parts))
  good <- held <- numeric(length(keys))
  good[keys] <- vapply(w$stock, function(r) .p_day(r$serviceable), integer(1L))
  held[keys] <- vapply(w$stock, function(r) .p_day(r$quarantine), integer(1L))
  opening_held <- sum(held)
  opening <- sum(good) + opening_held

  life <- if ('lifecycle' %in% names(inputs)) .repair_lifecycle(inputs$lifecycle, assets, parts, depots, allowed, pool, horizon) else NULL
  count <- length(w$planned_services)
  choices <- vector('list',count)
  jobs <- vector("list", count)
  ids <- quality <- character(count)
  job_pool <- integer(count)
  due <- vector("list", horizon)
  for (i in seq_len(count)) {
    r <- w$planned_services[[i]]
    asset <- assets[[.p_id(r$asset)]]
    .p_check(!is.null(asset) && r$spare %in% names(parts) && r$repair_center %in% names(centers))
    id <- .p_id(.repair_default(r$id, sprintf("service-%06d", i)))
    t <- .p_day(r$day)
    q <- if ("return_quality" %in% names(r)) .repair_default(r$return_quality, "unknown") else "repairable"
    .p_check(t < horizon && q %in% c("repairable", "unknown", "scrap"))
    ids[i] <- id
    quality[i] <- q
    job_pool[i] <- pool(asset$site, r$spare)
    if (!is.null(life)) {
      if (!is.null(r$alternatives)) .p_check(is.list(r$alternatives) || is.character(r$alternatives))
      choices[[i]] <- c(r$spare, vapply(r$alternatives,.p_id,''))
      .p_check(!anyDuplicated(choices[[i]]) && all(choices[[i]] %in% names(parts)))
    }
    due[[t+1L]] <- c(due[[t+1L]], i)
    jobs[[i]] <- list(id=id, asset=r$asset, depot=asset$site, revision=asset$revision, spare=r$spare,
                      center=r$repair_center, due_day=t, status="MISSED", reason=NULL,
                      service_day=NULL, inspect_day=NULL, return_day=NULL, disposition="NONE")
  }
  .p_check(!anyDuplicated(ids))
  core_pool <- job_pool
  core_part <- vapply(jobs, `[[`, "", "spare")
  waiting <- stats::setNames(vector("list", length(centers)), names(centers))
  arrivals <- vector("list", horizon)
  daily <- vector("list", horizon)
  center_days <- vector("list", horizon * length(centers))
  retries <- integer()
  scrapped <- pipeline <- overload <- total_served <- center_count <- 0L
  for (tick in days) {
    t <- tick-1L
    if (!is.null(life)) {
      opening_day <- .repair_start_day(life,t,good,held,pool)
      good <- opening_day$good;held <- opening_day$held
    }
    today <- arrivals[[tick]]
    for (i in today) {
      key <- core_pool[i]
      if (!is.null(life)) life$repairing[key] <- life$repairing[key]-1
      blocked <- !is.null(life) && core_part[i] %in% life$withdrawn
      if (blocked) held[key] <- held[key]+1 else good[key] <- good[key]+1
      jobs[[i]]$disposition <- if (blocked) 'HELD' else 'RELEASED' 
    }
    pipeline <- pipeline-length(today)
    active <- c(retries, due[[tick]])
    retries <- integer()
    visits <- stats::setNames(integer(length(depots)), names(depots))
    served <- immediate <- inspections <- 0L
    backlog_units <- numeric(length(good))
    for (i in active) {
      job <- jobs[[i]]
      depot <- job$depot
      key <- job_pool[i]
      part <- job$spare
      if (!is.null(life)) {
        job$revision <- life$revision[[job$asset]]; jobs[[i]]$revision <- job$revision
        eligible <- setdiff(intersect(choices[[i]],allowed[[job$revision]]),life$withdrawn)
        if (length(eligible)) {
          pools <- vapply(eligible,function(p) pool(depot,p),numeric(1L))
          j <- if(any(good[pools]>0)) which(good[pools]>0)[1L] else 1L
          part <- eligible[j];key <- unname(pools[j])
        } else part <- NA_character_
      }
      if (!part %in% allowed[[job$revision]]) {
        jobs[[i]]$status <- "UNQUALIFIED"
        jobs[[i]]$reason <- "REVISION"
        if (!is.null(life) && shortage=='backorder') {
          jobs[[i]]$status <- 'BACKLOG'; retries <- c(retries,i)
        }
        next
      }
      reason <- NULL
      if (good[key] == 0) reason <- "STOCK"
      else if (!is.null(technicians[[depot]]) && visits[depot] >= technicians[[depot]][tick])
        reason <- "TECHNICIAN"
      if (!is.null(reason)) {
        jobs[[i]]$reason <- reason
        jobs[[i]]$status <- if (shortage == "backorder") "BACKLOG" else "MISSED"
        if (shortage == "backorder") {
          retries <- c(retries,i); backlog_units[key] <- backlog_units[key]+1
        }
        next
      }
      good[key] <- good[key]-1
      if (!is.null(life)) {
        core <- .repair_default(life$mounted[[job$asset]],job$spare); core_pool[i] <- pool(depot,core);core_part[i] <- core
        life$mounted[[job$asset]] <- part; jobs[[i]]$core_spare <- core; jobs[[i]]$issued_spare <- part
      }
      visits[depot] <- visits[depot]+1L
      served <- served+1L
      immediate <- immediate+as.integer(job$due_day == t)
      jobs[[i]]$status <- if (job$due_day == t) "ON_TIME" else "LATE"
      jobs[[i]]["reason"] <- list(NULL)
      jobs[[i]]$service_day <- t
      jobs[[i]]$disposition <- "QUEUED"
      waiting[[job$center]] <- c(waiting[[job$center]], i)
    }
    for (center in names(centers)) {
      queue <- waiting[[center]]
      cap <- capacities[[center]][tick]
      starts <- if (policy == "unlimited") length(queue) else min(cap, length(queue))
      overload <- overload+as.integer(starts > cap)
      inspections <- inspections+starts
      if (starts > 0L) {
        ix <- seq_len(starts)
        waiting[center] <- list(queue[-ix])
        for (i in queue[ix]) {
          jobs[[i]]$inspect_day <- t
          already_withdrawn <- !is.null(life) && core_part[i] %in% life$withdrawn
          if (quality[i] == "repairable" && !already_withdrawn) {
            release <- unname(t + durations[center])
            if (release < horizon)
              arrivals[[release+1L]] <- c(arrivals[[release+1L]], i)
            if (!is.null(life)) life$repairing[core_pool[i]] <- life$repairing[core_pool[i]]+1
            pipeline <- pipeline+1L
            jobs[[i]]$return_day <- release
            jobs[[i]]$disposition <- "IN_REPAIR"
          } else if (quality[i] == "unknown" || (already_withdrawn && quality[i] != "scrap")) {
            held[core_pool[i]] <- held[core_pool[i]]+1
            jobs[[i]]$disposition <- "HELD"
          } else {
            scrapped <- scrapped+1L
            jobs[[i]]$disposition <- "SCRAPPED"
          }
        }
      }
      center_count <- center_count+1L
      center_days[[center_count]] <- list(day=t, center=center, capacity=cap, inspected=starts,
                                           queued=length(waiting[[center]]))
    }
    total_served <- total_served+served
    queued <- sum(lengths(waiting))
    if (!is.null(life)) .repair_review(life,t,good,backlog_units,horizon,length(due[[tick]])-immediate)
    received <- if (is.null(life)) 0 else life$received
    .p_check(sum(good)+sum(held)+queued+pipeline+scrapped == opening+received, "ERR_SPARES_BALANCE")
    daily[[tick]] <- list(day=t, demand=length(due[[tick]]), on_date=immediate, served=served,
                          inspections=inspections, released=length(today), serviceable=sum(good),
                          quarantine=sum(held), queued=queued, in_repair=pipeline, scrapped=scrapped,
                          backlog=length(retries))
  }
  metric <- inventory_service_metrics(lapply(daily, function(d)
    list(day=d$day, demand=d$demand, immediate=d$on_date)), integer())
  .p_check(metric$status == "OK", "ERR_SERVICE_METRIC")
  fill <- NULL
  if (count > 0) {
    immediate_qty <- as.numeric(metric$value$immediate_qty)
    fill <- .scm_text(floor((2*1e6*immediate_qty+count)/(2*count))/1e6)
  }
  summary <- list(assets=length(assets), scheduled_service=count,
                  on_date_service=sum(vapply(daily, "[[", numeric(1L), "on_date")),
                  overloaded_center_days=overload, closing_serviceable=sum(good), quarantine_excluded=opening_held,
                  service_completed=total_served, ending_backlog=length(retries),
                  ending_queued=queued, ending_in_repair=pipeline, scrapped=scrapped,
                  fill_rate=fill)
  stock <- lapply(seq_along(w$stock), function(i) {
    r <- w$stock[[i]]
    list(depot=r$depot, spare=r$spare, serviceable=good[keys[i]], quarantine=held[keys[i]])
  })
  output <- list(status="OK", policy=policy, shortage=shortage, summary=summary, jobs=jobs, daily=daily,
       closing_stock=stock, center_days=center_days)
  if (!is.null(life)) output$lifecycle <- list(orders=life$orders,receipts=life$receipts,reviews=life$reviews,movements=life$movements,
    mounted_spares=life$mounted,closing_on_order=sum(life$on_order),received_quantity=life$received,purchase_cost_eur=.p_txt(life$cost),
    holding_cost_eur=.p_txt(life$holding_cost),missed_due_cost_eur=.p_txt(life$missed_cost),total_cost_eur=.p_txt(life$cost+life$holding_cost+life$missed_cost))
  output
}
