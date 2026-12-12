# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.commissioning_portfolio <- function(world) {
  horizon <- .p_day(world$horizon)
  crews <- lapply(.p_named(world$crews), function(r) .p_day(r$daily_sections))
  empty <- function() stats::setNames(list(), character())
  sections <- owners <- stock <- empty()
  for (p in .p_named(world$projects)) {
    for (r in .p_named(p$sections)) {
      .p_check(!r$id %in% names(sections), "ERR_DUPLICATE_ID")
      sections[[r$id]] <- r
      owners[[r$id]] <- list(project=p$id, site=.p_id(p$site))
    }
  }
  for (r in world$allocated_stock) {
    site <- .p_id(r$site)
    .p_check(!site %in% names(stock), "ERR_DUPLICATE_SITE")
    stock[[site]] <- .p_map(r$items,.p_dec)
  }
  revisions <- if (is.null(world$revisions)) list() else .p_named(world$revisions)
  valid <- .p_day(world$valid_at)
  known <- .p_day(world$known_at)
  changes <- licence_changes <- empty()
  if (length(revisions)) {
    times <- vapply(revisions,function(r) .p_day(r$valid_from),1L)
    seen <- vapply(revisions,function(r) .p_day(r$known_from),1L)
    targets <- vapply(revisions,function(r) .p_id(r$section),"")
    fields <- vapply(revisions,function(r) .p_id(r$field),"")
    .p_check(all(targets %in% names(sections)) &&
             all(fields %in% c("required_materials","licence","release_day")), "ERR_SECTION_REVISION")
    .p_check(!anyDuplicated(data.frame(targets,fields,times,seen)), "ERR_DUPLICATE_REVISION")
    for (i in order(times,seen)) {
      if (seen[i]>known) next
      field <- fields[i]
      key <- targets[i]
      value <- revisions[[i]]$value
      if (field=="required_materials") {
        value <- .p_map(value,.p_dec)
        .p_check(length(value)>0L && all(unlist(value)>0))
      } else if (field=="licence") {
        .p_check(length(value)==1L && value %in% c("approved","denied","unknown"),"ERR_SECTION_LICENCE")
        licence_changes[[key]][[as.character(times[i])]] <- value
      } else .p_day(value)
      changes[[as.character(max(valid,times[i]))]][[key]][[field]] <- value
    }
  }
  needs <- empty()
  for (key in names(sections)) {
    r <- sections[[key]]
    pred <- r$predecessor
    .p_check(is.null(pred) || (pred %in% names(sections) &&
             owners[[pred]]$project==owners[[key]]$project),"ERR_SECTION_PREDECESSOR")
    .p_check(owners[[key]]$site %in% names(stock) && all(unlist(r$eligible_crews) %in% names(crews)),
             "ERR_SECTION_RESOURCE")
    .p_check(length(r$licence)==1L && r$licence %in% c("approved","denied","unknown"),"ERR_SECTION_LICENCE")
    needs[[key]] <- .p_map(r$required_materials,.p_dec)
    .p_check(length(needs[[key]])>0L && all(unlist(needs[[key]])>0) && .p_day(r$work_days)>0L)
    .p_day(r$release_day)
    .p_day(r$due)
  }
  for (key in names(sections)) {
    chain <- character()
    while (!is.null(key)) {
      .p_check(!key %in% chain,"ERR_SECTION_CYCLE")
      chain <- c(chain,key)
      key <- sections[[key]]$predecessor
    }
  }
  replay <- function(independent) {
    pools <- usage <- schedule <- last <- review_order <- empty()
    total <- lapply(crews,function(c) numeric(horizon))
    drawn <- lapply(stock,function(pool) lapply(pool,function(q) 0))
    active <- sections
    current_needs <- needs
    for (t in valid+seq_len(max(0,horizon-valid))-1L) {
      updates <- changes[[as.character(t)]]
      for (key in names(updates)) for (field in names(updates[[key]])) {
        value <- updates[[key]][[field]]
        if (field=="required_materials") current_needs[[key]] <- value else active[[key]][[field]] <- value
      }
      first <- TRUE
      repeat {
        rank <- due <- numeric()
        feasible <- empty()
        for (key in .p_sort(setdiff(names(sections),names(schedule)))) {
          r <- active[[key]]
          pred <- r$predecessor
          if (r$release_day>t || (!is.null(pred) && (is.null(schedule[[pred]]) || schedule[[pred]]$finish>t))) next
          owner <- owners[[key]]
          group <- if (independent) owner$project else "shared"
          site <- owner$site
          if (is.null(pools[[group]][[site]])) pools[[group]][[site]] <- stock[[site]]
          if (is.null(usage[[group]])) usage[[group]] <- lapply(crews,function(c) numeric(horizon))
          pool <- pools[[group]][[site]]
          need <- current_needs[[key]]
          full <- sum(vapply(names(need),function(m) !is.null(pool[[m]]) && pool[[m]]>=need[[m]],TRUE))
          rank[key] <- full/length(need)
          due[key] <- r$due
          last[[key]] <- list(day=t,filled_lines=full,required_lines=length(need),licence=r$licence)
          finish <- t+r$work_days
          if (full<length(need) || r$licence!="approved" || finish>horizon) next
          future <- licence_changes[[key]]
          if (length(future)) {
            days <- as.numeric(names(future))
            if (any(unlist(future[days>t & days<finish])!="approved")) next
          }
          slots <- seq.int(t+1L,finish)
          for (crew in .p_sort(unlist(r$eligible_crews))) {
            if (all(usage[[group]][[crew]][slots]<crews[[crew]])) {
              feasible[[key]] <- list(group=group,site=site,crew=crew,finish=finish,slots=slots)
              break
            }
          }
        }
        if (!length(rank)) break
        keys <- names(rank)[order(-rank,due,names(rank),method="radix")]
        if (first && length(keys)) review_order[[as.character(t)]] <- as.list(keys)
        first <- FALSE
        keys <- intersect(keys,names(feasible))
        if (!length(keys)) break
        key <- keys[1]
        a <- feasible[[key]]
        for (m in names(current_needs[[key]])) {
          q <- current_needs[[key]][[m]]
          pools[[a$group]][[a$site]][[m]] <- pools[[a$group]][[a$site]][[m]]-q
          drawn[[a$site]][[m]] <- drawn[[a$site]][[m]]+q
        }
        usage[[a$group]][[a$crew]][a$slots] <- usage[[a$group]][[a$crew]][a$slots]+1
        total[[a$crew]][a$slots] <- total[[a$crew]][a$slots]+1
        schedule[[key]] <- list(start=t,finish=a$finish,crew=a$crew,site=a$site,issued=lapply(current_needs[[key]],.p_txt))
      }
    }
    over <- list()
    for (s in .p_sort(names(drawn))) for (m in .p_sort(names(drawn[[s]]))) {
      q <- drawn[[s]][[m]]-stock[[s]][[m]]
      if (q>0) over[[length(over)+1L]] <- list(site=s,material=m,shortage=.p_txt(q))
    }
    list(schedule=schedule,review_order=review_order,last_review=last,
         unserved=as.list(.p_sort(setdiff(names(sections),names(schedule)))),
         on_time=sum(vapply(names(schedule),function(k) schedule[[k]]$finish<=sections[[k]]$due,TRUE)),
         overloaded_crew_days=sum(vapply(names(crews),function(c) sum(total[[c]]>crews[[c]]),0)),
         overdrawn_stock=over)
  }
  list(shared=replay(FALSE),independent_projects=replay(TRUE))
}
