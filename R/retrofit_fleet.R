.retrofit_fleet <- function(fleet) {
    cohorts <- .ec_named(fleet$cohorts)
    windows <- .ec_named(fleet$windows)
    .scm_require(length(cohorts)>0L,"ERR_EMPTY_FLEET")
    arcs <- options <- pending <- assigned <- supply <- list()
    retained <- lapply(cohorts,function(x) 0L)
    loads <- lapply(windows,function(x) 0L)
    arc <- function(src,dst,capacity,cost) {
        id <- sprintf("a%09d",length(arcs))
        arcs[[length(arcs)+1L]] <<- list(id=id,from=src,to=dst,capacity=capacity,cost=.q_text(cost))
        id
    }
    for (i in seq_along(cohorts)) {
        row <- cohorts[[i]]
        k <- row$id
        node <- paste0("c",i-1L)
        n <- .ec_day(row$assets)
        supply[[node]] <- n
        ready <- .ec_day(row$ready)
        end <- .ec_day(row$support_end)
        retire <- .ec_day(row$retire)
        rate <- .q_nonnegative(row$cost_per_unsupported_period)
        for (r in .ec_named(row$routes)) {
            j <- match(.p_id(r$window),names(windows))
            .scm_require(!is.na(j))
            w <- windows[[j]]
            start <- .ec_day(w$start)
            finish <- .ec_day(w$finish)
            .scm_require(finish>start,"ERR_WINDOW")
            .scm_require(is.null(r$qualified)||.ec_bool(r$qualified),"ERR_QUALIFICATION")
            if (start<ready || finish>retire || n==0 || .ec_day(w$slots)==0) next
            if (is.null(r$qualified)) pending[[length(pending)+1L]] <- list(cohort=k,route=r$id)
            if (!isTRUE(r$qualified)) next
            late <- max(0,finish-end)
            cost <- .q_plus(.q_nonnegative(r$exchange_cost),.q_mul(.q(late),rate))
            id <- arc(node,paste0("w",j-1L),n,cost)
            options[[id]] <- list(cohort=k,route=r$id,window=w$id,late=late)
        }
        if (!is.null(row$retain_cost)) {
            id <- arc(node,"sink",n,.q_nonnegative(row$retain_cost))
            options[[id]] <- list(cohort=k)
        }
    }
    for (j in seq_along(windows)) {
        w <- windows[[j]]
        .scm_require(.ec_day(w$finish)>.ec_day(w$start),"ERR_WINDOW")
        arc(paste0("w",j-1L),"sink",.ec_day(w$slots),.q(0))
    }
    ans <- network_min_cost_flow(supply,list(sink=sum(unlist(supply))),arcs)
    if (ans$status!="OK") {
        if (identical(ans$value$code,"ERR_INFEASIBLE_FLOW"))
            return(list(status=if (length(pending)) "UNDETERMINED" else "INFEASIBLE",code="FLEET_CAPACITY",pending=pending))
        return(list(status=ans$status,code=ans$value$code))
    }
    unsupported <- 0
    for (id in names(options)) {
        r <- options[[id]]
        n <- ans$value$flow[[id]]
        if (is.null(r$route)) retained[[r$cohort]] <- n else if (n>0L) {
            assigned[[length(assigned)+1L]] <- list(cohort=r$cohort,route=r$route,window=r$window,assets=n)
            loads[[r$window]] <- loads[[r$window]]+n
            unsupported <- unsupported+n*r$late
        }
    }
    list(status=if (length(pending)) "REVIEW" else "OK", assignments=assigned,retained=retained,
         window_loads=loads,unsupported_exchange_asset_periods=unsupported,cost=ans$value$cost,pending=pending)
}
