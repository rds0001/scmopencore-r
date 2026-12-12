# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.robust_map <- function(x,keys) {
    .scm_require(!is.null(x) && (is.list(x) || is.atomic(x)))
    if(length(x)) .scm_require(!is.null(names(x)) && !anyDuplicated(names(x)) && all(names(x) %in% keys))
    x
}

.robust_coefficients <- function(x,keys) {
    x <- .robust_map(x,keys)
    values <- stats::setNames(numeric(length(keys)),keys)
    for(k in names(x)) values[[k]] <- .scm_num(x[[k]])
    values
}

.robust_records <- function(rows) {
    .scm_require(!is.null(rows) && is.list(rows) && all(vapply(rows,is.list,FALSE)))
    .ec_named(rows)
}

.robust_input <- function(model) {
    .scm_require(is.list(model))
    variables <- .robust_records(model$variables)
    keys <- names(variables)
    .scm_require(length(keys)>0)
    kinds <- vapply(variables,function(row) {
        .scm_require(length(row$kind)==1L && row$kind %in% c("continuous","integer","binary"))
        row$kind
    },"")
    lower <- vapply(variables,function(row) .scm_num(row$lower),0.0)
    upper <- vapply(variables,function(row) .scm_num(row$upper),0.0)
    .scm_require(all(lower<=upper) && all(lower[kinds=="binary"]>=0 & upper[kinds=="binary"]<=1))
    integer <- which(kinds!="continuous")
    lower[integer] <- ceiling(lower[integer])
    upper[integer] <- floor(upper[integer])
    objective <- model$objective
    .scm_require(is.list(objective) && length(objective$sense)==1L && objective$sense %in% c("min","max"))
    cost <- .robust_coefficients(objective$coefficients,keys)
    rows <- lapply(.robust_records(model$constraints),function(row) {
        .scm_require(length(row$sense)==1L && row$sense %in% c("<=",">="))
        widths <- .robust_map(row$deviations,keys)
        widths <- lapply(widths,function(pair) {
            .scm_require(is.list(pair))
            c(down=.scm_nonnegative(pair$down),up=.scm_nonnegative(pair$up))
        })
        if(length(widths)) widths <- widths[order(names(widths),method="radix")]
        if("groups" %in% names(row)) {
            .scm_require(!"gamma" %in% names(row))
            groups <- lapply(.robust_records(row$groups),function(g) {
                .scm_require(is.list(g$variables)||is.character(g$variables))
                members <- unname(vapply(g$variables,function(v) {
                    .scm_require(is.character(v)&&length(v)==1L&&!is.na(v));v
                },""))
                gamma <- .scm_nonnegative(g$gamma)
                .scm_require(gamma<=length(members))
                list(gamma=gamma,members=members)
            })
            assigned <- as.character(unlist(lapply(groups,"[[","members"),use.names=FALSE))
            .scm_require(!anyDuplicated(assigned) && setequal(assigned,names(widths)))
        } else {
            budget <- .scm_nonnegative(row$gamma)
            .scm_require(budget<=length(widths))
            groups <- list(list(gamma=budget,members=names(widths)))
        }
        list(sign=if(row$sense=="<=") 1 else -1, rhs=.scm_num(row$rhs),groups=groups,
             nominal=.robust_coefficients(row$nominal,keys),widths=widths)
    })
    list(keys=keys,lower=lower,upper=upper,integer=integer,cost=cost,sense=objective$sense,rows=rows)
}

.robust_replay <- function(x,rows) {
    verified <- TRUE
    details <- lapply(rows,function(row) {
        nominal <- sum(x*row$nominal)
        keys <- names(row$widths)
        amounts <- vapply(keys,function(k) {
            signed <- row$sign*x[[k]]
            max(0,signed*row$widths[[k]][["up"]],-signed*row$widths[[k]][["down"]])
        },0.0)
        shifts <- stats::setNames(numeric(length(keys)),keys)
        increment <- 0
        for(g in row$groups) {
            remaining <- g$gamma
            members <- g$members
            if(length(members)) for(key in members[order(-amounts[members],members,method="radix")]) {
                if(remaining==0||amounts[[key]]==0) break
                used <- min(remaining,1)
                shifts[[key]] <- if(row$sign*x[[key]]>=0) used else -used
                increment <- increment+used*amounts[[key]]
                remaining <- remaining-used
            }
        }
        worst <- nominal+row$sign*increment
        slack <- row$sign*(row$rhs-worst)
        if(slack < -1e-8*max(1,abs(row$rhs),abs(worst))) verified <<- FALSE
        witness <- if(length(shifts)) as.list(shifts) else stats::setNames(list(),character())
        list(nominal_activity=nominal,worst_activity=worst,robust_increment=increment,slack=slack,adversary=witness)
    })
    if(!length(details)) details <- stats::setNames(list(),character())
    list(verified=verified,rows=details)
}

.robust_outcome <- function(state) {
    list(status=if(state=="INFEASIBLE") "INFEASIBLE" else "NOT_SOLVED",solver_status=state,verified=FALSE)
}

.robust_solve <- function(model) {
    data <- .robust_input(model)
    result <- .robust_optimise(data)
    if(identical(result$status,"NOT_SOLVED")) return(result)
    if(any(vapply(data$rows,function(r) any(vapply(r$groups,function(g) g$gamma>0,FALSE)),FALSE))) {
        nominal <- data
        nominal$rows <- lapply(data$rows,function(r) {r$groups<-lapply(r$groups,function(g) {g$gamma<-0;g});r})
        baseline <- .robust_optimise(nominal)
    } else baseline <- result
    result <- c(result,list(nominal_solver_status=baseline$solver_status, nominal_objective=baseline$objective_value,
                            nominal_decision=baseline$decision,price_of_robustness=NULL))
    if(result$solver_status=="OPTIMAL") {
        if(baseline$solver_status!="OPTIMAL") return(.robust_outcome("VERIFICATION_FAILED"))
        price <- (result$objective_value-baseline$objective_value)*if(data$sense=="min") 1 else -1
        if(price < -1e-8*max(1,abs(result$objective_value),abs(baseline$objective_value))) return(.robust_outcome("VERIFICATION_FAILED"))
        result$price_of_robustness <- max(0,price)
        active <- Filter(function(k) {
            row <- result$rows[[k]]
            abs(row$slack)<=1e-8*max(1,abs(data$rows[[k]]$rhs),abs(row$worst_activity))
        },names(result$rows))
        result$active_rows <- as.list(as.character(active))
    }
    result
}

.robust_optimise <- function(data) {
    if(any(data$lower>data$upper)) return(.robust_outcome("INFEASIBLE"))
    keys <- data$keys
    n <- length(keys)
    # lpSolve variables are nonnegative. Substitute x = lower + y throughout.
    m <- n+sum(vapply(data$rows,function(r) sum(vapply(r$groups,function(g) if(g$gamma>0) 1+length(g$members) else 0,0.0)),0.0))
    origins <- c(data$lower,numeric(m-n))
    base <- numeric(m)
    coefficients <- list()
    dirs <- character()
    rhs <- numeric()
    add <- function(a,dir,b) {
        coefficients[[length(coefficients)+1L]] <<- a
        dirs <<- c(dirs,dir)
        rhs <<- c(rhs,b-sum(a*origins))
    }
    for(i in seq_len(n)) {
        a <- base
        a[i] <- 1
        add(a,"<=",data$upper[i])
    }
    column <- n
    for(row in data$rows) {
        main <- base
        main[seq_len(n)] <- row$sign*row$nominal
        for(g in row$groups) {
            if(g$gamma==0) next
            column <- column+1L
            price <- column
            main[price] <- g$gamma
            for(key in g$members) {
                column <- column+1L
                main[column] <- 1
                pair <- row$widths[[key]]
                for(factor in c(row$sign*pair[["up"]],-row$sign*pair[["down"]])) {
                    a <- base
                    a[match(key,keys)] <- factor
                    a[c(price,column)] <- -1
                    add(a,"<=",0)
                }
            }
        }
        add(main,"<=",row$sign*row$rhs)
    }
    optimise <- function(goal,sense="min") {
        # A continuous objective column also preserves fractional cost gaps in
        # lp_solve's integer branch-and-bound when every original variable is integer.
        lower_cost <- sum(pmin(goal[seq_len(n)],0)*(data$upper-data$lower))
        matrix <- rbind(cbind(do.call(rbind,coefficients),0),c(goal,-1))
        fit <- lpSolve::lp(sense,c(numeric(m),1),matrix,c(dirs,"="),c(rhs,lower_cost),int.vec=data$integer)
        if(fit$status==0L) fit$solution <- fit$solution[seq_len(m)]
        fit
    }
    cost <- c(data$cost,numeric(m-n))
    scale <- max(abs(cost))
    goal <- if(scale>0) cost/scale else cost
    fit <- optimise(goal,data$sense)
    if(fit$status==2L) return(.robust_outcome("INFEASIBLE"))
    if(fit$status!=0L) return(.robust_outcome(if(fit$status==7L) "LIMIT_REACHED" else "NUMERICAL_FAILURE"))
    original <- sum(cost*(origins+fit$solution))
    if(scale>0) add(goal,"=",sum(goal*(origins+fit$solution)))
    x <- data$lower
    for(i in seq_len(n)) {
        if(data$lower[i]==data$upper[i]) next
        face <- base
        face[i] <- 1
        fit <- optimise(face)
        if(fit$status!=0L) return(.robust_outcome(if(fit$status==7L) "LIMIT_REACHED" else "NUMERICAL_FAILURE"))
        value <- origins[i]+fit$solution[i]
        if(i %in% data$integer) {
            if(abs(value-round(value))>1e-7) return(.robust_outcome("VERIFICATION_FAILED"))
            value <- round(value)
        }
        x[i] <- value
        add(face,"=",value)
    }
    replay <- .robust_replay(x,data$rows)
    objective <- sum(data$cost*x)
    tolerance <- 1e-8*pmax(1,abs(x))
    if(!replay$verified||any(x<data$lower-tolerance | x>data$upper+tolerance)||
       abs(objective-original)>1e-8*max(1,abs(original),abs(objective)))
        return(.robust_outcome("VERIFICATION_FAILED"))
    list(solver_status="OPTIMAL",verified=TRUE,decision=as.list(x),objective_value=objective,rows=replay$rows)
}
