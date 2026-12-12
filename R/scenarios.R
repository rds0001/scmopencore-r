.sc_costs <- function(plans, probabilities) {
    weights <- lapply(probabilities,.q_nonnegative)
    .scm_require(length(weights) && .q_cmp(Reduce(.q_plus,weights),.q(1)) == 0,"ERR_PROBABILITIES")
    .scm_require(length(plans) > 0)
    costs <- lapply(plans[order(names(plans),method="radix")],function(row) {
        .scm_require(setequal(names(row),names(weights)),"ERR_SCENARIO_COVERAGE")
        lapply(row[names(weights)],.q)
    })
    list(costs=costs,weights=weights)
}

.sc_weighted <- function(values, weights) {
    Reduce(.q_plus,Map(.q_mul,values[names(weights)],weights),init=.q(0))
}

.sc_lowest <- function(values) {
    best <- NULL
    for (k in sort(names(values),method="radix"))
        if (is.null(best) || .q_cmp(values[[k]],values[[best]]) < 0) best <- k
    best
}

scenarios_evaluate <- function(plans, probabilities, baseline, information_sets=NULL, sense="min", feasibility=NULL, scenario_snapshots=NULL, evaluation_holdout=NULL) {
    .scm_calculate("scenarios.evaluate",as.list(environment()),{
        tab <- .sc_costs(plans,probabilities)
        .scm_require(baseline %in% names(tab$costs))
        snapshot <- list()
        if(!is.null(scenario_snapshots)) {
            .scm_require(setequal(names(scenario_snapshots),names(plans)) && !anyDuplicated(names(scenario_snapshots)),"ERR_SCENARIO_SNAPSHOT")
            ref <- scenario_snapshots[[baseline]]
            for (data in scenario_snapshots) {
                .scm_require(setequal(names(data),names(probabilities)) && !anyDuplicated(names(data)) &&
                    all(vapply(data,function(v) is.character(v) && length(v)==1L && !is.na(v) && nzchar(v),FALSE)),"ERR_SCENARIO_SNAPSHOT")
                .scm_require(all(vapply(names(data),function(k) identical(enc2utf8(data[[k]]),enc2utf8(ref[[k]])),FALSE)),"ERR_SCENARIO_BYTES_MISMATCH")
            }
            snapshot$scenario_sha256 <- lapply(ref,function(v) digest::digest(enc2utf8(v),algo="sha256",serialize=FALSE))
        }
        result <- if(!is.null(information_sets) || !identical(sense,"min") || !is.null(feasibility) || !is.null(evaluation_holdout)) {
            .sc_compare_policy(tab,baseline,information_sets,sense,feasibility)
        } else {
            ev <- lapply(tab$costs,.sc_weighted,weights=tab$weights)
            list(expected_cost=lapply(ev,.q_text),
                 improvement=lapply(ev,function(x) .q_text(.q_plus(ev[[baseline]],x,-1))),
                 lowest_expected_cost=.sc_lowest(ev))
        }
        if (!is.null(evaluation_holdout)) result$holdout <- .sc_holdout(evaluation_holdout,names(tab$weights),
            names(tab$costs),result$executable$policy,baseline)
        c(result,snapshot)
    })
}

scenarios_information_value <- function(plans, probabilities, likelihoods = NULL, information_cost = "0",
                                       commitment_day = NULL, signal_day = NULL, detail = FALSE) {
    .scm_calculate("scenarios.information_value",as.list(environment()),{
        tab <- .sc_costs(plans,probabilities)
        ev <- lapply(tab$costs,.sc_weighted,weights=tab$weights)
        .scm_require(is.null(commitment_day) == is.null(signal_day))
        available <- is.null(signal_day) || .ec_day(signal_day) <= .ec_day(commitment_day)
        fixed <- .sc_lowest(ev)
        prior <- ev[[fixed]]
        .scm_require(.ec_bool(detail))
        fee <- .q_nonnegative(information_cost)
        bounds <- list()
        if (is.null(likelihoods) || detail) {
            best_cost <- lapply(names(tab$weights),function(s) {
                values <- lapply(tab$costs,function(row) row[[s]])
                values[[.sc_lowest(values)]]
            })
            perfect <- .sc_weighted(stats::setNames(best_cost,names(tab$weights)),tab$weights)
            evpi <- .q_plus(prior,perfect,-1)
            upper <- if (available) evpi else .q(0)
            bounds <- list(prior_plan=fixed,evpi=.q_text(evpi),
                gross_bounds=list(lower="0",upper=.q_text(upper)),
                net_bounds=list(lower=.q_text(.q_plus(.q(0),fee,-1)),upper=.q_text(.q_plus(upper,fee,-1))))
        }
        if (is.null(likelihoods)) {
            c(list(status=if (available && .q_cmp(evpi,.q(0))>0) "UNDETERMINED" else "OK",
                   without_signal=.q_text(prior),data_gaps=list("likelihoods")),bounds)
        } else {
            .scm_require(setequal(names(likelihoods),names(probabilities)))
            likes <- lapply(likelihoods,function(row) {
                ans <- lapply(row,.q_nonnegative)
                .scm_require(.q_cmp(Reduce(.q_plus,ans,init=.q(0)),.q(1)) == 0,"ERR_PROBABILITIES")
                ans
            })
            informed <- .q(0)
            policy <- list()
            for (g in sort(unique(unlist(lapply(likes,names))),method="radix")) {
                joint <- stats::setNames(lapply(names(tab$weights),function(s) {
                    w <- likes[[s]][[g]]
                    if (is.null(w)) .q(0) else .q_mul(w,tab$weights[[s]])
                }),names(tab$weights))
                if (!any(vapply(joint,function(q) q[1] > 0,FALSE))) next
                val <- lapply(tab$costs,.sc_weighted,weights=joint)
                best <- if (available) .sc_lowest(val) else fixed
                policy[[g]] <- best
                informed <- .q_plus(informed,val[[best]])
            }
            gross <- .q_plus(prior,informed,-1)
            c(list(without_signal=.q_text(prior),with_signal=.q_text(informed),policy=policy,
                 gross_value=.q_text(gross),net_value=.q_text(.q_plus(gross,fee,-1))),bounds)
        }
    })
}

scenarios_pareto <- function(candidates,directions,hard_thresholds=NULL,resolution=NULL,priority=NULL,weights=NULL,weight_axis=NULL) {
    .scm_calculate("scenarios.pareto",as.list(environment()),{
        objectives <- names(directions)
        .scm_require(length(objectives)>0 && all(unlist(directions) %in% c("min","max")))
        limits <- lapply(hard_thresholds,.q)
        widths <- lapply(resolution,.q_nonnegative)
        .scm_require(all(c(names(limits),names(widths)) %in% objectives) &&
                     all(vapply(widths,function(q) q[1]>0,FALSE)))
        if (!is.null(priority)) {
            priority <- unlist(priority,use.names=FALSE)
            .scm_require(length(priority)>0 && !anyDuplicated(priority) && all(priority %in% objectives))
        }
        points <- signed <- pending <- stats::setNames(list(),character())
        excluded <- list()
        for (row in .ec_named(candidates)) {
            k <- row$id
            .scm_require(is.null(row$feasible)||.ec_bool(row$feasible))
            if (identical(row$feasible,FALSE)) {excluded <- c(excluded,list(k)); next}
            .scm_require(all(names(row$objectives) %in% objectives))
            missing <- objectives[vapply(objectives,function(f) is.null(row$objectives[[f]]),FALSE)]
            known <- lapply(row$objectives[setdiff(objectives,missing)],.q)
            breaches <- vapply(intersect(names(limits),names(known)),function(f)
                .q_cmp(known[[f]],limits[[f]])*(if(directions[[f]]=="min") 1 else -1)>0,FALSE)
            if (any(breaches)) {excluded <- c(excluded,list(k)); next}
            if (is.null(row$feasible)) {
                pending[[k]] <- as.list(c("feasibility",sort(missing,method="radix")))
                next
            }
            if (length(missing)) {pending[[k]] <- as.list(sort(missing,method="radix")); next}
            signed[[k]] <- Map(function(q,d) .q_mul(q,.q(if(d=="min") 1 else -1)),known,directions)
            points[[k]] <- stats::setNames(lapply(objectives,function(f) {
                q <- signed[[k]][[f]]
                if (is.null(widths[[f]])) return(q)
                ratio <- .q_div(q,widths[[f]])
                .q(floor(ratio[1]/ratio[2]))
            }),objectives)
        }
        by <- lapply(points,function(point) {
            dominates <- vapply(points,function(other) {
                comp <- unlist(Map(.q_cmp,other,point))
                all(comp<=0) && any(comp<0)
            },FALSE)
            as.list(names(points)[dominates])
        })
        front <- names(points)[lengths(by)==0]
        result <- list(front=as.list(front),dominated_by=by,excluded=excluded)
        if (length(pending)) {result$status <- "REVIEW"; result$unassessed <- pending}
        if (!is.null(priority)) {
            ranked <- character()
            for (k in front) {
                at <- length(ranked)
                for (i in seq_along(ranked)) {
                    diffs <- vapply(priority,function(f) .q_cmp(signed[[k]][[f]],signed[[ranked[i]]][[f]]),0)
                    nonzero <- which(diffs!=0)
                    if (length(nonzero) && diffs[nonzero[1L]]<0) {at <- i-1L; break}
                }
                ranked <- append(ranked,k,after=at)
            }
            result$priority_order <- as.list(ranked)
        }
        if (!is.null(weights)) {
            .scm_require(setequal(names(weights), objectives) && !anyDuplicated(names(weights)),"ERR_OBJECTIVE_WEIGHTS")
            w <- lapply(weights[objectives],.q_nonnegative)
            .scm_require(.q_cmp(Reduce(.q_plus,w),.q(1))==0,"ERR_OBJECTIVE_WEIGHTS")
            scores <- lapply(signed[front],function(v) .sc_weighted(v,w))
            selected <- if(length(scores)) names(Filter(function(v) .q_cmp(v,scores[[.sc_lowest(scores)]])==0,scores)) else character()
            result$preference <- list(basis="caller_weights_on_supplied_scales",weights=lapply(w,.q_text),scores=lapply(scores,.q_text),selected=as.list(sort(selected,method="radix")))
        }
        if (!is.null(weight_axis)) {
            .scm_require(length(objectives)==2L && length(weight_axis)==1L && weight_axis %in% objectives,"ERR_WEIGHT_AXIS")
            other <- setdiff(objectives,weight_axis)
            lines <- lapply(signed[front],function(q) list(base=q[[other]],slope=.q_plus(q[[weight_axis]],q[[other]],-1)))
            regions <- stats::setNames(list(),character())
            ratio <- function(q) list(numerator=.scm_text(q[1]),denominator=.scm_text(q[2]))
            for (k in front) {
                low <- .q(0)
                high <- .q(1)
                for (line in lines) {
                    delta <- .q_plus(lines[[k]]$slope,line$slope,-1)
                    gap <- .q_plus(line$base,lines[[k]]$base,-1)
                    if (delta[1]==0) {
                        if (gap[1]<0) {low <- .q(2); break}
                    } else {
                        cross <- .q_div(gap,delta)
                        if (delta[1]>0 && .q_cmp(cross,high)<0) high <- cross
                        if (delta[1]<0 && .q_cmp(cross,low)>0) low <- cross
                    }
                }
                if (.q_cmp(low,high)<=0) regions[[k]] <- list(lower=ratio(low),upper=ratio(high))
            }
            result$weight_regions <- list(axis=weight_axis,complement=other,intervals=regions,
                unsupported=as.list(setdiff(front,names(regions))))
        }
        result
    })
}

scenarios_robust_budget <- function(nominal=NULL,deviations=NULL,gamma=NULL,capacity=NULL,model=NULL) {
    if(!is.null(model)) return(.scm_calculate("scenarios.robust_budget",list(nominal=nominal,deviations=deviations,
            gamma=gamma,capacity=capacity,model=model), {
        .scm_require(all(vapply(list(nominal,deviations,gamma,capacity),is.null,FALSE)))
        .robust_solve(model)
    }))
    .scm_calculate("scenarios.robust_budget",as.list(environment()),{
        budget <- .q_nonnegative(gamma)
        .scm_require(.q_value(budget) <= length(deviations))
        dev <- lapply(deviations,.q_nonnegative)
        order_ <- order(-vapply(dev,.q_value,0.0),names(dev),method="radix")
        extra <- .q(0)
        adversary <- list()
        for (key in names(dev)[order_]) {
            part <- if (.q_cmp(budget,.q(1)) >= 0) .q(1) else budget
            extra <- .q_plus(extra,.q_mul(part,dev[[key]]))
            budget <- .q_plus(budget,part,-1)
            adversary[[key]] <- .q_text(part)
        }
        total <- .q_plus(.q(nominal),extra)
        slack <- .q_plus(.q(capacity),total,-1)
        list(status=if(slack[1]>=0) "OK" else "VIOLATION", worst_activity=.q_text(total),
             robust_increment=.q_text(extra),slack=.q_text(slack),adversary=adversary)
    })
}

scenarios_stochastic_plan <- function(first_stage=NULL,probabilities=NULL,information_sets=NULL,hindsight=FALSE,material_tree=NULL) {
    if (!is.null(material_tree)) return(.scm_calculate("scenarios.stochastic_plan",as.list(environment()),{
        .scm_require(is.null(first_stage) && is.null(probabilities) && is.null(information_sets) && identical(hindsight,FALSE),"ERR_MATERIAL_TREE")
        if ("risk" %in% names(material_tree)) .sc_tree_risk(material_tree) else .sc_material_tree(material_tree)
    }))
    .scm_calculate("scenarios.stochastic_plan",as.list(environment()),{
        weights <- lapply(probabilities,.q_nonnegative)
        .scm_require(length(weights)>0 && .q_cmp(Reduce(.q_plus,weights),.q(1))==0,"ERR_PROBABILITIES")
        .scm_require(setequal(names(weights),names(information_sets)))
        groups <- split(names(information_sets),unlist(information_sets))
        rows <- .ec_named(first_stage)
        .scm_require(.ec_bool(hindsight))
        totals <- policies <- states_best <- choices <- list()

        for (k in sort(names(rows),method="radix")) {
            row <- rows[[k]]
            .scm_require(setequal(names(row$recourse),names(weights)),"ERR_SCENARIO_COVERAGE")
            total <- .q(row$cost)
            if (hindsight) for (state in names(weights)) for (a in sort(names(row$recourse[[state]]),method="radix")) {
                v <- .q_plus(total,.q(row$recourse[[state]][[a]]))
                if (is.null(states_best[[state]]) || .q_cmp(v,states_best[[state]])<0L) {
                    states_best[[state]] <- v
                    choices[[state]] <- list(first_stage=k,recourse=a)
                }
            }
            policy <- list()
            for (g in names(groups)) {
                states <- groups[[g]]
                common <- Reduce(intersect,lapply(row$recourse[states],names))
                if (!length(common)) break
                values <- stats::setNames(lapply(common,function(action) {
                    vals <- lapply(row$recourse[states],function(r) .q(r[[action]]))
                    .sc_weighted(vals,weights[states])
                }),common)
                action <- .sc_lowest(values)
                total <- .q_plus(total,values[[action]])
                policy[[g]] <- action
            }
            if (length(policy)==length(groups)) {totals[[k]] <- total; policies[[k]] <- policy}
        }
        comparison <- list()
        if (hindsight && setequal(names(states_best),names(weights))) {
            bound <- .sc_weighted(states_best, weights)
            comparison$hindsight <- list(kind="perfect_information_lower_bound",expected_cost=.q_text(bound),state_choices=choices)
        }
        if (!length(totals)) c(list(status="INFEASIBLE",code="ERR_NO_RECOURSE"),comparison)
        else {
            best <- .sc_lowest(totals)
            if (hindsight) comparison$cost_of_information_restriction <- .q_text(.q_plus(totals[[best]],bound,-1))
            c(list(first_stage=best,recourse=policies[[best]],expected_cost=.q_text(totals[[best]])),comparison)
        }
    })
}
