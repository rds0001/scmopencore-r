# Copyright RiskDataScience GmbH. SPDX-License-Identifier: AGPL-3.0-only

.sc_compare_policy <- function(tab,baseline,information_sets,sense,feasibility) {
    states <- .p_sort(names(tab$weights))
    actions <- .p_sort(names(tab$costs))
    .scm_require(length(sense)==1L && sense %in% c("min","max"))
    .scm_require(length(states)>0 && length(actions)>0 && all(nzchar(c(actions,states))))
    if(is.null(information_sets)) information_sets <- stats::setNames(rep("all",length(states)),states)
    covered <- function(v,ids) !anyDuplicated(names(v)) && setequal(names(v),ids)
    .scm_require(covered(information_sets,states),"ERR_INFORMATION_COVERAGE")
    group <- unname(vapply(information_sets[states],.p_id,""))
    groups <- stats::setNames(lapply(.p_sort(unique(group)),function(g) states[group==g]),.p_sort(unique(group)))
    by_id <- function(ids,fun) stats::setNames(lapply(ids,fun),ids)
    if(is.null(feasibility))
        feasibility <- by_id(actions,function(a) stats::setNames(rep(TRUE,length(states)),states))
    .scm_require(covered(feasibility,actions),"ERR_FEASIBILITY_COVERAGE")
    for(row in feasibility) {
        .scm_require(covered(row,states),"ERR_FEASIBILITY_COVERAGE")
        .scm_require(all(vapply(row,function(v) is.null(v)||identical(v,TRUE)||identical(v,FALSE),FALSE)),
                     "ERR_FEASIBILITY")
    }
    direction <- if(sense=="min") 1 else -1
    choose <- function(partition,hindsight) {
        blocked <- unknown <- character()
        choice <- list()
        for(g in names(partition)) {
            members <- partition[[g]]
            candidates <- actions[vapply(actions,function(a)
                !any(vapply(feasibility[[a]][members],identical,FALSE,FALSE)),FALSE)]
            if(!length(candidates)) {blocked <- c(blocked,g); next}
            obj <- function(a) {
                if(hindsight) tab$costs[[a]][[members[1L]]]
                else .sc_weighted(tab$costs[[a]],tab$weights[members])
            }
            winner <- candidates[1L]
            for(a in candidates[-1L]) if(direction*.q_cmp(obj(a),obj(winner))<0) winner <- a
            if(all(vapply(feasibility[[winner]][members],identical,FALSE,TRUE))) choice[[g]] <- winner
            else unknown <- c(unknown,g)
        }
        status <- if(length(blocked)) "INFEASIBLE" else if(length(unknown)) "UNDETERMINED" else "OK"
        result <- list(status=status,blocked_sets=as.list(blocked),unresolved_sets=as.list(unknown))
        if(status!="OK") return(list(result=result))
        realized <- list()
        for(g in names(partition)) for(s in partition[[g]]) realized[[s]] <- tab$costs[[choice[[g]]]][[s]]
        list(result=result,choice=choice,realized=realized,expected=.sc_weighted(realized,tab$weights))
    }
    ex <- choose(groups,FALSE)
    pi <- choose(by_id(states,identity),TRUE)
    txt <- function(q) if(!is.null(q)) .q_text(q)
    text_map <- function(q) if(!is.null(q)) lapply(q,.q_text)
    oriented <- function(a,b) if(sense=="min") .q_plus(a,b,-1) else .q_plus(b,a,-1)
    benchmark <- c(pi$result,list(benchmark_only=TRUE,best_in_hindsight=pi$choice,
                                by_state=text_map(pi$realized),expected=txt(pi$expected)))
    worst <- gap <- regret <- NULL
    if(!is.null(ex$realized)) worst <- Reduce(function(a,b) if(direction*.q_cmp(a,b)>0) a else b,ex$realized)
    if(!is.null(ex$expected) && !is.null(pi$expected)) {
        regret <- by_id(states,function(s) oriented(ex$realized[[s]],pi$realized[[s]]))
        gap <- oriented(ex$expected,pi$expected)
        .scm_require(all(vapply(regret,function(q) q[1L]>=0,FALSE)) &&
                     .q_cmp(.sc_weighted(regret,tab$weights),gap)==0,"ERR_SOLUTION_CHECK")
    }
    policy <- c(ex$result,list(policy=ex$choice,by_state=text_map(ex$realized),expected=txt(ex$expected),
                        worst=txt(worst),regret_by_state=text_map(regret),expected_regret=txt(gap)))
    base <- if(all(vapply(feasibility[[baseline]],identical,FALSE,TRUE)))
        .sc_weighted(tab$costs[[baseline]],tab$weights)
    status <- if(ex$result$status=="OK") pi$result$status else ex$result$status
    result <- list(status=status,sense=sense,executable=policy,perfect_information=benchmark,
                   information_gap=txt(gap),baseline_expected=txt(base),baseline_improvement=
                   if(!is.null(base) && !is.null(ex$expected)) .q_text(oriented(base,ex$expected)))
    if(status!="OK") result$code <- if(status=="INFEASIBLE") "ERR_NO_EXECUTABLE_POLICY" else "ERR_SCENARIO_FEASIBILITY_UNKNOWN"
    result
}

.sc_holdout <- function(sample,training,actions,policy,baseline) {
    states <- names(sample$information_sets)
    .scm_require(length(states)>0 && !anyDuplicated(states) && !any(states %in% training),"ERR_HOLDOUT_STATES")
    metrics <- sample$metrics
    .scm_require(length(metrics)>0 && !is.null(names(metrics)),"ERR_HOLDOUT_METRIC")
    weights <- sample$probabilities
    if (!is.null(weights)) {
        .scm_require(setequal(names(weights),states) && !anyDuplicated(names(weights)),"ERR_PROBABILITIES")
        weights <- lapply(weights,.q_nonnegative)
        .scm_require(.q_cmp(Reduce(.q_plus,weights),.q(1))==0,"ERR_PROBABILITIES")
    }
    labels <- vapply(sample$information_sets,.p_id,"")
    missing <- .p_sort(setdiff(labels,names(policy)))
    if (length(missing)) return(list(status="UNDETERMINED",unseen_information_sets=as.list(missing)))
    choices <- lapply(labels,function(g) policy[[g]])
    results <- lapply(metrics,function(m) {
        direction <- m$direction
        unit <- .p_id(m$unit)
        .scm_require(length(direction)==1L && direction %in% c("min","max") &&
            setequal(names(m$values),actions) && !anyDuplicated(names(m$values)),"ERR_HOLDOUT_METRIC")
        values <- lapply(m$values,function(row) {
            .scm_require(setequal(names(row),states) && !anyDuplicated(names(row)),"ERR_SCENARIO_COVERAGE")
            lapply(row,.q)
        })
        score <- function(selection) {
            observed <- stats::setNames(lapply(states,function(s) values[[selection[[s]]]][[s]]),states)
            worse <- function(a,b) if (.q_cmp(a,b)*(if(direction=="min") 1 else -1)>0) a else b
            out <- list(by_state=lapply(observed,.q_text),worst=.q_text(Reduce(worse,observed)),
                expected=if(is.null(weights)) NULL else .q_text(.sc_weighted(observed,weights)))
            if (!is.null(m$limit)) {
                limit <- .q(m$limit)
                breached <- .p_sort(names(Filter(function(v) .q_cmp(v,limit)*(if(direction=="min") 1 else -1)>0,observed)))
                out <- c(out,list(violated_states=as.list(breached),violation_probability=if (is.null(weights)) NULL
                    else .q_text(Reduce(.q_plus,weights[breached],init=.q(0)))))
            }
            out
        }
        list(unit=unit,direction=direction,policy=score(choices),baseline=score(stats::setNames(rep(baseline,length(states)),states)))
    })
    list(status="OK",action_by_state=choices,metrics=results,probability_basis=if(is.null(weights)) "missing" else "supplied")
}
