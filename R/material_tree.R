# Signed decimal operations for finite stock, cash, and path probabilities.
# Reuse the decimal digit arithmetic used for tariff and CVaR amounts.
.mt_parse <- function(x) {
    .scm_require(length(x)==1L && (is.numeric(x) || is.character(x)) && !is.na(x))
    negative <- if(is.numeric(x)) x<0 else startsWith(x,"-")
    mag <- .tariff_decimal(if(is.numeric(x)) abs(x) else sub("^[+-]","",x))
    mag$negative <- negative && any(mag$d)
    mag
}
.mt_pos <- function(x) {
    v <- .mt_parse(x)
    .scm_require(!v$negative)
    v
}
.mt_cmp <- function(x,y) {
    if (x$negative!=y$negative) return(if(x$negative) -1 else 1)
    .tariff_cmp(x,y)*(if(x$negative) -1 else 1)
}
.mt_add <- function(x,y,sign=1) {
    yn <- xor(y$negative,sign<0)
    cmp <- .tariff_cmp(x,y)
    if (x$negative==yn) {
        z <- .tariff_sum(x,y)
        negative <- yn
    } else if (cmp>=0) {
        z <- .tariff_difference(x,y)
        negative <- x$negative
    } else {
        z <- .tariff_difference(y,x)
        negative <- yn
    }
    z$negative <- negative && any(z$d)
    z
}
.mt_mul <- function(x,y) {
    z <- .tariff_product(x,y)
    z$negative <- xor(x$negative,y$negative) && any(z$d)
    z
}
.mt_div <- function(x,y) {
    .scm_require(any(y$d))
    z <- .tariff_decimal(.cvar_ratio(x,y))
    z$negative <- xor(x$negative,y$negative) && any(z$d)
    z
}
.mt_text <- function(x) paste0(if(x$negative) "-" else "",.tariff_text(x))

# Finite observable material tree. Each node represents one information history.
.sc_material_tree <- function(model) {
    nodes <- .ec_named(model$nodes)
    materials <- .p_sort(names(model$opening_stock))
    .scm_require(length(materials)>0 && !anyDuplicated(materials) && all(nzchar(materials)),"ERR_MATERIAL_TREE")
    vectorize <- function(data) {
        .scm_require(all(names(data) %in% materials) && !anyDuplicated(names(data)),"ERR_MATERIAL_TREE")
        stats::setNames(lapply(materials,function(m) {
            v <- data[[m]]
            if (is.null(v)) .mt_parse(0) else .mt_pos(v)
        }),materials)
    }
    root <- .p_id(model$root)
    .scm_require(root %in% names(nodes),"ERR_MATERIAL_TREE")
    parents <- character()
    rows <- list()
    for (k in names(nodes)) {
        n <- nodes[[k]]
        edges <- lapply(n$children,.mt_pos)
        if(length(edges)) .scm_require(.mt_cmp(Reduce(.mt_add,edges),.mt_parse(1))==0,"ERR_PROBABILITIES")
        .scm_require(length(names(edges))==length(edges) && !anyDuplicated(names(edges)) &&
            all(names(edges) %in% names(nodes)) && !any(names(edges) %in% c(root,parents)) &&
            (!length(edges) || is.null(n$terminal_min)),"ERR_MATERIAL_TREE")
        parents <- c(parents,names(edges))
        actions <- lapply(.ec_named(n$actions),function(a) list(cost=.mt_parse(a$cost),use=vectorize(a$consume),yield=vectorize(a$produce)))
        rows[[k]] <- list(edges=edges,actions=actions,receipts=vectorize(n$receipts),minimum=vectorize(n$terminal_min))
    }
    seen <- character()
    visit <- function(k) {
        .scm_require(!(k %in% seen),"ERR_MATERIAL_TREE")
        seen <<- c(seen,k)
        for (c in names(rows[[k]]$edges)) visit(c)
    }
    visit(root)
    .scm_require(setequal(seen,names(nodes)),"ERR_MATERIAL_TREE")
    memo <- new.env(parent=emptyenv())
    best <- function(k,stock) {
        # The serialized key retains node identity and exact reduced stock fractions.
        key <- digest::digest(list(k,stock),algo="sha256")
        if (exists(key,envir=memo,inherits=FALSE)) return(memo[[key]])
        row <- rows[[k]]
        available <- Map(.mt_add,stock,row$receipts)
        winner <- NULL
        for (id in .p_sort(names(row$actions))) {
            a <- row$actions[[id]]
            if(any(unlist(Map(.mt_cmp,available,a$use))<0)) next
            close <- Map(function(v,u,y) .mt_add(.mt_add(v,u,-1),y),available,a$use,a$yield)
            if(any(unlist(Map(.mt_cmp,close,row$minimum))<0)) next
            total <- a$cost
            feasible <- TRUE
            for (c in names(row$edges)) {
                child <- best(c,close)
                if (is.null(child)) {feasible <- FALSE; break}
                total <- .mt_add(total,.mt_mul(row$edges[[c]],child$total))
            }
            if (feasible && (is.null(winner) || .mt_cmp(total,winner$total)<0))
                winner <- list(total=total,action=id,close=close)
        }
        assign(key,winner,envir=memo)
        winner
    }
    stock <- vectorize(model$opening_stock)
    chosen <- best(root,stock)
    if (is.null(chosen)) return(list(status="INFEASIBLE",code="ERR_NO_RECOURSE"))
    ledger <- list()
    replay <- function(k,stock) {
        w <- best(k,stock)
        ledger[[k]] <<- list(action=w$action,cost_to_go=.mt_text(w$total),
            opening=lapply(stock,.mt_text),closing=lapply(w$close,.mt_text))
        for (c in names(rows[[k]]$edges)) replay(c,w$close)
    }
    replay(root,stock)
    list(expected_cost=.mt_text(chosen$total),nodes=ledger)
}

.sc_tree_risk <- function(model) {
    base <- .sc_material_tree(model)
    if (identical(base$status,"INFEASIBLE")) return(base)
    risk <- model$risk
    .scm_require(is.list(risk) && all(names(risk) %in% c("alpha","tail_weight","service_min","max_violation_probability")),"ERR_TREE_RISK")
    alpha <- .mt_pos(risk$alpha)
    weight <- .mt_pos(risk$tail_weight)
    one <- .mt_parse(1)
    .scm_require(.mt_cmp(alpha,one)<0 && .mt_cmp(weight,one)<=0,"ERR_TREE_RISK")
    nodes <- .ec_named(model$nodes)
    keys <- .p_sort(names(nodes))
    leaves <- names(Filter(function(n) !length(n$children),nodes))
    targets <- risk$service_min
    cap <- if (is.null(risk$max_violation_probability)) one else .mt_pos(risk$max_violation_probability)
    .scm_require((length(targets)>0)==!is.null(risk$max_violation_probability) && .mt_cmp(cap,one)<=0 &&
        all(names(targets) %in% leaves),"ERR_TREE_RISK")
    targets <- lapply(targets,function(r) {
        .scm_require(length(r)>0 && all(names(r) %in% names(model$opening_stock)),"ERR_TREE_RISK")
        lapply(r,.mt_pos)
    })
    options <- lapply(nodes[keys],function(n) {
        a <- .ec_named(n$actions)
        a[.p_sort(names(a))]
    })
    count <- prod(lengths(options))
    .scm_require(count<=100000,"ERR_POLICY_ENUMERATION_LIMIT")
    best_score <- best_mean <- winner <- NULL
    evaluate <- function(policy) {
        restricted <- model
        restricted$nodes <- lapply(keys,function(k) {
            n <- nodes[[k]]
            n$actions <- list(policy[[k]])
            n
        })
        result <- .sc_material_tree(restricted)
        if (identical(result$status,"INFEASIBLE")) return(NULL)
        paths <- list()
        breach <- .mt_parse(0)
        walk <- function(k,p,total) {
            total <- .mt_add(total,.mt_parse(policy[[k]]$cost))
            if (k %in% leaves) {
                miss <- any(vapply(names(targets[[k]]),function(m)
                    .mt_cmp(.mt_parse(result$nodes[[k]]$closing[[m]]),targets[[k]][[m]])<0,FALSE))
                if (miss) breach <<- .mt_add(breach,p)
                paths[[length(paths)+1L]] <<- list(cost=total,prob=p)
            } else {
                for (c in names(nodes[[k]]$children))
                    walk(c,.mt_mul(p,.mt_parse(nodes[[k]]$children[[c]])),total)
            }
        }
        walk(model$root,one,.mt_parse(0))
        if (.mt_cmp(breach,cap)>0) return(NULL)
        # Discrete CVaR is the minimum over loss support thresholds of
        # eta + expected positive excess / (1 - alpha).
        tail_mass <- .mt_add(one,alpha,-1)
        tail_numerator <- NULL
        for (pt in paths) {
            eta <- pt$cost
            excess <- .mt_parse(0)
            for (p in paths) if (.mt_cmp(p$cost,eta)>0)
                excess <- .mt_add(excess,.mt_mul(p$prob,.mt_add(p$cost,eta,-1)))
            candidate <- .mt_add(.mt_mul(eta,tail_mass),excess)
            if (is.null(tail_numerator) || .mt_cmp(candidate,tail_numerator)<0) tail_numerator <- candidate
        }
        mean <- .mt_parse(result$expected_cost)
        score <- .mt_add(.mt_mul(tail_mass,.mt_mul(.mt_add(one,weight,-1),mean)),.mt_mul(weight,tail_numerator))
        if (is.null(winner) || .mt_cmp(score,best_score)<0 || (.mt_cmp(score,best_score)==0 && .mt_cmp(mean,best_mean)<0)) {
            best_score <<- score
            best_mean <<- mean
            winner <<- c(result,list(objective=.mt_text(.mt_div(score,tail_mass)),cvar=.mt_text(.mt_div(tail_numerator,tail_mass)),
                service_violation_probability=.mt_text(breach),policy_combinations=as.integer(count)))
        }
    }
    enumerate <- function(i,policy) {
        if (i>length(keys)) return(evaluate(policy))
        k <- keys[[i]]
        for (a in options[[k]]) {
            policy[[k]] <- a
            enumerate(i+1L,policy)
        }
    }
    enumerate(1L,list())
    if (is.null(winner)) list(status="INFEASIBLE",code="ERR_NO_RECOURSE") else winner
}
