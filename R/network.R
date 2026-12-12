network_min_cost_flow <- function(supply, demand, arcs, detail=FALSE) {
    .scm_calculate("network.min_cost_flow", as.list(environment()), {
        .scm_require(.ec_bool(detail))
        whole <- function(x) {
            .scm_require(is.numeric(x) && length(x) == 1L && is.finite(x) &&
                         x >= 0 && x == floor(x) && x < .Machine$integer.max)
            x
        }
        s <- vapply(supply, whole, 0.0)
        d <- vapply(demand, whole, 0.0)
        .scm_require(sum(s) == sum(d), "ERR_FLOW_BALANCE")
        ids <- vapply(arcs, function(e) .p_id(e$id), "")
        .scm_require(!anyDuplicated(ids), "ERR_ARC_ID")
        arcs <- arcs[order(ids, method = "radix")]
        ids <- sort(ids, method = "radix")
        tail <- vapply(arcs, function(e) .p_id(e$from), "")
        head <- vapply(arcs, function(e) .p_id(e$to), "")
        nodes <- unique(c(names(s), names(d), tail, head))
        net <- stats::setNames(numeric(length(nodes)), nodes)
        net[names(s)] <- -s
        net[names(d)] <- net[names(d)] + d
        n <- length(arcs)
        out <- if (!n) {
            .scm_require(all(net == 0), "ERR_INFEASIBLE_FLOW")
            list(flow = stats::setNames(list(), character()), cost = "0")
        } else {
            incidence <- matrix(0, nrow = length(nodes), ncol = n)
            for (j in seq_len(n)) {
                incidence[match(tail[j], nodes), j] <- -1
                k <- match(head[j], nodes)
                incidence[k, j] <- incidence[k, j] + 1
            }
            cap <- vapply(arcs, function(e) whole(e$capacity), 0.0)
            lower <- vapply(arcs,function(e) {
                if (!"lower" %in% names(e)) return(0)
                v <- e$lower
                .scm_require(is.numeric(v) && length(v)==1L && is.finite(v) &&
                             v==floor(v) && v>=0 && v<=e$capacity,"ERR_FLOW_BOUNDS")
                v
            },0)
            decimals <- lapply(arcs, function(e) .q(e$cost))
            scale <- Reduce(function(a,b) .q_int(a/.p_gcd(a,b)*b),
                            vapply(decimals, function(v) unname(v[2L]), 0.0), init = 1)
            costs <- vapply(decimals, function(v) .q_int(v[1] * (scale/v[2])), 0.0)
            .scm_require(sum(abs(costs)*cap) < 2^50, "ERR_NUMERIC_RANGE")
            constraints <- rbind(incidence, diag(n))
            direction <- c(rep("=", length(net)), rep("<=", n))
            rhs <- c(net, cap)
            positive <- which(lower>0)
            if (length(positive)) {
                constraints <- rbind(constraints,diag(n)[positive,,drop=FALSE])
                direction <- c(direction,rep(">=",length(positive)))
                rhs <- c(rhs,lower[positive])
            }
            # Fix the cost optimum before lexicographically minimising arc flows.
            solve_tier <- function(obj) {
                fit <- lpSolve::lp("min", obj, constraints, direction, rhs, all.int = TRUE)
                if (fit$status == 2L) .scm_fail("ERR_INFEASIBLE_FLOW")
                .scm_require(fit$status == 0L, "ERR_SOLVER_STATUS")
                flow <- round(fit$solution)
                .scm_require(all(abs(flow-fit$solution) < 1e-7) &&
                    all(flow >= lower & flow <= cap) && all(as.vector(incidence %*% flow) == net),
                    "ERR_SOLUTION_CHECK")
                flow
            }
            flow <- solve_tier(costs)
            optimum <- sum(costs * flow)
            constraints <- rbind(constraints, costs)
            direction <- c(direction, "=")
            rhs <- c(rhs, optimum)
            for (j in seq_len(n)) {
                obj <- numeric(n)
                obj[j] <- 1
                flow <- solve_tier(obj)
                .scm_require(sum(costs*flow) == optimum, "ERR_SOLUTION_CHECK")
                constraints <- rbind(constraints, obj)
                direction <- c(direction, "=")
                rhs <- c(rhs, flow[j])
            }
            .scm_require(all((constraints %*% flow)[direction == "="] == rhs[direction == "="]),
                         "ERR_SOLUTION_CHECK")
            list(flow = stats::setNames(as.list(as.integer(flow)), ids), cost = .scm_text(optimum/scale))
        }
        if(detail) {
            potential <- stats::setNames(numeric(length(nodes)),nodes)
            inflow <- outflow <- potential
            source <- destination <- character()
            prices <- numeric()
            edges <- list()
            if(!n) scale <- 1
            for(i in seq_len(n)) {
                u <- tail[i]; v <- head[i]
                outflow[u] <- outflow[u]+flow[i]
                inflow[v] <- inflow[v]+flow[i]
                for(side in c("forward","reverse")) {
                    forward <- side=="forward"
                    room <- if(forward) cap[i]-flow[i] else flow[i]-lower[i]
                    if(!room) next
                    source <- c(source,if(forward) u else v)
                    destination <- c(destination,if(forward) v else u)
                    prices <- c(prices,if(forward) costs[i] else -costs[i])
                    edges[[length(edges)+1L]] <- list(id=ids[[i]],direction=side,capacity=unname(room))
                }
            }
            for(iteration in seq_len(max(0L,length(nodes)-1L))) {
                changed <- FALSE
                for(i in seq_along(edges)) {
                    dist <- potential[source[i]]+prices[i]
                    if(dist<potential[destination[i]]) {
                        potential[destination[i]] <- dist
                        changed <- TRUE
                    }
                }
                if(!changed) break
            }
            for(i in seq_along(edges)) {
                reduced <- prices[i]+potential[source[i]]-potential[destination[i]]
                .scm_require(reduced>=0,"ERR_SOLUTION_CHECK")
                edges[[i]]$reduced_cost <- .q_text(.q_reduce(reduced,scale))
            }
            out$potentials <- lapply(as.list(potential),function(x) .q_text(.q_reduce(x,scale)))
            out$residual_arcs <- edges
            out$node_balance <- stats::setNames(lapply(nodes,function(k)
                list(supply=if(k %in% names(s)) s[[k]] else 0,demand=if(k %in% names(d)) d[[k]] else 0,
                     inflow=inflow[[k]],outflow=outflow[[k]],unmet=0)),as.character(nodes))
        }
        out
    }, limits = "Single commodity with integer capacities and balanced external flows.")
}
