.ec_usage_tco <- function(alternatives,unit,rate,horizon,currency,basis,profile) {
    lower <- .scm_nonnegative(profile$lower)
    upper <- .scm_nonnegative(profile$upper)
    ref <- .scm_nonnegative(profile$reference)
    .scm_require(lower<=ref && ref<=upper,"ERR_USAGE_DOMAIN")
    uom <- .p_id(profile$unit)
    levels <- lapply(profile$scenarios,.scm_nonnegative)
    .scm_require(length(levels)>0 && length(names(levels))==length(levels) &&
        all(unlist(levels)>=lower & unlist(levels)<=upper),"ERR_USAGE_DOMAIN")
    fixed <- function(level) {
        variants <- lapply(alternatives,function(a) {
            a$flows <- lapply(a$flows,function(f) {
                slope <- if(is.null(f$cost_per_usage_unit)) 0 else .scm_num(f$cost_per_usage_unit)
                f$cost <- .scm_num(f$cost)+level*slope
                f$cost_per_usage_unit <- NULL
                f
            })
            a
        })
        economics_lifecycle_tco(variants,unit,rate,horizon,currency,basis)
    }
    reference <- fixed(ref)
    out <- c(list(status=reference$status),reference$value)
    if(reference$status!="OK") {
        if(length(reference$diagnostics)) out$code <- reference$diagnostics[[1L]]$code
        return(out)
    }
    # Accumulate all affine cash flows at a common year, in finite base ten.
    # This leaves exact ties and interval endpoints comparable before division.
    base <- .ec_signed_add(.ec_signed(1),.ec_signed(rate))
    zero <- .ec_signed(0)
    power <- function(year) .ec_compound(base,year)
    options <- .ec_named(alternatives)
    keys <- .p_sort(names(out$present_cost))
    terms <- lapply(options[keys],function(option) {
        life <- option$service_life_years
        starts <- if(is.null(life)) 0 else seq(0,max(horizon-1,0),by=life)
        b <- m <- zero
        for(flow in option$flows) {
            for(year in starts+flow$year) {
                if(year>horizon) next
                weight <- .ec_signed_mul(power(horizon-year),.ec_signed(.ec_flow_fx(flow,currency)))
                b <- .ec_signed_add(b,.ec_signed_mul(weight,.ec_signed(flow$cost)))
                if(!is.null(flow$cost_per_usage_unit))
                    m <- .ec_signed_add(m,.ec_signed_mul(weight,.ec_signed(flow$cost_per_usage_unit)))
            }
        }
        if(!is.null(option$terminal_residual)) b <- .ec_signed_add(b,.ec_signed(option$terminal_residual),-1)
        list(b=b,m=m)
    })
    divisor <- power(horizon)
    scenario <- function(level) {
        costs <- lapply(terms,function(t) .ec_signed_add(t$b,.ec_signed_mul(t$m,.ec_signed(level))))
        best <- Reduce(function(a,b) if(.ec_signed_add(a,b,-1)$sign<=0) a else b,costs)
        winners <- names(costs)[vapply(costs,function(c) .ec_signed_add(c,best,-1)$sign==0,FALSE)]
        list(usage=.scm_text(.scm_num(level)),present_cost=lapply(costs,.ec_signed_ratio,divisor),
             lowest=as.list(winners))
    }
    scenarios <- lapply(profile$scenarios,scenario)
    reference_costs <- scenario(profile$reference)
    out$lowest_cost <- reference_costs$lowest[[1L]]
    out$present_cost <- reference_costs$present_cost
    pairs <- if(length(keys)>1L) utils::combn(keys,2,simplify=FALSE) else list()
    breaks <- lapply(pairs,function(pair) {
        a <- terms[[pair[1L]]]
        z <- terms[[pair[2L]]]
        n <- .ec_signed_add(z$b,a$b,-1)
        d <- .ec_signed_add(a$m,z$m,-1)
        kind <- if(d$sign==0 && n$sign==0) "COINCIDENT" else "NONE"
        if(d$sign!=0) {
            bound <- function(x) d$sign*.ec_signed_add(n,.ec_signed_mul(d,.ec_signed(x)),-1)$sign
            if(bound(profile$lower)>=0 && bound(profile$upper)<=0) kind <- "POINT"
        }
        list(first=pair[1L],second=pair[2L],kind=kind,usage=if(kind=="POINT") .ec_signed_ratio(n,d) else NULL)
    })
    out$usage <- list(unit=uom,lower=.scm_text(lower),upper=.scm_text(upper),reference=.scm_text(ref),
                      scenarios=scenarios,break_even=breaks)
    out
}

.ec_signed <- function(x) {
    negative <- if(is.numeric(x)) x<0 else startsWith(x,"-")
    mag <- .tariff_decimal(if(is.numeric(x)) abs(x) else sub("^[+-]","",x))
    list(sign=if(!any(mag$d)) 0 else if(negative) -1 else 1,mag=mag)
}

.ec_signed_mul <- function(a,b) {
    if(a$sign*b$sign==0) return(.ec_signed(0))
    mag <- .tariff_product(a$mag,b$mag)
    nonzero <- which(mag$d!=0L)
    drop <- min(mag$s,min(nonzero)-1L)
    mag$d <- mag$d[seq.int(drop+1L,max(nonzero))]
    mag$s <- mag$s-drop
    list(sign=a$sign*b$sign,mag=mag)
}

.ec_signed_add <- function(a,b,direction=1) {
    b$sign <- b$sign*direction
    if(a$sign==0) return(b)
    if(b$sign==0) return(a)
    if(a$sign==b$sign) return(list(sign=a$sign,mag=.tariff_sum(a$mag,b$mag)))
    cmp <- .tariff_cmp(a$mag,b$mag)
    if(cmp==0) return(.ec_signed(0))
    if(cmp>0) list(sign=a$sign,mag=.tariff_difference(a$mag,b$mag))
    else list(sign=b$sign,mag=.tariff_difference(b$mag,a$mag))
}

.ec_signed_ratio <- function(a,b) {
    if(a$sign==0) return("0")
    x <- a$mag
    y <- b$mag
    shift <- max(0,length(x$d)-x$s-length(y$d)+y$s+1)
    x$s <- x$s+shift
    # Products may carry high-order zero digits.
    while(.tariff_cmp(x,y)>0) { x$s <- x$s+1; shift <- shift+1 }
    digits <- .tariff_decimal(.service_fraction(x,y))
    digits$s <- digits$s-shift
    if(digits$s<0) {
        digits$d <- c(integer(-digits$s),digits$d)
        digits$s <- 0L
    }
    paste0(if(a$sign*b$sign<0) "-" else "",.tariff_text(digits))
}

.ec_compound <- function(base,year) {
    result <- .ec_signed(1)
    factor <- base
    while(year>0) {
        if(year%%2==1) result <- .ec_signed_mul(result,factor)
        year <- floor(year/2)
        if(year>0) factor <- .ec_signed_mul(factor,factor)
    }
    result
}
