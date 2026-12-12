# A reduced small fraction stays on the ordinary fast path. For large
# intermediate denominators use base-ten integer arithmetic throughout.
.m_nat <- function(d) {
    used <- which(d != 0L)
    list(d=if(length(used)) d[seq_len(max(used))] else 0L,s=0L)
}

.m_divrem <- function(a,b) {
    .scm_require(any(b$d))
    rem <- .m_nat(0L)
    q <- integer(length(a$d))
    multiples <- list(.m_nat(0L))
    for (i in seq_len(9L)) multiples[[i+1L]] <- .tariff_sum(multiples[[i]],b)
    for (i in rev(seq_along(q))) {
        rem <- .m_nat(c(a$d[i],rem$d))
        lo <- 0L
        hi <- 9L
        while (lo<hi) {
            mid <- (lo+hi+1L)%/%2L
            if (.tariff_cmp(rem,multiples[[mid+1L]])>=0) lo <- mid else hi <- mid-1L
        }
        q[i] <- lo
        if(lo) rem <- .tariff_difference(rem,multiples[[lo+1L]])
    }
    list(q=.m_nat(q),r=rem)
}

.m_ratio <- function(n,d,s) {
    if(!any(n$d)) return(.q(0))
    n <- .m_nat(n$d)
    d <- .m_nat(d$d)
    a <- n
    b <- d
    while(any(b$d)) {
        rem <- .m_divrem(a,b)$r
        a <- b
        b <- rem
    }
    if(!identical(a$d,1L)) {
        n <- .m_divrem(n,a)$q
        d <- .m_divrem(d,a)$q
    }
    if(length(n$d)<=15L && length(d$d)<=15L)
        return(.q_reduce(s*as.numeric(.tariff_text(n)),as.numeric(.tariff_text(d))))
    list(n=n,d=d,sign=s)
}

.m_expand <- function(a) {
    if(is.list(a)) return(a)
    list(n=.tariff_decimal(sprintf("%.0f",abs(a[1]))),
         d=.tariff_decimal(sprintf("%.0f",a[2])),sign=sign(a[1]))
}

.m_sign <- function(a) if(is.list(a)) a$sign else sign(a[1])

.m_mul <- function(a,b) {
    if(!is.list(a) && !is.list(b) && max(abs(a))*max(abs(b))<2^52) return(.q_mul(a,b))
    a <- .m_expand(a)
    b <- .m_expand(b)
    .m_ratio(.tariff_product(a$n,b$n),.tariff_product(a$d,b$d),a$sign*b$sign)
}

.m_div <- function(a,b) {
    .scm_require(.m_sign(b)!=0)
    if(!is.list(b)) return(.m_mul(a,.q_reduce(b[2],b[1])))
    .m_mul(a,list(n=b$d,d=b$n,sign=b$sign))
}

.m_plus <- function(a,b,sign=1) {
    if(!is.list(a) && !is.list(b) && max(abs(a))*max(abs(b))<2^51) return(.q_plus(a,b,sign))
    a <- .m_expand(a)
    b <- .m_expand(b)
    lhs <- .tariff_product(a$n,b$d)
    rhs <- .tariff_product(b$n,a$d)
    s <- a$sign
    if(a$sign==b$sign*sign) n <- .tariff_sum(lhs,rhs)
    else if(.tariff_cmp(lhs,rhs)>=0) n <- .tariff_difference(lhs,rhs)
    else {n <- .tariff_difference(rhs,lhs); s <- b$sign*sign}
    .m_ratio(n,.tariff_product(a$d,b$d),s)
}

.m_cmp <- function(a,b) .m_sign(.m_plus(a,b,-1))

.m_ceiling <- function(a) {
    if(!is.list(a)) return(.q(a[1]%/%a[2]+as.integer(a[1]%%a[2]!=0)))
    .scm_require(a$sign>=0)
    parts <- .m_divrem(a$n,a$d)
    q <- parts$q
    if(any(parts$r$d)) q <- .tariff_sum(q,.m_nat(1L))
    .m_ratio(q,.m_nat(1L),1)
}

.m_text <- function(a) {
    if(!is.list(a)) return(.q_text(a))
    parts <- .m_divrem(a$n,a$d)
    digits <- parts$q
    rem <- parts$r
    scale <- 0L
    significant <- if(any(digits$d)) length(digits$d) else 0L
    if(significant>40L) {
        cut <- significant-40L
        first <- digits$d[cut]
        sticky <- any(digits$d[seq_len(cut-1L)]) || any(rem$d)
        kept <- .m_nat(digits$d[-seq_len(cut)])
        if(first>5L || (first==5L && (sticky || kept$d[1]%%2L)))
            kept <- .tariff_sum(kept,.m_nat(1L))
        return(paste0(if(a$sign<0) "-" else "",.tariff_text(kept),strrep("0",cut)))
    }
    while(any(rem$d) && significant<40L) {
        step <- .m_divrem(.m_nat(c(0L,rem$d)),a$d)
        digits <- .m_nat(c(step$q$d[1],digits$d))
        rem <- step$r
        scale <- scale+1L
        if(significant || any(digits$d)) significant <- significant+1L
    }
    cmp <- .tariff_cmp(.tariff_sum(rem,rem),a$d)
    if(cmp>0 || (cmp==0 && digits$d[1]%%2L)) digits <- .tariff_sum(digits,.m_nat(1L))
    digits$s <- scale
    paste0(if(a$sign<0) "-" else "",.tariff_text(digits))
}
