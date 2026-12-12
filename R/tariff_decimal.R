# Finite, nonnegative base-10 quantities. Digits are least significant first.
.tariff_decimal <- function(x) {
    if (is.numeric(x)) {
        .scm_require(length(x)==1L && is.finite(x) && x>=0 && abs(x)<2^53,"ERR_NUMERIC_RANGE")
        x <- if(x==trunc(x)) sprintf("%.0f",x) else format(x,digits=15L,scientific=FALSE,trim=TRUE)
    }
    if (is.character(x) && length(x)==1L && !is.na(x) && grepl("^-0+([.]0+)?$",x)) x <- "0"
    .scm_require(is.character(x) && length(x)==1L && !is.na(x) && grepl("^[+]?[0-9]+([.][0-9]+)?$",x))
    parts <- strsplit(sub("^[+]","",x),".",fixed=TRUE)[[1L]]
    fraction <- if(length(parts)==2L) sub("0+$","",parts[2L]) else ""
    digits <- sub("^0+","",paste0(parts[1L],fraction))
    list(d=if(nzchar(digits)) rev(utf8ToInt(digits)-48L) else 0L,s=nchar(fraction))
}

.tariff_align <- function(x, scale, size) {
    left <- scale-x$s
    c(integer(left),x$d,integer(size-left-length(x$d)))
}

.tariff_cmp <- function(x,y) {
    scale <- max(x$s,y$s)
    n <- max(length(x$d)+scale-x$s,length(y$d)+scale-y$s)
    diff <- .tariff_align(x,scale,n)-.tariff_align(y,scale,n)
    indices <- which(diff!=0L)
    if(length(indices)) sign(diff[max(indices)]) else 0
}

.tariff_sum <- function(x,y) {
    scale <- max(x$s,y$s)
    n <- max(length(x$d)+scale-x$s,length(y$d)+scale-y$s)
    d <- c(.tariff_align(x,scale,n)+.tariff_align(y,scale,n),0L)
    for(i in seq_len(n)) {
        d[i+1L] <- d[i+1L]+d[i]%/%10L
        d[i] <- d[i]%%10L
    }
    if (d[n+1L]==0L) d <- d[seq_len(n)]
    list(d=d,s=scale)
}

.tariff_difference <- function(x,y) {
    scale <- max(x$s,y$s)
    n <- max(length(x$d)+scale-x$s,length(y$d)+scale-y$s)
    d <- .tariff_align(x,scale,n)-.tariff_align(y,scale,n)
    for(i in seq_len(n)) {
        if(d[i]<0L) {
            .scm_require(i<n,"ERR_NEGATIVE_FULFILLMENT")
            d[i] <- d[i]+10L
            d[i+1L] <- d[i+1L]-1L
        }
    }
    last <- which(d != 0L)
    list(d=if(length(last)) d[seq_len(max(last))] else 0L,s=scale)
}

# Round a fraction between zero and one to 40 significant digits, ties to even.
.service_fraction <- function(part,total) {
    if (!any(total$d)) return(NULL)
    if (!any(part$d)) return("0")
    cmp <- .tariff_cmp(part,total)
    if (cmp==0) return("1")
    .scm_require(cmp<0)
    digits <- integer()
    significant <- 0L
    while (any(part$d) && significant<40L) {
        part$d <- c(0L,part$d)
        digit <- 0L
        while (.tariff_cmp(part,total)>=0) {
            part <- .tariff_difference(part,total)
            digit <- digit+1L
        }
        digits <- c(digits,digit)
        if (significant || digit) significant <- significant+1L
    }
    out <- list(s=length(digits),d=rev(digits))
    mid <- .tariff_cmp(.tariff_sum(part,part),total)
    if (mid>0 || (mid==0 && out$d[1]%%2L)) out <- .tariff_sum(out,list(s=out$s,d=1L))
    .tariff_text(out)
}

.tariff_product <- function(x,y) {
    d <- integer(length(x$d)+length(y$d))
    for (i in seq_along(x$d)) {
        carry <- 0L
        for(j in seq_along(y$d)) {
            k <- i+j-1L
            v <- d[k]+x$d[i]*y$d[j]+carry
            d[k] <- v%%10L
            carry <- v%/%10L
        }
        d[i+length(y$d)] <- carry
    }
    list(d=d,s=x$s+y$s)
}

.tariff_text <- function(x) {
    d <- c(x$d,integer(max(0L,x$s+1L-length(x$d))))
    whole <- sub("^0+","",paste0(rev(d[seq.int(x$s+1L,length(d))]),collapse=""))
    if(!nzchar(whole)) whole <- "0"
    fraction <- sub("0+$","",paste0(rev(d[seq_len(x$s)]),collapse=""))
    if(nzchar(fraction)) paste0(whole,".",fraction) else whole
}
