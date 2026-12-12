# Reduced fractions using exactly representable base-R integers in doubles.
# Check every product before use. Reject inputs exceeding the arithmetic range.
.q_int <- function(n) {
    .scm_require(is.finite(n) && abs(n) < 2^53 && n == trunc(n), "ERR_NUMERIC_RANGE")
    n
}

.q_reduce <- function(n, d) {
    .q_int(n)
    .q_int(d)
    .scm_require(d != 0)
    common <- .p_gcd(abs(n), abs(d))
    c(n = unname(n / common * sign(d)), d = unname(abs(d) / common))
}

.q <- function(x) {
    if (is.numeric(x)) {
        .scm_require(length(x) == 1L && is.finite(x))
        x <- if(x==trunc(x)) sprintf("%.0f",x) else format(x,digits=15,scientific=FALSE,trim=TRUE)
    }
    .scm_require(is.character(x) && length(x) == 1L && !is.na(x) &&
                 grepl("^[+-]?[0-9]+([.][0-9]+)?$", x))
    parts <- strsplit(sub("^[+-]", "", x), ".", fixed = TRUE)[[1L]]
    fraction <- if (length(parts) == 2) sub("0+$", "", parts[2]) else ""
    n <- as.numeric(paste0(parts[1], fraction))
    .q_reduce(if (startsWith(x, "-")) -n else n, 10^nchar(fraction))
}

.q_mul <- function(a, b) {
    g <- .p_gcd(abs(a[1]), b[2])
    h <- .p_gcd(abs(b[1]), a[2])
    .q_reduce((a[1]/g) * (b[1]/h), (a[2]/h) * (b[2]/g))
}

.q_plus <- function(a, b, sign = 1) {
    g <- .p_gcd(a[2], b[2])
    n <- .q_int(a[1] * (b[2]/g)) + sign * .q_int(b[1] * (a[2]/g))
    .q_reduce(n, a[2] * (b[2]/g))
}

.q_div <- function(a, b) .q_mul(a, .q_reduce(b[2], b[1]))
.q_cmp <- function(a, b) sign(.q_plus(a, b, -1)[1])
.q_value <- function(a) unname(a[1]/a[2])
.q_text <- function(a) {
    # Long division without ever multiplying a potentially 53-bit remainder by ten.
    n <- unname(abs(a[1]))
    d <- unname(a[2])
    whole <- floor(n/d)
    remainder <- n-whole*d
    integer_text <- sprintf("%.0f",whole)
    digits <- integer()
    significant <- if(whole==0) 0L else nchar(integer_text)
    while(remainder>0 && significant<40L) {
        next_remainder <- 0
        digit <- 0L
        for(i in seq_len(10L)) {
            if(next_remainder>=d-remainder) {
                next_remainder <- next_remainder-(d-remainder)
                digit <- digit+1L
            } else next_remainder <- next_remainder+remainder
        }
        digits <- c(digits,digit)
        if(significant>0L || digit>0L) significant <- significant+1L
        remainder <- next_remainder
    }
    # Round recurring rational output to 40 significant digits, ties to even.
    last <- length(digits)
    if(remainder>0 && (remainder>d-remainder ||
                        (remainder==d-remainder && digits[last]%%2L==1L))) {
        i <- last
        while(i>0L && digits[i]==9L) {digits[i] <- 0L; i <- i-1L}
        if(i>0L) digits[i] <- digits[i]+1L else integer_text <- sprintf("%.0f",whole+1)
    }
    fraction <- sub("0+$","",paste(digits,collapse=""))
    paste0(if(a[1]<0) "-" else "",integer_text,if(nzchar(fraction)) "." else "",fraction)
}
.q_nonnegative <- function(x) {
    ans <- .q(x)
    .scm_require(ans[1] >= 0)
    ans
}
