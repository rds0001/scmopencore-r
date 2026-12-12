.d_rolling_model <- function(history,horizon,pipeline,confidence) {
    .scm_require(is.list(pipeline) && all(names(pipeline) %in% c("model","transform","arguments")),"ERR_FORECAST_PIPELINE")
    family <- pipeline$model
    transform <- .mb_value(pipeline$transform,"identity")
    args <- .mb_value(pipeline$arguments,list())
    allowed <- list(baseline=c("method","window","seasonal_period"),linear_trend=character(),
                    arima=c("order","seasonal_order","deterministic"),
                    ets=c("alpha","initial_level","error","trend","seasonal","seasonal_periods","damped_trend",
                          "bounds","maxiter","initial_trend","beta","damping_parameter","selection"))
    .scm_require(family %in% names(allowed) && is.list(args) && all(names(args) %in% allowed[[family]]),"ERR_FORECAST_PIPELINE")
    .scm_require(transform %in% c("identity","log_median","standardize"),"ERR_TARGET_TRANSFORM")
    center <- 0; scale <- 1
    if(transform=="log_median") {
        .scm_require(all(history>0),"ERR_TARGET_TRANSFORM")
        history <- log(history)
    } else if(transform=="standardize") {
        center <- mean(history); scale <- sqrt(mean((history-center)^2))
        .scm_require(scale>0,"ERR_CONSTANT_TARGET")
        history <- (history-center)/scale
    }
    n <- length(history)
    interval <- .mb_value(confidence,0.95)
    fit <- switch(family,
       baseline=do.call(demand_forecast_baseline,c(list(series=history,horizon=horizon,confidence=confidence),args)),
       arima=do.call(demand_fit_arima,c(list(series=history,training_cutoff=n,horizon=horizon,confidence=interval),args)),
       ets=do.call(demand_fit_ets,c(list(series=history,training_cutoff=n,horizon=horizon,confidence=confidence),args)),
       linear_trend=demand_fit_regression(cbind(1,seq_len(n)-1),history,cbind(1,n+seq_len(horizon)-1),confidence=interval))
    if(fit$status!="OK") return(fit)
    undo <- function(values) {
        v <- vapply(values,.scm_num,0,USE.NAMES=FALSE)
        z <- if(transform=="log_median") exp(v) else center+scale*v
        .scm_require(all(is.finite(z)),"ERR_BACKTRANSFORM_RANGE")
        z
    }
    if(!is.null(confidence)) {
        bands <- fit$value$prediction_intervals
        for(i in 1:2) {
            key <- c("lower","upper")[i]
            vals <- if(!is.null(bands)) lapply(bands,"[[",i) else fit$value[[key]]
            fit$value[[key]] <- undo(vals)
        }
    }
    fit$value$forecast <- undo(fit$value$forecast)
    fit$value$origin_fit <- list(model=family,transform=transform,training_count=n,center=center,scale=scale)
    fit
}
