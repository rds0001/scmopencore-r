library(scmopencore)
fit <- demand_forecast_baseline(list(1,NULL,3),2,"moving_average",window=3,missing_policy="skip_missing",
                                observation_periods=c(4,6,8),period_step=2)$value
stopifnot(identical(unlist(fit$forecast),c("2","2")),identical(fit$used_periods,list(list(4L,8L),list(4L,8L))))
stopifnot(demand_forecast_baseline(1:2,1,observation_periods=c(4,6))$value$code=="ERR_IRREGULAR_GRID")
out <- demand_segment(list(kit=list(0,list(qty=9,project_id="refit"),0,3),slow=c(0,0)),list(kit=2,slow=8),
  c(.5,.9),list(),list(x_max=.5,y_max=1),list(adi_cutoff=2,cv2_cutoff=.25))$value$items
stopifnot(out$kit$project_demand$recurring_mean=="0.75",out$kit$variability_class=="Z",
          out$kit$intermittency_class=="lumpy",out$kit$positive_size_cv2=="0.25",is.null(out$slow$intermittency_class))
x <- list(region=list(reference="west",training=c("east","west","east","west","north","south"),future=c("east","west")))
regression <- function(v) demand_fit_regression(matrix(1,6,1),c(8,3,8,3,20,19),matrix(1,2,1),
  c(1,1,1,1,0,1),categorical_features=v,training_cutoff=5)$value
reg <- regression(x)
stopifnot(identical(reg$design$categorical_levels$region,list("west","east")),
          identical(reg$design$feature_names,list("x1","region=east")),is.null(reg$residuals[[5L]]),abs(reg$forecast[[1]]-8)<1e-8)
x$region$future <- c("north","south")
stopifnot(regression(x)$code=="ERR_UNKNOWN_CATEGORY")
fit <- demand_fit_ets(c(14,99),1,3,alpha=.5,initial_level=10,trend="add",damped_trend=TRUE,
                     beta=.25,initial_trend=4,damping_parameter=.5,confidence=.9)$value
stopifnot(fit$level=="13",fit$slope=="2.5",fit$sse=="4",identical(fit$forecast,list("14.25","14.875","15.1875")),
          fit$forecast_variance[[2]]==4*(1+.625^2))
score <- demand_backtest(c(3,0,0),c(0,1),c(1,2),percentage_metrics=TRUE)$value
stopifnot(score$overlap$forecast_pairs==3,score$overlap$repeated_target_periods==1,is.null(score$metrics[["1"]]$mape),
          score$metrics[["1"]]$zero_actuals==2)
fit <- function(at) demand_intermittent(c(1,0),3,"croston",.5,.5,1,1,.5,
  discontinuation=list(effective_period=3,known_at=at))$value$forecast
stopifnot(identical(fit(1),list("1","0","0")),identical(fit(2),list("1","1","1")))
