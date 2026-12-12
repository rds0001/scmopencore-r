library(scmopencore)
season <- demand_forecast_baseline(list(2, 4, NULL, 5), 3L, "seasonal_naive", seasonal_period = 2L,
                                   missing_policy = "skip_missing")
stopifnot(identical(season$value$forecast, list("2","5","2")))
segment <- demand_segment(list(a = list(2, list(qty = 10, stockout = TRUE), NULL),
                               b = c(0,2)), list(a = 5, b = 1), c(.8,.95), list(b = "critical"))
stopifnot(segment$value$items$a$abc == "A", segment$value$items$a$censored == 1L,
          segment$value$items$b$mean == "1", segment$value$items$b$cv == "1")
size <- demand_intermittent(c(0,0), 2L, "tsb", .5, .5, 8, 2, .5)
stopifnot(identical(size$value$forecast, list("1","1")))
fit <- demand_fit_ets(c(2,4,50), 2L, 1L, .5, 2)
stopifnot(fit$value$level == "3", fit$value$sse == "4")
walk <- demand_fit_arima(c(1,2,4,999), 3L, 2L)
stopifnot(identical(walk$value$forecast, list(4,4)), walk$value$innovation_variance == 2.5)
r <- demand_fit_regression(cbind(1, 0:4), c(3,5,7,9,11), matrix(c(1,6),ncol = 2), confidence = .95)
stopifnot(abs(r$value$forecast[[1]] - 15) < 1e-8, r$value$rank == 2L)
bad <- demand_fit_regression(cbind(1:4,1:4), 1:4, matrix(c(1,1),ncol = 2))
stopifnot(bad$value$code == "ERR_RANK_DEFICIENT")
h <- rbind(c(1,1), c(1,0), c(0,1))
reconciled <- demand_reconcile(c(10,4,3), h)
stopifnot(isTRUE(all.equal(unlist(reconciled$value$forecast), c(9,5,4))))
nn <- demand_reconcile(c(2,-4,4), h, nonnegative = TRUE)
stopifnot(isTRUE(all.equal(unlist(nn$value$bottom), c(0,3), tolerance = 1e-6)))
b <- demand_backtest(c(1,3,6,9), c(1L,2L), 1L)
stopifnot(b$value$metrics[["1"]]$mae == "3", b$value$metrics[["1"]]$bias == "-3")
world <- list(id = "s", weight = 1, selected = "bid")
o <- list(id = "bid", material = "M", qty = 4, group = "g")
q <- demand_offer_scenarios(list(o), list(world), list(list(id = "firm", material = "M", qty = 2)))
stopifnot(q$value$scenarios[[1]]$demand$M == "6")
res <- demand_reservation_value(list(list(id = "s", weight = 1, demand = 8, unit_margin = 7,
                                          displacement_per_unit = 2)), 5, 4, 10, 1)
stopifnot(res$value$expected_net_benefit == "2")
# The first eight observations fix an independent additive-error level-fit reference.
training <- c(8,10,7,9,10,8,11,12,100000)
estimated <- demand_fit_ets(training,8L,2L)
stopifnot(estimated$value$converged,abs(estimated$value$forecast[[1L]]-9.375)<.001,
          abs(estimated$value$sse-19.87698712)<1e-4)
# Constrained season and trend states give direct, reproducible forecast updates.
constraints <- list(smoothing_level=c(.4,.4),smoothing_trend=c(.1,.1),
                    smoothing_seasonal=c(.2,.2),initial_level=c(10,10),
                    initial_trend=c(1,1),initial_seasonal.0=c(2,2),initial_seasonal.1=c(0,0))
fixed <- demand_fit_ets(c(11,14,13,16),4L,2L,trend="add",seasonal="add",seasonal_periods=2L,bounds=constraints)
stopifnot(fixed$value$converged,identical(fixed$value$forecast,list(15,18)),fixed$value$sse==0)
stopifnot(demand_fit_ets(c(0,2,7),3L,1L,error="mul")$status=="ERROR")
errs <- rbind(c(0,0,1),c(1,2,-1),c(0,-1,2),c(-1,1,-2))
shrunk <- demand_reconcile(c(10,4,3),h,"mint_shrink",error_samples=errs,shrinkage=1)
weighted <- demand_reconcile(c(10,4,3),h,"wls",covariance=diag(diag(stats::cov(errs))))
stopifnot(shrunk$status=="OK",shrunk$value$shrinkage==1,
          isTRUE(all.equal(shrunk$value$bottom,weighted$value$bottom)))
xreg <- matrix(c(-3,-2,-1,0,1,2,3),ncol=1)
noise <- c(1,-1,0,0,0,-1,1)
external <- demand_fit_arima(as.numeric(8+2*xreg)+noise,7L,1L,order=c(0L,0L,0L),
                  deterministic="constant",xreg=xreg,future_xreg=matrix(4,ncol=1))
stopifnot(external$status=="OK",abs(external$value$forecast[[1L]]-16)<1e-5,
          abs(external$value$parameters$x1-2)<1e-5)
no_design <- demand_fit_arima(1:10,10L,1L,deterministic="constant")
stopifnot(no_design$status=="ERROR",no_design$value$code=="ERR_RANK_DEFICIENT")
vintages <- list(list(period=0L,known_at=0L,value=1),list(period=1L,known_at=1L,value=2),
                 list(period=1L,known_at=2L,value=20))
bands <- list(list(origin=1L,horizon=1L,known_at=1L,quantiles=list("0.1"=1,"0.9"=3)))
scored <- demand_backtest(c(1,20,4),1L,1L,observation_vintages=vintages,predictive_quantiles=bands,interval=c(.1,.9))
stopifnot(scored$value$predictions[[1L]]$forecast=="2",scored$value$metrics[["1"]]$pinball[["0.1"]]=="0.3",
          scored$value$metrics[["1"]]$interval_coverage=="0")
bands[[1L]]$known_at <- 2L
stopifnot(demand_backtest(c(1,20,4),1L,1L,predictive_quantiles=bands)$value$code=="ERR_FORECAST_VINTAGE")
intervals <- demand_forecast_baseline(c(3,10,5,12,7,14),3L,"seasonal_naive",
                                      seasonal_period=2L,confidence=.95)
stopifnot(intervals$value$degrees_of_freedom==4L,intervals$value$innovation_variance==4,
          identical(intervals$value$forecast_variance,list(4,4,8)))
ci <- demand_forecast_baseline(c(2,3),2L,confidence=.95,innovation_sd=2)
stopifnot(abs(ci$value$lower[[1L]]-(3-2*stats::qnorm(.975)))<1e-10)
coverage <- demand_backtest(c(1,2,3,4),2L,1L,forecast_confidence=.95)
stopifnot(coverage$status=="OK",coverage$value$metrics[["1"]]$interval_coverage=="1")
ses_intervals <- demand_fit_ets(c(2,4,50),2L,3L,.5,2,confidence=.9)
stopifnot(ses_intervals$value$innovation_variance==2,
          identical(ses_intervals$value$forecast_variance,list(2,2.5,3)),
          ses_intervals$value$interval_method=="fixed_student_t")
estimated_ci <- demand_fit_ets(training,8L,3L,confidence=.9)
stopifnot(estimated_ci$value$interval_method=="conditional_gaussian",
          abs(estimated_ci$value$innovation_variance*8-estimated_ci$value$sse)<1e-8)
policy <- list(opening_stock=1,underage_cost=1,overage_cost=1,lot_multiple=2,minimum_order=0)
priced <- demand_backtest(c(1,2,3,7,5),2L,c(1L,2L),inventory_policy=policy)
stopifnot(priced$value$predictions[[1L]]$inventory_decision$order_qty=="2",
          priced$value$metrics[["1"]]$mean_inventory_cost=="4",
          priced$value$predictions[[2L]]$inventory_decision$actual_demand=="12",
          priced$value$metrics[["2"]]$mean_inventory_cost=="5")


features <- list(feature_names=c("intercept","load"),as_of=4L,training_known_at=c(0L,1L,2L,3L,7L),
                 future_known_at=4L,future_source="scenario",scenario_id="demand-high")
x <- cbind(1,c(0,1,2,99,5000))
valid <- demand_fit_regression(x,c(2,5,8,90,120),matrix(c(1,4),nrow=1),weights=c(1,2,1,0,1),
                               training_cutoff=4L,design_contract=features,standardize="load")
stopifnot(valid$status=="OK",abs(valid$value$forecast[[1L]]-14)<1e-8,
          abs(valid$value$design$standardization$load$center-1)<1e-8)
features$future_known_at <- 5L
late <- demand_fit_regression(x,c(2,5,8,90,120),matrix(c(1,4),nrow=1),
                              training_cutoff=4L,design_contract=features)
stopifnot(late$value$code=="ERR_FUTURE_FEATURE")
logged <- demand_fit_regression(matrix(1,3,1),exp(1:3),matrix(1),target_transform="log",
                                backtransform="lognormal_mean")
stopifnot(logged$status=="OK",abs(logged$value$forecast[[1L]]-exp(2.5))<1e-8)
