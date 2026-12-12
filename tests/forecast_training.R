library(scmopencore)
bounds <- list(smoothing_level=c(.5,.5), smoothing_seasonal=c(.05,.48), initial_level=c(10,10),
               initial_seasonal.0=c(2,2), initial_seasonal.1=c(0,0))
w <- demand_fit_ets(c(12,12,12,13,12,14),4,2,seasonal='add',seasonal_periods=2,
                    bounds=bounds,score_holdout=TRUE)
stopifnot(w$status=='OK',abs(w$value$parameters$smoothing_seasonal-7/16)<1e-5,
          abs(w$value$holdout$mae-.65625)<1e-5)
a <- demand_fit_arima(c(2,5,4,-999),3,1,training_artifact=TRUE)$value$training
stopifnot(identical(unlist(a$effective_indices),1:2),identical(unlist(a$differenced_target),c(3,-1)),
          identical(a$differenced_design,list(list(),list())))
