# Plan recurring spares separately from a one-off refit and a known end of sales.
history <- list(spare=list(0,2,list(qty=10,project_id="refit"),0))
item <- scmopencore::demand_segment(history,list(spare=5),c(.75,.95),list(spare="essential"),
  variability_policy=list(x_max=.5,y_max=1),intermittency_policy=list(adi_cutoff=1.5,cv2_cutoff=.4))$value$items$spare
print(item$project_demand)
print(item$intermittency_class)
fit <- scmopencore::demand_intermittent(c(0,2,0,0),4,"tsb",.5,.5,2,2,.5,
  discontinuation=list(effective_period=6,known_at=3))
print(fit$value$forecast)
score <- scmopencore::demand_backtest(c(1,2,0,4),c(0,1,2),c(1,2),percentage_metrics=TRUE)
print(score$value$metrics)
print(score$value$overlap)
