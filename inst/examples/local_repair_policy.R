# Compare identical dated conditions, monetary rates and service commitments in W04.
world <- scmopencore::reference_world('W04')
i <- which(vapply(world$installed_assets,function(x) x$id=='ASSET-0602',FALSE))
world$installed_assets[[i]]$mounted_spare <- 'MAT-0002'
for (day in c(8L,10L)) world$planned_services <- c(world$planned_services,list(list(id=paste0('CHANGE-',day),asset='ASSET-0602',day=day,spare='MAT-0002',alternatives='MAT-0003',repair_center='REPAIR-0002')))
cost <- stats::setNames(lapply(world$spare_types,`[[`,'unit_cost_eur'),vapply(world$spare_types,`[[`,'','id'))
targets <- lapply(world$stock,function(row) list(depot=row$depot,spare=row$spare,target=2L,lead_days=3L,review_interval=4L,lot_multiple=2L,unit_cost_eur=cost[[row$spare]],order_cost_eur='3'))
lifecycle <- list(asset_revisions=list(list(id='EC-02',asset='ASSET-0602',revision='REV-0003',valid_day=7L,known_day=8L)),withdrawals=list(list(id='WD-02',spare='MAT-0002',valid_day=7L,known_day=8L)),economics=list(holding_eur_per_unit_day='0.01',missed_due_eur_per_job='100'))
plans <- lapply(list(repair_only=list(),local_target=targets),function(policy) {
  lifecycle$stock_targets <- policy
  scmopencore::plan_repair_network(list(world=world,lifecycle=lifecycle))
})
lapply(plans,function(plan) c(on_date=plan$summary$on_date_service,purchase_eur=plan$lifecycle$purchase_cost_eur,total_eur=plan$lifecycle$total_cost_eur))
