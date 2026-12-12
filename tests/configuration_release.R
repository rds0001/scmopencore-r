library(scmopencore)
a <- jsonlite::read_json(system.file('extdata','configuration_release.json',package='scmopencore'))
r <- do.call(bom_select_configuration,a)
plan <- r$value$configurations[[r$value$best]]
stopifnot(r$status=='OK',plan$cost=='16',plan$extras$adapter=='2',length(r$value$configurations)==4L,
          r$value$configurations[['CFG-00000004']]$failed[[1]]=='incompatible:bus-conflict')
a$engineering$known_at <- 1L
r <- do.call(bom_select_configuration,a)
stopifnot(r$status=='UNDETERMINED',r$value$configurations[[r$value$best]]$cost=='21')
a$engineering$max_configurations <- 3L
stopifnot(do.call(bom_select_configuration,a)$status=='NOT_SOLVED')
a$candidates <- list(list(id='U',choices=list(drive='motor-upgrade')))
a$engineering$parts[[2]]$known_from <- 4L
r <- do.call(bom_select_configuration,a)
stopifnot(r$status=='UNDETERMINED',is.null(r$value$configurations$U$cost),is.null(r$value$configurations$U$slots$drive$revision))
