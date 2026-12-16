column_families <- c(mz_analysis_names,singleMean='mzSingleMean')
column_results <- function(name,...) {
    ns <- asNamespace('MetaSynthesis')
    options <- get(paste0(name,'Options'),ns)$new(...)
    get(paste0(name,'Results'),ns)$new(options=options)
}

test_that('All seven result contracts hide wholly empty columns and restore their native applicability', {
    populate <- mz_service('mzSynthesisTable')
    for(name in unname(column_families)) {
        results <- column_results(name)
        for(table in Filter(function(item)inherits(item,'Table'),results$items)) {
            original <- vapply(table$columns,function(column)isTRUE(column$visible),logical(1))
            missing <- lapply(table$columns,function(column)if(column$type=='text')NA_character_ else NA_real_)
            filled <- lapply(table$columns,function(column)if(column$type=='text')'Value' else 0)
            populate(results,table$name,list(missing))
            expect_false(any(vapply(table$columns,function(column)isTRUE(column$visible),logical(1))),info=paste(name,table$name))
            # Anche le righe in cache devono riapplicare la regola di visualizzazione.
            for(column in table$columns)column$setVisible(TRUE)
            populate(results,table$name,list(missing))
            expect_false(any(vapply(table$columns,function(column)isTRUE(column$visible),logical(1))))
            populate(results,table$name,list(missing,filled))
            expect_identical(vapply(table$columns,function(column)isTRUE(column$visible),logical(1)),original,info=paste(name,table$name))
            expect_length(table$state$rows,2L)
        }
    }
})

test_that('Zero, false, infinite bounds and partially populated columns remain present', {
    results <- column_results('mzEffectSizes')
    populate <- mz_service('mzSynthesisTable')
    rows <- list(list(term='',estimate=NA_real_,lower=NA_real_,upper=NA_real_,p=NA_real_),
                 list(term='Term',estimate=0,lower=-Inf,upper=Inf,p=0))
    populate(results,'model',rows)
    for(name in c('term','estimate','lower','upper','p'))expect_true(results$model$columns[[name]]$visible)
    for(name in c('se','statistic'))expect_false(results$model$columns[[name]]$visible)
    expect_identical(results$model$state$rows,rows)
    populate(results,'model',list(list(term='  ',estimate=NaN,p=NA_real_)))
    expect_false(any(vapply(results$model$columns,function(column)isTRUE(column$visible),logical(1))))
    populate(results,'model',list(list(term='Term',estimate=FALSE)))
    expect_true(results$model$columns$estimate$visible)
})

test_that('Native conditional columns keep their contract rules after an empty result', {
    results <- column_results('mzEffectSizes',method='FE')
    populate <- mz_service('mzSynthesisTable')
    populate(results,'heterogeneity',list(list(tau=NA_real_,tau2=NA_real_,tau2Se=NA_real_)))
    row <- list(tau=0,tau2=0,tau2Se=.1,I2=0,H2=1,Q=0,df=12L,p=1,R2=0)
    populate(results,'heterogeneity',list(row))
    for(name in c('tau','tau2','tau2Se','R2'))expect_false(results$heterogeneity$columns[[name]]$visible)
    values <- results$options$values()
    methodOption <- results$options$option('method')
    methodOption$value <- 'REML'
    values$method <- 'REML'
    populate(results,'heterogeneity',list(row))
    for(name in c('tau','tau2','tau2Se'))expect_true(results$heterogeneity$columns[[name]]$visible)
    methodOption$value <- 'FE'
    values$method <- 'FE'
    populate(results,'heterogeneity',list(row))
    expect_false(results$heterogeneity$columns$tau2$visible)
})

test_that('Joint-test and contrast degrees of freedom follow z and t inference across all seven backends and reload', {
    ns <- asNamespace('MetaSynthesis')
    d <- mz_model_data();d$mean <- d$m1i;d$sd <- d$sd1i;d$n <- d$n1i
    for(family in names(column_families)) {
        name <- column_families[[family]]
        args <- if(family=='singleMean')list(study='study',mean='mean',sd='sd',n='n') else
            c(list(study='study'),as.list(mz_specs[[family]]$vars))
        args <- c(args,list(forest=FALSE,moderator=c('mod','group'),moderatorTestsShow=TRUE,
            contrastTableShow=TRUE,contrastModerator='group',test='z'))
        options <- do.call(get(paste0(name,'Options'),ns)$new,args)
        path <- tempfile();on.exit(unlink(path),add=TRUE)
        make <- function(){a <- get(paste0(name,'Class'),ns)$new(options=options,data=d,analysisId=7L,datasetId='column-presence');a$.setStatePathSource(function()path);a}
        a <- make()
        for(inference in c('z','knha','z')) {
            option <- options$option('test');option$value <- inference
            a$run()
            expect_false(is.null(a$results$state),info=paste(family,inference))
            expect_true(a$results$moderatorTests$visible)
            expect_true(a$results$contrastTable$visible)
            expect_true(a$results$moderatorTests$columns$df1$visible)
            expect_identical(a$results$moderatorTests$columns$df2$visible,inference!='z')
            expect_identical(a$results$contrastTable$columns$df$visible,inference!='z')
            rows <- a$results$moderatorTests$state$rows
            expect_identical(any(vapply(rows,function(row)!is.na(row$df2),logical(1))),inference!='z')
            a$.save();saved <- make();saved$init();saved$.load();saved$postInit()
            expect_identical(saved$results$moderatorTests$columns$df2$visible,inference!='z')
            expect_identical(saved$results$contrastTable$columns$df$visible,inference!='z')
            saved$run()
            expect_identical(saved$results$contrastTable$state$rows,a$results$contrastTable$state$rows)
        }
    }
})
