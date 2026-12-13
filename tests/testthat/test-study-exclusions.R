exclusion_families <- c(mz_analysis_names,singleMean='mzSingleMean')
exclusion_data <- function() {
    d <- mz_model_data();d$mean <- d$m1i;d$sd <- d$sd1i;d$n <- d$n1i;d
}
exclusion_analysis <- function(family,data=exclusion_data(),extra=list()) {
    args <- if(family=='singleMean')list(study='study',mean='mean',sd='sd',n='n') else
        c(list(study='study'),as.list(mz_specs[[family]]$vars))
    args <- utils::modifyList(c(args,list(forest=FALSE)),extra)
    ns <- asNamespace('MetaSynthesis')
    o <- do.call(get(paste0(exclusion_families[[family]],'Options'),ns)$new,args)
    get(paste0(exclusion_families[[family]],'Class'),ns)$new(options=o,data=data,analysisId=9L,datasetId='study-exclusions')
}
exclusion_option <- function(a,value) {
    option <- a$options$option('excludedStudiesShow');option$value <- value
}
exclusion_notices <- function(a)vapply(Filter(function(x)inherits(x,'Notice') && isTRUE(x$visible),a$results$items),function(x)x$content,'')

test_that('All seven analyses report actual missing inputs and moderators without refitting', {
    for(family in names(exclusion_families)) {
        d <- exclusion_data();column <- if(family=='singleMean')'mean' else unname(mz_specs[[family]]$vars[1])
        d$study[c(2,4)] <- 'Repeated label';d[[column]][2] <- NA;d$mod[4] <- NA
        d$study[6] <- ' ';d[[column]][6] <- NA
        rownames(d) <- as.character(seq_len(nrow(d))*10L)
        a <- exclusion_analysis(family,d,list(moderator='mod'));a$run()
        expect_false(a$options$excludedStudiesShow,info=family)
        expect_true(a$results$model$visible,info=family);expect_false(a$results$excludedStudies$visible)
        before <- a$results$state$key;fit <- a$results$state$context$fit
        a$.__enclos_env__$private$.cache$context$cacheProof <- 'retain-fit'
        exclusion_option(a,TRUE);a$run()
        expect_identical(a$results$state$key,before,info=family)
        expect_identical(a$results$state$context$cacheProof,'retain-fit',info=family)
        for(name in c('b','se','ci.lb','ci.ub','pval','tau2','k'))expect_identical(a$results$state$context$fit[[name]],fit[[name]],info=family)
        rows <- a$results$excludedStudies$state$rows
        expect_true(a$results$excludedStudies$visible,info=family);expect_length(rows,3L)
        expect_identical(vapply(rows,`[[`,0L,'row'),c(20L,40L,60L))
        expect_identical(vapply(rows[1:2],`[[`,'','study'),rep('Repeated label',2))
        expect_match(rows[[1]]$reason,column,fixed=TRUE)
        expect_match(rows[[2]]$reason,'Missing moderator values: mod.',fixed=TRUE)
        expect_match(rows[[3]]$reason,'Missing study label.',fixed=TRUE)
        expect_match(rows[[3]]$reason,column,fixed=TRUE);expect_true(is.na(rows[[3]]$study))
        expect_equal(a$results$state$context$excluded,length(rows))
        exclusion_option(a,FALSE);a$run();expect_false(a$results$excludedStudies$visible)
        expect_false(isTRUE(a$results$get('excludedStudiesNotice')$visible))
    }
})

test_that('Zero exclusions produce one informational notice and no empty table in seven analyses', {
    for(family in names(exclusion_families)) {
        a <- exclusion_analysis(family,extra=list(excludedStudiesShow=TRUE));a$run()
        expect_true(a$results$model$visible,info=family)
        expect_false(a$results$excludedStudies$visible,info=family)
        expect_length(a$results$excludedStudies$state$rows,0L)
        expect_identical(a$results$get('excludedStudiesNotice')$content,'No studies were excluded.')
        a$run();expect_equal(sum(vapply(a$results$items,function(x)x$name=='excludedStudiesNotice',logical(1))),1L)
        exclusion_option(a,FALSE);a$run();expect_false(isTRUE(a$results$get('excludedStudiesNotice')$visible))
    }
})

test_that('Study labels entirely absent among excluded rows do not create an empty Study column', {
    d <- exclusion_data();d$study[c(2,4)] <- NA_character_
    a <- exclusion_analysis('generic',d,list(excludedStudiesShow=TRUE));a$run()
    expect_length(a$results$excludedStudies$state$rows,2L)
    expect_false(a$results$excludedStudies$columns$study$visible)
    expect_true(a$results$excludedStudies$columns$row$visible)
    expect_true(a$results$excludedStudies$columns$reason$visible)
})

test_that('Double-zero and all-event policy reasons apply only to actually omitted studies', {
    d <- exclusion_data();d$ai[1] <- d$ci[1] <- 0;d$bi[2] <- d$di[2] <- 0
    for(pool in c('inverse','mh','peto')) {
        a <- exclusion_analysis('dichotomous',d,list(pooling=pool,measureDich=if(pool=='peto')'PETO' else 'OR',excludedStudiesShow=TRUE));a$run()
        expect_true(a$results$model$visible,info=pool)
        rows <- a$results$excludedStudies$state$rows;expect_length(rows,2L)
        expect_match(rows[[1]]$reason,'Double-zero',fixed=TRUE)
        expect_match(rows[[2]]$reason,'Double-all-event',fixed=TRUE)
    }
    singleZero <- exclusion_data();singleZero$ai[1] <- 0
    a <- exclusion_analysis('dichotomous',singleZero,list(pooling='mh',measureDich='OR',continuityAdd=0,continuityTo='none',excludedStudiesShow=TRUE));a$run()
    expect_true(a$results$model$visible);expect_equal(a$results$state$context$fit$k,nrow(singleZero))
    expect_true(anyNA(a$results$state$context$yi));expect_false(a$results$excludedStudies$visible)
    expect_identical(a$results$get('excludedStudiesNotice')$content,'No studies were excluded.')
})

test_that('Unestimable variances are listed but invalid model inputs still stop the analysis', {
    d <- exclusion_data();d$sd[3] <- 0
    a <- exclusion_analysis('singleMean',d,list(excludedStudiesShow=TRUE));a$run()
    expect_true(a$results$model$visible);rows <- a$results$excludedStudies$state$rows
    expect_length(rows,1L);expect_equal(rows[[1]]$row,3L);expect_match(rows[[1]]$reason,'not estimable',fixed=TRUE)
    d <- exclusion_data();d$vi[3] <- 0
    a <- exclusion_analysis('generic',d,list(excludedStudiesShow=TRUE));a$run()
    expect_null(a$results$state);expect_false(a$results$excludedStudies$visible)
    expect_false(isTRUE(a$results$get('excludedStudiesNotice')$visible))
    expect_true(any(grepl('Sampling variances must be positive',exclusion_notices(a),fixed=TRUE)))
})

test_that('Exclusion details are regenerated on native restore and clear when switched off', {
    for(family in names(exclusion_families)) {
        d <- exclusion_data();d$study[2] <- ''
        path <- tempfile(fileext='.bin');on.exit(unlink(path),add=TRUE)
        make <- function(show=TRUE){a <- exclusion_analysis(family,d,list(excludedStudiesShow=show));a$.setStatePathSource(function()path);a}
        a <- make();a$run();a$.__enclos_env__$private$.cache$context$cacheProof <- 'saved-fit';a$run();expected <- a$results$excludedStudies$state$rows;a$.save()
        restored <- make();restored$init();restored$.load();restored$postInit()
        expect_true(restored$results$excludedStudies$visible,info=family)
        expect_identical(restored$results$excludedStudies$state$rows,expected)
        expect_identical(restored$results$state$context$cacheProof,'saved-fit')
        exclusion_option(restored,FALSE);mz_service('mzSynthesisRestorePresentation')(restored$results,restored$options)
        expect_false(restored$results$excludedStudies$visible)
        expect_false(isTRUE(restored$results$get('excludedStudiesNotice')$visible))
    }
})

test_that('Unknown legacy exclusion details are not misreported as zero exclusions', {
    a <- exclusion_analysis('generic',extra=list(excludedStudiesShow=TRUE));a$run()
    state <- a$results$state;state$key$data <- NULL;state$context$rows <- NULL;state$context$excluded <- 1L
    mz_service('mzSynthesisPresentExclusions')(a$results,a$options,state)
    expect_false(a$results$excludedStudies$visible)
    expect_match(a$results$get('excludedStudiesNotice')$content,'unavailable',fixed=TRUE)
    mz_service('mzSynthesisHide')(a$results)
    expect_false(isTRUE(a$results$get('excludedStudiesNotice')$visible))
})

test_that('Summary conversion failures are mapped by row, not duplicate study labels', {
    a <- exclusion_analysis('singleMean',extra=list(excludedStudiesShow=TRUE));a$run()
    state <- a$results$state;state$context$rows <- setdiff(seq_len(nrow(state$key$data)),c(2L,4L));state$context$excluded <- 2L
    state$key$data$study <- rep('Repeated',nrow(state$key$data))
    state$context$conversions <- lapply(seq_len(nrow(state$key$data)),function(i)list(study='Repeated',mean=if(i==2L)NA_real_ else 1,sd=if(i==2L)NA_real_ else 0))
    detail <- mz_service('mzSynthesisExcludedRows')(state$context,state$key)
    expect_match(detail$rows[[1]]$reason,'reported summaries',fixed=TRUE)
    expect_match(detail$rows[[2]]$reason,'not estimable',fixed=TRUE)
})


test_that('Real skewness rejection reports the conversion row in both means models', {
    for(family in c('means','singleMean')) {
        d <- exclusion_data();d$med <- d$m1i;d$q1 <- d$med-1;d$q3 <- d$med+1
        d$med[2] <- 1.01;d$q1[2] <- 1;d$q3[2] <- 100
        extra <- list(meanSource1='quartiles',summaryMedian1='med',summaryQ11='q1',summaryQ31='q3',excludedStudiesShow=TRUE)
        a <- exclusion_analysis(family,d,extra);a$run()
        expect_true(a$results$model$visible,info=family)
        expect_equal(a$results$state$context$fit$k,nrow(d)-1L)
        rows <- a$results$excludedStudies$state$rows
        expect_length(rows,1L);expect_identical(rows[[1]]$row,2L)
        expect_match(rows[[1]]$reason,'reported summaries',fixed=TRUE)
        a$run();expect_length(a$results$excludedStudies$state$rows,1L)
    }
})

test_that('Repeated warnings and errors update native notices without duplicates or stale messages', {
    a <- exclusion_analysis('generic',extra=list(excludedStudiesShow=TRUE));a$run()
    for(i in 1:4) {
        mz_service('mzSynthesisClearNotices')(a$results)
        mz_service('mzSynthesisNotice')(a$results,a$options,c('First','Second'))
        mz_service('mzSynthesisClearNotices')(a$results)
        mz_service('mzSynthesisNotice')(a$results,a$options,'Replacement',jmvcore::NoticeType$ERROR)
        expect_setequal(exclusion_notices(a),c('Replacement','No studies were excluded.'))
        expect_false(a$results$get('analysisNotice2')$visible)
        expect_identical(a$results$get('analysisNotice')$type,jmvcore::NoticeType$ERROR)
        names <- vapply(a$results$items,function(x)x$name,'')
        expect_false(anyDuplicated(names)>0L)
    }
    mz_service('mzSynthesisClearNotices')(a$results)
    expect_identical(unname(exclusion_notices(a)),'No studies were excluded.')
})
