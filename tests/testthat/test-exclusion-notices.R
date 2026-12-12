test_that('Exclusions distinguish policy exclusions from missing inputs without double counting', {
    d <- mz_model_data()
    d$ai[c(1,5)] <- 0;d$ci[c(1,5)] <- 0
    d$bi[2] <- 0;d$di[2] <- 0;d$ai[3] <- 0
    d$ai[4] <- NA;d$mod[5] <- NA
    for(measure in c('OR','RR','PETO'))for(pool in if(measure=='PETO')c('inverse','peto') else c('inverse','mh')) {
        options <- mz_model_options('dichotomous',list(measureDich=measure,pooling=pool,moderator='mod',continuityAdd=.5,continuityTo='all',dropDoubleZero=TRUE))
        request <- mz_service('mzSynthesisRequest')(options,d)
        prep <- suppressWarnings(mz_service('mzSynthesisPrepare')(request))
        context <- list(rows=prep$rows,excluded=prep$excluded)
        counts <- mz_service('mzSynthesisExclusionCounts')(context,request$key,d)
        expect_identical(counts,c(doubleZeroAllEvent=2L,other=2L))
        expect_equal(sum(counts),prep$excluded)
        notes <- mz_service('mzSynthesisExclusionNotes')(context,request$key,d)
        expect_identical(notes,c('2 studies excluded: double-zero or double-all-event counts.','2 studies excluded: missing or non-estimable analysis inputs.'))
    }
})

test_that('Unchecked policy exclusions remain in the non-estimable category when necessary', {
    d <- mz_model_data();d$ai[1] <- 0;d$ci[1] <- 0;d$bi[2] <- 0;d$di[2] <- 0;d$ai[3] <- 0
    for(to in c('all','none')) {
        options <- mz_model_options('dichotomous',list(measureDich='OR',continuityAdd=.5,continuityTo=to,dropDoubleZero=FALSE))
        request <- mz_service('mzSynthesisRequest')(options,d)
        prep <- suppressWarnings(mz_service('mzSynthesisPrepare')(request))
        counts <- mz_service('mzSynthesisExclusionCounts')(list(rows=prep$rows,excluded=prep$excluded),request$key,d)
        expect_identical(counts,c(doubleZeroAllEvent=0L,other=if(to=='all')0L else 3L))
    }
})

test_that('Missing input notices work in all six families and singular counts are grammatical', {
    for(family in names(mz_specs)) {
        d <- mz_model_data();d$study[1] <- NA
        m <- mz_fit_model(family,d)
        fitBefore <- serialize(m$context$fit,NULL)
        notes <- mz_service('mzSynthesisExclusionNotes')(m$context,m$key,d)
        expect_identical(notes,'1 study excluded: missing or non-estimable analysis inputs.')
        expect_identical(serialize(m$context$fit,NULL),fitBefore)
    }
    d <- mz_model_data();d$ai[1] <- 0;d$ci[1] <- 0
    m <- mz_fit_model('dichotomous',d,list(measureDich='OR'))
    expect_identical(mz_service('mzSynthesisExclusionNotes')(m$context,m$key,d),'1 study excluded: double-zero or double-all-event counts.')
    m <- mz_fit_model('generic')
    expect_identical(mz_service('mzSynthesisExclusionNotes')(m$context,m$key,mz_model_data()),character())
})


test_that('Native Results display distinct notices and reuse the numerical fit', {
    d <- mz_model_data();d$ai[1] <- 0;d$ci[1] <- 0;d$bi[2] <- 0;d$di[2] <- 0;d$ai[4] <- NA
    o <- mz_test_options('dichotomous',study='study',ai='ai',bi='bi',ci='ci',di='di',measureDich='OR',
        continuityAdd=.5,continuityTo='all',dropDoubleZero=TRUE,forest=FALSE)
    a <- mz_test_analysis(o,d,analysisId=1L);a$run()
    notices <- vapply(Filter(function(x)inherits(x,'Notice'),a$results$items),function(x)x$content,'')
    expect_true('2 studies excluded: double-zero or double-all-event counts.' %in% notices)
    expect_true('1 study excluded: missing or non-estimable analysis inputs.' %in% notices)
    before <- serialize(a$results$state$context$fit,NULL)
    a$run()
    expect_identical(serialize(a$results$state$context$fit,NULL),before)
})
