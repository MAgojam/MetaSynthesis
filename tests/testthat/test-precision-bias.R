# Dati sintetici con strumento forte e raggruppamenti espliciti, senza file utente.
mz_bias_fixture <- function() {
    i <- seq_len(24L);N <- as.integer(round(seq(80,1400,length.out=24L)))
    SE <- 2/sqrt(N)*exp(.16*sin(i*1.7))
    data.frame(study=sprintf('Bias example %02d',i),yi=.18+.8*SE+.035*sin(i*2.3),vi=SE^2,
        N=N,group=factor(rep(paste0('Study ',1:6),each=4)))
}
mz_bias_set <- function(o,name,value) {option <- o$option(name);option$value <- value}
mz_bias_options <- function(...)get('mzEffectSizesOptions',asNamespace('MetaSynthesis'))$new(
    study='study',yi='yi',vi='vi',forest=FALSE,...)

test_that('Precision regressions agree with public MAIVE conventional fits for all methods and robust SEs', {
    d <- mz_bias_fixture();ctx <- mz_fit_model('generic',d)$context
    for(dependence in c('independent','cluster'))for(se in c('cr0','cr1','cr2')) {
        o <- mz_bias_options(biasDependence=dependence,biasSE=se,
            biasStudyId=if(dependence=='cluster')'group' else NULL)
        actual <- mz_service('mzSynthesisPrecisionFit')(ctx,o,d)
        dat <- data.frame(bs=d$yi,sebs=sqrt(d$vi),Ns=d$N)
        if(dependence=='cluster')dat$study_id <- as.character(d$group)
        for(method in 1:3) {
            native <- MAIVE::maive(dat,method=method,weight=0,instrument=0,
                studylevel=if(dependence=='cluster')2 else 0,SE=match(se,c('cr0','cr1','cr2'))-1,
                AR=0,first_stage=1,seed=NULL)
            row <- actual$values[[method]]
            expect_equal(row$estimate,native$beta_standard,tolerance=1e-10)
            expect_equal(row$se,native$SE_standard,tolerance=1e-10)
            expect_equal(c(row$lower,row$upper),native$beta_standard+c(-1,1)*qnorm(.975)*native$SE_standard,tolerance=1e-10)
        }
    }
})

test_that('MAIVE adapter preserves native results for methods, first stages, clustering and covariance choices', {
    d <- mz_bias_fixture();ctx <- mz_fit_model('generic',d)$context
    for(method in c('pet','peese','petpeese'))for(stage in c('levels','log'))
    for(dependence in c('independent','cluster'))for(se in c('cr0','cr1','cr2')) {
        o <- mz_bias_options(maiveN='N',maiveMethod=method,maiveFirstStage=stage,
            biasSE=se,biasDependence=dependence,biasStudyId=if(dependence=='cluster')'group' else NULL)
        value <- mz_service('mzSynthesisMaiveFit')(ctx,o,d)
        dat <- data.frame(bs=d$yi,sebs=sqrt(d$vi),Ns=d$N)
        if(dependence=='cluster')dat$study_id <- as.character(d$group)
        native <- MAIVE::maive(dat,method=match(method,c('pet','peese','petpeese')),weight=0,instrument=1,
            studylevel=if(dependence=='cluster')2 else 0,SE=match(se,c('cr0','cr1','cr2'))-1,
            AR=0,first_stage=as.integer(stage=='log'),seed=NULL)
        expect_equal(c(value$estimate,value$se,value$standard,value$standardSE,value$F,value$hausman,value$biasP),
            c(native$beta,native$SE,native$beta_standard,native$SE_standard,native[['F-test']],native$Hausman,native[['pub bias p-value']]),tolerance=1e-10)
        expect_equal(value$instrumented,as.numeric(native$SE_instrumented),tolerance=1e-10)
        expect_equal(c(value$lower,value$upper),value$estimate+c(-1,1)*qnorm(.975)*value$se)
    }
})

test_that('Weight choices and Anderson-Rubin limits keep the public package meaning', {
    d <- mz_bias_fixture();ctx <- mz_fit_model('generic',d)$context
    for(weight in c('variance','adjusted')) {
        o <- mz_bias_options(maiveN='N',maiveWeight=weight)
        actual <- mz_service('mzSynthesisMaiveFit')(ctx,o,d)
        native <- MAIVE::maive(data.frame(bs=d$yi,sebs=sqrt(d$vi),Ns=d$N),method=3,
            weight=match(weight,c('equal','variance','adjusted'))-1,instrument=1,studylevel=0,SE=2,AR=0,first_stage=1,seed=NULL)
        expect_equal(actual$estimate,native$beta)
        expect_equal(actual$instrumented,as.numeric(native$SE_instrumented))
    }
    o <- mz_bias_options(maiveN='N',maiveAR=TRUE)
    actual <- mz_service('mzSynthesisMaiveFit')(ctx,o,d)
    native <- MAIVE::maive(data.frame(bs=d$yi,sebs=sqrt(d$vi),Ns=d$N),method=3,
        weight=0,instrument=1,studylevel=0,SE=2,AR=1,first_stage=1,seed=NULL)
    expect_equal(c(actual$arLower,actual$arUpper),unname(native$AR_CI))
    mz_bias_set(o,'maiveWeight','variance')
    expect_error(mz_service('mzSynthesisMaiveFit')(ctx,o,d),'Anderson-Rubin intervals are unavailable',fixed=TRUE)
})

test_that('Optional failures preserve the main model and ordinary precision analyses need no sample size', {
    ns <- asNamespace('MetaSynthesis');d <- mz_bias_fixture()
    run <- function(data=d,...) {
        a <- get('mzEffectSizesClass',ns)$new(options=mz_bias_options(...),data=data,analysisId=96L);a$run();a
    }
    ordinary <- run(precisionTableShow=TRUE,precisionPlotShow=TRUE)
    expect_true(ordinary$results$precisionBiasTable$visible)
    expect_true(ordinary$results$precisionBiasPlot$visible)
    for(bad in c('missing','constant','negative','missingID','repeatedID','moderators')) {
        dat <- d;args <- list(maiveTableShow=TRUE,maiveN='N')
        if(bad=='missing')args$maiveN <- NULL
        if(bad=='constant')dat$N[] <- 100L
        if(bad=='negative')dat$N[1] <- -1L
        if(bad=='missingID')args$biasDependence <- 'cluster'
        if(bad=='repeatedID')args$biasStudyId <- 'group'
        if(bad=='moderators')args$moderator <- 'N'
        a <- do.call(run,c(list(data=dat),args))
        expect_true(a$results$model$visible,info=bad)
        expect_false(a$results$maiveDiagnostics$visible,info=bad)
        expect_true(!is.null(a$results$state$context$fit),info=bad)
    }
    d$yi[3] <- NA;d$N[3] <- NA
    a <- run(data=d,maiveN='N',maiveTableShow=TRUE,maiveStudyDetailsShow=TRUE)
    expect_true(a$results$maiveDiagnostics$visible)
    expect_equal(a$results$precisionBiasState$state$entries$maive$value$Ns,d$N[-3])
    expect_equal(a$results$state$context$rows,setdiff(seq_len(24),3))
})

test_that('Presentation changes reuse optional fits and independent native state survives reopening', {
    ns <- asNamespace('MetaSynthesis');d <- mz_bias_fixture();path <- tempfile(fileext='.bin');on.exit(unlink(path),add=TRUE)
    o <- mz_bias_options(maiveN='N',maiveTableShow=TRUE,maivePlotShow=TRUE,precisionPlotShow=TRUE)
    make <- function(data=d) {
        a <- get('mzEffectSizesClass',ns)$new(options=o,data=data,analysisId=97L)
        a$.setStatePathSource(function()path);a
    }
    a <- make();a$run();a$.__enclos_env__$private$.cache$context$proof <- 'main-fit'
    cache <- a$results$precisionBiasState$state;cache$entries$maive$value$proof <- 'maive-fit'
    a$results$precisionBiasState$setState(cache)
    mz_bias_set(o,'maiveStudyDetailsShow',TRUE);a$run()
    expect_identical(a$results$state$context$proof,'main-fit')
    expect_identical(a$results$precisionBiasState$state$entries$maive$value$proof,'maive-fit')
    expect_false(a$results$maiveStudies$columns$cluster$visible)
    expect_false(a$results$maiveDiagnostics$columns$arLower$visible)
    a$.save();b <- make();b$init();b$.load();b$postInit();b$run()
    expect_true(b$results$maiveFunnel$visible)
    expect_identical(b$results$precisionBiasState$state$entries$maive$value$proof,'maive-fit')
    expect_identical(b$results$state$context$proof,'main-fit')
    changed <- d;changed$N <- changed$N+100L
    c <- make(changed);c$init();c$.load();c$postInit();c$run()
    expect_identical(c$results$state$context$proof,'main-fit')
    expect_null(c$results$precisionBiasState$state$entries$maive$value$proof)
    mz_bias_set(o,'maiveTableShow',FALSE);mz_bias_set(o,'maivePlotShow',FALSE)
    mz_bias_set(o,'maiveStudyDetailsShow',FALSE);mz_bias_set(o,'precisionPlotShow',FALSE)
    c$run();expect_false(c$results$maiveFunnel$visible)
    expect_true(c$results$model$visible)
})

test_that('MAIVE preserves RNG state and display transforms do not transform uncertainty scales', {
    d <- mz_bias_fixture();d$yi <- d$yi-.5;ctx <- mz_fit_model('generic',d)$context
    o <- mz_bias_options(maiveN='N',genericMeasure='OR',backTransform=TRUE,maiveTableShow=TRUE)
    set.seed(118);seed <- .Random.seed
    value <- mz_service('mzSynthesisMaiveFit')(ctx,o,d)
    expect_identical(.Random.seed,seed)
    a <- mz_test_analysis(o,d,analysisId=98L);a$run()
    rows <- a$results$precisionBiasTable$state$rows
    expect_equal(rows[[length(rows)]]$estimate,exp(value$estimate))
    expect_equal(rows[[length(rows)]]$se,value$se)
    expect_identical(a$results$precisionBiasTable$columns$estimate$title,'Odds ratio')
    expect_true(a$results$precisionBiasTable$columns$p$visible)
})

# Le intestazioni su due livelli restano native e i limiti statistici non cambiano.
test_that('Compact precision headers and plot preserve scale, rows and saved presentation', {
    d <- mz_bias_fixture();o <- mz_bias_options(maiveN='N',maiveTableShow=TRUE,
        maiveStudyDetailsShow=TRUE,precisionPlotShow=TRUE)
    a <- mz_test_analysis(o,d,analysisId=99L);a$run()
    t <- a$results$precisionBiasTable
    expect_identical(t$columns$selected$title,'specification')
    expect_identical(t$columns$selected$superTitle,'Selected')
    expect_identical(paste(t$columns$estimate$superTitle,t$columns$estimate$title),'Supplied effect scale')
    expect_identical(t$columns$se$superTitle,'SE')
    expect_identical(t$columns$se$title,'(analysis scale)')
    expect_false('level' %in% names(t$columns))
    expect_identical(t$columns$lower$superTitle,'95% CI')
    payload <- a$results$precisionBiasPlot$state$payload
    expect_equal(payload$width,690)
    expect_equal(payload$displayWidth,610)
    expect_equal(payload$layout$right-payload$layout$left,280)
    expect_length(t$state$rows,6L)
    # Simula le vecchie intestazioni persistite, senza toccare fit e calcoli.
    t$columns$selected$setTitle('Selected specification');t$columns$selected$setSuperTitle('')
    t$columns$lower$setSuperTitle('CI');t$columns$upper$setSuperTitle('CI')
    a$results$maiveDiagnostics$columns$arLower$setSuperTitle('95% AR interval (analysis scale)')
    cache <- a$.__enclos_env__$private$.cache
    cache$presentation <- mz_service('mzSynthesisPresentationSnapshot')(a$results)
    a$results$setState(cache)
    path <- tempfile(fileext='.bin');on.exit(unlink(path),add=TRUE)
    a$.setStatePathSource(function()path);a$.save()
    b <- mz_test_analysis(o,d,analysisId=99L);b$.setStatePathSource(function()path)
    b$init();b$.load();b$postInit()
    expect_identical(b$results$precisionBiasTable$columns$lower$superTitle,'95% CI')
    b$run()
    expect_identical(b$results$precisionBiasTable$columns$selected$title,'specification')
    expect_identical(b$results$maiveDiagnostics$columns$arLower$superTitle,'95% AR interval')
})

# Il livello modifica solo i limiti Wald, non stimatori, SE, p o selezione PET/PEESE.
test_that('UI confidence levels govern every Wald row and plot while native AR remains at 95 percent', {
    d <- mz_bias_fixture()
    for(dependence in c('independent','cluster')) {
        o <- mz_bias_options(maiveN='N',maiveAR=TRUE,maiveTableShow=TRUE,
            precisionTableShow=TRUE,precisionPlotShow=TRUE,biasDependence=dependence,
            biasStudyId=if(dependence=='cluster')'group' else NULL)
        a <- mz_test_analysis(o,d,analysisId=100L);a$run()
        baseline <- a$results$precisionBiasTable$state$rows
        nativeData <- data.frame(bs=d$yi,sebs=sqrt(d$vi),Ns=d$N)
        if(dependence=='cluster')nativeData$study_id <- as.character(d$group)
        native <- MAIVE::maive(nativeData,method=3,weight=0,instrument=1,
            studylevel=if(dependence=='cluster')2 else 0,SE=2,AR=1,first_stage=1,seed=NULL)
        for(level in c(90,99,97.5,95)) {
            mz_bias_set(o,'level',level);a$run()
            rows <- a$results$precisionBiasTable$state$rows
            expect_length(rows,6L)
            expect_false('level' %in% names(a$results$precisionBiasTable$columns))
            expect_identical(a$results$precisionBiasTable$columns$lower$superTitle,paste0(level,'% CI'))
            expect_identical(a$results$precisionBiasTable$columns$upper$superTitle,paste0(level,'% CI'))
            expect_equal(lapply(rows,function(r)r[c('estimate','se','p','selected')]),
                lapply(baseline,function(r)r[c('estimate','se','p','selected')]))
            for(row in rows)expect_equal(c(row$lower,row$upper),
                row$estimate+c(-1,1)*qnorm((1+level/100)/2)*row$se,tolerance=1e-10)
            payload <- a$results$precisionBiasPlot$state$payload
            labels <- vapply(payload$annotations,`[[`,'','label')
            expect_true(paste0('Estimate [',level,'% CI]') %in% labels)
            expect_false('CI level' %in% labels)
            expect_false(any(labels %in% c('90%','95%','97.5%','99%')))
            expect_false(any(grepl('95% normal Wald',payload$text$note,fixed=TRUE)))
            diag <- a$results$maiveDiagnostics$state$rows[[1]]
            expect_equal(c(diag$arLower,diag$arUpper),unname(native$AR_CI))
            expect_identical(a$results$maiveDiagnostics$columns$arLower$superTitle,'95% AR interval')
            expect_equal(a$results$precisionBiasState$state$entries$classical$signature$options$level,level)
            expect_equal(a$results$precisionBiasState$state$entries$maive$signature$options$level,level)
        }
        mz_bias_set(o,'test','t');mz_bias_set(o,'level',90);a$run()
        rows <- a$results$precisionBiasTable$state$rows
        expect_equal(c(rows[[1]]$lower,rows[[1]]$upper),
            rows[[1]]$estimate+c(-1,1)*qt(.95,23)*rows[[1]]$se)
        for(row in rows[-1L])expect_equal(c(row$lower,row$upper),
            row$estimate+c(-1,1)*qnorm(.95)*row$se)
    }
})

# Una cache precedente al cambiamento non deve riproporre limiti fissi al 95%.
test_that('Old fixed-level caches migrate on reopening and transformed Wald limits follow the UI', {
    d <- mz_bias_fixture();d$yi <- d$yi-.5
    o <- mz_bias_options(level=90,maiveN='N',maiveTableShow=TRUE,precisionTableShow=TRUE,
        genericMeasure='OR',backTransform=TRUE)
    a <- mz_test_analysis(o,d,analysisId=101L);a$run()
    cache <- a$results$precisionBiasState$state
    for(name in c('classical','maive')) {
        cache$entries[[name]]$signature$version <- 1L
        cache$entries[[name]]$value$proof <- 'obsolete'
    }
    cache$entries$classical$value$values$PET$lower <- -999
    cache$entries$maive$value$lower <- -999
    a$results$precisionBiasState$setState(cache)
    path <- tempfile(fileext='.bin');on.exit(unlink(path),add=TRUE)
    a$.setStatePathSource(function()path);a$.save()
    b <- mz_test_analysis(o,d,analysisId=101L);b$.setStatePathSource(function()path)
    b$init();b$.load();b$postInit();b$run()
    for(name in c('classical','maive')) {
        expect_identical(b$results$precisionBiasState$state$entries[[name]]$signature$version,2L)
        expect_null(b$results$precisionBiasState$state$entries[[name]]$value$proof)
    }
    for(row in b$results$precisionBiasTable$state$rows) {
        expect_equal(log(c(row$lower,row$upper)),log(row$estimate)+c(-1,1)*qnorm(.95)*row$se)
    }
    expect_identical(b$results$precisionBiasTable$columns$lower$superTitle,'90% CI')
    expect_false('level' %in% names(b$results$precisionBiasTable$columns))
})
