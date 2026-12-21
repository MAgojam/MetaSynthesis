test_that('Term-wise VIF/GVIF uses the native grouped coefficients in all six models', {
    d <- mz_model_data();d$group <- factor(rep(c('A','B','C'),length.out=nrow(d)))
    for(family in names(mz_specs)) {
        m <- mz_fit_model(family,d,list(moderator=c('mod','group')))
        actual <- mz_service('mzSynthesisVif')(m$context,m$options)
        reference <- metafor::vif(m$context$fit,btt=list(2L,3:4),reestimate=FALSE,sim=FALSE)
        expect_equal(vapply(actual$rows,`[[`,0,'vif'),vapply(reference$vif,function(v)v$vif,0),ignore_attr=TRUE)
        expect_equal(vapply(actual$rows,`[[`,0,'sif'),vapply(reference$vif,function(v)v$sif,0),ignore_attr=TRUE)
        expect_identical(vapply(actual$rows,`[[`,0L,'df'),c(1L,2L))
        expect_identical(vapply(actual$rows,`[[`,'','term'),c('mod','group'))
    }
})

test_that('Permutation values match native permutest and preserve the caller RNG', {
    for(family in names(mz_specs))for(moderator in list(character(),c('mod','group'))) {
        m <- mz_fit_model(family,extra=list(moderator=moderator,permutationIterations=100L,permutationSeed=712L))
        set.seed(992L);before <- .Random.seed
        actual <- mz_service('mzSynthesisPermutations')(m$context,m$key,m$options)
        expect_identical(.Random.seed,before)
        reference <- metafor::permutest(m$context$fit,iter=100L,seed=712L,progbar=FALSE)
        expect_equal(actual$pval,reference$pval);expect_equal(actual$QMp,reference$QMp)
        expect_equal(actual$zval.perm,reference$zval.perm)
        expect_equal(actual$QM.perm,reference$QM.perm)
        payload <- mz_service('mzSynthesisPermutationPayload')(actual,m$options)
        expect_equal(sum(vapply(payload$rects,function(r)r$y1,0)),100)
    }
    m <- mz_fit_model('generic',extra=list(method='SJ2',permutationIterations=100,permutationSeed=1))
    expect_error(mz_service('mzSynthesisPermutations')(m$context,m$key,m$options),'SJ2 is not supported')
})

test_that('Measure-specific regression asymmetry matches native regtest including fitted lines', {
    cases <- list(dichotomous=c('egger','variance','ninv'),means=c('egger','variance','sampleSE'),
        correlations=c('egger','variance'),reliability=c('egger','variance'),proportions=c('egger','variance'),
        generic=c('egger','variance','ninv'))
    for(family in names(cases))for(method in cases[[family]]) {
        m <- mz_fit_model(family,extra=list(measureDich='OR',genericMeasure='OR',genericN='ni',asymmetryMethod=method))
        actual <- mz_service('mzSynthesisAsymmetry')(m$context,m$key,m$options)
        predictor <- switch(method,egger='sei',variance='vi',ninv='ninv',sampleSE='sqrtninv')
        model <- if(method %in% c('ninv','sampleSE'))'lm' else 'rma'
        reference <- metafor::regtest(m$context$fit,predictor=predictor,model=model,ret.fit=TRUE)
        expect_equal(actual$statistic,reference$zval);expect_equal(actual$p,reference$pval)
        expect_equal(actual$fitted,as.numeric(stats::fitted(reference$fit)))
        payload <- mz_service('mzSynthesisAsymmetryPayload')(actual,m$key,m$options)
        ix <- order(actual$x);expect_equal(payload$series[[2]]$x,actual$x[ix])
        expect_equal(payload$series[[2]]$y,actual$fitted[ix])
    }
    m <- mz_fit_model('generic',extra=list(asymmetryMethod='ninv'))
    expect_error(mz_service('mzSynthesisAsymmetry')(m$context,m$key,m$options),'log odds ratios and study sample sizes')
})

test_that('Moderator grids, confidence limits and prediction limits match native predict', {
    for(family in names(mz_specs)) {
        m <- mz_fit_model(family,extra=list(moderator=c('mod','group'),predictionModerator='mod',
            predictionBy='group',predictionPoints=7L,backTransform=FALSE))
        actual <- mz_service('mzSynthesisPredictions')(m$context,m$key,m$options)
        grid <- expand.grid(mod1=seq(1,13,length.out=7),mod2=levels(m$context$fit$data$mod2))
        grid$mod2 <- factor(grid$mod2,levels=levels(m$context$fit$data$mod2))
        stats::contrasts(grid$mod2) <- stats::contrasts(m$context$fit$data$mod2)
        design <- stats::model.matrix(~mod1+mod2,grid)[,-1,drop=FALSE]
        reference <- stats::predict(m$context$fit,newmods=design)
        expect_equal(vapply(actual$rows,`[[`,0,'estimate'),as.numeric(reference$pred))
        expect_equal(vapply(actual$rows,`[[`,0,'lower'),as.numeric(reference$ci.lb))
        expect_equal(vapply(actual$rows,`[[`,0,'upper'),as.numeric(reference$ci.ub))
        expect_equal(vapply(actual$rows,`[[`,0,'piLower'),as.numeric(reference$pi.lb))
        expect_equal(vapply(actual$rows,`[[`,0,'piUpper'),as.numeric(reference$pi.ub))
        m$options$predictionModerator <- 'group';m$options$predictionBy <- NULL
        categorical <- mz_service('mzSynthesisPredictions')(m$context,m$key,m$options)
        expect_length(categorical$rows,2L)
        expect_match(categorical$note,'mod = 7',fixed=TRUE)
    }
})

test_that('BLUP and residual SVG coordinates preserve the native uncertainties', {
    for(family in names(mz_specs)) {
        m <- mz_fit_model(family,extra=list(backTransform=FALSE))
        native <- metafor::blup(m$context$fit)
        payload <- mz_service('mzSynthesisBlupPayload')(native,m$context,m$key,m$options)
        expect_equal(tail(payload$series,1)[[1]]$x,native$pred)
        expect_equal(payload$series[[2]]$x,c(native$pi.lb[1],native$pi.ub[1]))
        expect_equal((payload$layout$bottom-payload$layout$top)/36,length(native$pred))
        expect_true(all(vapply(head(payload$series,2),function(s)isTRUE(s$caps),FALSE)))
        residual <- mz_service('mzSynthesisResidualPayload')(m$context,m$key,m$options)
        expect_equal(residual$nativeResiduals,stats::rstandard(m$context$fit)$z)
        expect_true(residual$constantFitted)
        expect_equal(residual$series[[1]]$x,c(0,stats::rstandard(m$context$fit)$z[1]))
        expect_equal(residual$nativeFitted,as.numeric(stats::fitted(m$context$fit)))
        mod <- mz_fit_model(family,extra=list(moderator='mod'))
        scatter <- mz_service('mzSynthesisResidualPayload')(mod$context,mod$key,mod$options)
        expect_false(scatter$constantFitted)
        expect_equal(scatter$series[[1]]$x,as.numeric(stats::fitted(mod$context$fit)))
        expect_equal(scatter$series[[1]]$y,stats::rstandard(mod$context$fit)$z)
        text <- vapply(payload$annotations,`[[`,'','label')
        fmt <- function(v)formatC(v,format='f',digits=3)
        expect_true(paste0(fmt(native$pred[1]),' [',fmt(native$pi.lb[1]),', ',fmt(native$pi.ub[1]),']') %in% text)
    }
})

test_that('Permutation inference follows the selected native t-based test', {
    for(family in names(mz_specs))for(test in c('t','knha','adhoc')) {
        m <- mz_fit_model(family,extra=list(test=test,moderator='mod',permutationIterations=100L,permutationSeed=712L))
        actual <- mz_service('mzSynthesisPermutations')(m$context,m$key,m$options)
        native <- metafor::permutest(m$context$fit,iter=100L,seed=712L,progbar=FALSE)
        expect_equal(actual$pval,native$pval);expect_equal(actual$QMp,native$QMp)
        expect_equal(actual$QM.perm,native$QM.perm)
    }
})

test_that('An interrupted seeded calculation restores even an initially absent RNG state', {
    had <- exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE)
    if(had)previous <- get('.Random.seed',envir=.GlobalEnv)
    on.exit(if(had)assign('.Random.seed',previous,envir=.GlobalEnv),add=TRUE)
    if(had)rm('.Random.seed',envir=.GlobalEnv)
    expect_error(mz_service('mzSynthesisWithSeed')(712,function()stop('Interrupted')),'Interrupted')
    expect_false(exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE))
})


test_that('RoB reports expose every count and percentage and preserve all study ratings', {
    d <- mz_model_data();d$D1 <- rep(c('low','unclear','high',NA),length.out=nrow(d));d$D2 <- 'high'
    for(family in c('dichotomous','means','generic')) {
        m <- mz_fit_model(family,d,list(robDomains=c('D1','D2')))
        ratings <- mz_service('mzSynthesisRobCollect')(m$context,m$options,d,requested=TRUE)
        summary <- mz_service('mzSynthesisRobPayload')(ratings,m$context,m$options)
        traffic <- mz_service('mzSynthesisRobPayload')(ratings,m$context,m$options,traffic=TRUE)
        expected <- vapply(c('low','unclear','high','na'),function(code)sum(ratings$values[[1]]==code),0L)
        expect_equal(unname(summary$counts[[1]]),unname(expected))
        expect_equal(unname(summary$percentages[[1]]),100*unname(expected)/nrow(d))
        texts <- vapply(summary$annotations,`[[`,'','label')
        for(i in seq_along(expected))expect_true(paste0(expected[i],' (',format(round(100*expected[i]/nrow(d),1),trim=TRUE,scientific=FALSE),'%)') %in% texts)
        expect_equal(sum(vapply(traffic$series,function(v)length(v$x),0L)),2L*nrow(d))
        expect_equal(vapply(traffic$series,`[[`,'','symbol'),c('+','?','−','·'))
        expect_true(traffic$width<=800);expect_true(traffic$cleanAxes)
    }
})


test_that('Dense prediction curves use native predict and retain table values at common grid points', {
    for(family in names(mz_specs)) {
        m <- mz_fit_model(family,extra=list(moderator=c('mod','group'),predictionModerator='mod',predictionBy='group',predictionPoints=5L,backTransform=TRUE))
        table <- mz_service('mzSynthesisPredictions')(m$context,m$key,m$options)
        curve <- mz_service('mzSynthesisPredictions')(m$context,m$key,m$options,points=101L)
        expect_length(table$rows,10L);expect_length(curve$rows,202L)
        indices <- unlist(lapply(0:1,function(g)g*101L+c(1L,26L,51L,76L,101L)))
        expect_equal(curve$x[indices],table$x)
        for(field in c('estimate','lower','upper','piLower','piUpper'))expect_equal(vapply(curve$rows[indices],`[[`,0,field),vapply(table$rows,`[[`,0,field))
        grid <- expand.grid(mod1=seq(1,13,length.out=101),mod2=levels(m$context$fit$data$mod2))
        grid$mod2 <- factor(grid$mod2,levels=levels(m$context$fit$data$mod2));stats::contrasts(grid$mod2) <- stats::contrasts(m$context$fit$data$mod2)
        design <- stats::model.matrix(~mod1+mod2,grid)[,-1,drop=FALSE]
        native <- stats::predict(m$context$fit,newmods=design,level=95)
        transform <- mz_service('mzSynthesisDisplay')(m$key$measure,TRUE,m$options$translate)$transform
        expect_equal(vapply(curve$rows,`[[`,0,'estimate'),as.numeric(transform(native$pred)))
        expect_equal(vapply(curve$rows,`[[`,0,'lower'),as.numeric(transform(native$ci.lb)))
        expect_equal(vapply(curve$rows,`[[`,0,'piUpper'),as.numeric(transform(native$pi.ub)))
        m$options$predictionModerator <- 'group';m$options$predictionBy <- NULL
        factorTable <- mz_service('mzSynthesisPredictions')(m$context,m$key,m$options)
        factorCurve <- mz_service('mzSynthesisPredictions')(m$context,m$key,m$options,points=101L)
        expect_equal(factorCurve,factorTable)
    }
})
