extensions_single_options <- function(...)get('mzSingleMeanOptions',asNamespace('MetaSynthesis'))$new(...)
extensions_single_data <- function(){d<-mz_model_data();d$mean<-d$m1i;d$sd<-d$sd1i;d$n<-d$n1i;d}
# Confronti con riferimenti nativi per le cinque estensioni approvate.
extensions_fixture <- function(family='generic',extra=list()) {
    d <- mz_model_data();i <- seq_len(nrow(d));d$group <- factor(rep(c('A','B','C'),length.out=nrow(d)))
    mz_fit_model(family,d,utils::modifyList(list(moderator=c('mod','group')),extra))
}

test_that('Extended terms reproduce native formulas and preserve additive defaults', {
    for(family in names(mz_specs))for(test in c('z','knha')) {
        m <- extensions_fixture(family,list(test=test,moderatorInteractions=list(c('mod','group')),quadraticModerators='mod'))
        expected <- metafor::rma(yi=m$prepared$yi,vi=m$prepared$vi,mods=~mod1*mod2+I(mod1^2),data=m$prepared$mods,method='REML',test=test)
        expect_equal(unname(m$context$fit$b),unname(expected$b),tolerance=1e-8)
        expect_equal(m$context$fit$ci.lb,expected$ci.lb,tolerance=1e-8)
        expect_equal(m$context$fit$tau2,expected$tau2,tolerance=1e-8)
        labels <- mz_service('mzSynthesisCoefficientLabels')(m$context)
        expect_length(labels,nrow(expected$b));expect_true(any(grepl(' × ',labels,fixed=TRUE)))
        v <- mz_service('mzSynthesisVif')(m$context,list(translate=identity))
        expect_length(v$rows,4L)
        rows <- mz_service('mzSynthesisJointTests')(m$context)
        design <- mz_service('mzSynthesisModeratorTerms')(m$context)
        for(j in seq_along(rows)) {
            native <- anova(expected,btt=which(design$assignment[design$keep]==j))
            expect_equal(rows[[j]]$statistic,as.numeric(native$QM),tolerance=1e-8)
            expect_equal(rows[[j]]$p,as.numeric(native$QMp),tolerance=1e-8)
        }
        o <- utils::modifyList(m$options,list(predictionModerator='mod',predictionBy='group',predictionPoints=5,backTransform=FALSE))
        pred <- mz_service('mzSynthesisPredictions')(m$context,m$key,o)
        expect_length(pred$rows,15L)
        X <- model.matrix(~mod1*mod2+I(mod1^2),pred$grid)
        native <- predict(expected,newmods=X[,-1,drop=FALSE])
        expect_equal(vapply(pred$rows,`[[`,0.0,'estimate'),as.numeric(native$pred),tolerance=1e-8)
    }
    plain <- extensions_fixture();expect_null(plain$key$interactions);expect_null(plain$key$quadratics)
    expect_null(plain$context$modelFormula)
    expect_error(extensions_fixture(extra=list(quadraticModerators='group')),'Continuous')
    expect_error(extensions_fixture(extra=list(moderatorInteractions=list(c('missing','mod')))),'distinct moderators')
})

test_that('Contrasts use native conditional design differences and adjusted p-values', {
    for(inference in c('z','t','knha','adhoc'))for(extended in c(FALSE,TRUE)) {
        extra <- list(test=inference)
        if(extended)extra <- c(extra,list(moderatorInteractions=list(c('mod','group')),quadraticModerators='mod'))
        m <- extensions_fixture(extra=extra)
        o <- list(translate=identity,contrastModerator='group',contrastAdjust='holm',level=95)
        value <- mz_service('mzSynthesisContrasts')(m$context,o)
        expect_length(value$rows,3L);expect_match(value$reference,'mod = 7')
        grid <- m$context$fit$data[rep(1,3),];grid$mod1 <- mean(m$prepared$mods$mod1)
        grid$mod2 <- factor(c('A','B','C'),levels=levels(m$prepared$mods$mod2))
        X <- model.matrix(mz_service('mzSynthesisDesignFormula')(m$context),grid)
        pairs <- combn(1:3,2);p <- numeric(3)
        for(j in 1:3) {
            delta <- X[pairs[2,j],]-X[pairs[1,j],]
            native <- anova(m$context$fit,X=matrix(delta,nrow=1))
            expect_equal(value$rows[[j]]$estimate,as.numeric(native$Xb))
            expect_equal(value$rows[[j]]$se,as.numeric(native$se))
            p[j] <- native$pval
            q <- if(inference=='z')qnorm(.975) else qt(.975,m$context$fit$ddf)
            expect_equal(value$rows[[j]]$lower,as.numeric(native$Xb)-q*native$se,tolerance=1e-8)
        }
        expect_equal(vapply(value$rows,`[[`,0.0,'p'),p.adjust(p,'holm'))
    }
})

test_that('Henmi-Copas is a separate native sensitivity calculation', {
    for(family in names(mz_specs))for(level in c(90,95)) {
        m <- mz_fit_model(family,extra=list(level=level))
        o <- list(translate=identity,backTransform=TRUE)
        native <- metafor::hc(m$context$fit)
        rows <- mz_service('mzSynthesisHenmiCopas')(m$context,o,m$key)
        transform <- mz_service('mzSynthesisDisplay')(m$key$measure,TRUE)$transform
        expect_equal(rows[[2]]$estimate,transform(as.numeric(native$beta)))
        expect_equal(rows[[2]]$lower,transform(as.numeric(native$ci.lb)))
        expect_equal(rows[[2]]$upper,transform(as.numeric(native$ci.ub)))
        expect_equal(rows[[2]]$se,native$se)
    }
    m <- extensions_fixture();expect_error(mz_service('mzSynthesisHenmiCopas')(m$context,list(translate=identity),m$key),'without moderators')
})

test_that('Converted summaries use native conv.fivenum and preserve original data', {
    for(family in c('means','singleMean'))for(mode in c('quartiles','range','five')) {
        d <- mz_model_data();count <- if(family=='singleMean')1L else 2L
        extra <- list()
        for(i in seq_len(count)) {
            n<-d[[paste0('n',i,'i')]];mean<-d[[paste0('m',i,'i')]];sd<-d[[paste0('sd',i,'i')]]
            for(field in c('Median','Q1','Q3','Min','Max')) {
                name <- paste0('summary',field,i)
                d[[name]] <- mean+switch(field,Median=0,Q1=-.67448975,Q3=.67448975,Min=-2.5,Max=2.5)*sd
                extra[[name]] <- name
            }
            extra[[paste0('meanSource',i)]] <- mode
        }
        original <- serialize(d,NULL)
        if(family=='singleMean') {
            d$n<-d$n1i
            o <- do.call(extensions_single_options,c(list(study='study',n='n',forest=FALSE),extra))
            request<-mz_service('mzSynthesisRequest')(o,d)
            prepared<-mz_service('mzSynthesisPrepare')(request)
            m<-list(prepared=prepared,key=request$key,context=mz_service('mzSynthesisFit')(prepared,request$key))
        } else m <- mz_fit_model(family,d,extra)
        args<-list(median=d$summaryMedian1,n=d$n1i)
        if(mode!='range')args<-c(args,list(q1=d$summaryQ11,q3=d$summaryQ31))
        if(mode!='quartiles')args<-c(args,list(min=d$summaryMin1,max=d$summaryMax1))
        expected <- do.call(metafor::conv.fivenum,args)
        actual <- m$prepared$inputs[[if(family=='singleMean')'mi' else 'm1i']]
        expect_equal(actual,as.numeric(expected$mean))
        expect_equal(m$prepared$inputs[[if(family=='singleMean')'sdi' else 'sd1i']],as.numeric(expected$sd))
        expect_length(m$context$conversions,nrow(d)*count)
        if(family=='means')expect_identical(serialize(d,NULL),original)
        expect_false(any(grepl('summary',names(m$prepared$inputs))))
    }
    d<-extensions_single_data();d$q1<-d$mean+2;d$med<-d$mean;d$q3<-d$mean+1
    o<-extensions_single_options(study='study',n='n',meanSource1='quartiles',summaryMedian1='med',summaryQ11='q1',summaryQ31='q3')
    request<-mz_service('mzSynthesisRequest')(o,d)
    expect_error(mz_service('mzSynthesisPrepare')(request),'ordered')
})

test_that('Dichotomous GLMM OR reproduces native count fits and invalidates model cache', {
    d <- mz_model_data()
    for(model in c('UM.FS','UM.RS','CM.AL','CM.EL')) {
        points <- if(model=='UM.RS')1L else 7L
        m <- suppressWarnings(mz_fit_model('dichotomous',d,list(pooling='glmm',measureDich='OR',glmmModel=model,glmmPoints=points)))
        native <- suppressWarnings(metafor::rma.glmm(ai=d$ai,bi=d$bi,ci=d$ci,di=d$di,measure='OR',model=model,nAGQ=points,method='ML'))
        expect_s3_class(m$context$fit,'rma.glmm')
        expect_equal(m$context$fit$b,native$b,tolerance=1e-7)
        expect_equal(m$context$fit$ci.lb,native$ci.lb,tolerance=1e-7)
        expect_equal(m$context$fit$tau2,native$tau2,tolerance=1e-7)
        expect_equal(m$key$glmmModel,model)
    }
    expect_error(mz_fit_model('dichotomous',d,list(pooling='glmm',measureDich='RR')),'effect measure')
})


test_that('All seven backends persist new results and invalidate only affected caches', {
    families <- c(mz_analysis_names,singleMean='mzSingleMean')
    for(family in names(families)) {
        ns <- asNamespace('MetaSynthesis');name <- families[[family]]
        d <- extensions_single_data();d$group <- factor(rep(c('A','B','C'),length.out=nrow(d)))
        args <- if(family=='singleMean')list(study='study',mean='mean',sd='sd',n='n') else
            c(list(study='study'),as.list(mz_specs[[family]]$vars))
        args <- c(args,list(forest=FALSE,moderator=c('mod','group'),
            moderatorInteractions=list(c('mod','group')),quadraticModerators='mod',
            moderatorTestsShow=TRUE,contrastTableShow=TRUE,contrastModerator='group',
            vifTableShow=TRUE,predictionTableShow=TRUE,predictionModerator='mod',predictionBy='group'))
        options <- do.call(get(paste0(name,'Options'),ns)$new,args)
        file <- tempfile();on.exit(unlink(file),add=TRUE)
        make <- function(){a<-get(paste0(name,'Class'),ns)$new(options=options,data=d,analysisId=7L,datasetId='extensions');a$.setStatePathSource(function()file);a}
        a <- make();a$run()
        expect_false(is.null(a$results$state),info=family)
        for(item in c('moderatorTests','contrastTable','vifTable','predictionTable'))expect_true(a$results$get(item)$visible,info=paste(family,item))
        expect_length(a$results$moderatorTests$state$rows,4L)
        expect_length(a$results$contrastTable$state$rows,3L)
        key <- a$results$state$key;fit <- a$results$state$context$fit$b
        a$.save();saved <- make();saved$init();saved$.load();saved$postInit();saved$run()
        expect_equal(saved$results$state$key,key)
        expect_equal(saved$results$contrastTable$state,a$results$contrastTable$state)
        option <- options$option('contrastAdjust');option$value <- 'bonferroni';a$run()
        expect_identical(a$results$state$key,key);expect_equal(a$results$state$context$fit$b,fit)
        option <- options$option('quadraticModerators');option$value <- character();a$run()
        expect_false(identical(a$results$state$key,key))
        expect_length(a$results$moderatorTests$state$rows,3L)
    }
})

test_that('New sensitivity tables disappear when their prerequisites are removed', {
    d<-mz_model_data();o<-mz_test_options(study='study',ai='ai',bi='bi',ci='ci',di='di',forest=FALSE,hcTableShow=TRUE)
    a<-mz_test_analysis(o,d);a$run();expect_true(a$results$hcTable$visible)
    # Il Core rilegge le colonne al cambio delle assegnazioni: creare una fixture
    # con la proiezione aggiornata senza riusare la precedente vista dei dati.
    o<-mz_test_options(study='study',ai='ai',bi='bi',ci='ci',di='di',forest=FALSE,
        moderator='mod',hcTableShow=TRUE,moderatorTestsShow=TRUE)
    a<-mz_test_analysis(o,d);a$run();expect_false(a$results$hcTable$visible)
    expect_true(a$results$moderatorTests$visible)
    option<-o$option('pooling');option$value<-'glmm';a$run()
    expect_s3_class(a$results$state$context$fit,'rma.glmm')
    expect_false(a$results$moderatorTests$visible);expect_false(a$results$hcTable$visible)
})
