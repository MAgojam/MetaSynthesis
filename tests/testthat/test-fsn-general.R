test_that('the existing fail-safe N methods agree with the current metafor API', {
    for(family in names(mz_specs)) {
        model <- mz_fit_model(family)
        for(type in c('Rosenthal','Orwin','Rosenberg')) {
            options <- utils::modifyList(model$options,list(fsntype=type,fsnExact=FALSE))
            actual <- mz_service('mzSynthesisFsn')(model$context,model$key,options)
            expected <- metafor::fsn(x=model$context$yi,vi=model$context$vi,type=type)
            expect_equal(actual,expected)
        }
    }
})

test_that('General approximate uses the selected estimator and matches metafor directly', {
    for(family in names(mz_specs))for(method in c('FE','DL','REML')) {
        model <- mz_fit_model(family,extra=list(method=method))
        options <- utils::modifyList(model$options,list(fsntype='General',fsnExact=FALSE))
        before <- serialize(model$context,NULL)
        actual <- mz_service('mzSynthesisFsn')(model$context,model$key,options)
        expected <- metafor::fsn(x=model$context$fit,type='General',alpha=.05,exact=FALSE,verbose=FALSE)
        expect_equal(actual,expected)
        expect_identical(actual$method,model$context$fit$method)
        expect_identical(actual$alpha,.05)
        expect_true(is.na(actual$target))
        expect_identical(serialize(model$context,NULL),before)
    }
})

test_that('General Exact matches native z and Knapp-Hartung calculations', {
    data <- mz_model_data();data$yi <- rep(c(.2,.3,.25),length.out=nrow(data));data$vi <- rep(.04,nrow(data))
    for(test in c('z','knha')) {
        model <- mz_fit_model('generic',data,extra=list(test=test))
        options <- utils::modifyList(model$options,list(fsntype='General',fsnExact=TRUE))
        actual <- mz_service('mzSynthesisFsn')(model$context,model$key,options)
        expected <- metafor::fsn(x=model$context$fit,type='General',alpha=.05,exact=TRUE,verbose=FALSE)
        expect_equal(actual,expected)
        expect_gt(actual$fsnum,0)
        if(test!='z') {
            options$fsnExact <- FALSE
            expect_error(mz_service('mzSynthesisFsn')(model$context,model$key,options),
                'requires Exact calculations',fixed=TRUE)
        }
    }
})

test_that('General does not silently replace SJ2 or a moderator model', {
    model <- mz_fit_model('generic')
    options <- utils::modifyList(model$options,list(fsntype='General',fsnExact=FALSE))
    key <- model$key;key$method <- 'SJ2'
    expect_error(mz_service('mzSynthesisFsn')(model$context,key,options),'SJ2',fixed=TRUE)
    model <- mz_fit_model('generic',extra=list(moderator='mod'))
    expect_error(mz_service('mzSynthesisFsn')(model$context,model$key,options),
        'without moderators',fixed=TRUE)
})
