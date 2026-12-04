for (family in names(mz_specs)) local({
    current <- family
    test_that(paste(current,'does not substitute an intercept TOST for overall equivalence'), {
        for (variable in c('mod','group')) {
            model <- mz_fit_model(current,extra=list(moderator=variable))
            options <- utils::modifyList(model$options,
                list(tostLower=-1,tostUpper=1,tostAlpha=.05))
            expect_error(mz_service('mzSynthesisTost')(model$context,options),
                'Testing the meta-regression intercept would address a different question',fixed=TRUE)
            expect_false(mz_service('mzSynthesisClassicPlot')(list(name='tost'),
                list(context=model$context,key=model$key),NULL,options))
        }
        model <- mz_fit_model(current)
        options <- utils::modifyList(model$options,
            list(tostLower=-1,tostUpper=1,tostAlpha=.05))
        actual <- mz_service('mzSynthesisTost')(model$context,options)
        expected <- TOSTER::TOSTmeta(ES=as.numeric(model$context$fit$b[1]),
            se=model$context$fit$se[1],low_eqbound_d=-1,high_eqbound_d=1,
            alpha=.05,plot=FALSE,verbose=FALSE)
        expect_equal(actual,expected)
    })
})
