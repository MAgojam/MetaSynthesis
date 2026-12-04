for (family in names(mz_specs)) local({
    current <- family
    test_that(paste(current,'cannot render a covariate plot without continuous covariates'), {
        for (moderators in list(character(),'group')) {
            model <- mz_fit_model(current,extra=list(moderator=moderators))
            expect_length(model$key$covariates,0L)
            expect_false(mz_service('mzSynthesisClassicPlot')(list(name='scatter'),
                list(context=model$context,key=model$key),NULL,model$options))
        }
        data <- mz_model_data();data$mod <- as.integer(data$mod)
        for (moderators in list('mod',c('mod','group'))) {
            model <- mz_fit_model(current,data,extra=list(moderator=moderators))
            expect_identical(model$key$covariates,'mod')
        }
    })
})
