# Adattato da Metafora: i factor sono quelli consegnati dal Core a MetaSynthesis.
for (family in names(mz_specs)) local({
    current <- family
    test_that(paste(current,'keeps numeric nominal and ordinal moderators categorical'), {
        data <- mz_model_data()
        for (ordered in c(FALSE,TRUE)) {
            data$code <- factor(rep(c(10,30,70),length.out=nrow(data)),ordered=ordered)
            attr(data$code,'values') <- c(10,30,70)
            categorical <- mz_fit_model(current,data,list(moderator='code'))
            expect_identical(categorical$key$factors,'code')
            expect_length(categorical$key$covariates,0L)
            expect_true(is.factor(categorical$prepared$mods$mod1))
            expect_false(is.ordered(categorical$prepared$mods$mod1))
            referenceData <- data
            referenceData$code <- factor(as.character(data$code),levels=levels(data$code),ordered=FALSE)
            reference <- do.call(metafor::rma,mz_native_args(current,data,
                list(mods=stats::model.matrix(~code,referenceData)[,-1,drop=FALSE])))
            expect_equal(as.numeric(categorical$context$fit$b),as.numeric(reference$b),tolerance=1e-9)
            mixed <- mz_fit_model(current,data,list(moderator=c('mod','code')))
            expect_identical(mixed$key$covariates,'mod')
            expect_identical(mixed$key$factors,'code')
            expect_equal(unname(mixed$context$fit$X),
                unname(stats::model.matrix(~mod+code,referenceData)),ignore_attr=TRUE)
        }
        continuous <- mz_fit_model(current,data,list(moderator='mod'))
        expect_identical(continuous$key$covariates,'mod')
        expect_length(continuous$key$factors,0L)
    })
})
