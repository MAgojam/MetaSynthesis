test_that('Forest subgroup order only moves complete sections and preserves study criteria', {
    modes <- c('none','study','studyDesc','obs','fit','prec','resid','rstandard','abs.resid','abs.rstandard')
    for(family in names(mz_specs)) {
        model <- mz_fit_model(family,extra=list(subgroup='group',moderator='mod'))
        ctx <- model$context
        initial <- serialize(ctx,NULL)
        predicted <- as.numeric(stats::fitted(ctx$fit))
        residual <- ctx$yi-predicted
        standardized <- stats::rstandard(ctx$fit)$z
        for(mode in modes) {
            expected <- switch(mode,none=seq_along(ctx$yi),study=order(ctx$labels),
                studyDesc=order(ctx$labels,decreasing=TRUE),obs=order(ctx$yi),fit=order(predicted),
                prec=order(ctx$vi,ctx$yi),resid=order(residual,ctx$yi),
                rstandard=order(standardized,ctx$yi),abs.resid=order(abs(residual),ctx$yi),
                abs.rstandard=order(abs(standardized),ctx$yi))
            sections <- list()
            for(reverse in c(FALSE,TRUE)) {
                ordering <- mz_service('mzSynthesisForestOrder')(ctx,
                    list(forestOrder=mode,ordSubgr=reverse))
                expect_identical(sort(ordering$indices),seq_along(ctx$yi))
                for(group in ordering$groups) {
                    expectedGroup <- expected[as.character(ctx$grouping[expected])==group]
                    observed <- ordering$indices[ordering$labels[ordering$indices]==group]
                    expect_identical(observed,expectedGroup,info=paste(family,mode,reverse,group))
                }
                sections[[length(sections)+1L]] <- ordering$groups
            }
            expect_identical(sections[[1]],rev(sections[[2]]))
        }
        expect_identical(serialize(ctx,NULL),initial)
    }
})

test_that('native Forest and risk-of-bias positions retain the same study identities', {
    model <- mz_fit_model('dichotomous',extra=list(subgroup='group',moderator='mod'))
    ctx <- model$context
    grDevices::pdf(NULL,width=12,height=10)
    on.exit(grDevices::dev.off(),add=TRUE)
    for(mode in c('none','study','studyDesc','obs','fit','prec','resid','rstandard','abs.resid','abs.rstandard'))
        for(reverse in c(FALSE,TRUE)) {
            options <- list(forestOrder=mode,ordSubgr=reverse,addfit=FALSE,addpred=FALSE,
                showweights=TRUE,shadeRows=FALSE,pchForest='bSquare',steps=5L,xAxisTitle='')
            ordering <- mz_service('mzSynthesisForestOrder')(ctx,options)
            layout <- mz_service('mzSynthesisForestLayout')(ctx,95,model$key$measure,options=options)
            expect_identical(order(layout$args$order),ordering$indices)
            plotted <- do.call(metafor::forest,layout$args)
            positions <- mz_service('mzSynthesisRobRows')(ctx,layout$args,plotted)
            expect_identical(positions$index,rev(ordering$indices))
            # Associare dati e domini RoB agli indici, anche con etichette duplicate.
            expect_identical(ctx$labels[positions$index],ctx$labels[rev(ordering$indices)])
        }
})
