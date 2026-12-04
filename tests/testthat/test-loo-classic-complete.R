test_that('complete LOO plot preserves metafor results and subgroup ordering', {
    actualForest <- metafor::forest
    captured <- plotted <- NULL
    testthat::local_mocked_bindings(forest=function(...) {
        captured <<- list(...)
        plotted <<- actualForest(...)
        invisible(plotted)
    },.package='metafor')
    grDevices::pdf(NULL,width=10.4,height=7.5)
    on.exit(grDevices::dev.off(),add=TRUE)
    for(family in names(mz_specs))for(method in c('FE','REML'))for(grouped in c(FALSE,TRUE)) {
        model <- mz_fit_model(family,extra=list(method=method,level=99,
            subgroup=if(grouped)'group' else NULL))
        o <- utils::modifyList(model$options,list(backTransform=FALSE,leave1outPrediction=method!='FE',
            leave1outOrder='studyDesc',leave1outGroupOrder=TRUE,leave1outShade=TRUE))
        raw <- mz_service('mzSynthesisSensitivity')(model$context,model$key,'loo',o)
        before <- serialize(raw,NULL)
        data <- mz_service('mzSynthesisLooPlotData')(raw,model$context,model$key,o)
        expect_equal(sum(data$rows$summary),if(grouped)2L else 1L)
        expect_true(all(diff(data$y)<0))
        expected <- mz_service('mzSynthesisSensitivityRows')(raw,model$context,model$key,'loo',o,list(transform=identity))
        expect_equal(data$rows$estimate[!data$rows$summary],vapply(expected,`[[`,0,'estimate'))
        if(!grouped) {
            native <- metafor::leave1out(model$context$fit)
            expect_equal(vapply(raw,`[[`,0,'estimate'),as.numeric(native$estimate),tolerance=1e-8)
            for(pair in list(c('lower','ci.lb'),c('upper','ci.ub'),c('p','pval')))
                expect_equal(vapply(raw,`[[`,0,pair[1]),as.numeric(native[[pair[2]]]),tolerance=1e-8)
            expect_equal(vapply(raw,`[[`,0,'I2')*100,as.numeric(native$I2),tolerance=1e-8)
            expect_equal(vapply(raw,`[[`,0,'tau2'),if(method=='FE')rep(NA_real_,length(raw)) else as.numeric(native$tau2),tolerance=1e-8)
            expect_equal(data$rows$estimate[data$rows$summary],as.numeric(model$context$fit$b))
        } else {
            expect_equal(vapply(data$headers,`[[`,'','label'),c('Z','A'))
            for(g in seq_along(data$headers)) {
                reference <- model$context$groups[[match(data$headers[[g]]$label,
                    vapply(model$context$groups,`[[`,'','group'))]]
                expect_equal(data$rows$estimate[which(data$rows$summary)[g]],reference$estimate)
                expect_equal(data$rows$tau[which(data$rows$summary)[g]],sqrt(reference$tau2))
            }
        }
        for(back in c(FALSE,TRUE)) {
            o$backTransform <- back
            expect_true(mz_service('mzSynthesisLooPlot')(raw,model$context,model$key,o))
            expect_equal(captured$x,data$rows$estimate)
            expect_equal(captured$rows,data$y)
            expect_gte(min(abs(diff(data$y))),1.3)
            expect_equal(captured$cex,.95)
            expect_equal(ncol(captured$ilab),if(method=='FE')3L else 5L)
            expect_identical(captured$ilab[,3],sprintf('%.1f',data$rows$I2*100))
            bounds <- c(data$rows$lower,data$rows$upper,
                if(o$leave1outPrediction)c(data$rows$piLower,data$rows$piUpper))
            bounds <- bounds[is.finite(bounds)]
            expect_lte(plotted$alim[1],min(bounds));expect_gte(plotted$alim[2],max(bounds))
            expect_gt(min(captured$ilab.xpos),plotted$alim[2])
            expect_lt(max(captured$ilab.xpos),plotted$textpos[2])
            selected <- which(!data$rows$summary&cumsum(!data$rows$summary)%%2L==1L)
            expectedShade <- if(o$leave1outPrediction)as.vector(rbind(data$y[selected],data$piY[selected])) else data$y[selected]
            expect_equal(captured$shade,expectedShade)
            expect_identical(serialize(raw,NULL),before)
        }
    }
})
