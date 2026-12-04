test_that('complete cumulative plot preserves the prefixes and native table data', {
    actualForest <- metafor::forest
    captured <- plotted <- NULL
    testthat::local_mocked_bindings(forest=function(...) {
        captured <<- list(...);plotted <<- actualForest(...);invisible(plotted)
    },.package='metafor')
    grDevices::pdf(NULL,width=10.4,height=7.5)
    on.exit(grDevices::dev.off(),add=TRUE)
    for(family in names(mz_specs))for(method in c('FE','REML'))for(grouped in c(FALSE,TRUE)) {
        model <- mz_fit_model(family,extra=list(method=method,subgroup=if(grouped)'group' else NULL))
        o <- utils::modifyList(model$options,list(cumulativeOrder='study',cumulativeDirection='desc',
            cumulativePrediction=method!='FE',cumulativeGroupOrder=TRUE,cumulativeShade=TRUE))
        raw <- mz_service('mzSynthesisSensitivity')(model$context,model$key,'cumulative',o)
        before <- serialize(raw,NULL)
        for(back in c(FALSE,TRUE)) {
            o$backTransform <- back
            data <- mz_service('mzSynthesisSensitivityPlotData')(raw,model$context,model$key,o,'cumulative')
            expect_equal(sum(data$rows$summary),0)
            expect_equal(nrow(data$rows),length(raw))
            expect_true(all(diff(data$y)<0))
            expected <- mz_service('mzSynthesisSensitivityRows')(raw,model$context,model$key,'cumulative',o,list(transform=identity))
            expect_equal(data$rows$label,vapply(expected,`[[`,'','study'))
            expect_equal(data$rows$estimate,vapply(expected,`[[`,0,'estimate'))
            expect_true(mz_service('mzSynthesisSensitivityPlot')(raw,model$context,model$key,o,'cumulative'))
            expect_equal(captured$x,data$rows$estimate)
            expect_equal(captured$rows,data$y)
            expect_equal(ncol(captured$ilab),if(method=='FE')3L else 5L)
            expect_equal(captured$ilab[1,3],'\u2014')
            expect_true(all(vapply(data$sections,function(s)
                isTRUE(all.equal(s$estimate,data$rows$estimate[s$end],tolerance=1e-8)),logical(1))))
            bounds <- c(data$rows$lower,data$rows$upper,
                if(o$cumulativePrediction)c(data$rows$piLower,data$rows$piUpper))
            bounds <- bounds[is.finite(bounds)]
            expect_lte(plotted$alim[1],min(bounds));expect_gte(plotted$alim[2],max(bounds))
            expect_gt(min(captured$ilab.xpos),plotted$alim[2])
            expect_identical(serialize(raw,NULL),before)
        }
    }
})
