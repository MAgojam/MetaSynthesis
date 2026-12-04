test_that('larger Forest defaults increase row spacing and text without moving study data', {
    data <- mz_model_data()[rep(seq_len(13),length.out=24),]
    data$study <- sprintf('Synthetic study %02d',seq_len(24))
    options <- list(method='REML',addfit=TRUE,addpred=TRUE,showweights=TRUE,
        shadeRows=TRUE,pchForest='bSquare',steps=5L,xAxisTitle='',mainTitle='',
        forestOrder='none',ordSubgr=FALSE,translate=identity)
    measure <- function(model,width,height,font) {
        grDevices::pdf(NULL,width=width/96,height=height/96)
        on.exit(grDevices::dev.off(),add=TRUE)
        o <- utils::modifyList(model$options,options)
        layout <- mz_service('mzSynthesisForestLayout')(model$context,95,
            model$key$measure,options=o)
        columns <- mz_service('mzSynthesisForestColumns')(model$context,o,identity)
        layout$args$cex <- font
        geometry <- mz_service('mzSynthesisForestGeometry')(layout$args,columns,
            layout$args$slab,model$context)
        plotted <- do.call(metafor::forest,geometry$args)
        rob <- mz_service('mzSynthesisRobRows')(model$context,geometry$args,plotted)
        list(cex=geometry$args$cex,pitch=graphics::par('pin')[2]/diff(geometry$args$ylim),
            rows=rob$rows,index=rob$index,values=geometry$args$ilab)
    }
    for(family in names(mz_specs))for(grouped in c(FALSE,TRUE)) {
        model <- mz_fit_model(family,data,list(subgroup=if(grouped)'group' else NULL))
        before <- model$context$fit[c('yi','vi','beta','se','ci.lb','ci.ub','tau2','I2')]
        old <- measure(model,700,520,.85)
        new <- measure(model,800,650,.95)
        expect_gt(new$pitch,old$pitch)
        expect_gt(new$cex,old$cex)
        expect_identical(new$rows,old$rows)
        expect_identical(new$index,old$index)
        expect_identical(new$values,old$values)
        expect_identical(model$context$fit[names(before)],before)
    }
})

test_that('Forest readability renderer replaces an old saved image only once', {
    image <- jmvcore::Image$new(options=jmvcore::Options$new(package='MetaSynthesis',name='mzSynthesis'),
        name='forest',mode='vector')
    key <- list(kind='forest',rob=NULL)
    image$setState(key);image$.setPath('older.svg');image$.setPlot('older-plot')
    key$renderVersion <- 1L
    expect_true(mz_service('mzSynthesisForestState')(image,key))
    expect_null(image$filePath)
    expect_null(image$.__enclos_env__$private$.plot)
    image$.setPath('current.svg')
    expect_false(mz_service('mzSynthesisForestState')(image,key))
    expect_identical(image$filePath,'current.svg')
})
