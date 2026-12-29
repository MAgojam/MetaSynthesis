# Ripristino in postInit, dopo load e prima del Results intermedio del Core.
mzSynthesisPresentationSnapshot <- function(results) {
    snapshot <- list()
    for(item in results$items) {
        if(inherits(item,'Notice') || item$name %in% c('gettingStarted','classicState','roadmapState','precisionBiasState'))next
        value <- list(visible=item$visible,title=item$title,refs=item$getRefs())
        if(inherits(item,'Image'))value$renderMode <- item$mode
        if(inherits(item,'Table'))value$columns <- lapply(item$columns,function(column)
            list(title=column$title,superTitle=column$superTitle))
        snapshot[[item$name]] <- value
        if(!inherits(item,'Image'))item$setStatus('complete')
    }
    snapshot
}

mzSynthesisRestorePresentation <- function(results,options) {
    mzSynthesisClearExclusionNotice(results)
    excludedTable <- results$get('excludedStudies')
    if(!is.null(excludedTable))excludedTable$setVisible(FALSE)
    saved <- results$state$presentation
    if(is.null(saved) || mzSynthesisNeedsHelp(options) ||
       !identical(results$state$key$family,options$modelType))return(invisible(FALSE))
    for(name in names(saved)) {
        item <- results$get(name)
        if(is.null(item))next
        meta <- saved[[name]]
        if(name=='trimfillPlot' && !is.null(item$state$value)) {
            signature <- item$state
            signature$value <- mzSynthesisTrimfillCompact(signature$value)
            item$setState(signature)
        }
        # Image.fromProtoBuf riparte dalle dimensioni definite nel .r.yaml.
        # Ripristinare la base dinamica PRIMA del Results intermedio del Core:
        # aspettare .run causerebbe il salto 750 -> altezza del contenuto.
        if(inherits(item,'Image')) {
            mode <- if(!is.null(item$state$renderMode))item$state$renderMode else meta$renderMode
            if(!is.null(mode))item$setMode(mode)
        }
        if(inherits(item,'Image') && !is.null(item$state$layoutSize)) {
            size <- item$state$layoutSize
            item$setSize(size$width,size$height)
        }
        if(inherits(item,'Table')) {
            cached <- item$state
            # Migra la vecchia tabella Q/p separati usando i fit, senza ristimarli.
            if(name=='subgroups' && length(cached$rows) &&
               ('QTest' %in% names(cached$rows[[1]]) || !is.numeric(cached$rows[[1]]$I2))) {
                display <- mzSynthesisDisplay(results$state$key$measure,options$backTransform,options$translate)
                cached <- list(rows=mzSynthesisSubgroupRows(results$state$context,display,options$translate),note=cached$note)
            }
            if(name=='heterogeneity' && length(cached$rows) && !is.numeric(cached$rows[[1]]$tau2))
                cached <- list(rows=mzSynthesisHeterogeneityRows(results$state$context),note=cached$note)
            if(name=='model' && results$state$key$method=='FE' &&
               !identical(results$state$context$fit$test,'z') && length(cached$note)) {
                previous <- cached$note==options$translate('Test statistics: z-test (Fixed-Effects)')
                cached$note[previous] <- mzSynthesisInferenceNote(results$state$context$fit,results$state$key,options$translate)
            }
            if(name=='selectionTable' && length(cached$rows))cached$rows <-
                mzSynthesisSelectionRows(results$state$context,cached$rows,options$translate)
            if(!is.null(cached$rows))mzSynthesisTable(results,name,cached$rows,cached$note,cached$footnotes)
            for(column in intersect(names(meta$columns),names(item$columns))) {
                # Titoli dinamici del forest e della scala del confronto.
                # I titoli statici restano quelli del contratto corrente, anche dopo upgrade.
                # Le intestazioni statiche nuove prevalgono su quelle salvate prima
                # del layout compatto; misura e livello CI sono ripristinati esplicitamente.
                if(name %in% c('precisionBiasTable','maiveDiagnostics','maiveStudies') &&
                   !((name=='precisionBiasTable' && column=='estimate') ||
                     (name=='maiveStudies' && column=='effect')))next
                if(name %in% c('precisionBiasTable','maiveStudies','forestTable','estimatorComparison','predictionTable','hcTable','moderatorTests','contrastTable') || (name=='model' && column=='statistic') ||
                   (name=='subgroups' && column=='Q'))
                    item$columns[[column]]$setTitle(meta$columns[[column]]$title)
                item$columns[[column]]$setSuperTitle(meta$columns[[column]]$superTitle)
            }
        }
        if(name=='predictionTable') {
            entry <- results$roadmapState$state$entries$predictions
            value <- entry$value
            if(length(value$rows) && is.null(value$mzError) &&
               identical(entry$signature$locale,mzSynthesisLocaleKey())) {
                value$scale <- mzSynthesisDisplay(results$state$key$measure,options$backTransform,options$translate)$scale
                mzSynthesisPredictionTable(results,value,options)
            } else meta$visible <- FALSE
        }
        if(name=='precisionBiasTable')for(column in c('lower','upper'))
            item$columns[[column]]$setSuperTitle(jmvcore::format(options$translate('{level}% CI'),level=options$level))
        if(name=='forestTable')mzSynthesisForestSummaryHeaders(item,results$state$key,options$translate)
        if(name=='model')item$setTitle(meta$title)
        refs <- meta$refs
        # Le cache della prima revisione non salvavano refs nello snapshot.
        if(is.null(refs) && name %in% c('model','heterogeneity','subgroups','forest','funnel'))
            refs <- mzSynthesisReferences(results$state$key)
        if(!is.null(refs))item$setRefs(refs)
        item$setVisible(meta$visible)
        # Non mostrare nel Results intermedio il grafico appena disattivato.
        showOption <- switch(name,trimfillPlot='trimfillPlotShow',
            selectionPlot='selectionPlotShow',heterogeneityProfile='profilePlotShow',
            estimatorPlot='estimatorPlotShow',excludedStudies='excludedStudiesShow',heterogeneityCI='heterogeneityCiShow',
            vifTable='vifTableShow',permutationPlot='permutationPlotShow',permutationTable='permutationTableShow',
            residualPlot='residualPlotShow',blupPlot='blupPlotShow',predictionPlot='predictionPlotShow',
            predictionTable='predictionTableShow',robSummary='robSummaryShow',robTraffic='robTrafficShow',
            asymmetryPlot='asymmetryPlotShow',asymmetryTable='asymmetryTableShow',selectionProfile='selectionProfileShow',NULL)
        if(!is.null(showOption) && !isTRUE(options[[showOption]]))item$setVisible(FALSE)
        if(name=='predictionPlot' && (!identical(results$roadmapState$state$predictionVersion,2L) ||
           !identical(item$state$locale,mzSynthesisLocaleKey())))item$setVisible(FALSE)
        if(name=='funnel' && mzSynthesisPooling(options)=='glmm' && length(options$moderator))item$setVisible(FALSE)
        if(name=='heterogeneityCI' && identical(options$method,'FE'))item$setVisible(FALSE)
        if(name %in% c('predictionPlot','predictionTable') && any(results$state$context$fit$coef.na))
            item$setVisible(FALSE)
        if(length(options$moderator) && name %in% c('radial','gosh','loo','looTable','cumulative',
            'cumulativeTable','pcurve','puniformBias','puniformEstimate','labbe'))item$setVisible(FALSE)
        if(name=='labbe' && (options$modelType!='dichotomous' || options$measureDich=='PETO'))item$setVisible(FALSE)
        if(mzSynthesisPooling(options)!='inverse' && name %in% c('estimatorPlot','estimatorComparison',
            'heterogeneityCI','heterogeneityProfile','influence','qq','likelihood','radial','baujat','gosh',
            'loo','looTable','cumulative','cumulativeTable','tost','tostSummary','tostTests','tostIntervals',
            'pcurve','puniformBias','puniformEstimate','selectionPlot','selectionProfile','selectionTable',
            'selectionFit','trimfillPlot','trimfillTable','tesTable','tesPower','biasTests',
            'permutationPlot','permutationTable','residualPlot','blupPlot','predictionPlot','predictionTable',
            'asymmetryPlot','asymmetryTable','scatter','labbe','report'))item$setVisible(FALSE)
        if(!inherits(item,'Image'))item$setStatus('complete')
    }
    mzSynthesisPresentExclusions(results,options,results$state)
    invisible(TRUE)
}
