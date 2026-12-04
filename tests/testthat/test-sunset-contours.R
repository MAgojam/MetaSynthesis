test_that('Sunset separates pooled confidence limits and null significance contours', {
    for(family in names(mz_specs))for(inverse in c(FALSE,TRUE)) {
        model <- mz_fit_model(family,extra=list(subgroup='group'))
        options <- utils::modifyList(model$options,list(sunsetFunnel=TRUE,yaxis='sei',
            yaxisInv=inverse,backTransform=FALSE,sunsetPalette='red-yellow-green',enhanceFunnel=FALSE))
        state <- list(context=model$context,key=model$key)
        before <- serialize(model$context,NULL)
        without <- mz_service('mzSynthesisSunsetData')(state,options)
        options$enhanceFunnel <- TRUE
        with <- mz_service('mzSynthesisSunsetData')(state,options)
        expect_length(without$contours,0L)
        expect_equal(without$referenceFunnel$center,as.numeric(model$context$fit$b[1]))
        expect_identical(without$referenceFunnel$level,model$key$level)
        expect_equal(without$referenceFunnel$z,stats::qnorm(.975))
        expect_equal(vapply(with$contours,`[[`,0,'z'),stats::qnorm(1-c(.01,.05,.10)/2))
        expect_identical(vapply(with$contours,`[[`,'','label'),c('p = 0.01','p = 0.05','p = 0.10'))
        for(name in c('contours','extent','ticks','tickLabels')) {
            with[[name]] <- NULL;without[[name]] <- NULL
        }
        expect_identical(with,without)
        expect_identical(serialize(model$context,NULL),before)
    }
})

test_that('Sunset reference funnel follows the model confidence level without tau2', {
    for(level in c(90,95,99)) {
        model <- mz_fit_model('dichotomous',extra=list(level=level))
        options <- utils::modifyList(model$options,list(sunsetFunnel=TRUE,yaxis='sei',
            yaxisInv=FALSE,backTransform=FALSE,enhanceFunnel=FALSE))
        payload <- mz_service('mzSynthesisSunsetData')(list(context=model$context,key=model$key),options)
        z <- stats::qnorm((1+level/100)/2)
        expect_equal(payload$referenceFunnel$z,z)
        expect_equal(payload$referenceFunnel$center,as.numeric(model$context$fit$b[1]))
        expect_identical(payload$text$reference,paste0(level,'% pseudo-confidence limits'))
        bounds <- payload$referenceFunnel$center+c(-1,1)*z*payload$seMax
        expect_lte(payload$extent[1],bounds[1]);expect_gte(payload$extent[2],bounds[2])
        expect_length(payload$contours,0L)
    }
})

test_that('Sunset centers the pooled funnel using the actual Classic X limits', {
    grDevices::pdf(NULL,width=8,height=6)
    on.exit(grDevices::dev.off(),add=TRUE)
    for(family in names(mz_specs))for(inverse in c(FALSE,TRUE)) {
        model <- mz_fit_model(family)
        options <- utils::modifyList(model$options,list(sunsetFunnel=TRUE,yaxis='sei',
            yaxisInv=inverse,backTransform=FALSE,enhanceFunnel=FALSE))
        state <- list(context=model$context,key=model$key)
        metafor::funnel(model$context$fit,level=model$key$level,
            yaxis=if(inverse)'seinv' else 'sei')
        classic <- graphics::par('usr')[1:2]
        effect <- as.numeric(model$context$fit$b[1])
        payload <- mz_service('mzSynthesisSunsetData')(state,options)
        expect_equal(mean(payload$extent),effect,tolerance=1e-12)
        expect_equal(payload$extent,effect+c(-1,1)*max(abs(classic-effect)),tolerance=1e-12)
        expect_true(all(model$context$yi>=payload$extent[1]&model$context$yi<=payload$extent[2]))
        options$enhanceFunnel <- TRUE
        enhanced <- mz_service('mzSynthesisSunsetData')(state,options)
        # Geometria dell'originale Metafora D3, con quantile R non arrotondato.
        originalRange <- range(c(model$context$yi,
            -stats::qnorm(.995)*enhanced$seMax,stats::qnorm(.995)*enhanced$seMax,
            enhanced$referenceFunnel$center+c(-1,1)*enhanced$referenceFunnel$z*enhanced$seMax))
        expect_equal(enhanced$extent,originalRange+c(-1,1)*diff(originalRange)*.07)
    }
})

test_that('Sunset cache follows Significance contours and round-trips the old content', {
    model <- mz_fit_model('dichotomous')
    options <- utils::modifyList(model$options,list(sunsetFunnel=TRUE,yaxis='sei',
        yaxisInv=FALSE,backTransform=FALSE,enhanceFunnel=FALSE))
    state <- list(context=model$context,key=model$key)
    result <- jmvcore::Svg$new(jmvcore::Options$new(package='MetaSynthesis',name='mzSynthesis'),
        name='sunset',title='Sunset plot',clearWith=character())
    present <- mz_service('mzSynthesisSunsetPresent')
    present(result,state,options);original <- result$content
    expect_false(result$state$contours)
    options$enhanceFunnel <- TRUE;present(result,state,options)
    expect_true(result$state$contours)
    expect_false(identical(result$content,original))
    options$enhanceFunnel <- FALSE;present(result,state,options)
    expect_identical(result$content,original)
})
