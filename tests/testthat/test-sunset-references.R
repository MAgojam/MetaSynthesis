test_that('Sunset method citation is restored even when cached content is reused', {
    model <- mz_fit_model('dichotomous')
    settings <- utils::modifyList(model$options,list(sunsetFunnel=TRUE,yaxis='sei',
        yaxisInv=FALSE,backTransform=FALSE,enhanceFunnel=FALSE))
    state <- list(key=model$key,context=model$context)
    result <- jmvcore::Svg$new(options=jmvcore::Options$new(package='MetaSynthesis',name='mzSynthesis'),
        name='sunset')
    present <- mz_service('mzSynthesisSunsetPresent')
    present(result,state,settings)
    expect_true('sunset' %in% result$getRefs())
    content <- result$content;signature <- result$state
    result$setRefs('metafor')
    present(result,state,settings)
    expect_true(all(c('metafor','metaforPackage','sunset') %in% result$getRefs()))
    expect_identical(result$content,content)
    expect_identical(result$state,signature)
})
