test_that('corrected Funnel renderer invalidates an older saved image once', {
    image <- jmvcore::Image$new(options=jmvcore::Options$new(package='MetaSynthesis',name='mzSynthesis'),
        name='funnel',mode='vector')
    key <- list(kind='funnel',options=list(enhanceFunnel=TRUE))
    image$setState(key);image$.setPath('older-funnel.svg');image$.setPlot('older-plot')
    key$renderVersion <- 1L
    expect_true(mz_service('mzSynthesisFunnelState')(image,key))
    expect_null(image$filePath)
    # Il getter pubblico plot costruisce un Plot quando la cache è NULL.
    expect_null(image$.__enclos_env__$private$.plot)
    image$.setPath('corrected-funnel.svg')
    expect_false(mz_service('mzSynthesisFunnelState')(image,key))
    expect_identical(image$filePath,'corrected-funnel.svg')
})
