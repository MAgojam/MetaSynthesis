test_that('Forest ignores selected RoB domains and ratings while RoB is off', {
    image <- jmvcore::Image$new(options=jmvcore::Options$new(package='MetaSynthesis',name='mzSynthesis'),
        name='forest',mode='vector',clearWith='forestRobShow')
    key <- list(key=list(family='dichotomous'),kind='forest')
    image$setState(key);image$.setPath('cached-forest.svg')
    image$.setPlot('cached-plot-object')
    for(domains in list(character(),'D1',c('D1','D2'),'D2',character())) {
        options <- list(modelType='dichotomous',forestRobShow=FALSE,robDomains=domains)
        key$rob <- mz_service('mzSynthesisRobCollect')(list(rows=1:3),options,NULL)
        expect_null(key$rob)
        expect_false(mz_service('mzSynthesisForestState')(image,key))
        expect_identical(image$filePath,'cached-forest.svg')
        expect_identical(image$plot,'cached-plot-object')
    }
})

test_that('Forest invalidates when effective RoB annotations change', {
    data <- data.frame(D1=c('Low','High','Unclear'),D2=c('High','Low','Low'))
    context <- list(rows=1:3)
    options <- list(modelType='dichotomous',forestRobShow=TRUE,robDomains='D1',translate=identity)
    image <- jmvcore::Image$new(options=jmvcore::Options$new(package='MetaSynthesis',name='mzSynthesis'),
        name='forest',mode='vector',clearWith='forestRobShow')
    key <- list(kind='forest',rob=NULL)
    for(domains in list('D1',c('D1','D2'),'D2',character())) {
        image$.setPath('cached-forest.svg')
        options$robDomains <- domains
        key$rob <- mz_service('mzSynthesisRobCollect')(context,options,data)
        expect_true(mz_service('mzSynthesisForestState')(image,key))
        expect_null(image$filePath)
    }
    options$robDomains <- 'D1';key$rob <- mz_service('mzSynthesisRobCollect')(context,options,data)
    mz_service('mzSynthesisForestState')(image,key);image$.setPath('cached-forest.svg')
    expect_false(mz_service('mzSynthesisForestState')(image,key))
    expect_identical(image$filePath,'cached-forest.svg')
    data$D1[1] <- 'High';key$rob <- mz_service('mzSynthesisRobCollect')(context,options,data)
    expect_true(mz_service('mzSynthesisForestState')(image,key))
    expect_null(image$filePath)
})
