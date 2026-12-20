# La riduzione dello starter non cambia la disponibilità o i calcoli dell’analisi.
test_that('Comparative starters retain their input guidance and follow the missing-input lifecycle', {
    d <- mz_model_data()
    for(family in c('dichotomous','means')) {
        o <- mz_test_options(family,forest=FALSE)
        assignOption <- function(name,value) {option <- o$option(name);option$value <- value}
        a <- mz_test_analysis(o,data.frame(),analysisId=116L)
        a$init()
        expect_true(a$results$gettingStarted$visible)
        text <- a$results$gettingStarted$content
        expect_match(text,'Select the following required study variables:',fixed=TRUE)
        expect_match(text,'Optional study variables:',fixed=TRUE)
        expect_match(text,'mz-ms-help-native-icon',fixed=TRUE)
        expect_match(text,'<svg',fixed=TRUE)
        expect_false(grepl('mz-ms-help-compact',text,fixed=TRUE))
        expect_false(grepl('Help (?)',text,fixed=TRUE))
        expect_false(grepl('Info &amp; Notes',text,fixed=TRUE))
        if(family=='dichotomous')expect_match(text,'Non-events are counts, not the total group sizes.',fixed=TRUE)
        else expect_match(text,'Use standard deviations, not standard errors.',fixed=TRUE)
        expect_false(grepl('<script|<iframe',text))
        assignOption('study','study')
        for(name in names(mz_specs[[family]]$vars))assignOption(name,mz_specs[[family]]$vars[[name]])
        a <- mz_test_analysis(o,d,analysisId=116L)
        a$run()
        expect_false(a$results$gettingStarted$visible)
        expect_true(a$results$model$visible)
        assignOption(names(mz_specs[[family]]$vars)[1],NULL)
        a$run()
        expect_true(a$results$gettingStarted$visible)
        expect_match(a$results$gettingStarted$content,'mz-ms-help-native-icon',fixed=TRUE)
    }
})

test_that('The other five models retain input guidance and share the native Help icon', {
    ns <- asNamespace('MetaSynthesis')
    names <- c(correlations='mzCorrelations',reliability='mzAlphas',proportions='mzProportions',
        generic='mzEffectSizes',singleMean='mzSingleMean')
    for(name in names) {
        o <- get(paste0(name,'Options'),ns)$new()
        text <- mz_service('mzSynthesisGettingStarted')(o)
        expect_false(grepl('mz-ms-help-compact',text,fixed=TRUE))
        expect_match(text,'Select the following required study variables:',fixed=TRUE)
        expect_match(text,'mz-ms-help-common',fixed=TRUE)
        expect_match(text,'mz-ms-help-native-icon',fixed=TRUE)
        expect_match(text,'Measure type = Continuous.',fixed=TRUE)
    }
})

# Anche un’analisi vuota salvata con il vecchio HTML riceve il nuovo richiamo.
test_that('Previously saved comparative starter content is refreshed after loading', {
    o <- mz_test_options('dichotomous',forest=FALSE)
    a <- mz_test_analysis(o,data.frame(),analysisId=117L);a$init()
    a$results$gettingStarted$setContent('<section>Legacy starter</section>')
    path <- tempfile(fileext='.bin');on.exit(unlink(path),add=TRUE)
    a$.setStatePathSource(function()path);a$.save()
    b <- mz_test_analysis(o,data.frame(),analysisId=117L);b$.setStatePathSource(function()path)
    b$init();b$.load();b$postInit()
    expect_true(b$results$gettingStarted$visible)
    expect_match(b$results$gettingStarted$content,'Select the following required study variables:',fixed=TRUE)
    expect_match(b$results$gettingStarted$content,'mz-ms-help-native-icon',fixed=TRUE)
    expect_false(grepl('Legacy starter',b$results$gettingStarted$content,fixed=TRUE))
})
