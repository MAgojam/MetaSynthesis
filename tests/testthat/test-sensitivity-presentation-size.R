test_that('tab changes restore dynamic image size before the intermediate Results', {
    getFromNamespace('initProtoBuf','jmvcore')()
    for(name in c('loo','cumulative'))for(scale in c(1,1.25))for(family in names(mz_specs)) {
        native <- jmvcore::Options$new(package='MetaSynthesis',name='mzSynthesis')
        native$.addOption(jmvcore::OptionNumber$new(paste0('results/',name,'/heightScale'),scale))
        create <- function() {
            group <- jmvcore::Group$new(options=native,name='',title='Meta-analysis')
            group$add(jmvcore::Image$new(options=native,name=name,width=1040,height=750,mode='vector',clearWith=paste0(name,'PlotShow')))
            group
        }
        previous <- create();image <- previous$get(name)
        image$setSize(1040,1120)
        image$setState(list(renderVersion=3L,layoutSize=list(width=1040L,height=1120L)))
        image$.setPath('cached-sensitivity.svg');image$setVisible(TRUE)
        savedState <- image$state
        snapshot <- mz_service('mzSynthesisPresentationSnapshot')(previous)
        payload <- image$asProtoBuf(includeState=FALSE)
        settings <- mz_model_options(family)
        for(section in c('model','forest','funnel','diagnostics','sensitivity','bias')) {
            fresh <- create();restored <- fresh$get(name)
            restored$fromProtoBuf(payload,'uiSection',character())
            restored$setState(savedState)
            fresh$setState(list(key=list(family=family),presentation=snapshot))
            # Riproduce il difetto: il Core ha applicato l'altezza del .r.yaml.
            expect_equal(restored$size$height,as.integer(round(750*scale)))
            settings$uiSection <- section
            expect_true(mz_service('mzSynthesisRestorePresentation')(fresh,settings))
            expect_equal(restored$size$height,as.integer(1120*scale))
            expect_true(restored$visible)
            expect_identical(restored$filePath,'cached-sensitivity.svg')
            expect_identical(restored$state,savedState)
        }
    }
})
