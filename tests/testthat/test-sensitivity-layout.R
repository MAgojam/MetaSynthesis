test_that('sensitivity headers and two-line rows fit at the actual image size', {
    actualForest <- metafor::forest
    captured <- NULL
    testthat::local_mocked_bindings(forest=function(...) {
        captured <<- list(...)
        actualForest(...)
    },.package='metafor')
    model <- mz_fit_model('means')
    # Stessi problemi della segnalazione: 24 studi, tre sottogruppi, PI.
    model$context$labels <- sprintf('Synthetic study %02d',seq_len(24L))
    raw <- lapply(seq_len(24L),function(i)list(study=model$context$labels[i],
        group=rep(c('Community','Hospital','Outpatient'),each=8L)[i],
        estimate=.3,lower=.1,upper=.5,p=.01,I2=.85,tau=.2,tau2=.04,
        piLower=-.1,piUpper=.7,reference=.3,k=7L,step=i))
    model$context$groups <- lapply(c('Community','Hospital','Outpatient'),function(g)
        list(group=g,estimate=.3,lower=.1,upper=.5,p=.01,I2=.85,tau2=.04,
            piLower=-.1,piUpper=.7))
    before <- serialize(raw,NULL)
    for(kind in c('loo','cumulative'))for(prediction in c(FALSE,TRUE)) {
        o <- utils::modifyList(model$options,list(leave1outPrediction=prediction,
            cumulativePrediction=prediction,leave1outOrder='none',leave1outGroupOrder=FALSE,
            cumulativeOrder='study',cumulativeDirection='none',cumulativeGroupOrder=FALSE))
        data <- mz_service('mzSynthesisSensitivityPlotData')(raw,model$context,model$key,o,kind)
        expect_gt(data$height,750)
        # Il dispositivo ha le dimensioni effettivamente assegnate al risultato:
        # non basta controllare una distanza astratta nelle coordinate y.
        grDevices::pdf(NULL,width=1040/96,height=data$height/96)
        tryCatch({
            expect_true(mz_service('mzSynthesisSensitivityPlot')(raw,model$context,model$key,o,kind))
            headingY <- captured$ylim[2]-1
            separatorY <- captured$ylim[2]-2
            textHeight <- graphics::strheight('Ag',cex=.95)
            groupHeight <- graphics::strheight('Ag',cex=.85)
            headers <- vapply(data$headers,`[[`,0,'y')
            expect_gt(headingY-textHeight/2,separatorY)
            expect_gt(separatorY,max(headers)+groupHeight/2)
            if(prediction) {
                piHeight <- graphics::strheight('PI [-0.100, 0.700]',cex=.85)
                expect_gt(.95,(textHeight+piHeight)/2)
                expect_gt(min(abs(diff(data$y)))-.95,(textHeight+piHeight)/2)
                # Spazio fisico effettivo, almeno 28 px fra righe con PI.
                pixels <- min(abs(diff(data$y)))/diff(graphics::par('usr')[3:4])*
                    graphics::par('pin')[2]*96
                expect_gte(pixels,28)
            }
            for(j in seq_along(data$headers)) {
                first <- data$sections[[j]]$start
                expect_gt(headers[j]-data$y[first],(textHeight+groupHeight)/2)
                expect_lte(headers[j]-data$y[first],1.3)
            }
            expect_identical(serialize(raw,NULL),before)
        },finally=grDevices::dev.off())
    }
})

test_that('sensitivity height grows with content and respects native resize factors', {
    options <- jmvcore::Options$new(package='MetaSynthesis',name='mzSynthesis')
    image <- jmvcore::Image$new(options=options,name='loo',width=1040,height=750,mode='vector')
    options$.addOption(jmvcore::OptionNumber$new('results/loo/heightScale',1.25))
    image$setSize(1040,1200)
    expect_equal(image$size$height,1500L)
    expect_equal(image$size$width,1040L)
})
