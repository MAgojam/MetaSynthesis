test_that('cumulative Study directions select the right prefixes and estimates', {
    data <- mz_model_data()[1:6,]
    data$study <- c('Delta','Alpha','Charlie','Bravo','Alpha','Echo')
    data$vi <- c(.06,.01,.05,.03,.04,.02)
    model <- mz_fit_model('generic',data,list(method='FE'))
    specs <- list(
        list(order='study',direction='none',index=1:6),
        list(order='study',direction='asc',index=c(2,5,4,3,1,6)),
        list(order='study',direction='desc',index=c(6,1,3,4,2,5)),
        list(order='se',direction='asc',index=c(2,6,4,5,3,1)),
        list(order='se',direction='desc',index=c(1,3,5,4,6,2)),
        list(order='variable',direction='asc',index=c(2,6,4,5,3,1)),
        list(order='variable',direction='desc',index=c(1,3,5,4,6,2)),
        # Anche una chiamata R senza normalizzazione UI resta deterministica.
        list(order='se',direction='none',index=c(2,6,4,5,3,1)))
    for(spec in specs) {
        rows <- mz_service('mzSynthesisSensitivity')(model$context,model$key,'cumulative',
            list(cumulativeOrder=spec$order,cumulativeDirection=spec$direction,
                cumulativePrediction=FALSE),ordering=data$vi)
        expect_identical(vapply(rows,`[[`,'','study'),data$study[spec$index])
        for(i in seq_along(rows)) {
            index <- spec$index[seq_len(i)]
            estimate <- stats::weighted.mean(data$yi[index],1/data$vi[index])
            margin <- stats::qnorm(.975)*sqrt(1/sum(1/data$vi[index]))
            expect_equal(rows[[i]]$estimate,estimate,tolerance=1e-10)
            expect_equal(rows[[i]]$lower,estimate-margin,tolerance=1e-10)
            expect_equal(rows[[i]]$upper,estimate+margin,tolerance=1e-10)
            expect_equal(rows[[i]]$k,i)
        }
    }
})

test_that('cumulative label sorting and No Order apply independently within subgroups', {
    data <- mz_model_data()[1:6,]
    data$study <- c('C','B','A','C','B','A')
    data$group <- factor(c('Z','A','Z','A','Z','A'))
    model <- mz_fit_model('generic',data,list(method='FE',subgroup='group'))
    for(spec in list(list(direction='none',index=c(2,4,6,1,3,5)),
                     list(direction='asc',index=c(6,2,4,3,5,1)),
                     list(direction='desc',index=c(4,2,6,1,5,3)))) {
        rows <- mz_service('mzSynthesisSensitivity')(model$context,model$key,'cumulative',
            list(cumulativeOrder='study',cumulativeDirection=spec$direction,
                cumulativePrediction=FALSE))
        expect_identical(vapply(rows,`[[`,'','study'),data$study[spec$index])
        expect_identical(vapply(rows,`[[`,'','group'),c('A','A','A','Z','Z','Z'))
        for(i in seq_along(rows)) {
            start <- if(i<=3)1L else 4L
            index <- spec$index[start:i]
            expect_equal(rows[[i]]$estimate,
                stats::weighted.mean(data$yi[index],1/data$vi[index]),tolerance=1e-10)
        }
    }
})

test_that('cumulative prefixes agree directly with metafor cumul across six families', {
    for(family in names(mz_specs))for(direction in c('none','asc','desc')) {
        model <- mz_fit_model(family)
        ctx <- model$context
        values <- if(direction=='none')seq_along(ctx$yi) else ctx$labels
        native <- metafor::cumul(ctx$fit,order=values,decreasing=direction=='desc',
            collapse=FALSE,progbar=FALSE)
        rows <- mz_service('mzSynthesisSensitivity')(ctx,model$key,'cumulative',
            list(cumulativeOrder='study',cumulativeDirection=direction,cumulativePrediction=FALSE))
        expect_identical(vapply(rows,`[[`,'','study'),as.character(native$slab))
        for(field in c('estimate','lower','upper','p','tau2','I2')) {
            target <- switch(field,lower='ci.lb',upper='ci.ub',p='pval',field)
            expected <- as.numeric(native[[target]])
            if(field=='I2')expected <- expected/100
            actual <- vapply(rows,`[[`,0,field)
            if(field %in% c('tau2','I2')) {
                # cumul restituisce 0 a k=1; il modulo segnala esplicitamente
                # l'eterogeneità non stimabile, come già dichiarato nelle note.
                keep <- native$k>=2
                expect_true(all(is.na(actual[!keep])))
                expect_equal(actual[keep],expected[keep],tolerance=1e-8,
                    info=paste(family,direction,field))
            } else expect_equal(actual,expected,tolerance=1e-8,
                info=paste(family,direction,field))
        }
        expect_equal(vapply(rows,`[[`,0,'k'),as.numeric(native$k))
        expect_equal(rows[[length(rows)]]$estimate,as.numeric(ctx$fit$b),tolerance=1e-8)
    }
})

test_that('cumulative ordering keeps tied studies stable and missing keys last', {
    model <- mz_fit_model('generic',mz_model_data()[1:6,],list(method='FE'))
    values <- c(2,NA,1,1,3,NA)
    for(spec in list(list(direction='asc',index=c(3,4,1,5,2,6)),
                     list(direction='desc',index=c(5,1,3,4,2,6)))) {
        rows <- mz_service('mzSynthesisSensitivity')(model$context,model$key,'cumulative',
            list(cumulativeOrder='variable',cumulativeDirection=spec$direction,
                cumulativePrediction=FALSE),ordering=values)
        expect_identical(vapply(rows,`[[`,'','study'),model$context$labels[spec$index])
        expect_identical(length(rows),length(values))
        expect_equal(rows[[length(rows)]]$estimate,as.numeric(model$context$fit$b),tolerance=1e-10)
        ranks <- integer(length(values));ranks[spec$index] <- seq_along(values)
        native <- metafor::cumul(model$context$fit,order=ranks,collapse=FALSE,progbar=FALSE)
        expect_equal(vapply(rows,`[[`,0,'estimate'),as.numeric(native$estimate),tolerance=1e-10)
    }
})

test_that('cumulative subgroup order moves sections without changing prefixes', {
    raw <- list(
        list(study='Z2',group='Z',step=1L,k=1L,estimate=.2,lower=.1,upper=.3),
        list(study='Z1',group='Z',step=2L,k=2L,estimate=.4,lower=.3,upper=.5),
        list(study='A2',group='A',step=1L,k=1L,estimate=-.2,lower=-.3,upper=-.1),
        list(study='A1',group='A',step=2L,k=2L,estimate=-.4,lower=-.5,upper=-.3))
    for(reverse in c(FALSE,TRUE)) {
        index <- if(reverse)1:4 else c(3,4,1,2)
        rows <- mz_service('mzSynthesisSensitivityRows')(raw,list(),list(),'cumulative',
            list(cumulativeGroupOrder=reverse),list(transform=identity))
        expect_identical(rows,raw[index])
    }
})
