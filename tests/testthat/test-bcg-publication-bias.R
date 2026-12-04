# Conteggi BCG pubblici, per riprodurre il confronto desktop dell'autore.
mz_bcg_counts <- function() data.frame(study=paste0('BCG ',seq_len(13L)),
    ai=c(4,6,3,62,33,180,8,505,29,17,186,5,27),
    bi=c(119,300,228,13536,5036,1361,2537,87886,7470,1699,50448,2493,16886),
    ci=c(11,29,11,248,47,372,10,499,45,65,141,3,29),
    di=c(128,274,209,12619,5761,1079,619,87892,7232,1600,27197,2338,17825))

test_that('BCG log odds ratio publication-bias results retain their estimator', {
    for(method in c('FE','REML')) {
        model <- mz_fit_model('dichotomous',mz_bcg_counts(),
            extra=list(measureDich='OR',method=method))
        ctx <- model$context
        egger <- mz_service('mzSynthesisDerived')('regtest',ctx$fit,model$key)
        trim <- mz_service('mzSynthesisDerived')('trimfill',ctx$fit,model$key)
        rank <- metafor::ranktest(ctx$fit)
        options <- utils::modifyList(model$options,list(fsntype='Rosenthal',fsnExact=FALSE))
        fsn <- mz_service('mzSynthesisFsn')(ctx,model$key,options)
        expect_equal(fsn$fsnum,607)
        expect_equal(as.numeric(rank$tau),2/78,tolerance=1e-10)
        expect_equal(rank$pval,.9523619,tolerance=1e-6)
        if(method=='FE') {
            expect_equal(egger$zval,-5.283993,tolerance=1e-6)
            expect_lt(egger$pval,.001)
            expect_equal(trim$k0,4)
        } else {
            expect_equal(egger$zval,-.7742903,tolerance=1e-6)
            expect_equal(egger$pval,.4387591,tolerance=1e-6)
            expect_equal(trim$k0,0)
            expect_equal(as.numeric(trim$b),-.7451778,tolerance=1e-6)
            expect_equal(trim$pval,6.1826e-5,tolerance=1e-6)
        }
        expect_equal(egger$zval,metafor::regtest(ctx$fit)$zval)
        expect_equal(trim$pval,metafor::trimfill(ctx$fit)$pval)
        expect_true(is.na(trim$p.k0)) # L0 non fornisce un test del numero di studi.
    }
})
