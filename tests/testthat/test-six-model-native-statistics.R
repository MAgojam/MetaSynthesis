# Adattato dal test omonimo Metafora: servizi nativi, senza renderer Interactive.
for (family in names(mz_specs)) local({
    current <- family
    test_that(paste(current,'statistics agree with independent metafor fits'), {
        for (method in c('FE','REML'))
            for (inference in if (method=='FE') 'z' else c('z','t','knha','adhoc')) {
                settings <- list(method=method,test=inference,level=99)
                fit <- mz_fit_model(current,extra=settings)$context$fit
                reference <- do.call(metafor::rma,mz_native_args(current,extra=settings))
                for (field in c('yi','vi','beta','se','zval','pval','ci.lb','ci.ub',
                                'tau2','I2','H2','QE','QEp'))
                    expect_equal(as.numeric(fit[[field]]),as.numeric(reference[[field]]),
                        tolerance=1e-9,info=paste(current,method,inference,field))
                expect_equal(as.numeric(stats::weights(fit)),as.numeric(stats::weights(reference)),
                    tolerance=1e-9)
            }
    })
})
