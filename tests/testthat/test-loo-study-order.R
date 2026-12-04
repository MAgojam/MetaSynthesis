mz_loo_rows <- function(labels, groups=NULL) {
    lapply(seq_along(labels),function(i) {
        row <- list(study=labels[i],estimate=i/10,lower=i/10-.05,upper=i/10+.05,
            piLower=i/10-.1,piUpper=i/10+.1,p=i/100,reference=0,k=8L,step=i)
        if(!is.null(groups))row$group <- groups[i]
        row
    })
}

test_that('LOO study order preserves data order or sorts labels in either direction', {
    labels <- c('C','A','B','A',NA_character_)
    for(groups in list(NULL,rep('',length(labels)))) {
        raw <- mz_loo_rows(labels,groups)
        for(spec in list(list(mode='none',index=1:5),
                         list(mode='study',index=c(2,4,3,1,5)),
                         list(mode='studyDesc',index=c(1,3,2,4,5)),
                         list(mode='shift',index=5:1),
                         list(mode='estimate',index=1:5),list(mode='pval',index=1:5))) {
            rows <- mz_service('mzSynthesisSensitivityRows')(raw,list(fit=list(b=0)),list(),
                'loo',list(leave1outOrder=spec$mode),list(transform=identity))
            expect_identical(vapply(rows,`[[`,'','study'),labels[spec$index])
            expect_equal(vapply(rows,`[[`,0,'estimate'),spec$index/10)
            expect_identical(raw,mz_loo_rows(labels,groups))
        }
    }
})

test_that('LOO label direction sorts within subgroups without changing subgroup order', {
    raw <- mz_loo_rows(c('B','C','A','B'),c('Z','A','Z','A'))
    for(reverseGroups in c(FALSE,TRUE))for(mode in c('none','study','studyDesc')) {
        expected <- switch(mode,none=c(2,4,1,3),study=c(4,2,3,1),studyDesc=c(2,4,1,3))
        if(reverseGroups)expected <- c(expected[3:4],expected[1:2])
        rows <- mz_service('mzSynthesisSensitivityRows')(raw,list(),list(),'loo',
            list(leave1outOrder=mode,leave1outGroupOrder=reverseGroups),list(transform=identity))
        expect_equal(vapply(rows,`[[`,0,'estimate'),expected/10)
        expect_identical(vapply(rows,`[[`,'','group'),if(reverseGroups)c('Z','Z','A','A') else c('A','A','Z','Z'))
    }
})
