test_that('Forest Study order uses labels and preserves ties and complete subgroup blocks', {
    data <- mz_model_data()
    data$study <- c('Zulu','Beta','Alpha','Beta','Echo','Delta','Kappa',
        'Gamma','Iota','Theta','Eta','Zeta','Mu')
    permutations <- list(none=seq_len(13L),
        study=c(3L,2L,4L,6L,5L,11L,8L,9L,7L,13L,10L,12L,1L),
        studyDesc=c(1L,12L,10L,13L,7L,9L,8L,11L,5L,6L,2L,4L,3L))
    for(family in names(mz_specs))for(grouped in c(FALSE,TRUE)) {
        model <- mz_fit_model(family,data,extra=list(moderator='mod',
            subgroup=if(grouped)'group' else NULL))
        ctx <- model$context;before <- serialize(ctx,NULL)
        for(mode in names(permutations))for(groupOrder in c(FALSE,TRUE)) {
            actual <- mz_service('mzSynthesisForestOrder')(ctx,
                list(forestOrder=mode,ordSubgr=groupOrder))
            expected <- permutations[[mode]]
            if(grouped) {
                groups <- if(groupOrder)c('A','Z') else c('Z','A')
                expected <- unlist(lapply(groups,function(group)
                    expected[as.character(ctx$grouping[expected])==group]),use.names=FALSE)
            }
            expect_identical(actual$indices,expected,info=paste(family,grouped,mode,groupOrder))
        }
        expect_identical(serialize(ctx,NULL),before)
    }
})
