# Backend means: lifecycle, cache e delega ai servizi del pacchetto.
mzMeanDifferencesClass <- R6::R6Class('mzMeanDifferencesClass', inherit=mzMeanDifferencesBase,
    private=list(
        .cache=NULL,
        .init=function() {
            mzSynthesisUpdateHelp(self$results,self$options)
        },
        .postInit=function() {
            # L'engine chiama init PRIMA di load: solo qui la cache è disponibile.
            mzSynthesisCompactResultKeys(self$results)
            mzSynthesisRestorePresentation(self$results,self$options)
            mzSynthesisUpdateHelp(self$results,self$options)
        },
        .run=function() {
            for(item in self$results$items)if(grepl('^analysisNotice[0-9]*$',item$name))
                self$results$remove(item$name)
            mzSynthesisUpdateHelp(self$results,self$options)
            tryCatch({
                request <- mzSynthesisRequest(self$options, self$data)
                if(!request$ready) {
                    mzSynthesisHide(self$results,keepHelp=TRUE)
                    self$results$setState(NULL)
                    if(!identical(request$reason,'missing'))
                        mzSynthesisNotice(self$results, self$options, request$message,position=2L)
                    return()
                }
                if(is.null(private$.cache))private$.cache <- self$results$state
                if(!is.null(private$.cache$key))private$.cache$key <- mzSynthesisKeyHash(private$.cache$key)
                if(is.null(private$.cache) || !identical(private$.cache$key, request$key)) {
                    messages <- character()
                    context <- withCallingHandlers(
                        private$.mzCompute(request),
                        warning=function(w) {
                            messages <<- unique(c(messages, conditionMessage(w)))
                            invokeRestart('muffleWarning')
                        })
                    private$.cache <- list(key=request$key, context=context, messages=messages)
                }
                self$results$setState(private$.cache)
                mzSynthesisPresent(self$results, self$options, private$.cache,self$data)
                private$.cache$presentation <- mzSynthesisPresentationSnapshot(self$results)
                self$results$setState(private$.cache)
            }, error=function(error) {
                private$.cache <- NULL
                self$results$setState(NULL)
                mzSynthesisHide(self$results)
                if(identical(error$code, 'restart'))stop(error)
                mzSynthesisNotice(self$results, self$options, conditionMessage(error),
                    jmvcore::NoticeType$ERROR)
            })
        },
        .mzCompute=function(request) {
            prepared <- mzSynthesisPrepare(request, self$options$translate)
            mzSynthesisFit(prepared, request$key, self$options$translate)
        },
        .mzForest=function(image, ggtheme, theme, ...) {
            rob <- if(is.null(image))self$results$forest$state$rob else image$state$rob
            mzSynthesisForest(self$results$state$context, self$options$level,
                self$results$state$key$measure,self$options$backTransform,self$options$translate,self$options,rob)
        },
        .mzFunnel=function(image, ggtheme, theme, ...) {
            mzSynthesisFunnel(self$results$state$context, self$options$level,
                self$options$translate,self$results$state$key$measure,self$options$backTransform,self$options)
        },
        .mzClassic=function(image, ggtheme, theme, ...) {
            mzSynthesisClassicPlot(image,self$results$state,self$results$classicState$state,
                self$options)
        }
    ))
