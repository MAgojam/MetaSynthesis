# Il Core carica scripts da R/<pacchetto>/ e adotta l'SVG nel proprio result Svg.
# Il metadata conserva dati escapati; il codice eseguibile non contiene testo del dataset.
mzSynthesisD3Svg <- function(payload,script,className="mz-ms-sunset") {
    mzEscape <- function(text) {
        for(pair in list(c('&','&amp;'),c('<','&lt;'),c('>','&gt;'),c('"','&quot;')))
            text <- gsub(pair[1],pair[2],text,fixed=TRUE)
        text
    }
    data <- jsonlite::toJSON(payload,auto_unbox=TRUE,digits=NA,na='null',null='null')
    height <- if(is.null(payload$height))590L else as.integer(payload$height)
    width <- if(is.null(payload$width))700L else as.integer(payload$width)
    displayWidth <- if(is.null(payload$displayWidth))width else as.integer(payload$displayWidth)
    displayHeight <- height*displayWidth/width
    sizing <- if(isTRUE(payload$responsive))' style="max-width:100%;height:auto" preserveAspectRatio="xMinYMin meet"' else ''
    paste0('<svg xmlns="http://www.w3.org/2000/svg" class="',className,'" ',
        'width="',displayWidth,'" height="',displayHeight,'" viewBox="0 0 ',width,' ',height,'"',sizing,' role="img" ',
        'aria-label="',mzEscape(payload$text$title),'">',
        '<metadata class="mz-ms-data">',mzEscape(data),'</metadata></svg>',
        '<script>',script,'</script>')
}

# Cache, assets e inizializzazione condivisi da tutti i risultati SVG D3.
# Gli argomenti payload/script sono valutati soltanto quando il contenuto cambia.
mzSynthesisSvgPresent <- function(result,signature,payload,script,className="mz-ms-sunset") {
    signature$svgVersion <- 3L
    signature$locale <- mzSynthesisLocaleKey()
    if(!identical(result$state,signature)||!nzchar(result$content)) {
        result$setContent(mzSynthesisD3Svg(payload,script,className))
        result$setScripts(c('extdata/d3.min.js','extdata/mz-svg.js',
            'extdata/mz-sunset.js','extdata/mz-static.js','extdata/mz-estimators.js'))
        result$setState(signature)
    }
    result$setVisible(TRUE)
}

# Sorgente leggibile, non minificato: solo elementi del nostro SVG, nessun bridge.
mzSynthesisSunsetScript <- function() "globalThis.mzSynthesisRenderSunset();"
