# Sette guide iniziali: solo testo statico tradotto, nessun codice eseguibile o tabella di risultati.
mzSynthesisEscape <- function(text) {
    text <- gsub('&','&amp;',text,fixed=TRUE)
    text <- gsub('<','&lt;',text,fixed=TRUE)
    text <- gsub('>','&gt;',text,fixed=TRUE)
    gsub('"','&quot;',text,fixed=TRUE)
}

mzSynthesisHelpItem <- function(label,text)paste0('<li><strong>',mzSynthesisEscape(label),'</strong>: ',
    mzSynthesisEscape(text),'</li>')

# Stesso tracciato vettoriale dell’icona Help del Core; nessun carattere sostitutivo.
mzSynthesisNativeHelpIcon <- function(mzTranslate=mzSynthesisIdentity) {
    paste0('<svg class="mz-ms-help-native-icon" xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" role="img" aria-label="',
        mzSynthesisEscape(mzTranslate('Help')),'" focusable="false">',
        '<path fill="currentColor" d="M12 2C6.48 2 2 6.48 2 12s4.48 10 10 10 10-4.48 10-10S17.52 2 12 2zm1 17h-2v-2h2v2zm2.07-7.75l-.9.92C13.45 12.9 13 13.5 13 15h-2v-.5c0-1.1.45-2.1 1.17-2.83l1.24-1.26c.37-.36.59-.86.59-1.41 0-1.1-.9-2-2-2s-2 .9-2 2H8c0-2.21 1.79-4 4-4s4 1.79 4 4c0 .88-.36 1.68-.93 2.25z"/></svg>')
}

# Un solo blocco comune: le sette guide aggiungono soltanto i propri input specifici.
mzSynthesisCommonHelp <- function(options) {
    . <- options$translate
    items <- c(
        mzSynthesisHelpItem(.('Year'),.('Optional integer years or text labels, for example 2020–2022 or In press. Year is descriptive and is not added as a moderator automatically.')),
        mzSynthesisHelpItem(.('Subgroup'),.('An optional nominal or ordinal variable for subgroup analysis.')),
        mzSynthesisHelpItem(.('Moderators'),.('Assign optional continuous covariates and nominal or ordinal factors to the Moderators box.')))
    moderatorNotice <- paste0('<aside class="mz-ms-help-moderator-notice"><p><strong>',
        mzSynthesisEscape(.('Moderators: a covariate must have Measure type = Continuous.')),
        '</strong> ',mzSynthesisEscape(.('Data type can be Integer or Decimal.')),'</p></aside>')
    paste0('<div class="mz-ms-help-common"><p>',mzSynthesisEscape(.('Optional study variables:')),
        '</p><ul>',paste(items,collapse=''),'</ul>',moderatorNotice,'<hr><p class="mz-ms-help-native">',
        mzSynthesisNativeHelpIcon(.),'<strong>',mzSynthesisEscape(.('Help')),'</strong>: ',
        mzSynthesisEscape(.('Use the Help icon on the right of jamovi for guidance on this model, its parameters and options, and interpretation of the results.')),
        '</p></div>')
}

mzSynthesisGettingStarted <- function(options) {
    . <- options$translate
    kind <- options$modelType
    title <- switch(kind,
        correlations=.('Getting Started with Correlation Meta-Analysis'),
        reliability=.('Getting Started with Reliability Generalization'),
        dichotomous=.('Getting Started with Dichotomous Meta-Analysis'),
        means=.('Getting Started with Mean Differences Meta-Analysis'),
        singleMean=.('Getting Started with One-Group Means Meta-Analysis'),
        proportions=.('Getting Started with Proportions Meta-Analysis'),
        generic=.('Getting Started with Effect Size Meta-Analysis'))
    mzItem <- mzSynthesisHelpItem
    required <- switch(kind,
        correlations=c(mzItem(.('Correlation coefficient'),.('The correlation reported by each study.')),
            mzItem(.('Sample size'),.('The number of participants in each study.'))),
        reliability=c(mzItem(.('Cronbach’s alpha'),.('The reliability coefficient reported by each study.')),
            mzItem(.('Number of items'),.('The number of items in the instrument.')),
            mzItem(.('Sample size'),.('The number of participants in each study.'))),
        dichotomous=c(mzItem(.('Experimental Group'),.('Two columns: number of events and number of non-events.')),
            mzItem(.('Control Group'),.('Two columns: number of events and number of non-events.'))),
        means=c(mzItem(.('Group One'),.('Three columns: mean, standard deviation and sample size.')),
            mzItem(.('Group Two'),.('Three columns: mean, standard deviation and sample size.'))),
        singleMean=mzItem(.('One Group'),.('Three columns: mean, standard deviation and sample size.')),
        proportions=c(mzItem(.('Events'),.('The number of participants with the outcome.')),
            mzItem(.('Total sample size'),.('The number of participants observed. Events cannot exceed this total.'))),
        generic=c(mzItem(.('Effect size'),.('The study estimate on the analysis scale.')),
            mzItem(.('Variance, standard error or confidence interval'),
                .('Choose one input mode. For confidence intervals, select both limits and the original input confidence level.'))))
    detail <- switch(kind,
        correlations=.('Use correlations strictly between -1 and 1 and integer sample sizes of at least 4.'),
        reliability=.('Alpha must be below 1. Negative estimates are permitted. Use at least 2 items and integer sample sizes of at least 3.'),
        dichotomous=.('Supply non-negative integer counts. Both groups must have a positive total. Non-events are counts, not the total group sizes.'),
        means=.('Use standard deviations, not standard errors. Each group needs an integer sample size of at least 2. A ratio of means requires positive means.'),
        singleMean=.('Use standard deviations, not standard errors, and integer sample sizes of at least 2. Log mean requires positive study means. Back-transform exponentiates fitted log means; SEs, tests and heterogeneity remain on the log scale.'),
        proportions=.('Use integer counts and a positive total sample size. Select the effect measure before interpreting the analysis scale.'),
        generic=.('Input effects and confidence limits must use the same analysis scale; use logarithms for ratio measures. CI mode assumes normal Wald intervals. Input CI (%) and the output confidence level are independent.'))
    paste0('<style>',
        '.mz-ms-help{padding:16px;border:1px solid #b8c3d0;border-left:4px solid #3e6da9;border-radius:8px;margin:10px 0;color:inherit;background:transparent;}',
        '.mz-ms-help h3{margin:0 0 12px;font-size:1.15em;color:#3e6da9;}',
        '.mz-ms-help strong{color:#3e6da9;}',
        '.mz-ms-help .mz-ms-help-common strong{color:#397d78;}',
        '.mz-ms-help .mz-ms-help-moderator-notice{margin:12px 0;padding:10px 14px;border:1px solid #c38a27;border-left:5px solid #c38a27;border-radius:6px;background:rgba(195,138,39,.08);}',
        '.mz-ms-help .mz-ms-help-moderator-notice p{margin:8px 0;}',
        '.mz-ms-help .mz-ms-help-moderator-notice strong{color:inherit;}',
        '.mz-ms-help p{line-height:1.5;margin:8px 0;}',
        '.mz-ms-help ul{padding-left:22px;line-height:1.5;}',
        '.mz-ms-help li{margin:4px 0;}',
        '.mz-ms-help .mz-ms-help-native-icon{width:20px;height:20px;display:inline-block;vertical-align:-4px;margin-right:6px;color:#3e6da9;}',
        '.mz-ms-help hr{border:0;border-top:1px solid #b8c3d0;margin:18px 0;}',
        '</style><section class="mz-ms-help"><h3>',mzSynthesisEscape(title),'</h3><p>',
        mzSynthesisEscape(.('Select the following required study variables:')),'</p><ul>',
        mzItem(.('Study'),.('A descriptive nominal text label for each study. Distinct labels make studies easier to recognize.')),
        paste(required,collapse=''),'</ul><p>',mzSynthesisEscape(detail),'</p><hr>',
        mzSynthesisCommonHelp(options),'</section>')
}

# La guida è completa già in init: nessuna fase intermedia invisibile tra due selezioni.
mzSynthesisUpdateHelp <- function(results,options) {
    help <- results$gettingStarted
    visible <- mzSynthesisNeedsHelp(options)
    if(visible) {
        content <- mzSynthesisGettingStarted(options)
        if(!identical(help$content,content))help$setContent(content)
    }
    if(!identical(help$visible,visible))help$setVisible(visible)
    help$setStatus('complete')
    invisible(visible)
}
