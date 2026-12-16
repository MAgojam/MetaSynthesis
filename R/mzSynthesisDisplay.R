# Trasformazioni solo di presentazione: mai applicate a input, fit, SE o p-value.
mzSynthesisDisplay <- function(measure, enabled=FALSE, mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    transform <- if(isTRUE(enabled))switch(measure,
        RR=exp, OR=exp, PETO=exp, ROM=exp, MNLN=exp, PLN=exp,ZCOR=metafor::transf.ztor,
        PLO=metafor::transf.ilogit,PRZ=metafor::transf.iprobit,PAS=metafor::transf.iarcsin,
        AHW=metafor::transf.iahw,ABT=metafor::transf.iabt) else NULL
    active <- is.function(transform)
    scale <- if(active)switch(measure,RR=.('Risk ratio'),OR=.('Odds ratio'),
        PETO=.('Odds ratio (Peto)'),ROM=.('Ratio of means'),MNLN=.('Mean'),ZCOR=.('Correlation'),
        PLO=.('Proportion'),PLN=.('Proportion'),PAS=.('Proportion'),PRZ=.('Proportion'),
        AHW=.('Cronbach alpha'),ABT=.('Cronbach alpha')) else mzSynthesisScale(measure,mzTranslate)
    list(active=active, transform=if(active)transform else identity, scale=scale)
}


# Titolo coerente per il modello effettivo, condiviso da tabelle e grafici.
mzSynthesisModelTitle <- function(key,moderators=key$moderators,mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    if(length(moderators)).('Mixed-Effects Model') else
        if(key$method=='FE').('Fixed-Effects Model') else .('Random-Effects Model')
}
