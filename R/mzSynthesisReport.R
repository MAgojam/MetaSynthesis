# Report narrativo Methods/Results trasferito da Metafora/R/mzHtmlRepoService.R.
# Le funzioni testuali e le verifiche del modello restano quelle del servizio originale.
# Contenuto Html statico, senza tabelle numeriche, script, iframe, pandoc o debug.
mzSynthesisReportBibliography <- list(
  cochran1954      = "Cochran, 1954",
  higgins2002      = "Higgins & Thompson, 2002",
  riley2011        = "Riley et al., 2011",
  begg1994         = "Begg & Mazumdar, 1994",
  sterne2005       = "Sterne & Egger, 2005",
  viechtbauer2005  = "Viechtbauer, 2005",
  viechtbauer2010a = "Viechtbauer, 2010",
  viechtbauer2010b = "Viechtbauer & Cheung, 2010",
  rcore2020        = "R Core Team, 2020",
  dersimonian1986  = "DerSimonian & Laird, 1986",
  hunter1990       = "Hunter & Schmidt, 1990",
  hedges1985       = "Hedges & Olkin, 1985",
  sidik2005        = "Sidik & Jonkman, 2005",
  paule1982        = "Paule & Mandel, 1982",
  knapp2003        = "Knapp & Hartung, 2003",
  dersimonian2007  = "DerSimonian & Kacker, 2007"
  # Chiavi non verificate con sufficiente certezza (es. brannick2019,
  # viechtbauer2021, morris1983, hardy1996) sono volutamente omesse: la
  # citazione viene semplicemente saltata invece di rischiare un'attribuzione
  # non corretta.
)

#' Formatta una o piu' citekey (stile "key1; key2") in "(Cit. 1; Cit. 2)".
#' Le chiavi non presenti nella tabella statica vengono omesse in silenzio.
mzSynthesisReportCite <- function(keys_str) {
  if (!nzchar(keys_str)) return("")
  keys <- trimws(strsplit(keys_str, ";\\s*")[[1]])
  cites <- vapply(keys, function(k) {
    v <- mzSynthesisReportBibliography[[k]]
    if (is.null(v)) "" else v
  }, character(1))
  cites <- cites[nzchar(cites)]
  if (length(cites) == 0) return("")
  sprintf("(%s)", paste(cites, collapse = "; "))
}


# ------------------------------------------------------------------------------
# 2. Formattatori numerici (equivalenti leggeri a fmtx di metafor)
#    I valori sono avvolti in <span class="mz-report-stat"> per lo styling
#    (classe definita in .mzHtmlTabsCss(), mzHtmlService.R).
# ------------------------------------------------------------------------------

mzSynthesisReportNumber <- function(val, digits = 4) {
  if (is.null(val) || length(val) == 0 || is.na(val))
    return("<span class='mz-report-stat'>NA</span>")
  sprintf("<span class='mz-report-stat'>%s</span>",
          formatC(round(val, digits), format = "f", digits = digits))
}

mzSynthesisReportP <- function(p, pdigits = 4) {
  if (is.na(p)) return("<span class='mz-report-stat'>p = NA</span>")
  if (p < 10^(-pdigits)) {
    sprintf("<span class='mz-report-stat'>p &lt; %s</span>",
            formatC(round(10^(-pdigits), pdigits), format = "f", digits = pdigits))
  } else {
    sprintf("<span class='mz-report-stat'>p = %s</span>",
            formatC(round(p, pdigits), format = "f", digits = pdigits))
  }
}

mzSynthesisReportDigits <- function(x) {
  defaults <- list(est = 4, se = 4, test = 4, pval = 4, ci = 4, var = 4, het = 4)
  d <- x$digits
  if (is.list(d)) {
    for (nm in names(defaults)) {
      if (is.null(d[[nm]]) || !is.numeric(d[[nm]])) d[[nm]] <- defaults[[nm]]
    }
    return(d)
  }
  if (is.numeric(d) && length(d) == 1)
    return(stats::setNames(as.list(rep(d, length(defaults))), names(defaults)))
  defaults
}


# ------------------------------------------------------------------------------
# 3. Informazioni di modello (tipo, nome, metodo tau^2, riferimento tau^2)
# ------------------------------------------------------------------------------

mzSynthesisReportModelInfo <- function(x,mzTranslate=mzSynthesisIdentity) {
  . <- mzTranslate

  model <- if (is.element(x$method, c("FE", "EE", "CE"))) x$method else "RE"

  model.name <- c(
    FE = .("fixed-effects"), EE = .("equal-effects"),
    CE = .("common-effects"), RE = .("random-effects")
  )[model]

  tau2.method <- c(
    HS = .("Hunter-Schmidt"), HSk = .("k-corrected Hunter-Schmidt"),
    HE = .("Hedges'"), CO = .("Hedges'"), VC = .("Hedges'"),
    DL = .("DerSimonian-Laird"), GENQ = .("generalized Q-statistic"),
    GENQM = .("(median-unbiased) generalized Q-statistic"),
    SJ = .("Sidik-Jonkman"), ML = .("maximum-likelihood"),
    REML = .("restricted maximum-likelihood"), EB = .("empirical Bayes"),
    PM = .("Paule-Mandel"), MP = .("Paule-Mandel"),
    PMM = .("(median-unbiased) Paule-Mandel")
  )[x$method]
  if (is.na(tau2.method)) tau2.method <- .("restricted maximum-likelihood")
  if (identical(if(is.null(attr(x,'mz_estimator')))x$method else attr(x,'mz_estimator'), "SJ2")) tau2.method <- .("Sidik-Jonkman (HE initialization)")

  tau2_ref_map <- c(
    HS = "hunter1990; viechtbauer2005", HSk = "hunter1990; viechtbauer2005",
    HE = "hedges1985", CO = "hedges1985", VC = "hedges1985",
    DL = "dersimonian1986", GENQ = "dersimonian2007",
    SJ = "sidik2005", REML = "viechtbauer2005",
    PM = "paule1982", MP = "paule1982"
  )
  tau2.ref <- unname(tau2_ref_map[x$method])
  if (is.na(tau2.ref)) tau2.ref <- ""

  list(model = model, model.name = model.name,
       tau2.method = tau2.method, tau2.ref = tau2.ref)
}

# Etichette locali dei codici supportati, verificate contro metafor dello snapshot.
mzSynthesisReportMeasureLabels <- function(mzTranslate=mzSynthesisIdentity) {
  . <- mzTranslate
  c(OR = .("log odds ratio"), RR = .("log risk ratio"), PETO = .("log odds ratio"),
RD = .("risk difference"), AS = .("arcsine difference"),
COR = .("correlation coefficient"), UCOR = .("correlation coefficient"),
ZCOR = .("fisher's z transformed correlation coefficient"), MD = .("mean difference"),
SMD = .("standardized mean difference"), SMDH = .("standardized mean difference"),
SMD1 = .("standardized mean difference"), SMD1H = .("standardized mean difference"),
ROM = .("log ratio of means"), MN = .("mean"), MNLN = .("log mean"), PR = .("proportion"), PLN = .("log proportion"),
PLO = .("log odds"), PRZ = .("probit transformed proportion"), PAS = .("arcsine transformed proportion"),
PFT = .("double arcsine transformed proportion"), ARAW = .("cronbach's alpha"),
AHW = .("transformed cronbach's alpha"), ABT = .("transformed cronbach's alpha"),
GEN = .("observed outcome"))
}

# Etichetta del report senza dipendenze dall'API privata della libreria.
mzSynthesisReportMeasure <- function(x,mzTranslate=mzSynthesisIdentity) {
  measure <- unname(mzSynthesisReportMeasureLabels(mzTranslate)[x$measure])
  if (length(measure) != 1L || is.na(measure)) measure <- tolower(x$measure)

  measure <- sub("observed outcome", "outcome", measure)
  measure <- sub("fisher's z", "Fisher r-to-z", measure)
  measure <- sub("yule", "Yule", measure)
  measure <- sub("freeman", "Freeman", measure)
  measure <- sub("tukey", "Tukey", measure)
  measure <- sub("log ratio of means", "response ratio", measure)
  measure <- sub("cronbach", "Cronbach", measure)

  measure
}


# ------------------------------------------------------------------------------
# 4. Generazione testo Methods (HTML/Unicode, niente LaTeX)
# ------------------------------------------------------------------------------

mzSynthesisReportMethods <- function(x, digits, measure, info, alpha, self=NULL) {
  . <- self$options$translate

  parts <- c()

  if (x$measure != "GEN")
    parts <- c(parts, sprintf(.("The analysis was carried out using the %s as the outcome measure."), measure))

  parts <- c(parts, sprintf(.("The analysis used the %s model."),
                             info$model.name))

  if (info$model == "RE") {
    tau2_cite <- mzSynthesisReportCite(info$tau2.ref)
    tau2_cite <- if (nzchar(tau2_cite)) paste0(" ", tau2_cite) else ""
    parts <- c(parts, sprintf(
      .("The amount of heterogeneity (i.e., \u03c4<sup>2</sup>) was estimated using the %1$s estimator%2$s."),
      info$tau2.method, tau2_cite))
  }

  qtest_cite <- mzSynthesisReportCite("cochran1954")
  i2_cite <- mzSynthesisReportCite("higgins2002")

  if (is.element(info$model, c("FE", "EE", "CE"))) {
    parts <- c(parts, sprintf(
      .("The Q-test for heterogeneity %1$s and the I<sup>2</sup> statistic %2$s are reported."),
      qtest_cite, i2_cite))
  }

  if (info$model == "RE") {
    parts <- c(parts, sprintf(
      .("In addition to the estimate of \u03c4<sup>2</sup>, the Q-test for heterogeneity %1$s and the I<sup>2</sup> statistic %2$s are reported."),
      qtest_cite, i2_cite))
    parts <- c(parts, sprintf(
      .("In case any amount of heterogeneity is detected (i.e., \u03c4<sup>2</sup> &gt; 0, regardless of the results of the Q-test), a prediction interval for the true outcomes is also provided %s."),
      mzSynthesisReportCite("riley2011")))
  }

  if (x$test == "knha")
    parts <- c(parts, sprintf(
      .("Tests and confidence intervals were computed using the Knapp and Hartung method %s."),
      mzSynthesisReportCite("knapp2003")))

  parts <- c(parts, sprintf(
    .("Studentized residuals and Cook's distances are used to examine whether studies may be outliers and/or influential in the context of the model %s."),
    mzSynthesisReportCite("viechtbauer2010b")))

  alphaStr <- formatC(alpha, format = "f", digits = 3)
  parts <- c(parts, sprintf(
    .("Studies with a studentized residual larger than the 100 \u00d7 (1 \u2212 %1$s/(2 \u00d7 k))th percentile of a standard normal distribution are considered potential outliers (i.e., using a Bonferroni correction with two-sided \u03b1 = %2$s for k studies included in the meta-analysis)."),
    alphaStr, alphaStr))

  parts <- c(parts,
    .("Studies with a Cook's distance larger than the median plus six times the interquartile range of the Cook's distances are considered to be influential."))

  parts <- c(parts, sprintf(
    .("The rank correlation test %1$s and the regression test %2$s, using the standard error of the observed outcomes as predictor, are used to check for funnel plot asymmetry."),
    mzSynthesisReportCite("begg1994"), mzSynthesisReportCite("sterne2005")))

  parts <- c(parts, sprintf(
    .("The analysis was carried out using R (version %1$s) %2$s and the <strong>metafor</strong> package (version %3$s) %4$s."),
    getRversion(), mzSynthesisReportCite("rcore2020"), x$version, mzSynthesisReportCite("viechtbauer2010a")))

  paste0("<p>", paste(parts, collapse = " "), "</p>")
}


# ------------------------------------------------------------------------------
# 5. Generazione testo Results (HTML/Unicode, niente LaTeX)
# ------------------------------------------------------------------------------

mzSynthesisReportResults <- function(x, digits, measure, info, level, crit, self=NULL) {
  . <- self$options$translate

  paragraphs <- c()

  # --- paragrafo 1: stima principale --------------------------------------
  p1 <- c()

  p1 <- c(p1, sprintf(.("A total of k=%s studies were included in the analysis."),
                       sprintf("<span class='mz-report-stat'>%d</span>", x$k)))

  p1 <- c(p1, sprintf(
    .("Statistical significance is evaluated at alpha = %s, matching the selected confidence level."),
    formatC(x$level,format='f',digits=3)))

  p1 <- c(p1, sprintf(
    .("Observed %1$s values ranged from %2$s to %3$s,"),
    measure, mzSynthesisReportNumber(min(x$yi), digits$est), mzSynthesisReportNumber(max(x$yi), digits$est)))

  pct_pos <- mean(x$yi > 0)
  p1 <- c(p1, sprintf(
    .("with the majority of estimates being %1$s (%2$d%%)."),
    ifelse(pct_pos > 0.50, .("positive"), .("negative")),
    ifelse(pct_pos > 0.50, round(100 * pct_pos), round(100 * (1 - pct_pos)))))

  est_symbol <- ifelse(is.element(info$model, c("FE", "EE", "CE")), "\u03b8", "\u03bc")
  p1 <- c(p1, sprintf(
    .("The estimated average %1$s based on the %2$s model was %3$s = %4$s (%5$s%% CI: %6$s to %7$s)."),
    measure, info$model.name, est_symbol, mzSynthesisReportNumber(c(x$beta), digits$est),
    level, mzSynthesisReportNumber(x$ci.lb, digits$ci), mzSynthesisReportNumber(x$ci.ub, digits$ci)))

  p1 <- c(p1, sprintf(
    .("Therefore, the average outcome %1$s significantly from zero (%2$s = %3$s, %4$s)."),
    ifelse(x$pval >= x$level, .("did not differ"), .("differed")),
    ifelse(x$test == "z", "z", sprintf("t(%d)", x$ddf)),
    mzSynthesisReportNumber(x$zval, digits$test),
    mzSynthesisReportP(x$pval, digits$pval)))

  p1 <- c(p1, .("A forest plot showing the observed outcomes and the estimate based on the model is provided in the accompanying Forest Plot output."))

  paragraphs <- c(paragraphs, paste(p1, collapse = " "))

  # --- paragrafo 2: eterogeneita' + intervallo di previsione --------------
  p2 <- c()

  het_intro <- if (x$QEp >= x$level) {
    .("The Q-test for heterogeneity was not significant, but some heterogeneity may still be present in the true outcomes")
  } else {
    .("According to the Q-test, the true outcomes appear to be heterogeneous")
  }

  het_stats <- sprintf("(Q(%d) = %s, %s", x$k - 1, mzSynthesisReportNumber(x$QE, digits$test), mzSynthesisReportP(x$QEp, digits$pval))
  if (info$model == "RE")
    het_stats <- paste0(het_stats, sprintf(", \u03c4<sup>2</sup> = %s", mzSynthesisReportNumber(x$tau2, digits$var)))
  het_stats <- paste0(het_stats, sprintf(", I<sup>2</sup> = %s%%).", mzSynthesisReportNumber(x$I2, digits$het)))

  p2 <- c(p2, paste(het_intro, het_stats))

  pred_callout <- NULL
  if (info$model == "RE" && x$tau2 > 0) {
    predres <- tryCatch(stats::predict(x), error = function(e) NULL)
    if (!is.null(predres)) {
      p2 <- c(p2, sprintf(
        .("A %1$s%% prediction interval for the true outcomes is given by %2$s to %3$s."),
        level, mzSynthesisReportNumber(predres$pi.lb, digits$ci), mzSynthesisReportNumber(predres$pi.ub, digits$ci)))

      pred_callout <- if (c(x$beta) > 0 && predres$pi.lb < 0) {
        .("Hence, although the average outcome is estimated to be positive, in some studies the true outcome may in fact be negative.")
      } else if (c(x$beta) < 0 && predres$pi.ub > 0) {
        .("Hence, although the average outcome is estimated to be negative, in some studies the true outcome may in fact be positive.")
      } else {
        .("Hence, even though there may be some heterogeneity, the true outcomes of the studies are generally in the same direction as the estimated average outcome.")
      }
    }
  }

  para2_html <- paste0("<p>", paste(p2, collapse = " "), "</p>")
  if (!is.null(pred_callout))
    para2_html <- paste0(para2_html, sprintf("<div class='mz-report-callout'>%s</div>", pred_callout))

  paragraphs <- c(paragraphs, para2_html)

  # --- paragrafo 3: pesi elevati, outlier, influenza -----------------------
  p3 <- c()

  w <- tryCatch(stats::weights(x), error = function(e) NULL)
  if (!is.null(w)) {
    largeweight <- w / 100 >= 3 / x$k
    if (any(largeweight)) {
      nms <- names(largeweight)[largeweight]
      if (is.null(nms) || !any(nzchar(nms))) nms <- paste(.("study"), which(largeweight))
      n_lw <- sum(largeweight)
      lw_lbl <- if (n_lw == 1) .("One study") else if (n_lw == 2) .("Two studies") else .("Several studies")
      p3 <- c(p3, sprintf(
        if(n_lw==1) .("%1$s (%2$s) had relatively large weight compared to the rest of the studies (weight at least three times the equal-weight share 1/k).") else
            .("%1$s (%2$s) had relatively large weights compared to the rest of the studies (weights at least three times the equal-weight share 1/k)."),
        lw_lbl, paste(nms, collapse = "; ")))
    }
  }

  infres <- tryCatch(mzSynthesisDerived(mzTranslate=.,'influence',x,self$key), error = function(e) NULL)
  if (!is.null(infres)) {
    zi <- infres$inf$rstudent
    abszi <- abs(zi)
    slabs <- infres$inf$slab

    if (all(abszi < crit, na.rm = TRUE)) {
      p3 <- c(p3, sprintf(
        .("An examination of the studentized residuals revealed that none of the studies had a value larger than \u00b1%s and hence there was no indication of outliers in the context of this model."),
        mzSynthesisReportNumber(crit, digits$test)))
    } else {
      out_idx <- which(abszi >= crit & !is.na(abszi))
      n_out <- length(out_idx)
      out_lbl <- if (n_out == 1) .("one study") else if (n_out == 2) .("two studies") else .("several studies")
      p3 <- c(p3, sprintf(
        if(n_out==1) .("An examination of the studentized residuals revealed that %1$s (%2$s) had a value larger than \u00b1%3$s and may be a potential outlier in the context of this model.") else
            .("An examination of the studentized residuals revealed that %1$s (%2$s) had values larger than \u00b1%3$s and may be potential outliers in the context of this model."),
        out_lbl, paste(slabs[out_idx], collapse = "; "),
        mzSynthesisReportNumber(crit, digits$test)))
    }

    cook_d <- infres$inf$cook.d
    is_infl <- cook_d > (stats::median(cook_d, na.rm = TRUE) + 6 * stats::IQR(cook_d, na.rm = TRUE))
    if (all(!is_infl, na.rm = TRUE)) {
      p3 <- c(p3, .("According to the Cook's distances, none of the studies could be considered to be overly influential."))
    } else {
      infl_idx <- which(is_infl & !is.na(is_infl))
      n_infl <- length(infl_idx)
      infl_lbl <- if (n_infl == 1) .("one study") else if (n_infl == 2) .("two studies") else .("several studies")
      p3 <- c(p3, sprintf(
        .("According to the Cook's distances, %1$s (%2$s) could be considered to be overly influential."),
        infl_lbl, paste(slabs[infl_idx], collapse = "; ")))
    }
  }

  if (length(p3) > 0)
    paragraphs <- c(paragraphs, paste0("<p>", paste(p3, collapse = " "), "</p>"))

  # --- paragrafo 4: bias di pubblicazione -----------------------------------
  ranktest_res <- tryCatch(suppressWarnings(metafor::ranktest(x)), error = function(e) NULL)
  regtest_res  <- tryCatch(mzSynthesisDerived(mzTranslate=.,'regtest',x,self$key), error = function(e) NULL)

  if (!is.null(ranktest_res) && !is.null(regtest_res)) {
    rp <- ranktest_res$pval
    gp <- regtest_res$pval

    p4 <- .("A funnel plot of the estimates is provided in the accompanying Funnel Plot output.")

    if (rp >= x$level && gp >= x$level) {
      p4 <- paste(p4, sprintf(
        .("Neither the rank correlation nor the regression test indicated any funnel plot asymmetry (%1$s and %2$s, respectively)."),
        mzSynthesisReportP(rp, digits$pval), mzSynthesisReportP(gp, digits$pval)))
    } else if (rp < x$level && gp < x$level) {
      p4 <- paste(p4, sprintf(
        .("Both the rank correlation and the regression test indicated potential funnel plot asymmetry (%1$s and %2$s, respectively)."),
        mzSynthesisReportP(rp, digits$pval), mzSynthesisReportP(gp, digits$pval)))
    } else if (rp >= x$level && gp < x$level) {
      p4 <- paste(p4, sprintf(
        .("The regression test indicated funnel plot asymmetry (%1$s) but not the rank correlation test (%2$s)."),
        mzSynthesisReportP(gp, digits$pval), mzSynthesisReportP(rp, digits$pval)))
    } else {
      p4 <- paste(p4, sprintf(
        .("The rank correlation test indicated funnel plot asymmetry (%1$s) but not the regression test (%2$s)."),
        mzSynthesisReportP(rp, digits$pval), mzSynthesisReportP(gp, digits$pval)))
    }

    paragraphs <- c(paragraphs, paste0("<p>", p4, "</p>"))
  }

  paste(paragraphs, collapse = "\n")
}


# ------------------------------------------------------------------------------
mzSynthesisReportTabs <- function(tabs, group_id, active = 1) {

  n <- length(tabs)
  labelsTxt <- names(tabs)

  radios <- character(n)
  labelsHtml <- character(n)
  panels <- character(n)
  rules <- character(n)

  for (i in seq_len(n)) {
    rid <- sprintf("%s-tab-%d", group_id, i)
    checkedAttr <- if (i == active) "checked" else ""

    radios[i] <- sprintf("<input type='radio' name='%s' id='%s' %s>", group_id, rid, checkedAttr)
    labelsHtml[i] <- sprintf("<label for='%s'>%s</label>", rid, labelsTxt[i])
    panels[i] <- sprintf("<div class='mz-ms-report-panel' id='%s-panel'>%s</div>", rid, tabs[[i]])

    rules[i] <- paste0(
      "#", rid, ":checked ~ .mz-ms-report-panels #", rid, "-panel { display: block; } ",
      "#", rid, ":checked ~ .mz-ms-report-tabs-nav label[for='", rid, "'] { color: #3E6DA9; font-weight: 700; border-bottom-color: #3E6DA9; }"
    )
  }

  paste0(
    "<style>", paste(rules, collapse = "\n"), "</style>",
    "<div class='mz-ms-report-tabs'>",
    paste(radios, collapse = ""),
    "<div class='mz-ms-report-tabs-nav'>", paste(labelsHtml, collapse = ""), "</div>",
    "<div class='mz-ms-report-panels'>", paste(panels, collapse = ""), "</div>",
    "</div>"
  )
}

# Scope univoco per analisi; i nomi provenienti dal dataset sono escapati prima del markup.
mzSynthesisReportHtml <- function(state, options) {
    . <- options$translate
    mzError <- function(text)paste0('<p class="mz-ms-report-message">',mzSynthesisEscape(text),'</p>')
    x <- state$context$fit
    if(is.null(x) || !inherits(x,'rma.uni'))return(mzError(.('No valid model provided for reporting.')))
    if(!x$test %in% c('z','knha'))return(mzError(.("Reporting is only available when test='z' or test='knha'.")))
    if(!x$weighted || !is.null(x$weights))return(mzError(.('Reporting is not available for unweighted models or models with custom weights.')))
    if(!x$int.only)return(mzError(.('Reporting is not currently available for models with moderators.')))
    if(x$k<2L)return(mzError(.('Reporting is not available when k = 1.')))
    x$measure <- state$key$measure
    x$slab <- mzSynthesisEscape(state$context$labels)
    attr(x,'mz_estimator') <- state$key$method
    self <- list(options=options,key=state$key)
    tryCatch({
        digits <- mzSynthesisReportDigits(x)
        measure <- mzSynthesisReportMeasure(x,options$translate)
        info <- mzSynthesisReportModelInfo(x,options$translate)
        alpha <- x$level;level <- 100*(1-alpha)
        crit <- stats::qnorm(alpha/(2*x$k),lower.tail=FALSE)
        methods <- mzSynthesisReportMethods(x,digits,measure,info,alpha,self)
        results <- mzSynthesisReportResults(x,digits,measure,info,level,crit,self)
        analysis <- options$analysis
        id <- if(!is.null(analysis))paste0('mz-ms-report-',analysis$analysisId) else basename(tempfile('mz-ms-report-'))
        id <- gsub('[^A-Za-z0-9_-]','-',id)
        panels <- mzSynthesisReportTabs(stats::setNames(list(methods,results),c(.('Methods'),.('Results'))),id)
        paste0('<style>',
            '.mz-ms-report{margin:10px 0;color:inherit;}',
            '.mz-ms-report>summary{color:#3e6da9;font-weight:600;cursor:pointer;border-bottom:1px solid #b8c3d0;padding:8px 0;}',
            '.mz-ms-report .mz-ms-report-tabs-nav{display:flex;gap:4px;border-bottom:1px solid #d7dde3;margin:12px 0;}',
            '.mz-ms-report .mz-ms-report-tabs>input{position:absolute;opacity:0;width:1px;height:1px;}',
            '.mz-ms-report .mz-ms-report-tabs-nav label{padding:6px 14px;cursor:pointer;border-bottom:2px solid transparent;}',
            '.mz-ms-report .mz-ms-report-panel{display:none;line-height:1.7;}',
            '.mz-ms-report .mz-ms-report-panel p{margin:0 0 14px;text-align:justify;}',
            '.mz-ms-report .mz-report-stat{font-weight:600;color:inherit;}',
            '.mz-ms-report .mz-report-callout{padding:10px 14px;background:rgba(62,109,169,.12);color:inherit;border-left:3px solid #3e6da9;}',
            '</style><details class="mz-ms-report" open><summary>',mzSynthesisEscape(.('Text-Based Report')),
            '</summary>',panels,'</details>')
    },error=function(e)mzError(sprintf(.('Error generating the report: %s'),conditionMessage(e))))
}
