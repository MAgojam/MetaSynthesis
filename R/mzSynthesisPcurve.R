# Nucleo statistico portato da Metafora/R/mzPlotService.R::.mzPcurveStats.
mzSynthesisPcurveStats <- function(yi, vi, mzTranslate=mzSynthesisIdentity) {
    . <- mzTranslate
    if (length(yi) != length(vi) || any(!is.finite(yi)) ||
        any(!is.finite(vi) | vi <= 0))
        stop(.('p-curve requires finite effects and strictly positive sampling variances.'))
    sei <- sqrt(vi)
    k <- length(yi)

    # Z e p-values
    zi <- abs(yi / sei)
    pi <- 2 * stats::pnorm(-zi)
    pi <- pmin(pmax(pi, 2.2e-16), 1 - 2.2e-16)

    ksig <- sum(pi < 0.05, na.rm = TRUE)
    khalf <- sum(pi < 0.025, na.rm = TRUE)

    if (ksig < 3) {
        return()
    }

    # Funzioni helper
    getncp <- function(df, power) {
        xc <- stats::qchisq(0.95, df = df)
        f <- function(ncp) stats::pchisq(xc, df = df, ncp = ncp) - (1 - power)
        stats::uniroot(f, c(0, 1000))$root
    }

    stouffer <- function(pp) {
        pp <- pp[is.finite(pp)]
        if (!length(pp)) return(NA_real_)
        sum(stats::qnorm(pp)) / sqrt(length(pp))
    }

    pct <- function(x) paste0(formatC(100 * x, format = "f", digits = 0), "%")

    cleanp <- function(p) {
        if (is.na(p)) {
            return("N/A")
        }
        if (p < 0.0001) {
            return("< .0001")
        }
        if (p > 0.9999) {
            return("> .9999")
        }
        paste0("= ", substr(round(p, 4), 2, 6))
    }

    # Calcoli pp-values
    df1 <- rep(1, k)
    value <- zi^2

    ppr <- ifelse(pi < 0.05, 20 * pi, NA)
    ppr <- pmin(pmax(ppr, 2.2e-16), 1 - 2.2e-16)

    ppr_half <- ifelse(pi < 0.025, 40 * pi, NA)
    ppr_half <- pmin(pmax(ppr_half, 2.2e-16), 1 - 2.2e-16)

    ncp33 <- rep(getncp(1, 1 / 3), k)

    pp33 <- ifelse(pi < 0.05, 3 * (stats::pchisq(value, df = df1, ncp = ncp33) - 2 / 3), NA)
    pp33 <- pmin(pmax(pp33, 2.2e-16), 1 - 2.2e-16)

    prop33_025 <- mean(ifelse(pi < 0.05, 1 - stats::pchisq(stats::qchisq(0.975, df = df1), df = df1, ncp = ncp33), NA), na.rm = TRUE)
    # La curva half condiziona una sola volta su p < .025 (correzione ufficiale 4.10).
    prop25 <- prop33_025

    pp33_half <- ifelse(pi < 0.025, (1 / prop25) * (stats::pchisq(value, df = df1, ncp = ncp33) - (1 - prop25)), NA)
    pp33_half <- pmin(pmax(pp33_half, 2.2e-16), 1 - 2.2e-16)

    # Stouffer
    Zppr <- stouffer(ppr)
    Zpp33 <- stouffer(pp33)
    Zppr_half <- stouffer(ppr_half)
    Zpp33_half <- stouffer(pp33_half)

    p_Zppr <- stats::pnorm(Zppr)
    p_Zpp33 <- stats::pnorm(Zpp33)
    p_Zppr_half <- stats::pnorm(Zppr_half)
    p_Zpp33_half <- stats::pnorm(Zpp33_half)

    # Binomial
    prop25_obs <- sum(pi < 0.025) / sum(pi < 0.05)
    binom_r <- 1 - stats::pbinom(prop25_obs * ksig - 1, ksig, 0.5)

    pp025 <- ifelse(pi < 0.05, 3 * (1 - stats::pchisq(stats::qchisq(0.975, df = df1), df = df1, ncp = ncp33)), NA)
    pp025 <- pp025[!is.na(pp025)]
    binom_33 <- mzSynthesisPoissonBinomialCdf(sum(pi < 0.025),pp025)

    # Power
    powerfit <- function(pwr) {
        ncp_est <- rep(getncp(1, pwr), k)
        pp_est <- ifelse(pi < 0.05, (stats::pchisq(value, df = df1, ncp = ncp_est) - (1 - pwr)) / pwr, NA)
        pp_est <- pmin(pmax(pp_est, 2.2e-16), 1 - 2.2e-16)
        stouffer(pp_est)
    }

    fit <- sapply(5:99 / 100, function(p) abs(powerfit(p)))
    hat <- (which.min(fit) + 4) / 100

    get_pct <- function(pct) {
        z <- stats::qnorm(pct)
        f <- function(pwr) powerfit(pwr) - z
        stats::uniroot(f, c(0.0501, 0.99))$root
    }

    p05 <- stats::pnorm(powerfit(0.051))
    p99 <- stats::pnorm(powerfit(0.99))

    lb <- if (p05 <= 0.95) 0.05 else if (p99 >= 0.95) 0.99 else get_pct(0.95)
    ub <- if (p05 <= 0.05) 0.05 else if (p99 >= 0.05) 0.99 else get_pct(0.05)

    # Curve
    prop33f <- function(pc) mean(ifelse(pi < 0.05, 1 - stats::pchisq(stats::qchisq(1 - pc, df = df1), df = df1, ncp = ncp33), NA), na.rm = TRUE) * 3

    green <- c(
        prop33f(0.01),
        prop33f(0.02) - prop33f(0.01),
        prop33f(0.03) - prop33f(0.02),
        prop33f(0.04) - prop33f(0.03),
        1 - prop33f(0.04)
    ) * 100

    ps <- ceiling(pi[pi < 0.05] * 100) / 100
    blue <- sapply(c(0.01, 0.02, 0.03, 0.04, 0.05), function(i) sum(ps == i) / ksig * 100)

    x <- c(0.01, 0.02, 0.03, 0.04, 0.05)

    list(k=k,
         ksig=ksig,
         khalf=khalf,
         pi=pi,
         ppr=ppr,
         ppr_half=ppr_half,
         pp33=pp33,
         pp33_half=pp33_half,
         p_Zppr=p_Zppr,
         p_Zpp33=p_Zpp33,
         p_Zppr_half=p_Zppr_half,
         p_Zpp33_half=p_Zpp33_half,
         binom_r=binom_r,
         binom_33=binom_33,
         hat=hat,
         lb=lb,
         ub=ub,
         x=x,
         blue=blue,
         green=green,
         pct=pct,
         cleanp=cleanp)
}

# Convoluzione esatta indipendente delle probabilità di Bernoulli, senza codice
# derivato da poibin. Conserva solo i coefficienti necessari per P(S <= q).
mzSynthesisPoissonBinomialCdf <- function(q,probabilities) {
    if(length(q)!=1L || is.na(q) || any(!is.finite(probabilities)) ||
       any(probabilities<0 | probabilities>1))stop('Invalid Poisson-binomial probabilities or quantile.')
    if(q<0)return(0)
    if(q>=length(probabilities))return(1)
    q <- as.integer(floor(q))
    mass <- c(1,rep(0,q))
    for(p in probabilities)mass <- mass*(1-p)+c(0,utils::head(mass,-1L))*p
    min(1,max(0,sum(mass)))
}

