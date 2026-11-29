library(GB2)
library(philentropy)
library(MSCquartets)
library(parallel)

# funkcje dla rozkładu Pareto
rpareto  <- function(n, alpha, x_m) x_m * runif(n)^(-1 / alpha)
qpareto   <- function(p, alpha, x_m) x_m * (1 - p)^(-1 / alpha)
ppareto <- function(x, alpha, x_m) ifelse(x < x_m, 0, 1 - (x_m / x)^alpha)


granice_grup <- function(par, k,rozklad) {
  
  probs <- seq(0, 1, length.out = k + 1)
  
  if(rozklad=="gb2"){
    granice <- qgb2(probs[-c(1, length(probs))],          
                    shape1 = par["a"], scale = par["b"],
                    shape2 = par["r"], shape3 = par["q"])
  }
  if(rozklad=="pareta"){
    granice <- qpareto(probs[-c(1, length(probs))],
                       par[["alpha"]], par[["x_m"]])
  }
  return(granice)
}

prawdziwe_prawd <- function(x, granice, n) {
  ni <- tabulate(findInterval(x, granice) + 1, nbins = length(granice) + 1)
  prawd <- ni / n
  return(prawd)
}

prawd_grup <- function(par, granice,rozklad) {
  if(rozklad=="gb2"){
    cdf <- pgb2(granice, shape1 = par[1], scale = par[2], shape2 = par[3], shape3 = par[4])
  }
  
  if(rozklad=="pareta"){
    cdf <- ppareto(granice,par[1], par[2])
  }
  
  prawd <- diff(c(0, cdf, 1))
  return(prawd)
}

dywergencje <- function(p, g, metody, lambda = 2 / 3) {
  if (any(!is.finite(g))) return(1e10)
  g_pearson <- pmax(g, 1e-6) # Dla JSD jest problem dla rozkładów pareta z ciężkim ogonem
  g_pearson <- g_pearson / sum(g_pearson)
  
  g <- pmax(g, 1e-12) # Dla pearsona jest problem dla rozkładów gb2 z ciężkim ogonem
  g <- g / sum(g)

  v <- switch(metody,
              KLD     = KL(rbind(p, g), test.na = FALSE, unit = "log"),
              HD      = hellinger(P = p, Q = g, testNA = FALSE),
              PEARSON = pearson_chi_sq(P = p, Q = g_pearson, testNA = FALSE, epsilon = 1e-6),
              JSD     = JSD(rbind(p, g), test.na = FALSE, unit = "log"),
              PD      = powerDivStat(obs = p, expd = g, lambda = lambda),
              stop("Nieznana dywergencja")
  )
  if (is.finite(v)) v else 1e10
}

# qZ = 1 - Q(p/2) / Q(1/2 + p/2), qD = 1 - Q(p/2) / Q(1 - p/2)
krzywe <- function(par, rozklad, N = 2000) {
  if(rozklad=="gb2"){
    Q <- function(p) qgb2(p, shape1 = par[1], scale = par[2], shape2 = par[3], shape3 = par[4])
  }
  
  if(rozklad=="pareta"){
    Q <- function(p) qpareto(p, par[1], par[2])
  }
  
  p <- (1:N) / N
  qZ <- 1 - Q(p/2) / Q((1 + p)/2)
  qD <- 1 - Q(p / 2) / Q(1 - p / 2)
  return(list(qZ = qZ, qD = qD))
}

qZI_qDI <- function(par,rozklad){
  krzywe_qZ_qD <- krzywe(par,rozklad)
  qZI <- mean(krzywe_qZ_qD$qZ)
  qDI <- mean(krzywe_qZ_qD$qD)
  return(c(qZI = qZI, qDI = qDI))
}


# G = (2/μ) * ∫[0 to 1] p * Q(p) dp - 1
Gini <- function(par,rozklad){
  if(rozklad=="gb2"){
    a <- par[[1]]                                         
    b <- par[[2]]
    r <- par[[3]]
    q <- par[[4]]
    
    if (!is.finite(a * q) || a * q <= 1) return(NA)
    
    mu <- b * exp(lbeta(r + 1 / a, q - 1 / a)) / exp(lbeta(r, q))
    
    Q <- function(p) qgb2(p, shape1 = a, scale = b, shape2 = r, shape3 = q)
    f <- function(z) {
      w <- z * Q(z)
      w[!is.finite(w)] <- 0      # punkty bardzo blisko 1, gdzie qgb2 zwraca Inf/NaN
      return(w)
    }
    calka <- tryCatch(integrate(f, 0, 1, subdivisions = 1000, rel.tol = 1e-4)$value,
                      error = function(e) NA)
    
    G <- (2 / mu) * calka - 1
    return(if (is.finite(G)) G else NA)
  }
  
  if(rozklad=="pareta"){
    alpha <- par[[1]]                               
    
    if (!is.finite(alpha) || alpha <= 1) return(NA)      
    
    G <- 1 / (2 * alpha - 1)
    return(G)
  }
}

estymacja <- function(p, granice, metoda, eps = 1e-6,rozklad) {
  
  funkcja_celu <- function(par) {
    g <- tryCatch(prawd_grup(par, granice,rozklad), error = function(e) NULL)
    if (is.null(g)) return(1e10)
    
    v <- tryCatch(dywergencje(p, g, metoda), error = function(e) 1e10)
    return(v)
  }
  
  if(rozklad=="gb2"){
    punkty_startowe <- c(a = 3, b = 5, r = 0.5, q = 1)
    ogr_dolne <- c(0.001, 0.001, 0.001, 0.001)
    ogr_gorne <- c(10^6, 10^6, 10^6, 10^6)
    
    minimalizuj <- function(start) {
      wynik <- tryCatch(
        optim(start, funkcja_celu, method = "L-BFGS-B",
              lower = ogr_dolne, upper = ogr_gorne,
              control = list(pgtol = eps, ndeps = rep(1e-8, 4), maxit = 15000)),
        error = function(e) NULL)
      return(wynik)
    }
    nazwy <- c("a", "b", "r", "q")
    
    wynik <- minimalizuj(punkty_startowe)
    if (is.null(wynik)) return(NULL)
    
    par <- unname(wynik$par)
    par_ogr_dol  <- par <= ogr_dolne + 1e-6                         
    par_ogr_gorne <- is.finite(ogr_gorne) & par >= ogr_gorne - 1e-6  
  }
  
  if(rozklad=="pareta"){
    punkty_startowe <- c(alpha = 2.5, x_m = 0.5) 
    ogr_dolne <- c(0.01, 0.01)
    ogr_gorne <- c(10^6, granice[1])
    
    minimalizuj <- function(start) {
      wynik <- tryCatch(
        optim(start, funkcja_celu, method = "L-BFGS-B",
              lower = ogr_dolne, upper = ogr_gorne,
              control = list(pgtol = eps, ndeps = rep(1e-8, 2), maxit = 15000)),
        error = function(e) NULL)
      return(wynik)
    }
    nazwy <- c("alpha", "x_m")
    
    wynik <- minimalizuj(punkty_startowe)
    if (is.null(wynik)) return(NULL)
    
    par <- unname(wynik$par)
    par_ogr_dol  <- par <= ogr_dolne + 1e-6                         
    par_ogr_gorne <- is.finite(ogr_gorne) & par >= ogr_gorne - 1e-6  
  }


  
  
  return(list(par = par, wartosc_dyw = wynik$value, conv = wynik$convergence,
              brzeg_dol = par_ogr_dol, brzeg_gora = par_ogr_gorne))
}


jedna_replikacja <- function(i, scena, granice, prawdziwe, krzywe0, metody, eps, rozklad) {
  n <- scena$n
  k <- scena$k
  par0 <- scena$par
  
  set.seed(i)
  
  if(rozklad=="gb2"){
    X <- rgb2(n, shape1 = par0["a"], scale = par0["b"],
              shape2 = par0["r"], shape3 = par0["q"])
    
    licznosci <- prawdziwe_prawd(X, granice, n)
    
    wiersze <- list()
    for (metoda in metody) {
      dop <- estymacja(licznosci, granice, metoda, eps, rozklad)
      
      if (is.null(dop)) {
        par <- rep(NA, 4)
        idx <- c(qZI = NA, qDI = NA)
        gini <- NA
        ise_z <- NA
        ise_d <- NA
        wartosc_dyw <- NA; conv <- NA
        brzeg_dol <- rep(NA, 4); brzeg_gora <- rep(NA, 4)
      } else {
        par <- dop$par
        idx <- qZI_qDI(par,rozklad)
        gini <- Gini(par,rozklad)
        kr <- krzywe(par,rozklad)
        ise_z <- mean((kr$qZ - krzywe0$qZ)^2)
        ise_d <- mean((kr$qD - krzywe0$qD)^2)
        wartosc_dyw <- dop$wartosc_dyw; conv <- dop$conv
        brzeg_dol <- dop$brzeg_dol; brzeg_gora <- dop$brzeg_gora
      }
      
      
      wiersze[[length(wiersze) + 1]] <- data.frame(
        etykieta = scena$label, n = n, k = k,
        a = par0[["a"]], b = par0[["b"]], r = par0[["r"]], q = par0[["q"]],
        aq = par0[["a"]] * par0[["q"]],
        qZI_true = prawdziwe[["qZI"]], qDI_true = prawdziwe[["qDI"]], Gini_true = prawdziwe[["Gini"]],
        rep = i,metoda = metoda, puste_grupy = sum(licznosci == 0),
        a_hat = par[1], b_hat = par[2], r_hat = par[3], q_hat = par[4], aq_hat = par[1] * par[4],
        a_brzeg_dol = brzeg_dol[1],b_brzeg_dol = brzeg_dol[2],
        r_brzeg_dol = brzeg_dol[3],q_brzeg_dol = brzeg_dol[4],
        a_brzeg_gora = brzeg_gora[1],b_brzeg_gora = brzeg_gora[2],
        r_brzeg_gora = brzeg_gora[3],q_brzeg_gora = brzeg_gora[4],
        srednia_inf = par[1] * par[4] <= 1,
        wartosc_dyw = wartosc_dyw, conv = conv,
        qZI = idx[["qZI"]], qDI = idx[["qDI"]], Gini = gini,
        qZI_blad2 = (idx[["qZI"]] - prawdziwe[["qZI"]])^2,
        qDI_blad2 = (idx[["qDI"]] - prawdziwe[["qDI"]])^2,
        Gini_blad2 = (gini - prawdziwe[["Gini"]])^2,
        ISE_qZ = ise_z, ISE_qD = ise_d,
        row.names = NULL, stringsAsFactors = FALSE)
    }
  }
  
  if(rozklad=="pareta"){
    X <- rpareto(n, par0[["alpha"]], par0[["x_m"]])
    
    licznosci <- prawdziwe_prawd(X, granice, n)
    
    wiersze <- list()
    for (metoda in metody) {
      dop <- estymacja(licznosci, granice, metoda, eps,rozklad)
      
      if (is.null(dop)) {
        par <- rep(NA, 2)
        idx <- c(qZI = NA, qDI = NA)
        gini <- NA
        ise_z <- NA
        ise_d <- NA
        wartosc_dyw <- NA; conv <- NA
        brzeg_dol <- rep(NA, 2); brzeg_gora <- rep(NA, 2)
      } else {
        par <- dop$par
        idx <- qZI_qDI(par,rozklad)
        gini <- Gini(par,rozklad)
        kr <- krzywe(par,rozklad)
        ise_z <- mean((kr$qZ - krzywe0$qZ)^2)
        ise_d <- mean((kr$qD - krzywe0$qD)^2)
        wartosc_dyw <- dop$wartosc_dyw; conv <- dop$conv
        brzeg_dol <- dop$brzeg_dol; brzeg_gora <- dop$brzeg_gora
      }
      
      
      wiersze[[length(wiersze) + 1]] <- data.frame(
        etykieta = scena$label, n = n, k = k,
        alpha = par0[["alpha"]], x_m = par0[["x_m"]],
        qZI_true = prawdziwe[["qZI"]], qDI_true = prawdziwe[["qDI"]], Gini_true = prawdziwe[["Gini"]],
        rep = i,metoda = metoda, puste_grupy = sum(licznosci == 0),
        alpha_hat = par[1], x_m_hat = par[2],
        alpha_brzeg_dol = brzeg_dol[1],x_m_brzeg_dol = brzeg_dol[2],
        alpha_brzeg_gora = brzeg_gora[1],x_m_brzeg_gora = brzeg_gora[2],
        wartosc_dyw = wartosc_dyw, conv = conv,
        alpha_blad2 = (par[1] - par0[["alpha"]])^2,
        x_m_blad2 = (par[2] - par0[["x_m"]])^2,
        qZI = idx[["qZI"]], qDI = idx[["qDI"]], Gini = gini,
        qZI_blad2 = (idx[["qZI"]] - prawdziwe[["qZI"]])^2,
        qDI_blad2 = (idx[["qDI"]] - prawdziwe[["qDI"]])^2,
        Gini_blad2 = (gini - prawdziwe[["Gini"]])^2,
        ISE_qZ = ise_z, ISE_qD = ise_d,
        row.names = NULL, stringsAsFactors = FALSE)
    }
  }
  return(do.call(rbind, wiersze))
}
