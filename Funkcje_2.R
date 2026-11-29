# Wszystkie funkcje

# Generatory rozkładów
GENERATORY <- list(
  pareto  = function(n, alpha, xm = 1) xm*(1-runif(n))^(-1/alpha),
  weibull = function(n, theta) rweibull(n, shape = theta, scale = 1),
  dagum   = function(n, theta) (runif(n)^(-1 / theta) - 1)^(-1 / 2),
  lognorm = function(n, theta) rlnorm(n, meanlog = 0, sdlog = theta)
)

# funkcja do tworzenia k grup z próby, gdzie grupy to k równoległych 
# kwantyli dla rozkładu Pareto(xm=1, alpha=2)
grupowanie_Pareto <- function(x, k, xm=1, alpha=2) {
  u <- seq(1/k, (k-1)/k, length.out = k-1)
  granice <- c(xm, xm * (1-u)^(-1/alpha), Inf)
  grupy <- cut(
    x,
    breaks = granice,
    include.lowest = TRUE,
    right = TRUE,
    labels = FALSE
  )
  return(list(
              liczebnosci = tabulate(grupy, nbins = k),
              granice = granice))
}

# Estymatory
ESTYMATORY <- list(
  NW = function(x) {
    xm <- min(x)
    alpha <- length(x)/sum(log(x/xm))
    return(list(
      xm = xm, 
      alpha = alpha))
    },
  KLD = function(dane) {
    liczebnosci <- dane$liczebnosci
    granice <- dane$granice
    
    n <- sum(liczebnosci)
    p_emp <- liczebnosci/n
    
    f <- function(parametry) {
      xm <- parametry[1]
      alpha <- parametry[2]
      # Pierwsza grupa: od xm do c1
      p1 <- 1 - (xm / granice[2])^alpha
      
      # Pozostałe grupy
      dolne <- granice[2:(length(granice)-1)]
      gorne <- granice[3:length(granice)]
      
      pozostale <- (xm / dolne)^alpha -
        (xm / gorne)^alpha
      
      p_teor <- c(p1, pozostale)   
      aktywne <- p_emp > 0
      
      sum(p_emp[aktywne] *
            log(p_emp[aktywne] / p_teor[aktywne]))
    }
    
    xm_start <- granice[1]
    alpha_start <- 2
    
    wynik <- optim(
      par = c(granice[1], 2),
      fn = f,
      method = "L-BFGS-B",
      lower = c(0.0001, 0.0001),
      upper = c(granice[2] * (1 - 1e-8), 100),
      control = list(maxit = 1000)
    )
    
    return(list(
      xm = wynik$par[1],
      alpha = wynik$par[2]))
  }
)

uruchom_scenariusz <- function(alpha, n, M, k, xm = 1) {
  
  wyniki <- data.frame(
    powtorzenie = integer(),
    liczba_grup = integer(),
    alpha_hat = numeric(),
    alpha = numeric(),
    n = integer()
  )
  
  for (i in 1:M) {
    
    # Generujemy jedna probe
    set.seed(10000 + i)
    x <- GENERATORY$pareto(n, alpha, xm)
    
    if (k == 0) {
      # 1. Estymator ML z pelnej proby
      ml <- ESTYMATORY$NW(x)
    } else {
      # 2. Estymator ML/KLD dla k grup
      dane <- grupowanie_Pareto(x, k = k, xm = xm)
      ml <- ESTYMATORY$KLD(dane)
    }
    
    wyniki <- rbind(
      wyniki,
      data.frame(
        powtorzenie = i,
        liczba_grup = k,
        alpha_hat = ml$alpha,
        alpha = alpha,
        n = n
      )
    )
  }
  
  return(wyniki)
}