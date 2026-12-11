wyniki_symulacji_gb2 <- read.csv("results_eksp1/wyniki_symulacji_gb2.csv")
wyniki_symulacji_pareto <- read.csv("results_eksp1/wyniki_symulacji_pareto.csv")

tabela_wynikow <- function(wyniki, kolumna, fun = mean, skala = 1, wersja="podstawowa") {
  KOLEJNOSC <- c("HD", "JSD", "KLD", "PD", "PEARSON") 
  v <- as.numeric(wyniki[[kolumna]])
  v[!is.finite(v)] <- NA
  
  f <- function(x) {
    if (all(is.na(x))) return(NA)
    return(fun(x[!is.na(x)]))
  }

  if (wersja == "qZI") {
    d <- data.frame(wyniki[c("qZI_true","etykieta", "n", "k", "metoda")], wartosc = v)
    tab <- aggregate(wartosc ~ qZI_true + etykieta + n + k + metoda, data = d, FUN = f, na.action = na.pass)
    tab$wartosc <- round(skala * tab$wartosc,3)
    szer <- reshape(tab, idvar = c("qZI_true","etykieta", "n", "k"), timevar = "metoda", direction = "wide")
    names(szer) <- sub("^wartosc\\.", "", names(szer))
    szer <- szer[, c("qZI_true","etykieta", "n", "k", intersect(KOLEJNOSC, names(szer)))]
    names(szer)[names(szer) == "qZI_true"] <- "qZI"
    szer$qZI <- round(szer$qZI,3)
    
  } else if (wersja == "qDI") {
    d <- data.frame(wyniki[c("qDI_true","etykieta", "n", "k", "metoda")], wartosc = v)
    tab <- aggregate(wartosc ~ qDI_true + etykieta + n + k + metoda, data = d, FUN = f, na.action = na.pass)
    tab$wartosc <- round(skala * tab$wartosc,3)
    szer <- reshape(tab, idvar = c("qDI_true","etykieta", "n", "k"), timevar = "metoda", direction = "wide")
    names(szer) <- sub("^wartosc\\.", "", names(szer))
    szer <- szer[, c("qDI_true","etykieta", "n", "k", intersect(KOLEJNOSC, names(szer)))]
    names(szer)[names(szer) == "qDI_true"] <- "qDI"
    szer$qDI <- round(szer$qDI,3)
  } else if (wersja == "Gini"){
    d <- data.frame(wyniki[c("Gini_true","etykieta", "n", "k", "metoda")], wartosc = v)
    tab <- aggregate(wartosc ~ Gini_true + etykieta + n + k + metoda, data = d, FUN = f, na.action = na.pass)
    tab$wartosc <- round(skala * tab$wartosc,3)
    szer <- reshape(tab, idvar = c("Gini_true","etykieta", "n", "k"), timevar = "metoda", direction = "wide")
    names(szer) <- sub("^wartosc\\.", "", names(szer))
    szer <- szer[, c("Gini_true","etykieta", "n", "k", intersect(KOLEJNOSC, names(szer)))]
    names(szer)[names(szer) == "Gini_true"] <- "Gini"
    szer$Gini <- round(szer$Gini,3)
  } else{
    d <- data.frame(wyniki[c("etykieta", "n", "k", "metoda")], wartosc = v)
    tab <- aggregate(wartosc ~ etykieta + n + k + metoda, data = d, FUN = f, na.action = na.pass)
    tab$wartosc <- round(skala * tab$wartosc,3)
    szer <- reshape(tab, idvar = c("etykieta", "n", "k"), timevar = "metoda", direction = "wide")
    names(szer) <- sub("^wartosc\\.", "", names(szer))
    szer <- szer[, c("etykieta", "n", "k", intersect(KOLEJNOSC, names(szer)))]
  }
  
  szer <- szer[order(szer$etykieta, szer$n, szer$k), ]
  rownames(szer) <- NULL
  return(szer)
}


wszystkie_tabele <- function(wyniki,rozklad) {
  porownanie_n <- subset(wyniki, k==10)
  porownanie_k <- subset(wyniki, n==100)
  gini_n <- subset(porownanie_n, !is.na(Gini_true))
  gini_k <- subset(porownanie_k, !is.na(Gini_true))
  
  #porównanie dla różnych n
  MSE_qZI_n   = tabela_wynikow(porownanie_n, "qZI_blad2", skala = 1000, wersja = "qZI")
  MSE_qDI_n   = tabela_wynikow(porownanie_n, "qDI_blad2", skala = 1000, wersja = "qDI")
  MSE_Gini_n  = tabela_wynikow(gini_n, "Gini_blad2", skala = 1000, wersja = "Gini")
  MISE_qZ_n   = tabela_wynikow(porownanie_n, "ISE_qZ", skala = 1000)
  MISE_qD_n   = tabela_wynikow(porownanie_n, "ISE_qD", skala = 1000)
  
  #porównanie dla różnych k
  MSE_qZI_k   = tabela_wynikow(porownanie_k, "qZI_blad2", skala = 1000, wersja = "qZI")
  MSE_qDI_k   = tabela_wynikow(porownanie_k, "qDI_blad2", skala = 1000, wersja = "qDI")
  MSE_Gini_k  = tabela_wynikow(gini_k, "Gini_blad2", skala = 1000, wersja = "Gini")
  MISE_qZ_k   = tabela_wynikow(porownanie_k, "ISE_qZ", skala = 1000)
  MISE_qD_k   = tabela_wynikow(porownanie_k, "ISE_qD", skala = 1000)
  
  #sprawdzenie czy parametry uciekają do ograniczeń (procenty)   
  if(rozklad=="gb2"){
    a_brzeg_gora      = tabela_wynikow(wyniki, "a_brzeg_gora", skala = 100)  
    a_brzeg_dol       = tabela_wynikow(wyniki, "a_brzeg_dol", skala = 100)
    b_brzeg_gora      = tabela_wynikow(wyniki, "b_brzeg_gora", skala = 100)  
    b_brzeg_dol       = tabela_wynikow(wyniki, "b_brzeg_dol", skala = 100)
    r_brzeg_gora      = tabela_wynikow(wyniki, "r_brzeg_gora", skala = 100)  
    r_brzeg_dol       = tabela_wynikow(wyniki, "r_brzeg_dol", skala = 100)
    q_brzeg_gora      = tabela_wynikow(wyniki, "q_brzeg_gora", skala = 100)   
    q_brzeg_dol       = tabela_wynikow(wyniki, "q_brzeg_dol", skala = 100)
    
    tabele <- list(MSE_qZI_n = MSE_qZI_n,MSE_qDI_n = MSE_qDI_n,
      MSE_Gini_n = MSE_Gini_n,MISE_qZ_n = MISE_qZ_n,MISE_qD_n = MISE_qD_n,
      MSE_qZI_k = MSE_qZI_k,MSE_qDI_k = MSE_qDI_k,MSE_Gini_k = MSE_Gini_k,
      MISE_qZ_k = MISE_qZ_k,MISE_qD_k = MISE_qD_k,a_brzeg_gora = a_brzeg_gora,
      a_brzeg_dol = a_brzeg_dol,b_brzeg_gora = b_brzeg_gora,b_brzeg_dol = b_brzeg_dol,
      r_brzeg_gora = r_brzeg_gora,r_brzeg_dol = r_brzeg_dol,
      q_brzeg_gora = q_brzeg_gora,q_brzeg_dol = q_brzeg_dol)
  }
  
  if(rozklad=="pareta"){
    alpha_brzeg_gora      = tabela_wynikow(wyniki, "alpha_brzeg_gora", skala = 100)  
    alpha_brzeg_dol       = tabela_wynikow(wyniki, "alpha_brzeg_dol", skala = 100)
    x_m_brzeg_gora        = tabela_wynikow(wyniki, "x_m_brzeg_gora", skala = 100)   
    x_m_brzeg_dol         = tabela_wynikow(wyniki, "x_m_brzeg_dol", skala = 100)
    
    tabele <- list(MSE_qZI_n = MSE_qZI_n,MSE_qDI_n = MSE_qDI_n,
                   MSE_Gini_n = MSE_Gini_n,MISE_qZ_n = MISE_qZ_n,MISE_qD_n = MISE_qD_n,
                   MSE_qZI_k = MSE_qZI_k,MSE_qDI_k = MSE_qDI_k,MSE_Gini_k = MSE_Gini_k,
                   MISE_qZ_k = MISE_qZ_k,MISE_qD_k = MISE_qD_k,
                   alpha_brzeg_gora=alpha_brzeg_gora,alpha_brzeg_dol=alpha_brzeg_dol,
                   x_m_brzeg_gora=x_m_brzeg_gora,x_m_brzeg_dol=x_m_brzeg_dol)
  }
  
  return(tabele)
}

tabele_gb2 <- wszystkie_tabele(wyniki_symulacji_gb2,"gb2")
tabele_pareto <- wszystkie_tabele(wyniki_symulacji_pareto,"pareta")

for (nazwa in names(tabele_gb2)) {
  tabela <- tabele_gb2[[nazwa]]
  write.csv(tabela, file = file.path("tables_eksp1", paste0(nazwa, "_gb2.csv")))
}

for (nazwa in names(tabele_pareto)) {
  tabela <- tabele_pareto[[nazwa]]
  write.csv(tabela, file = file.path("tables_eksp1", paste0(nazwa, "_pareto.csv")))
}
