source("Funkcje_eksp_1.R")

symulacje <- function(scenariusze, M = 100,
                      metody = c("KLD", "HD", "PEARSON", "PD", "JSD"),
                      eps = 1e-8, rdzenie = 7) {
  klaster <- makeCluster(rdzenie)
  on.exit(stopCluster(klaster), add = TRUE)
  clusterEvalQ(klaster, {
    library(GB2); library(philentropy); library(MSCquartets)
  })
  clusterExport(klaster,
                c("rpareto","qpareto","ppareto","granice_grup", "prawdziwe_prawd",
                  "prawd_grup", "dywergencje", "qZI_qDI","Gini",
                  "krzywe", "estymacja", "jedna_replikacja"),
                envir = globalenv())
  
  wyniki <- list()
  for (scena in scenariusze) {
    n <- scena$n
    k <- scena$k
    par <- scena$par
    rozklad <- scena$rozklad
    granice <- granice_grup(par, k,rozklad)
    
    prawdziwe <- c(qZI_qDI(par,rozklad), Gini = Gini(par,rozklad))
    krzywe0 <- krzywe(par,rozklad)
    cat(sprintf("%s: n = %d, k = %d, M = %d, rdzenie = %d\n", scena$label, n, k, M, rdzenie))
    
    lista <- parLapply(klaster, 1:M, jedna_replikacja, scena = scena, granice = granice,
                       prawdziwe = prawdziwe, krzywe0 = krzywe0, metody = metody, eps = eps,
                       rozklad = rozklad)
    
    wyniki[[length(wyniki) + 1]] <- do.call(rbind, lista)
  }
  wyniki <- do.call(rbind, wyniki)
  rownames(wyniki) <- NULL
  return(wyniki)
}


Scenariusze_gb2 <- list(
  list(n = 50, k = 10, par = c(a = 3.5, b = 10.0, r = 0.8, q = 1.5),rozklad="gb2" ,label = "GB2_lekki_ogon"),
  list(n = 80, k = 10, par = c(a = 3.5, b = 10.0, r = 0.8, q = 1.5),rozklad="gb2" , label = "GB2_lekki_ogon"),
  list(n = 100, k = 10, par = c(a = 3.5, b = 10.0, r = 0.8, q = 1.5),rozklad="gb2" , label = "GB2_lekki_ogon"),
  list(n = 200, k = 10, par = c(a = 3.5, b = 10.0, r = 0.8, q = 1.5),rozklad="gb2" , label = "GB2_lekki_ogon"),
  list(n = 100, k = 6, par = c(a = 3.5, b = 10.0, r = 0.8, q = 1.5),rozklad="gb2" , label = "GB2_lekki_ogon"),
  list(n = 100, k = 8, par = c(a = 3.5, b = 10.0, r = 0.8, q = 1.5),rozklad="gb2" , label = "GB2_lekki_ogon"),
  list(n = 50, k = 10, par = c(a = 1.5, b = 10.0, r = 0.6, q = 0.4),rozklad="gb2" , label = "GB2_ciezki_ogon"),
  list(n = 80, k = 10, par = c(a = 1.5, b = 10.0, r = 0.6, q = 0.4),rozklad="gb2" , label = "GB2_ciezki_ogon"),
  list(n = 100, k = 10, par = c(a = 1.5, b = 10.0, r = 0.6, q = 0.4),rozklad="gb2" , label = "GB2_ciezki_ogon"),
  list(n = 200, k = 10, par = c(a = 1.5, b = 10.0, r = 0.6, q = 0.4),rozklad="gb2" , label = "GB2_ciezki_ogon"),
  list(n = 100, k = 6, par = c(a = 1.5, b = 10.0, r = 0.6, q = 0.4),rozklad="gb2" , label = "GB2_ciezki_ogon"),
  list(n = 100, k = 8, par = c(a = 1.5, b = 10.0, r = 0.6, q = 0.4),rozklad="gb2" , label = "GB2_ciezki_ogon")
)

wyniki_symulacji_gb2 <- symulacje(Scenariusze_gb2,M = 1000)
write.csv(wyniki_symulacji_gb2,file = file.path("results_eskp1", "wyniki_symulacji_gb2.csv"))

Scenariusze_pareto <- list(
  list(n = 50, k = 10, par = c(alpha = 0.5, x_m = 1), rozklad = "pareta", label = "Pareto_ciężki_ogon"),
  list(n = 50, k = 10, par = c(alpha = 2.5, x_m = 1), rozklad = "pareta", label = "Pareto_umiarkowany_ogon"),
  list(n = 50, k = 10, par = c(alpha = 5, x_m = 1), rozklad = "pareta", label = "Pareto_lekki ogon"),
  list(n = 80, k = 10, par = c(alpha = 0.5, x_m = 1), rozklad = "pareta", label = "Pareto_ciężki_ogon"),
  list(n = 80, k = 10, par = c(alpha = 2.5, x_m = 1), rozklad = "pareta", label = "Pareto_umiarkowany_ogon"),
  list(n = 80, k = 10, par = c(alpha = 5, x_m = 1), rozklad = "pareta", label = "Pareto_lekki ogon"),
  list(n = 100, k = 10, par = c(alpha = 0.5, x_m = 1), rozklad = "pareta", label = "Pareto_ciężki_ogon"),
  list(n = 100, k = 10, par = c(alpha = 2.5, x_m = 1), rozklad = "pareta", label = "Pareto_umiarkowany_ogon"),
  list(n = 100, k = 10, par = c(alpha = 5, x_m = 1), rozklad = "pareta", label = "Pareto_lekki ogon"),
  list(n = 200, k = 10, par = c(alpha = 0.5, x_m = 1), rozklad = "pareta", label = "Pareto_ciężki_ogon"),
  list(n = 200, k = 10, par = c(alpha = 2.5, x_m = 1), rozklad = "pareta", label = "Pareto_umiarkowany_ogon"),
  list(n = 200, k = 10, par = c(alpha = 5, x_m = 1), rozklad = "pareta", label = "Pareto_lekki ogon"),
  list(n = 100, k = 6, par = c(alpha = 0.5, x_m = 1), rozklad = "pareta", label = "Pareto_ciężki_ogon"),
  list(n = 100, k = 6, par = c(alpha = 2.5, x_m = 1), rozklad = "pareta", label = "Pareto_umiarkowany_ogon"),
  list(n = 100, k = 6, par = c(alpha = 5, x_m = 1), rozklad = "pareta", label = "Pareto_lekki ogon"),
  list(n = 100, k = 8, par = c(alpha = 0.5, x_m = 1), rozklad = "pareta", label = "Pareto_ciężki_ogon"),
  list(n = 100, k = 8, par = c(alpha = 2.5, x_m = 1), rozklad = "pareta", label = "Pareto_umiarkowany_ogon"),
  list(n = 100, k = 8, par = c(alpha = 5, x_m = 1), rozklad = "pareta", label = "Pareto_lekki ogon")
)

wyniki_symulacji_pareto <- symulacje(Scenariusze_pareto, M = 10000)
write.csv(wyniki_symulacji_pareto,file = file.path("results_eskp1", "wyniki_symulacji_pareto.csv"))
