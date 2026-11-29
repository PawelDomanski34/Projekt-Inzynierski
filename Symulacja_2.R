source("Funkcje_2.R")

uruchom_wszystko <- function(M = 10000, katalog = "results_2") {
  dir.create(katalog, showWarnings = FALSE, recursive = TRUE)
  for (n in c(50, 100, 200, 500)) {
    for (alpha in c(0.5, 1, 2, 3)) {
      for (k in c(0, 5, 7, 10)) {
        uruchom_scenariusz(alpha, n, M, k) -> wyniki
        
        nazwa_pliku <- paste0(
          "alpha_", alpha,
          "_n_", n,
          "_k_", k,
          ".csv"
        )
        
        write.csv(
          wyniki,
          file = file.path(katalog, nazwa_pliku),
          row.names = FALSE
        )
        
      }
    }
  }
}

uruchom_wszystko()

