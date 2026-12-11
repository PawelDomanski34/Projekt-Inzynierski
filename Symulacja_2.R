source("Funkcje_2.R")

uruchom_wszystko <- function(M = 10000, katalog = "results_2") {
  dir.create(katalog, showWarnings = FALSE, recursive = TRUE)
  for (n in c(50, 100, 200, 500)) {
    for (alpha in c(0.5, 1, 2, 3)) {
      for (k in c(0, 5, 7, 10)) {
        nazwa_pliku <- paste0(
          "alpha_", alpha,
          "_n_", n,
          "_k_", k,
          ".csv"
        )
        if (file.exists(paste0(katalog, "/alpha_", alpha,"_n_", 
                               n,"_k_", k,".csv"))) {
          print(paste0("Plik dla alpha=", alpha," n=", 
                       n," k=", k, " już istnieje."))
        } else {
          uruchom_scenariusz(alpha, n, M, k) -> wyniki
          
          write.csv(
            wyniki,
            file = file.path(katalog, nazwa_pliku),
            row.names = FALSE
          ) 
        }
      }
    }
  }
}

uruchom_wszystko()

