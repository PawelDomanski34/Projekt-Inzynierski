library(dplyr)
# ładowanie wszystkich plików
pliki <- list.files(
  path = "results_2",
  pattern = "\\.csv$",
  full.names = TRUE
)
# wszystko w jednej tabeli
wyniki <- do.call(
  rbind,
  lapply(pliki, read.csv)
)
# k jako factor
wyniki$liczba_grup <- factor(
  wyniki$liczba_grup,
  levels = c(0, 5, 7, 10)
)

# podsumowanie estymatorów
M <- 10000

podsumowanie <- wyniki %>%
  group_by(alpha, n, liczba_grup) %>%
  summarise(
    obciazenie = sum(alpha_hat - alpha)/M,
    MCSE_obciazenie = sd(alpha_hat)/sqrt(M),
    wariancja = var(alpha_hat),
    MCSE_wariancja = sd((alpha_hat - mean(alpha_hat))^2 ) /sqrt(M),
    MSE = sum((alpha_hat - alpha)^2)/M,
    MCSE_MSE = sd((alpha_hat - alpha)^2)/sqrt(M),
    blad_wzgledny = sum(abs(alpha_hat - alpha)/alpha)*100/M,
    MCSE_blad_wzgledny = sd(abs(alpha_hat - alpha)/alpha)*100/sqrt(M),
    
    .groups = "drop"
  ) %>%
  arrange(alpha, n, liczba_grup)
