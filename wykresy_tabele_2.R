source("Agregowanie_2.R")
dir.create("tables_2", showWarnings = FALSE)
dir.create("figures_2", showWarnings = FALSE)
# BOXPLOTY ESTYMATORÓW
library(ggplot2)

rysuj_boxplot <- function(dane, a) {
  
  dane_a <- subset(dane, alpha == a)
  
  wykres <- ggplot(
    dane_a,
    aes(
      x = liczba_grup,
      y = alpha_hat,
      fill = liczba_grup
    )
  ) +
    geom_boxplot(
      outlier.alpha = 0.3,
      width = 0.7
    ) +
    geom_hline(
      yintercept = a,
      linetype = "dashed",
      color = "red",
      linewidth = 0.8
    ) +
    facet_wrap(~ n, ncol = 2, scales = "free_y") +
    labs(
      x = "Liczba grup k",
      y = expression(hat(alpha)),
      fill = "Liczba grup"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold"),
      legend.position = "none",
      strip.text = element_text(size = 14, face = "bold")
    )
  
  return(wykres)
}

for (a in sort(unique(wyniki$alpha))) {
  
  p <- rysuj_boxplot(wyniki, a)
  
  ggsave(
    filename = paste0("figures_2/boxplot_alpha_", a, ".pdf"),
    plot = p,
    width = 7,
    height = 7,
    dpi = 300
  )
}


# TABELE ESTYMATORÓW
library(gt)

rysuj_tabele_var <- function(dane, a) {
  
  tabela <- dane %>%
    filter(alpha == a) %>%
    mutate(
      metoda = ifelse(
        liczba_grup == 0,
        "ML --- pełna próba",
        paste("KLD ---", liczba_grup, "grup")
      )
    ) %>%
    select(
      n,
      metoda,
      obciazenie,
      MCSE_obciazenie,
      wariancja,
      MCSE_wariancja
    ) %>%
    gt() %>%
    cols_label(
      n = "Liczebność próby",
      metoda = "Metoda",
      obciazenie = "Obciążenie",
      MCSE_obciazenie = "MCSE",
      wariancja = "Wariancja",
      MCSE_wariancja = "MCSE"
    ) %>%
    fmt_number(
      columns = c(obciazenie, wariancja),
      decimals = 3
    ) %>%
    fmt_number(
      columns = MCSE_obciazenie,
      decimals = 4
    ) %>%
    fmt_number(
      columns = c(MCSE_wariancja),
      decimals = 6
    ) %>%
    cols_align(
      align = "center",
      columns = everything()
    ) %>%
    tab_options(
      table.font.size = 13,
      heading.title.font.size = 18,
      heading.subtitle.font.size = 13,
      table.border.top.width = px(2),
      table.border.bottom.width = px(2)
    )
  
  return(tabela)
}

rysuj_tabele_bw <- function(dane, a) {
  
  tabela <- dane %>%
    filter(alpha == a) %>%
    mutate(
      metoda = ifelse(
        liczba_grup == 0,
        "ML --- pełna próba",
        paste("KLD ---", liczba_grup, "grup")
      )
    ) %>%
    select(
      n,
      metoda,
      MSE,
      MCSE_MSE,
      blad_wzgledny,
      MCSE_blad_wzgledny
    ) %>%
    gt() %>%
    cols_label(
      n = "Liczebność próby",
      metoda = "Metoda",
      MSE = "MSE",
      MCSE_MSE = "MCSE",
      blad_wzgledny = "Błąd względny (%)",
      MCSE_blad_wzgledny = "MCSE (%)"
    ) %>%
    fmt_number(
      columns = c(MSE),
      decimals = 3
    ) %>%
    fmt_number(
      columns = c(MCSE_MSE),
      decimals = 6
    ) %>%
    fmt_number(
      columns = blad_wzgledny,
      decimals = 1
    ) %>%
    fmt_number(
      columns = MCSE_blad_wzgledny,
      decimals = 2
    ) %>%
    cols_align(
      align = "center",
      columns = everything()
    ) %>%
    tab_options(
      table.font.size = 13,
      heading.title.font.size = 18,
      heading.subtitle.font.size = 13,
      table.border.top.width = px(2),
      table.border.bottom.width = px(2)
    )
  
  return(tabela)
}

zapisz_tabele <- function(tabela, plik) {
  kod <- as.character(gt::as_latex(tabela))
  
  linie <- strsplit(kod, "\n")[[1]]
  
  # Usunięcie zewnętrznego środowiska table
  linie <- linie[
    !grepl("^\\s*\\\\begin\\{table\\}", linie) &
      !grepl("^\\s*\\\\end\\{table\\}", linie)
  ]
  
  writeLines(linie, plik)
}

for (a in sort(unique(podsumowanie$alpha))) {
  
  tabela1 <- rysuj_tabele_var(podsumowanie, a)
  tabela2 <- rysuj_tabele_bw(podsumowanie, a)
  
  zapisz_tabele(
    tabela1,
    paste0("tables_2/tabela_var_alpha_", a, ".tex")
  )
  zapisz_tabele(
    tabela2,
    paste0("tables_2/tabela_bw_alpha_", a, ".tex")
  )
}

# Tabele Prawdopodobieństw
tabela_prawdopodobienstw <- function(k, alphas = c(0.5, 1, 2, 3),
                                     xm = 1) {
  
  # Granice grup wyznaczone dla alpha = 2
  granice <- xm * (1 - (0:k)/k)^(-1/2)
  granice[k + 1] <- Inf
  
  # Prawdopodobieństwa dla poszczególnych alpha
  wyniki <- lapply(alphas, function(a) {
    (xm / granice[-1])^a
  })
  
  # Obliczenie prawdopodobieństw grup
  prawdopodobienstwa <- do.call(rbind, lapply(alphas, function(a) {
    (xm / granice[-(k + 1)])^a -
      (xm / granice[-1])^a
  }))
  
  tabela <- data.frame(
    alpha = alphas,
    prawdopodobienstwa
  )
  
  colnames(tabela) <- c("alpha", paste0("G", 1:k))
  
  tabela
}

for (k in c(5, 7, 10)) {
  
  tabela <- tabela_prawdopodobienstw(k)
  
  tabela_gt <- tabela %>%
    gt() %>%
    cols_label(alpha = html("$\\alpha$")) %>%
    fmt_number(
      columns = -alpha,
      decimals = 3
    ) %>%
    cols_align(
      align = "center",
      columns = everything()
    )
  
  zapisz_tabele(
    tabela_gt,
    paste0("tables_2/prawdopodobienstwa_k", k, ".tex")
  )
}


