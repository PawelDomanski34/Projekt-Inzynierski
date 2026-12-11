source("Funkcje_eksp_1.R")

library(Ecdat)
dane <- PSID
dane <- subset(dane, hours >= 1000 & educatn %in% c(16, 17))
dane$earnings <- dane$earnings/1000

granice <- c(5, 10, 15, 20, 25, 30, 40, 50, 70)

liczności <- tabulate(findInterval(dane$earnings, granice) + 1, nbins = length(granice) + 1)

przedzialy <- c(
  "[0,5)", "[5,10)", "[10,15)", "[15,20)",
  "[20,25)", "[25,30)", "[30,40)", "[40,50)",
  "[50,70)", "70+"
)

dane$earnings <- cut(
  dane$earnings,
  breaks = c(0, granice, Inf),
  labels = przedzialy,
  right = FALSE,
  include.lowest = TRUE
)

dane$age <- cut(
  dane$age,
  breaks = c(30, 40, Inf),
  labels = c("[30,39]", "[40,50]"),
  right = FALSE,
  include.lowest = TRUE
)

dane <- dane[,c("earnings","age")]
tabelka <- as.data.frame(table(dane))

tab<-xtabs(Freq~earnings+age,data=tabelka)
p1 <- tab[, 1] / sum(tab[, 1])
p2 <- tab[, 2] / sum(tab[, 2])

gb2_p1 <- estymacja(p1,granice,metoda = "PEARSON", rozklad = "gb2")
gb2_p2 <- estymacja(p2,granice,metoda = "PEARSON", rozklad = "gb2")
gb2_g1 <- prawd_grup(gb2_p1$par, granice, "gb2")
gb2_g2 <- prawd_grup(gb2_p2$par, granice, "gb2")

tabela <- data.frame(p1 = round(p1, 3),
                     g1 = round(gb2_g1, 3),
                     p2 = round(p2, 3),
                     g2 = round(gb2_g2, 3))

write.csv(tabela, file = file.path("tables_dane_rzecz", "gb2_dane_rzecz.csv"))

#implementacja testu chi^2 Pearson
test_chi_2_pearson <- function(p,g,n,liczba_param){
  k <- length(p)
  d <- liczba_param
  df <- k - 1 - d
  statystyka <- n * sum((p-g)^2 / g)
  p_value <- pchisq(statystyka, df = df, lower.tail = FALSE)
  return(p_value)
}

p_value_30_39 <- test_chi_2_pearson(p1,gb2_g1,sum(tab[,1]),4)
p_value_40_50 <- test_chi_2_pearson(p2,gb2_g2,sum(tab[,2]),4)

wiek <- c("[30,39]", "[40,50]")
n <- c(sum(tab[,1]),sum(tab[,2]))
tabela2 <- data.frame(Wiek=wiek,p_value=c(p_value_30_39,p_value_40_50),n=n)
write.csv(tabela2, file = file.path("tables_dane_rzecz", "dane_rzecz_p_value.csv"))

krzywe_1 <- qZI_qDI(gb2_p1$par, "gb2")
krzywe_2 <- qZI_qDI(gb2_p2$par, "gb2")
qZI <- c(krzywe_1[1], krzywe_2[1])
qDI <- c(krzywe_1[2], krzywe_2[2])

tabela3 <- data.frame(Wiek = wiek, qZI = round(qZI, 3), qDI = round(qDI, 3))

write.csv(tabela3, file = file.path("tables_dane_rzecz", "dane_rzecz_qZI_qDI.csv"))

#Tworzenie wykresów

krzywe_30_39 <- krzywe(gb2_p1$par, "gb2", N=1000)
krzywe_40_50 <- krzywe(gb2_p2$par, "gb2", N=1000)
p <- (1:1000) / 1000

library(ggplot2)
library(dplyr)
library(tidyr)

dane <- data.frame(
  p = p,
  qZ_30_39 = krzywe_30_39$qZ,
  qZ_40_50 = krzywe_40_50$qZ,
  qD_30_39 = krzywe_30_39$qD,
  qD_40_50 = krzywe_40_50$qD
)

dane_qZ <- dane %>%
  select(p, qZ_30_39, qZ_40_50) %>%
  pivot_longer(
    cols = -p,
    names_to = "grupa",
    values_to = "qZ"
  ) %>%
  mutate(
    grupa = recode(grupa,
                   "qZ_30_39" = "30-39",
                   "qZ_40_50" = "40-50"
    )
  )

wykres_qZ <- ggplot(dane_qZ, aes(x = p, y = qZ, color = grupa)) +
  geom_line(linewidth = 0.8) +
  scale_color_manual(
    values = c("30-39" = "#1f77b4", "40-50" = "#ff7f0e")
  ) +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  labs(
    x = expression(italic(p)),
    y = expression(qZ(italic(p))),
    color = NULL
  ) +
  theme_bw() +
  theme(
    legend.position = "top",
    legend.text = element_text(size = 11),
    axis.title = element_text(size = 13),
    axis.text = element_text(size = 11),
    panel.grid.minor = element_blank()
  )

dane_qD <- dane %>%
  select(p, qD_30_39, qD_40_50) %>%
  pivot_longer(
    cols = -p,
    names_to = "grupa",
    values_to = "qD"
  ) %>%
  mutate(
    grupa = recode(grupa,
                   "qD_30_39" = "30-39",
                   "qD_40_50" = "40-50"
    )
  )

wykres_qD <- ggplot(dane_qD, aes(x = p, y = qD, color = grupa)) +
  geom_line(linewidth = 0.8) +
  scale_color_manual(
    values = c("30-39" = "#1f77b4", "40-50" = "#ff7f0e")
  ) +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  labs(
    x = expression(italic(p)),
    y = expression(qD(italic(p))),
    color = NULL
  ) +
  theme_bw() +
  theme(
    legend.position = "top",
    legend.text = element_text(size = 11),
    axis.title = element_text(size = 13),
    axis.text = element_text(size = 11),
    panel.grid.minor = element_blank()
  )

library(patchwork)

ggsave(
  "figures_dane_rzecz/wykresy_qZ_qD_dane_rzecz.pdf",
  wykres_qZ + wykres_qD,
  width = 12,
  height = 4.5,
  device = "pdf"
)
