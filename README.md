# Projekt-Inżynierski
Projekt Inżynierski dotyczący analizy danych zgrupowanych

# 1. Wprowadzenie

Repozytorium zawiera kod źródłowy, wyniki badań symulacyjnych oraz skrypty wykorzystywane w projekcie inżynierskim poświęconym estymacji parametrów rozkładu GB2 i Pareto na podstawie danych zgrupowanych oraz analizie nierówności dochodowych. Szczególna uwaga poświęcona jest porównaniu klas φ-dywergencji metody minimalnej odległości oraz klasycznej metody największej wiarygodności z dywergencją Kullbacka-Leiblera.

---

## 2. Struktura repozytorium

```
├── Funkcje_eksp_1.R                 # Funkcje wykorzystywane w pierwszym eskperymencie
├── Agregowanie_eksp_1.R             # Skrypt do tworzenia tabel na podstawie danych ze ze skryptu Symulacje_eksp_1.R
├── Symulacje_eksp_1.R               # Skrypt uruchamiający symulacje dla zadanych scenariuszy, zapisujący wyniki w results_eksp_1
├── results_eksp_1/                  # Pliki danych wygenerowanych ze skryptu Symulacje_eksp_1.R
├── tables_eksp1/                    # Tabele wygenerowane ze skryptu Agregowanie_eksp_1.R
│
├── Funkcje_2.R                      # Funkcje wykorzystywane w drugim eskperymencie
├── Agregowanie_2.R                  # Skrypt agregujący dane z results_2
├── Symulacja_2.R                    # Skrypt włączający tworzenie danych dla zadanych scenariuszy, zapisujący wyniki w results_2
├── wykresy_tabele_2.R               # Skrypt tworzący wykresy i tabele na podstawie zagregowanych danych, zapisujący wyniki w figures_2 i tables_2
├── results_2/                       # Pliki danych wygenerowanych ze skryptu Symulacja_2.R
├── figures_2/                       # Wykresy PDF wygenerowane ze skryptu wykresy_tabele_2.R
├── tables_2/                        # Tabele wygenerowane ze skryptu wykresy_tabele_2.R
│
├── Analiza_danych_rzecz.R           # Przeprowadzona analiza dla danych rzeczywistych wraz z tworzeniem tabel i wykresów
├── tables_dane_rzecz/               # Tabele wygenerowane w pliku Analiza_danych_rzecz.R
├── figures_dane_rzecz/              # Wykres wygenerowany w pliku Analiza_danych_rzecz.R
│
└── requirements.txt
```

---

## 3. Środowisko

Wszystkie skrypty działają w wersji **RStudio 4.6.1**. wykorzystywane biblioteki:

```
GB2==2.1.2
philentropy==0.10.0
MSCquartets==3.3
parallel==4.5.0
dplyr==1.2.1
ggplot2==4.0.3
gt==1.4.0
Ecdat==0.4.7
tidyr==1.3.1
patchwork==1.3.2
```

## 4. Odtwarzanie wyników

Aby odtworzyć wyniki 1 eksperymentu należy wykonać skrypty w danej kolejności:
- Funkcje_eksp_1.R,
- Symulacje_eksp_1.R,
- Agregowanie_eksp_1.R,
  
Aby odtworzyć wyniki 2 eksperymentu należy wykonać skrypty w danej kolejności:
- Funkcje_2.R,
- Symulacja_2.R,
- Agregowanie_2.R,
- wykresy_tabele_2.R.

Aby odtworzyć wyniki analizy danych rzeczywistych należy uruchomić skrypt:
- Analiza_danych_rzecz.R
