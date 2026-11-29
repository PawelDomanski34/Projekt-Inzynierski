# Projekt-Inżynierski
Projekt Inżynierski dotyczący analizy danych zgrupowanych

# 1. Wprowadzenie

Repozytorium zawiera kod źródłowy, wyniki badań symulacyjnych oraz skrypty wykorzystywane w projekcie inżynierskim poświęconym estymacji parametrów rozkładu GB2 i Pareto na podstawie danych zgrupowanych oraz analizie nierówności dochodowych. Szczególna uwaga poświęcona jest porównaniu klas φ-dywergencji metody minimalnej odległości oraz klasycznej metody największej wiarygodności z dywergencją Kullbacka-Leiblera.

---

## 2. Struktura repozytorium

```
.
│
├── Funkcje_2.R                      # Funkcje wykorzystywane w drugim eskperymencie
├── Agregowanie_2.R                  # Skrypt agregujący dane z results_2
├── Symulacja_2.R                    # Skrypt włączający tworzenie danych dla zadanych scenariuszy, zapisujący wyniki w results_2
├── wykresy_tabele_2.R               # Skrypt tworzący wykresy i tabele na podstawie zagregowanych danych, zapisujący wyniki w figures_2 i tables_2
├── results_2/                       # Pliki danych wygenerowanych ze skryptu Symulacja_2.R
├── figures_2/                       # Wykresy PDF wygenerowane ze skryptu wykresy_tabele_2.R
├── tables_2/                        # Tabele wygenerowane ze skryptu wykresy_tabele_2.R
│
└── requirements.txt
```

---

## 3. Środowisko

Wszystkie skrypty działają w wersji **RStudio 4.6.1**. wykorzystywane biblioteki:

```
dplyr==1.2.1
ggplot2==4.0.3
gt==1.4.0

```

## 4. Odtwarzanie wyników

Aby odtworzyć wyniki 1 eksperymentu należy...

Aby odtworzyć wyniki 2 eksperymentu należy wykonać skrypty w danej kolejności:
- Funkcje_2.R,
- Symulacja_2.R,
- Agregowanie_2.R,
- wykresy_tabele_2.R.

Aby odtworzyć wyniki analizy danych rzeczywistych...
