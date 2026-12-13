rm(list = ls())
# =====================================================================
#  Część 1: Przygotowanie danych
#
#  Wejście:  graduates-major-data.csv     (dane dla kierunków)
#            graduates-national-data.csv  (dane dla całej Polski)
#  Wyjście:  dane_kierunki.csv            (wybrane kierunki, z grupą)
#            dane_polska.csv              (punkt odniesienia)
#            zarobki_wojewodztwa.csv      (średnie ważone dla województw)
# =====================================================================
# install.packages(c("data.table", "dplyr", "stringr"))
library(data.table)
library(dplyr)
library(stringr)

plik_kierunki <- 'source_data/graduates-major-data.csv'
plik_polska   <- 'source_data/graduates-national-data.csv'


# =====================================================================
#  1. Wczytanie tylko potrzebnych kolumn
# =====================================================================
# Pliki ELA: separator ";" i przecinek dziesiętny.

lata <- 1:5   # lata po uzyskaniu dyplomu (P1–P5)

kolumny_kierunki <- c(
  # identyfikacja
  "P_ROKDYP", "P_KIERUNEK_NAZWA", "P_POZIOM", "P_FORMA",
  "P_NAZWA_UCZELNI", "P_WOJ", "P_N", "P_N_WZUS",
  # ścieżka absolwenta
  "P_PROC_DOSW",    # % z doświadczeniem pracy przed dyplomem
  "P_IF_2st",       # % idących na studia II stopnia (dla absolwentów I st.)
  "P_CZAS_PRACA",   # średni czas do pierwszej pracy (miesiące)
  "P_CZY_SAMOZ",    # % z doświadczeniem samozatrudnienia
  "P_WWZ_DOSW", "P_WWZ_NDOSW",   # WWZ osób z doświadczeniem / bez
  # wskaźniki w latach 1–5 po dyplomie
  paste0("P_WWZ_P", lata),             # względny wskaźnik zarobków
  paste0("P_E_ZAR_P", lata),           # średnie zarobki w zł
  paste0("P_WWB_P", lata),             # względny wskaźnik bezrobocia
  paste0("P_PROC_MIES_BEZR_P", lata)   # ryzyko bezrobocia w %
)

# te same zmienne w pliku dla Polski mają przedrostek "PL_" zamiast "P_"
kolumny_polska <- c("PL_ROKDYP", "PL_POZIOM",
                    sub("^P_", "PL_", setdiff(kolumny_kierunki,
                        c("P_ROKDYP", "P_KIERUNEK_NAZWA", "P_FORMA",
                          "P_NAZWA_UCZELNI", "P_WOJ", "P_POZIOM"))))

#wczytujemy za pomocą fread bo to jest optymalniejsze - wczytywanie tylko potrzebnych kolumn - nie wszystkich tak jak read.csv
kierunki <- fread(plik_kierunki, select = kolumny_kierunki,
                  sep = ";", dec = ",", encoding = "UTF-8",  
                  colClasses = list(character = "P_POZIOM"))
polska   <- fread(plik_polska, select = kolumny_polska,
                  sep = ";", dec = ",", encoding = "UTF-8",
                  colClasses = list(character = "PL_POZIOM"))

# =====================================================================
#  2. Wybór kierunków i podział na grupy
# =====================================================================
# Ujednolicenie nazw kierunków

kierunki <- kierunki %>%
  mutate(nazwa_kierunku = P_KIERUNEK_NAZWA %>%
           str_to_lower() %>%                       
           str_remove("\\s*-\\s*k\\. unikatowy") %>%
           str_squish())

# Listy kierunków w grupach (po ujednoliceniu nazw).
# Świadomie pominięte: makrokierunki, Informatyka i ekonometria,
# Elektrotechnika i automatyka
kierunki_informatyczne <- c(
  "informatyka",
  "informatyka stosowana",
  "informatyka techniczna",
  "teleinformatyka",
  "cyberbezpieczeństwo",
  "kryptologia i cyberbezpieczeństwo"
)

kierunki_techniczne <- c(
  "automatyka i robotyka",
  "automatyka i robotyka stosowana",
  "automatyka i robotyka przemysłowa",
  "automatyka przemysłowa i robotyka",
  "automatyka przemysłowa",
  "automatyka, robotyka i informatyka przemysłowa",
  "automatyka i informatyka przemysłowa",
  "automatyka, robotyka i systemy sterowania",
  "automatyka, cybernetyka i robotyka",
  "automatyka i sterowanie robotów",
  "robotyka i automatyka",
  "robotyka i automatyzacja procesów",
  "mechatronika",
  "mechatronika/mechatronics",
  "inżynieria mechatroniczna"
)

dane <- kierunki %>%
  filter(nazwa_kierunku %in% c(kierunki_informatyczne, kierunki_techniczne)) %>% #utworzenie grup
  mutate(grupa_kierunku = if_else(nazwa_kierunku %in% kierunki_informatyczne,
                                  "informatyczna", "techniczna"))


# kontrola: czy żaden kierunek z list nie „zniknął” (literówka w nazwie) – powinno być character(0)
setdiff(c(kierunki_informatyczne, kierunki_techniczne), unique(dane$nazwa_kierunku))


# =====================================================================
#  3. Nazwy województw (kody TERYT z kolumny P_WOJ)
# =====================================================================
# P_WOJ = województwo, w którym znajduje się jednostka prowadząca studia
# (miejsce studiowania, nie zamieszkania ani pracy).

#kody są od 2 co 32 co 2 skaczą, odpowiednio dolnośląskie = 2, kujawsko-pomorskie = 4, lubelskie =6 itd. 
wojewodztwa <- tibble(
  P_WOJ = seq(2, 32, by = 2),
  wojewodztwo = c("dolnośląskie", "kujawsko-pomorskie", "lubelskie", "lubuskie",
                  "łódzkie", "małopolskie", "mazowieckie", "opolskie",   
                  "podkarpackie", "podlaskie", "pomorskie", "śląskie",
                  "świętokrzyskie", "warmińsko-mazurskie", "wielkopolskie",
                  "zachodniopomorskie")
)

dane <- dane %>% left_join(wojewodztwa, by = "P_WOJ")

# 8 wierszy nie ma województwa – to informatyka na Wydziale Ekonomiczno-Informatycznym
# Uniwersytetu w Białymstoku w Wilnie (jednostka za granicą). Zostają w danych,
# ale w analizie regionalnej są pomijane.
sum(is.na(dane$wojewodztwo))   # oczekiwane: 8


# =====================================================================
#  4. Zapis czystych danych
# =====================================================================
fwrite(dane,   "cleaned_data/dane_kierunki.csv", sep = ";", dec = ",", bom = TRUE)
fwrite(polska, "cleaned_data/dane_polska.csv",   sep = ";", dec = ",", bom = TRUE)

# =====================================================================
#  5. Zarobki w województwach (osobny plik)
# =====================================================================
# Średnia ważona liczbą absolwentów obecnych w ZUS (P_N_WZUS) – każdy
# wiersz to średnia dla jednego kierunku na jednej uczelni, więc zwykła
# średnia dawałaby tę samą wagę kierunkowi z 20 i z 500 absolwentami.
# Łączymy wszystkie roczniki (pojedynczy rocznik w województwie to czasem
# kilka osób). Domyślnie: studia II stopnia.

prog_absolwentow <- 100   # poniżej tej liczby – „za mało danych”

zarobki_woj <- dane %>%
  filter(P_POZIOM == "2", !is.na(wojewodztwo)) %>%
  group_by(wojewodztwo, grupa_kierunku) %>%
  summarise(
    absolwenci   = sum(P_N),
    wwz_p1       = weighted.mean(P_WWZ_P1,   w = P_N_WZUS, na.rm = TRUE),
    zarobki_zl_p1 = weighted.mean(P_E_ZAR_P1, w = P_N_WZUS, na.rm = TRUE),
    wwb_p1       = weighted.mean(P_WWB_P1,   w = P_N_WZUS, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(za_malo_danych = absolwenci < prog_absolwentow)


fwrite(zarobki_woj, "cleaned_data/zarobki_wojewodztwa.csv", sep = ";", dec = ",", bom = TRUE)

# =====================================================================
#  6. Statystyki opisowe (tabela na poster)
# =====================================================================
# Jak czytać kolumny:
#  - kierunki        – liczba wierszy (kierunek na danej uczelni w danym roczniku)
#                      z niepustą wartością zmiennej
#  - absolwenci      – suma absolwentów w tych wierszach
#  - srednia_wazona  – średnia ważona liczbą absolwentów obecnych w ZUS,
#                      czyli wartość dla „przeciętnego absolwenta” grupy
#  - mediana, odch_std, min, max – liczone po kierunkach (każdy wiersz
#                      ma tę samą wagę), czyli pokazują ROZRZUT między
#                      kierunkami; mediana = „typowy kierunek”, nie typowy absolwent
#
# Uwaga do zarobków w zł (P_E_ZAR_P1): łączymy roczniki 2014–2024, a płace
# w tym czasie mocno wzrosły (inflacja), więc średnia w zł miesza różne
# poziomy cen. Do porównań między grupami lepszy jest WWZ – jest liczony
# względem zarobków w powiecie w tym samym czasie.

library(tidyr)

zmienne_opisowe <- c(
  P_WWZ_P1            = "WWZ w 1. roku po dyplomie",
  P_E_ZAR_P1          = "Średnie zarobki w 1. roku (zł)",
  P_PROC_MIES_BEZR_P1 = "Ryzyko bezrobocia w 1. roku (%)",
  P_PROC_DOSW         = "Doświadczenie pracy przed dyplomem (%)",
  P_CZAS_PRACA        = "Czas do pierwszej pracy (mies.)"
)

statystyki <- dane %>%
  filter(P_POZIOM == "2") %>%
  # z formatu „szerokiego” (zmienna = kolumna) na „długi” (zmienna = wiersz),
  # żeby policzyć te same statystyki dla wszystkich zmiennych naraz
  pivot_longer(all_of(names(zmienne_opisowe)),
               names_to = "zmienna", values_to = "wartosc") %>%
  filter(!is.na(wartosc)) %>%
  group_by(zmienna, grupa_kierunku) %>%
  summarise(
    kierunki       = n(),
    absolwenci     = sum(P_N),
    srednia_wazona = weighted.mean(wartosc, w = P_N_WZUS),  #ważona bo różna ilość absolwentów na danych uczelniach/województwach
    mediana        = median(wartosc),
    odch_std       = sd(wartosc),
    min            = min(wartosc),
    max            = max(wartosc),
    .groups = "drop"
  ) %>%
  # czytelne nazwy zmiennych i kolejność jak w liście powyżej
  mutate(zmienna = factor(zmienne_opisowe[zmienna], levels = zmienne_opisowe)) %>%
  arrange(zmienna, grupa_kierunku) %>%
  mutate(across(srednia_wazona:max, ~ round(.x, 2)))


fwrite(statystyki, "cleaned_data/statystyki_opisowe.csv", sep = ";", dec = ",", bom = TRUE)
