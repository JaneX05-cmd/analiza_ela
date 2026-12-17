rm(list = ls())
# =====================================================================
#  Projekt 2 „Co powie nam ELA?”
#  Kierunki informatyczne vs automatyka, robotyka i mechatronika
#
#  Jak uruchomić: otwórz projekt RStudio (projekt_analiza_ela.Rproj)
#  i uruchom cały plik. Ścieżki są względne wobec folderu projektu.
#
#  Część 1: przygotowanie danych            -> cleaned_data/
#  Część 2: analiza + robocze wykresy       -> charts/charts_in_work/
#  Część 3: wykresy na plakat W1–W6         -> charts/actual_charts/
#  Zapis wszystkich wykresów: na końcu pliku.
# =====================================================================

# install.packages(c("data.table", "dplyr", "stringr", "tidyr",
#                    "ggplot2", "scales", "sf"))
library(data.table)
library(dplyr)
library(stringr)
library(tidyr)
library(ggplot2)
library(scales)
library(sf)

# Foldery na wyniki – tworzone, jeśli jeszcze ich nie ma
katalog_roboczy <- file.path("charts/charts_in_work")   # robocze wykresy (część 2)
katalog_wynikow <- file.path("charts/actual_charts")    # wykresy na plakat (część 3)
for (katalog in c("cleaned_data", katalog_roboczy, katalog_wynikow)) {
  dir.create(katalog, recursive = TRUE, showWarnings = FALSE)
}


# #####################################################################
#  CZĘŚĆ 1: PRZYGOTOWANIE DANYCH
#
#  Wejście:  graduates-major-data.csv     (dane dla kierunków)
#            graduates-national-data.csv  (dane dla całej Polski)
#  Wyjście:  dane_kierunki.csv            (wybrane kierunki, z grupą)
#            dane_polska.csv              (punkt odniesienia)
#            zarobki_wojewodztwa.csv      (średnie ważone dla województw)
#            statystyki_opisowe.csv       (tabela na plakat)
# #####################################################################

plik_kierunki <- 'source_data/graduates-major-data.csv'
plik_polska   <- 'source_data/graduates-national-data.csv'


# =====================================================================
#  1.1 Wczytanie tylko potrzebnych kolumn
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
#  1.2 Wybór kierunków i podział na grupy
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
#  1.3 Nazwy województw (kody TERYT z kolumny P_WOJ)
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
#  1.4 Zapis czystych danych
# =====================================================================
fwrite(dane,   "cleaned_data/dane_kierunki.csv", sep = ";", dec = ",", bom = TRUE)
fwrite(polska, "cleaned_data/dane_polska.csv",   sep = ";", dec = ",", bom = TRUE)

# =====================================================================
#  1.5 Zarobki w województwach (osobny plik)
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
#  1.6 Statystyki opisowe (tabela na poster)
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


# #####################################################################
#  CZĘŚĆ 2: ANALIZA + ROBOCZE WYKRESY
#
#  Wejście:  dane, polska (z części 1, już w pamięci)
#  Wyjście:  3 robocze wykresy (zapis na końcu pliku, charts/charts_in_work/)
#            + liczby do wniosków wypisane w konsoli
#
#  Ustalenia:
#   - główna analiza: studia II stopnia (P_POZIOM == "2"),
#   - porównania w WWZ, nie w złotówkach,
#   - średnie ważone liczbą absolwentów w ZUS (P_N_WZUS),
#   - ścieżka P1–P5 tylko dla roczników 2014–2020,
#   - tylko statystyki opisowe, bez testów.
#
#  Historia posteru (3 wykresy):
#   W1. Informatycy zarabiają więcej przez całe 5 lat (ścieżka P1–P5).
#   W2. I nie płacą za to większym ryzykiem bezrobocia (słupki 100%).
#   W3. Ale przewaga na starcie maleje w najmłodszych rocznikach.
# #####################################################################

# Kolory i motyw roboczych wykresów (wersje na plakat mają własne – część 3)
kolory_robocze <- c(informatyczna = "#2B6CB0",   # informatyka – niebieski
                    techniczna    = "#DD6B20",   # automatyka i robotyka – pomarańczowy
                    Polska        = "#8A8A8A")   # wszyscy absolwenci – szary
etykiety_robocze <- c(informatyczna = "Informatyka",
                      techniczna    = "Automatyka i robotyka",
                      Polska        = "Wszyscy absolwenci (Polska)")

motyw_roboczy <- theme_minimal(base_size = 12) +
  theme(legend.position = "top", panel.grid.minor = element_blank())

mgr <- dane %>% filter(P_POZIOM == "2")   # główny zbiór: II stopień

# =====================================================================
#  2.1 W1. Ścieżka zarobków: WWZ w latach P1–P5
# =====================================================================
# Roczniki 2014–2020 i tylko wiersze z WWZ we WSZYSTKICH 5 latach – w każdym
# roku liczymy średnią dla tych samych kierunków (inaczej zmiana średniej
# mogłaby wynikać z tego, że małe kierunki „wypadają” z danych).

wwz_kol <- paste0("P_WWZ_P", 1:5)

sciezka_baza <- mgr %>%
  filter(between(P_ROKDYP, 2014, 2020)) %>%
  filter(if_all(all_of(wwz_kol), ~ !is.na(.x)))

sciezka_grupy <- sciezka_baza %>%
  pivot_longer(all_of(wwz_kol), names_to = "rok", values_to = "wwz") %>%
  mutate(rok = as.integer(sub("P_WWZ_P", "", rok))) %>%
  group_by(grupa = grupa_kierunku, rok) %>%
  summarise(wwz = weighted.mean(wwz, w = P_N_WZUS), .groups = "drop")

# Polska: II stopień, te same roczniki, ważone liczbą absolwentów w ZUS
sciezka_pl <- polska %>%
  filter(PL_POZIOM == "2", between(PL_ROKDYP, 2014, 2020)) %>%
  pivot_longer(paste0("PL_WWZ_P", 1:5), names_to = "rok", values_to = "wwz") %>%
  mutate(rok = as.integer(sub("PL_WWZ_P", "", rok))) %>%
  group_by(rok) %>%
  summarise(wwz = weighted.mean(wwz, w = PL_N_WZUS), .groups = "drop") %>%
  mutate(grupa = "Polska")

sciezka <- bind_rows(sciezka_grupy, sciezka_pl)

cat("\n=== W1: WWZ w latach po dyplomie ===\n")
print(sciezka %>% pivot_wider(names_from = grupa, values_from = wwz) %>%
        mutate(roznica_IT_minus_AiR = informatyczna - techniczna), digits = 3)
print(sciezka %>% group_by(grupa) %>%
        summarise(p1 = wwz[rok == 1], p5 = wwz[rok == 5],
                  wzrost_proc = 100 * (p5 / p1 - 1)), digits = 3)

w1_robocze <- ggplot(sciezka, aes(rok, wwz, colour = grupa)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey60") +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.5) +
  geom_text(aes(label = number(wwz, accuracy = 0.01, decimal.mark = ",")),
            vjust = -1, size = 3.2, show.legend = FALSE) +
  scale_colour_manual(values = kolory_robocze, labels = etykiety_robocze, name = NULL) +
  scale_x_continuous(breaks = 1:5, labels = paste0(1:5, ". rok")) +
  labs(title = "Zarobki w kolejnych latach po magisterce",
       subtitle = "WWZ: 1 = przeciętne zarobki w powiecie zamieszkania. Roczniki 2014–2020",
       x = "Rok po dyplomie", y = "WWZ (średnia ważona)") +
  motyw_roboczy

# =====================================================================
#  2.2 W2. Zarobki kontra bezpieczeństwo pracy
# =====================================================================
# Punkt = kierunek na uczelni (wszystkie roczniki i obie formy razem,
# średnie ważone). Linie podziału: WWZ = 1 oraz średnie ryzyko bezrobocia
# w Polsce (II stopień, roczniki 2014–2024, ważone).

kierunek_uczelnia <- mgr %>%
  filter(!is.na(P_WWZ_P1), !is.na(P_PROC_MIES_BEZR_P1)) %>%
  group_by(P_NAZWA_UCZELNI, nazwa_kierunku, grupa = grupa_kierunku) %>%
  summarise(absolwenci = sum(P_N),
            wwz_p1     = weighted.mean(P_WWZ_P1, w = P_N_WZUS),
            bezr_p1    = weighted.mean(P_PROC_MIES_BEZR_P1, w = P_N_WZUS),
            .groups = "drop")

bezr_pl <- polska %>% filter(PL_POZIOM == "2") %>%
  summarise(b = weighted.mean(PL_PROC_MIES_BEZR_P1, w = PL_N_WZUS)) %>% pull(b)

cat("\n=== W2: ryzyko bezrobocia w 1. roku (%) ===\n")
print(mgr %>% filter(!is.na(P_PROC_MIES_BEZR_P1)) %>%
        group_by(grupa = grupa_kierunku) %>%
        summarise(bezr_p1 = weighted.mean(P_PROC_MIES_BEZR_P1, w = P_N_WZUS)), digits = 3)
cat("Polska (II st.):", round(bezr_pl, 2), "%\n")

# Każdy kierunek na uczelni trafia do jednej z 4 stref; liczymy, jaka część
# absolwentów grupy studiowała na kierunkach z danej strefy.
strefy_poziomy <- c("wysokie zarobki, niskie ryzyko",
                    "wysokie zarobki, wyższe ryzyko",
                    "niższe zarobki, niskie ryzyko",
                    "niższe zarobki, wyższe ryzyko")
kwadranty <- kierunek_uczelnia %>%
  mutate(strefa = case_when(
    wwz_p1 >= 1 & bezr_p1 <  bezr_pl ~ strefy_poziomy[1],
    wwz_p1 >= 1 & bezr_p1 >= bezr_pl ~ strefy_poziomy[2],
    wwz_p1 <  1 & bezr_p1 <  bezr_pl ~ strefy_poziomy[3],
    TRUE                             ~ strefy_poziomy[4])) %>%
  group_by(grupa, strefa) %>%
  summarise(kierunki = n(), absolwenci = sum(absolwenci), .groups = "drop_last") %>%
  mutate(proc_absolwentow = 100 * absolwenci / sum(absolwenci)) %>%
  ungroup()
cat("\nUdział absolwentów w strefach:\n")
print(as.data.frame(mutate(kwadranty, proc_absolwentow = round(proc_absolwentow, 1))))

# Liczba do tekstu: na ilu uczelniach z obiema grupami informatyka ma wyższy WWZ
# (uczelnie z min. 50 absolwentami w danej grupie)
obie <- mgr %>%
  filter(!is.na(P_WWZ_P1)) %>%
  group_by(P_NAZWA_UCZELNI, grupa = grupa_kierunku) %>%
  summarise(absolwenci = sum(P_N),
            wwz_p1 = weighted.mean(P_WWZ_P1, w = P_N_WZUS), .groups = "drop") %>%
  filter(absolwenci >= 50) %>%
  select(-absolwenci) %>%
  pivot_wider(names_from = grupa, values_from = wwz_p1) %>%
  filter(!is.na(informatyczna), !is.na(techniczna))
cat("\nUczelnie z obiema grupami:", nrow(obie),
    "| informatyka wyżej na:", sum(obie$informatyczna > obie$techniczna),
    "| mediana różnicy WWZ:", round(median(obie$informatyczna - obie$techniczna), 2), "\n")

# Wykres: poziome słupki 100% – jaka część absolwentów jest w której strefie.
# Najważniejsza strefa (zielona) zaczyna się od lewej, żeby od razu dało się
# porównać jej długość w obu grupach.
w2_dane <- kwadranty %>%
  mutate(strefa = factor(strefa, levels = rev(strefy_poziomy)),
         grupa  = factor(grupa, levels = c("techniczna", "informatyczna")))

w2_robocze <- ggplot(w2_dane, aes(proc_absolwentow, grupa, fill = strefa)) +
  geom_col(width = 0.6, colour = "white") +
  geom_text(aes(label = if_else(proc_absolwentow >= 5,
                                paste0(number(proc_absolwentow, accuracy = 1), "%"), "")),
            position = position_stack(vjust = 0.5), size = 4,
            colour = if_else(w2_dane$strefa == strefy_poziomy[1], "white", "grey20")) +
  scale_fill_manual(values = c("wysokie zarobki, niskie ryzyko" = "#2F855A",
                               "wysokie zarobki, wyższe ryzyko" = "#9AE6B4",
                               "niższe zarobki, niskie ryzyko"  = "#CBD5E0",
                               "niższe zarobki, wyższe ryzyko"  = "#F6AD55"),
                    # strefa „wysokie zarobki, wyższe ryzyko” to ok. 0,1% – pomijamy ją w legendzie
                    breaks = strefy_poziomy[-2], name = NULL) +
  scale_y_discrete(labels = etykiety_robocze) +
  scale_x_continuous(labels = function(x) paste0(x, "%"), expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(title = "Wysokie zarobki i niskie ryzyko bezrobocia – kto ma oba?",
       subtitle = paste0("% absolwentów, 1. rok po magisterce\nWysokie zarobki: WWZ ≥ 1; ",
                         "niskie ryzyko: poniżej średniej Polski (",
                         number(bezr_pl, accuracy = 0.1, decimal.mark = ","), "%)"),
       x = "% absolwentów grupy", y = NULL) +
  motyw_roboczy +
  theme(panel.grid.major.y = element_blank(),
        legend.position = "bottom", legend.justification = "left",
        axis.text.y = element_text(size = 12, face = "bold"),
        plot.title.position = "plot",
        plot.margin = margin(10, 20, 10, 10))

# =====================================================================
#  2.3 W3. Start na rynku w kolejnych rocznikach (2014–2024)
# =====================================================================
roczniki <- mgr %>%
  filter(!is.na(P_WWZ_P1)) %>%
  group_by(grupa = grupa_kierunku, P_ROKDYP) %>%
  summarise(wwz_p1 = weighted.mean(P_WWZ_P1, w = P_N_WZUS), .groups = "drop") %>%
  bind_rows(polska %>% filter(PL_POZIOM == "2") %>%
              transmute(grupa = "Polska", P_ROKDYP = PL_ROKDYP, wwz_p1 = PL_WWZ_P1))

cat("\n=== W3: WWZ w 1. roku wg rocznika ===\n")
print(pivot_wider(roczniki, names_from = grupa, values_from = wwz_p1) %>%
        arrange(P_ROKDYP), digits = 3)

w3_robocze <- ggplot(roczniki, aes(P_ROKDYP, wwz_p1, colour = grupa)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey60") +
  geom_line(linewidth = 1.1) + geom_point(size = 2) +
  scale_colour_manual(values = kolory_robocze, labels = etykiety_robocze, name = NULL) +
  scale_x_continuous(breaks = 2014:2024) +
  labs(title = "Start na rynku pracy w kolejnych rocznikach",
       subtitle = "WWZ w 1. roku po magisterce", x = "Rok dyplomu", y = "WWZ w 1. roku") +
  motyw_roboczy

# --- Kontrola W3: czy spadek w 2023–2024 nie wynika ze zmiany składu danych?
# (a) tylko studia stacjonarne
cat("\nW3 – tylko studia stacjonarne:\n")
print(mgr %>% filter(P_FORMA == "S", !is.na(P_WWZ_P1)) %>%
        group_by(grupa = grupa_kierunku, P_ROKDYP) %>%
        summarise(wwz_p1 = weighted.mean(P_WWZ_P1, w = P_N_WZUS), .groups = "drop") %>%
        pivot_wider(names_from = grupa, values_from = wwz_p1) %>%
        filter(P_ROKDYP >= 2020), digits = 3)

# (b) te same kierunki (uczelnia + kierunek + forma) w 2022 i 2024
para <- mgr %>%
  filter(P_ROKDYP %in% c(2022, 2024), !is.na(P_WWZ_P1)) %>%
  group_by(P_NAZWA_UCZELNI, nazwa_kierunku, P_FORMA, grupa = grupa_kierunku, P_ROKDYP) %>%
  summarise(wwz = weighted.mean(P_WWZ_P1, w = P_N_WZUS), .groups = "drop") %>%
  pivot_wider(names_from = P_ROKDYP, values_from = wwz, names_prefix = "r") %>%
  filter(!is.na(r2022), !is.na(r2024))
cat("\nW3 – te same kierunki w 2022 i 2024:\n")
print(para %>% group_by(grupa) %>%
        summarise(kierunkow = n(), spadek_na = sum(r2024 < r2022)))

# (c) zarobki w zł na starcie (kontekst – rosną wolniej niż lokalne płace)
cat("\nW3 – średnie zarobki w 1. roku (zł):\n")
print(mgr %>% filter(P_ROKDYP >= 2021, !is.na(P_E_ZAR_P1)) %>%
        group_by(grupa = grupa_kierunku, P_ROKDYP) %>%
        summarise(zl = round(weighted.mean(P_E_ZAR_P1, w = P_N_WZUS)), .groups = "drop") %>%
        pivot_wider(names_from = grupa, values_from = zl))

# =====================================================================
#  2.4 Liczby pomocnicze do tekstu (bez wykresów)
# =====================================================================
cat("\n=== Do tekstu ===\n")

# Samozatrudnienie – ograniczenie danych (B2B: ZUS widzi podstawę składek,
# nie faktyczny dochód, więc zarobki informatyków są raczej zaniżone)
print(mgr %>% filter(!is.na(P_CZY_SAMOZ)) %>%
        group_by(grupa = grupa_kierunku) %>%
        summarise(proc_samozatrudnienia = weighted.mean(P_CZY_SAMOZ, w = P_N_WZUS)), digits = 3)
cat("Polska (II st.):",
    round(polska %>% filter(PL_POZIOM == "2") %>%
            summarise(weighted.mean(PL_CZY_SAMOZ, w = PL_N_WZUS)) %>% pull(), 1), "%\n")

# Ilu absolwentów I stopnia idzie na magisterkę (uzasadnienie wyboru II st.)
print(dane %>% filter(P_POZIOM == "1", !is.na(P_IF_2st)) %>%
        group_by(grupa = grupa_kierunku) %>%
        summarise(proc_na_2st = weighted.mean(P_IF_2st, w = P_N)), digits = 3)

# Kontrola: forma studiów (na informatyce więcej niestacjonarnych)
print(mgr %>% filter(!is.na(P_WWZ_P1)) %>%
        group_by(P_FORMA, grupa = grupa_kierunku) %>%
        summarise(absolwenci = sum(P_N),
                  wwz_p1 = weighted.mean(P_WWZ_P1, w = P_N_WZUS), .groups = "drop"),
      digits = 3)

# Kontrola: mechatronika obniża wynik grupy technicznej
print(mgr %>% filter(!is.na(P_WWZ_P1)) %>%
        mutate(podgrupa = case_when(
          grupa_kierunku == "informatyczna"   ~ "informatyka (wszystkie)",
          grepl("mechatroni", nazwa_kierunku) ~ "mechatronika",
          TRUE                                ~ "automatyka i robotyka")) %>%
        group_by(podgrupa) %>%
        summarise(absolwenci = sum(P_N),
                  wwz_p1 = weighted.mean(P_WWZ_P1, w = P_N_WZUS)), digits = 3)


# #####################################################################
#  CZĘŚĆ 3: WYKRESY NA PLAKAT (W1–W6)
#
#  Wejście:  sciezka, w2_dane, strefy_poziomy, bezr_pl, roczniki (część 2)
#            mgr, zarobki_woj (części 1–2)
#  Wyjście:  W1–W6 (zapis na końcu pliku, charts/actual_charts/)
# #####################################################################

# =====================================================================
#  3.1 Ustawienia wyglądu
# =====================================================================
# Rozmiary PNG w cm. Legenda: "top", "bottom", "left", "right" albo "none".
# Wyrównanie tekstu: 0 = lewo, 0.5 = środek, 1 = prawo.
uklad <- data.frame(
  wykres = paste0("W", 1:6),
  szerokosc = c(23, 24, 27, 27, 22, 22),
  wysokosc = c(14, 12, 15, 16, 12, 12),
  legenda = c("top", "bottom", "top", "bottom", "none", "bottom"),
  tytul = rep(0.5, 6),
  podtytul = rep(0.5, 6),
  podpis = rep(0.5, 6)
)
wiersze_legendy_w1 <- 1
kolumny_legendy_w2 <- 2
wiersze_legendy_w3 <- 1
wiersze_legendy_w6 <- 1
kolumny_map_w4 <- 2
wskaznik_w4 <- "WWZ"  # dostępne: "WWZ", "WWB", "PLN"
# W4, kolory dla wyniku ujemnego, zera i wyniku dodatniego.
kolory_wwz_w4 <- c(ponizej = "#963F39", zero = "#FAF6E8", powyzej = "#28765A")
krok_legendy_w4 <- 20
lata_na_osi_w3 <- 2014:2024
podzialka_w6 <- seq(1, 1.6, by = 0.2)
odsuniecie_etykiet_w1 <- c(grupy = -0.75, Polska = 1.7)
odsuniecie_etykiet_w6 <- -1.05
jasnosc_tla_w3 <- 0.35  # krycie wyróżnienia 2023–2024; 0 usuwa tło
pokaz_w_plots <- TRUE
# FALSE: grafiki do plakatu z tytułami; opisy dodaj w PowerPoincie.
# TRUE: wykresy z pełnymi opisami do samodzielnego użycia.
opisy_w_png <- FALSE

motyw <- theme_minimal(base_size = 12) +
  theme(legend.location = "plot", legend.justification = "center",
        panel.grid.minor = element_blank(),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.margin = margin(12, 14, 12, 14))

dopasuj_uklad <- function(wykres, id) {
  ustaw <- uklad[uklad$wykres == id, ]
  wykres + theme(
    legend.position = ustaw$legenda,
    plot.title = element_text(face = "bold", hjust = ustaw$tytul),
    plot.subtitle = element_text(hjust = ustaw$podtytul),
    plot.caption = element_text(hjust = ustaw$podpis)
  )
}

# Dane z części 2 (W1–W3) i z części 1 (W4). Kolejność grup w W2 na plakacie:
w2_dane$grupa <- factor(w2_dane$grupa, levels = c("informatyczna", "techniczna"))
strefy <- strefy_poziomy
regiony <- zarobki_woj

kolory <- c(informatyczna = "#235A91", techniczna = "#B84B14", Polska = "#737373")
etykiety <- c(informatyczna = "Kierunki informatyczne",
              techniczna = "Automatyka, robotyka i mechatronika",
              Polska = "Absolwenci w Polsce")
liczba <- label_number(decimal.mark = ",")
wwz_etykieta <- label_number(accuracy = 0.01, decimal.mark = ",")
procent <- label_number(decimal.mark = ",", suffix = "%")
skala_grup <- scale_colour_manual(values = kolory, breaks = names(kolory),
                                   labels = etykiety, name = NULL)

# =====================================================================
#  3.2 W1. Ścieżka zarobków przez pięć lat
# =====================================================================
w1 <- ggplot(sciezka, aes(rok, wwz, colour = grupa)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey65") +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.5) +
  geom_text(aes(label = wwz_etykieta(wwz),
                vjust = ifelse(grupa == "Polska", odsuniecie_etykiet_w1[["Polska"]],
                               odsuniecie_etykiet_w1[["grupy"]])),
            size = 3.2, show.legend = FALSE) +
  skala_grup +
  scale_x_continuous(breaks = 1:5) +
  scale_y_continuous(labels = liczba, expand = expansion(mult = c(0.10, 0.13))) +
  guides(colour = guide_legend(nrow = wiersze_legendy_w1, byrow = TRUE)) +
  labs(title = "Zarobki w ciągu pięciu lat od skończenia studiów",
       subtitle = "Studia II stopnia, roczniki 2014–2020",
       x = "Rok po dyplomie", y = "WWZ (średnia ważona)",
       caption = "WWZ równy 1 odpowiada przeciętnym zarobkom w powiecie zamieszkania.") +
  motyw

# =====================================================================
#  3.3 W2. Zarobki i ryzyko bezrobocia
# =====================================================================
kolory_stref <- setNames(c("#28765A", "#A9CFC0", "#D4DCE5", "#F2C078"), strefy)
w2_dane$etykieta <- ifelse(w2_dane$proc_absolwentow >= 5,
                           label_number(accuracy = 1, suffix = "%",
                                        decimal.mark = ",")(w2_dane$proc_absolwentow), "")
w2_dane$tekst <- ifelse(w2_dane$strefa == strefy[1], "white", "#1F2937")
prog <- label_number(accuracy = 0.1, suffix = "%", decimal.mark = ",")(bezr_pl)

w2 <- ggplot(w2_dane, aes(proc_absolwentow, grupa, fill = strefa)) +
  geom_col(width = 0.6, colour = "white") +
  geom_text(aes(label = etykieta, colour = tekst),
            position = position_stack(vjust = 0.5), size = 3.6) +
  scale_colour_identity() +
  scale_fill_manual(values = kolory_stref, breaks = strefy,
                    labels = c("WWZ ≥ 1, niskie ryzyko", "WWZ ≥ 1, wyższe ryzyko",
                               "WWZ < 1, niskie ryzyko", "WWZ < 1, wyższe ryzyko"),
                    drop = FALSE, name = NULL) +
  facet_wrap(vars(grupa), ncol = 1, scales = "free_y",
             labeller = as_labeller(etykiety)) +
  scale_x_continuous(breaks = seq(0, 100, 25), labels = procent,
                     expand = expansion(mult = 0.015)) +
  guides(fill = guide_legend(ncol = kolumny_legendy_w2, byrow = TRUE)) +
  labs(title = "Zarobki i ryzyko bezrobocia po skończeniu studiów",
       subtitle = paste0("Pierwszy rok po dyplomie. Niskie ryzyko oznacza wynik poniżej ", prog, "."),
       x = "Udział absolwentów", y = NULL,
       caption = "Kategorię przypisano według zagregowanych wyników kierunku na uczelni.") +
  motyw +
  theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank(),
        strip.text = element_text(face = "bold", size = 10))

# =====================================================================
#  3.4 W3. Start zawodowy kolejnych roczników
# =====================================================================
roznica <- function(rocznik) {
  wartosci <- setNames(roczniki$wwz_p1[roczniki$P_ROKDYP == rocznik],
                        roczniki$grupa[roczniki$P_ROKDYP == rocznik])
  wartosci[["informatyczna"]] - wartosci[["techniczna"]]
}
opis_zmiany <- paste0("Różnica WWZ zmalała z ", wwz_etykieta(roznica(2022)),
                      " do ", wwz_etykieta(roznica(2024)), " między rocznikami 2022 i 2024.")

zakres_w3 <- range(roczniki$P_ROKDYP, na.rm = TRUE) + c(-0.5, 0.5)
w3 <- ggplot(roczniki, aes(P_ROKDYP, wwz_p1, colour = grupa)) +
  annotate("rect", xmin = 2022.5, xmax = Inf, ymin = -Inf, ymax = Inf,
           fill = "#B7CAE2", alpha = jasnosc_tla_w3) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey65") +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.5) +
  skala_grup +
  scale_x_continuous(breaks = lata_na_osi_w3, limits = zakres_w3,
                     expand = expansion(mult = 0)) +
  scale_y_continuous(labels = liczba) +
  guides(colour = guide_legend(nrow = wiersze_legendy_w3, byrow = TRUE)) +
  labs(title = "Spadek przewagi płacowej informatyki",
       subtitle = opis_zmiany, x = "Rocznik dyplomu",
       y = "WWZ w 1. roku po dyplomie") +
  motyw

# =====================================================================
#  3.5 W5. Rozkład wyników uczelni w każdej grupie kierunków
# =====================================================================
# Średnia uczelni ważona liczbą absolwentów ujętych w ZUS.
uczelnie <- mgr |>
  filter(is.finite(P_WWZ_P1), is.finite(P_N_WZUS), P_N_WZUS > 0,
         !is.na(P_NAZWA_UCZELNI), nzchar(P_NAZWA_UCZELNI)) |>
  group_by(grupa_kierunku, P_NAZWA_UCZELNI) |>
  summarise(wwz_uczelni = weighted.mean(P_WWZ_P1, P_N_WZUS), .groups = "drop") |>
  mutate(grupa_kierunku = factor(grupa_kierunku, levels = rev(names(etykiety))))

w5_stat <- uczelnie |>
  group_by(grupa_kierunku) |>
  summarise(uczelnie = n(), mediana = median(wwz_uczelni), .groups = "drop")
print(w5_stat)
skroty_uczelni <- c(informatyczna = "Kierunki\ninformatyczne",
                    techniczna = "Automatyka, robotyka\ni mechatronika")
etykiety_uczelni <- setNames(
  paste0(skroty_uczelni[as.character(w5_stat$grupa_kierunku)], "\n", w5_stat$uczelnie, " uczelni"),
  as.character(w5_stat$grupa_kierunku)
)

w5 <- ggplot(uczelnie, aes(wwz_uczelni, grupa_kierunku, colour = grupa_kierunku)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey55") +
  geom_boxplot(width = 0.36, coef = 1.5, staplewidth = 0.5,
               outlier.shape = 16, outlier.size = 2,
               fill = "white", linewidth = 0.65) +
  geom_text(data = w5_stat, aes(x = mediana, label = wwz_etykieta(mediana)),
            nudge_y = 0.23, vjust = 0, size = 3.5, show.legend = FALSE) +
  scale_colour_manual(values = kolory, guide = "none") +
  scale_y_discrete(labels = etykiety_uczelni) +
  scale_x_continuous(limits = function(x) c(min(0.6, x[1]), max(1.8, x[2])),
                     breaks = seq(0.6, 1.8, by = 0.2), labels = liczba,
                     expand = expansion(mult = 0)) +
  labs(title = "Jak różnią się wyniki uczelni?",
       subtitle = "Pierwszy rok po dyplomie · studia II stopnia · roczniki 2014–2024",
       x = "Względne zarobki (WWZ)", y = NULL,
       caption = paste0("Linia w pudełku oznacza medianę. Wąsy sięgają do skrajnych wyników\n",
                        "w granicach 1,5 rozstępu międzykwartylowego od pudełka. ",
                        "Punkty oznaczają wartości odstające.")) +
  motyw + theme(panel.grid.major.y = element_blank(),
                axis.title.x = element_text(hjust = 0.5))

# =====================================================================
#  3.6 W6. Doświadczenie przed dyplomem
# =====================================================================
# Mediany dla tego samego zestawu programów i roczników w obrębie grupy.
# Dane bez końcówki _P1 obejmują cały dostępny okres po dyplomie.
doswiadczenie <- mgr |>
  filter(is.finite(P_WWZ_NDOSW), is.finite(P_WWZ_DOSW)) |>
  group_by(grupa_kierunku) |>
  summarise(bez = median(P_WWZ_NDOSW), z = median(P_WWZ_DOSW),
            grupy = n(), .groups = "drop") |>
  mutate(grupa_kierunku = factor(grupa_kierunku, levels = c("techniczna", "informatyczna")))
print(doswiadczenie)
w6_punkty <- doswiadczenie |>
  pivot_longer(c(bez, z), names_to = "doswiadczenie", values_to = "wartosc")

w6 <- ggplot(doswiadczenie, aes(y = grupa_kierunku)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey55") +
  geom_segment(aes(x = bez, xend = z, yend = grupa_kierunku),
               linewidth = 1.15, colour = "#A5B6C7") +
  geom_point(data = w6_punkty, aes(x = wartosc, colour = doswiadczenie), size = 4) +
  geom_text(data = w6_punkty, aes(x = wartosc, label = wwz_etykieta(wartosc)),
            vjust = odsuniecie_etykiet_w6, size = 3.5) +
  scale_colour_manual(values = c(bez = "#667788", z = "#235A91"),
                      breaks = c("bez", "z"),
                      labels = c("Bez doświadczenia", "Z doświadczeniem"), name = NULL) +
  guides(colour = guide_legend(nrow = wiersze_legendy_w6, byrow = TRUE)) +
  scale_y_discrete(labels = c(informatyczna = "Kierunki\ninformatyczne",
                              techniczna = "Automatyka,\nrobotyka,\nmechatronika")) +
  expand_limits(x = podzialka_w6) +
  scale_x_continuous(breaks = podzialka_w6, labels = liczba,
                     expand = expansion(mult = 0.05)) +
  labs(title = "Zarobki a doświadczenie przed dyplomem",
       subtitle = "Studia II stopnia · cały dostępny okres po dyplomie",
       x = "Względne zarobki (mediana WWZ)", y = NULL,
       caption = paste0("Porównano te same grupy program–rocznik w obu kategoriach doświadczenia.\n",
                        "Wcześniejsza praca mogła przypadać przed studiami lub w ich trakcie.")) +
  motyw + theme(panel.grid.major.y = element_blank(),
                axis.title.x = element_text(hjust = 0.5))

# =====================================================================
#  3.7 W4. Mapa województw
# =====================================================================
# Granice NUTS 2 z GISCO. PL91 i PL92 po połączeniu dają mazowieckie.
# Pierwsze uruchomienie pobiera GeoJSON do source_data, a kolejne czytają kopię.
granice_plik <- file.path("source_data", "NUTS_RG_03M_2024_4326_LEVL_2.geojson")
if (!file.exists(granice_plik)) {
  url <- paste0("https://gisco-services.ec.europa.eu/distribution/v2/nuts/geojson/",
                basename(granice_plik))
  pobrany <- tempfile(fileext = ".geojson")
  download.file(url, pobrany, mode = "wb", quiet = TRUE)
  if (!file.copy(pobrany, granice_plik)) stop("Nie udało się zapisać granic w source_data.")
  unlink(pobrany)
}

slownik <- c(PL21 = "małopolskie", PL22 = "śląskie", PL41 = "wielkopolskie",
             PL42 = "zachodniopomorskie", PL43 = "lubuskie", PL51 = "dolnośląskie",
             PL52 = "opolskie", PL61 = "kujawsko-pomorskie", PL62 = "warmińsko-mazurskie",
             PL63 = "pomorskie", PL71 = "łódzkie", PL72 = "świętokrzyskie",
             PL81 = "lubelskie", PL82 = "podkarpackie", PL84 = "podlaskie",
             PL91 = "mazowieckie", PL92 = "mazowieckie")

granice <- st_read(granice_plik, quiet = TRUE) |>
  filter(CNTR_CODE == "PL", NUTS_ID %in% names(slownik)) |>
  mutate(wojewodztwo = unname(slownik[NUTS_ID])) |>
  st_transform(2180) |>
  st_make_valid() |>
  group_by(wojewodztwo) |>
  summarise(.groups = "drop")
stopifnot(nrow(granice) == 16L, all(regiony$wojewodztwo %in% granice$wojewodztwo))

grupy_mapy <- c("informatyczna", "techniczna")
polaczenie <- tidyr::expand_grid(wojewodztwo = granice$wojewodztwo,
                                grupa_kierunku = grupy_mapy) |>
  left_join(regiony, by = c("wojewodztwo", "grupa_kierunku")) |>
  mutate(
    za_malo_danych = coalesce(za_malo_danych, TRUE),
    grupa_kierunku = factor(grupa_kierunku, levels = grupy_mapy)
  )
mapa <- left_join(granice, polaczenie, by = "wojewodztwo", relationship = "one-to-many")
stopifnot(nrow(mapa) == 32L)

odchylenia_wwz <- 100 * (mapa$wwz_p1[!mapa$za_malo_danych] - 1)
limit_wwz <- krok_legendy_w4 *
  ceiling(max(c(krok_legendy_w4, abs(odchylenia_wwz)), na.rm = TRUE) / krok_legendy_w4)
etykieta_proc_w4 <- label_number(accuracy = 0.1, decimal.mark = ",", suffix = "%",
                                 style_positive = "plus", style_negative = "minus")
opis_x_w4 <- "× oznacza brak wyniku lub mniej niż 100 absolwentów w danej grupie kierunków."
zrodlo_w4 <- "Źródło danych: ELA. Granice: Eurostat GISCO, NUTS 2024. © EuroGeographics for the administrative boundaries."

mapa_wskaznika <- function(kolumna, tytul, wyjasnienie, skala) {
  dane_mapy <- mapa |>
    mutate(wartosc = if_else(za_malo_danych, NA_real_, as.numeric(.data[[kolumna]])))
  if (kolumna == "wwz_p1") {
    dane_mapy <- dane_mapy |>
      mutate(
        roznica_proc = 100 * (wartosc - 1),
        etykieta = case_when(is.na(roznica_proc) ~ "×",
                             round(roznica_proc, 1) == 0 ~ "0%",
                             TRUE ~ etykieta_proc_w4(roznica_proc)),
        kolor_tekstu = if_else(abs(roznica_proc) >= 0.75 * limit_wwz,
                              "white", "#172D43", missing = "#586579")
      )
    podpisy <- st_set_geometry(dane_mapy, st_point_on_surface(st_geometry(dane_mapy)))
    wykres <- ggplot(dane_mapy) +
      geom_sf(aes(fill = roznica_proc), colour = "#FFFFFF", linewidth = 0.35) +
      geom_sf_text(data = podpisy, aes(label = etykieta, colour = kolor_tekstu),
                   size = 3, fontface = "bold") +
      scale_colour_identity()
  } else {
    brak_wyniku <- dane_mapy |> filter(is.na(wartosc))
    st_geometry(brak_wyniku) <- st_point_on_surface(st_geometry(brak_wyniku))
    wykres <- ggplot(dane_mapy) +
      geom_sf(aes(fill = wartosc), colour = "#FFFFFF", linewidth = 0.35) +
      geom_sf_text(data = brak_wyniku, label = "×", colour = "#586579", size = 4)
  }
  wykres +
    facet_wrap(vars(grupa_kierunku), ncol = kolumny_map_w4,
               labeller = as_labeller(etykiety[grupy_mapy])) +
    coord_sf(datum = NA) +
    skala +
    labs(
      title = tytul,
      subtitle = "Pierwszy rok po dyplomie · studia II stopnia · roczniki 2014–2024",
      caption = paste(wyjasnienie, "Województwo według miejsca studiowania.",
                      opis_x_w4, zrodlo_w4, sep = "\n")
    ) +
    theme_void(base_size = 12) + motyw +
    theme(
      axis.text = element_blank(), axis.ticks = element_blank(),
      axis.title = element_blank(), panel.grid = element_blank(),
      strip.text = element_text(face = "bold", margin = margin(6, 2, 6, 2)),
      panel.spacing = grid::unit(6, "mm")
    )
}

pasek <- guide_colourbar(barwidth = grid::unit(72, "mm"))
szary <- "#DBE0E5"
w4 <- switch(wskaznik_w4,
WWZ = mapa_wskaznika(
  "wwz_p1", "Zarobki absolwentów według województwa",
  "+20% oznacza zarobki o 20% wyższe od średniej w powiecie zamieszkania absolwenta.",
  scale_fill_gradient2(
    low = kolory_wwz_w4[["ponizej"]], mid = kolory_wwz_w4[["zero"]],
    high = kolory_wwz_w4[["powyzej"]], midpoint = 0, na.value = szary,
    limits = c(-limit_wwz, limit_wwz),
    breaks = seq(-limit_wwz, limit_wwz, by = krok_legendy_w4),
    labels = label_number(accuracy = 1, suffix = "%",
                          style_positive = "plus", style_negative = "minus"),
    name = "Zarobki względem lokalnej średniej",
    guide = guide_colourbar(barwidth = grid::unit(115, "mm"),
                            theme = theme(legend.title.position = "top",
                                          legend.title = element_text(hjust = 0.5)))
  )
),
WWB = mapa_wskaznika(
  "wwb_p1", "Gdzie bezrobocie absolwentów było relatywnie niższe?",
  "WWB = 1 oznacza bezrobocie na poziomie lokalnej stopy bezrobocia. Niższa wartość oznacza korzystniejszy wynik.",
  scale_fill_gradient2(low = "#235A91", mid = "#FFF8EE", high = "#B34D17",
                       midpoint = 1, na.value = szary, labels = liczba,
                       name = "WWB", guide = pasek)
),
PLN = mapa_wskaznika(
  "zarobki_zl_p1", "Ile zarabiali absolwenci w różnych województwach?",
  "Zarobki podano w złotych z danego okresu, bez korekty o inflację.",
  scale_fill_gradient(low = "#E6EFF8", high = "#235A91", na.value = szary,
                      labels = scales::label_number(big.mark = " ", suffix = " zł"),
                      name = "Średnie zarobki nominalne", guide = pasek)
),
stop("Ustaw wskaznik_w4 na WWZ, WWB albo PLN."))


# #####################################################################
#  ZAPIS WYKRESÓW
# #####################################################################

# =====================================================================
#  Robocze wykresy z części 2 -> charts/charts_in_work/
# =====================================================================
robocze <- list(
  W1_sciezka_wwz              = list(wykres = w1_robocze, wysokosc = 14),
  W2_zarobki_i_bezpieczenstwo = list(wykres = w2_robocze, wysokosc = 9),
  W3_roczniki_wwz_p1          = list(wykres = w3_robocze, wysokosc = 14)
)
for (nazwa in names(robocze)) {
  ggsave(file.path(katalog_roboczy, paste0(nazwa, ".png")), robocze[[nazwa]]$wykres,
         width = 20, height = robocze[[nazwa]]$wysokosc,
         units = "cm", dpi = 200, bg = "white")
}
message("Zapisano robocze wykresy w: ", normalizePath(katalog_roboczy))

# =====================================================================
#  Wykresy na plakat (część 3) -> charts/actual_charts/
# =====================================================================
wykresy <- list(W1 = w1, W2 = w2, W3 = w3, W4 = w4, W5 = w5, W6 = w6)
nazwy <- c(
  W1 = "W1_zarobki_przez_piec_lat",
  W2 = "W2_zarobki_i_bezrobocie",
  W3 = "W3_start_w_kolejnych_rocznikach",
  W4 = "W4_mapa_wojewodztw",
  W5 = "W5_zarobki_na_uczelniach",
  W6 = "W6_doswiadczenie_przed_dyplomem"
)

for (id in names(wykresy)) {
  ustaw <- uklad[uklad$wykres == id, ]
  wykresy[[id]] <- dopasuj_uklad(wykresy[[id]], id)
  if (id == "W3") {
    # Domyślny tytuł w theme_minimal ma rozmiar rel(1.2).
    wykresy[[id]] <- wykresy[[id]] + theme(plot.title = element_text(size = rel(1.2 * 1.15)))
  }
  if (!opisy_w_png) {
    podpis_mapy <- if (id == "W4") paste(opis_x_w4, zrodlo_w4, sep = "\n") else NULL
    wykresy[[id]] <- wykresy[[id]] +
      labs(subtitle = NULL, caption = podpis_mapy)
  }
  do_zapisu <- wykresy[[id]]
  if (id %in% c("W5", "W6")) {
    # Podpis osi X wyśrodkowany w tym samym obszarze co tytuł wykresu.
    do_zapisu <- ggplotGrob(do_zapisu)
    kolumny <- c("l", "r")
    do_zapisu$layout[do_zapisu$layout$name == "xlab-b", kolumny] <-
      do_zapisu$layout[do_zapisu$layout$name == "title", kolumny]
  }
  ggsave(file.path(katalog_wynikow, paste0(nazwy[[id]], ".png")),
         do_zapisu, width = ustaw$szerokosc, height = ustaw$wysokosc,
         units = "cm", dpi = 300, bg = "white")
  if (interactive() && pokaz_w_plots) {
    if (id %in% c("W5", "W6")) {
      grid::grid.newpage()
      grid::grid.draw(do_zapisu)
    } else {
      print(do_zapisu)
    }
  }
}
message("Zapisano W1–W6 w: ", normalizePath(katalog_wynikow))
