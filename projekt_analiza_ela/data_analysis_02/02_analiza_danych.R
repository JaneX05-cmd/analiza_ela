rm(list = ls())
# =====================================================================
#  Część 2: Analiza + robocze wykresy (Miłosz)
#  Projekt 2 „Co powie nam ELA?” – informatyka vs automatyka i robotyka
#
#  Wejście:  dane_kierunki.csv, dane_polska.csv
#            (wynik skryptu 01_przygotowanie_danych.R)
#  Wyjście:  3 robocze wykresy w folderze wykresy_robocze/ (PNG)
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
# =====================================================================

library(data.table)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)


# Wspólne kolory – Mati może je podmienić, ważne żeby były wszędzie te same
kolory <- c(informatyczna = "#2B6CB0",   # informatyka – niebieski
            techniczna    = "#DD6B20",   # automatyka i robotyka – pomarańczowy
            Polska        = "#8A8A8A")   # wszyscy absolwenci – szary
etykiety <- c(informatyczna = "Informatyka",
              techniczna    = "Automatyka i robotyka",
              Polska        = "Wszyscy absolwenci (Polska)")

theme_set(theme_minimal(base_size = 12) +
            theme(legend.position = "top", panel.grid.minor = element_blank()))

# Zapisuje wykres do PNG i od razu pokazuje go w zakładce Plots (RStudio)
zapisz <- function(nazwa, wykres, w = 20, h = 14) {
  print(wykres)
  ggsave(file.path("charts", nazwa), wykres,
         width = w, height = h, units = "cm", dpi = 200, bg = "white")
}

plik_kierunki <- 'cleaned_data/dane_kierunki.csv'
plik_polska   <- 'cleaned_data/dane_polska.csv'

# =====================================================================
#  0. Wczytanie danych
# =====================================================================
dane   <- fread(plik_kierunki, sep = ";", dec = ",", encoding = "UTF-8",
                colClasses = list(character = "P_POZIOM"))
polska <- fread(plik_polska,   sep = ";", dec = ",", encoding = "UTF-8",
                colClasses = list(character = "PL_POZIOM"))

mgr <- dane %>% filter(P_POZIOM == "2")   # główny zbiór: II stopień

# =====================================================================
#  W1. Ścieżka zarobków: WWZ w latach P1–P5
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

w1 <- ggplot(sciezka, aes(rok, wwz, colour = grupa)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey60") +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2.5) +
  geom_text(aes(label = number(wwz, accuracy = 0.01, decimal.mark = ",")),
            vjust = -1, size = 3.2, show.legend = FALSE) +
  scale_colour_manual(values = kolory, labels = etykiety, name = NULL) +
  scale_x_continuous(breaks = 1:5, labels = paste0(1:5, ". rok")) +
  labs(title = "Zarobki w kolejnych latach po magisterce",
       subtitle = "WWZ: 1 = przeciętne zarobki w powiecie zamieszkania. Roczniki 2014–2020",
       x = "Rok po dyplomie", y = "WWZ (średnia ważona)")
zapisz("W1_sciezka_wwz.png", w1)

# =====================================================================
#  W2. Zarobki kontra bezpieczeństwo pracy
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

w2 <- ggplot(w2_dane, aes(proc_absolwentow, grupa, fill = strefa)) +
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
  scale_y_discrete(labels = etykiety) +
  scale_x_continuous(labels = function(x) paste0(x, "%"), expand = c(0, 0)) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(title = "Wysokie zarobki i niskie ryzyko bezrobocia – kto ma oba?",
       subtitle = paste0("% absolwentów, 1. rok po magisterce\nWysokie zarobki: WWZ ≥ 1; ",
                         "niskie ryzyko: poniżej średniej Polski (",
                         number(bezr_pl, accuracy = 0.1, decimal.mark = ","), "%)"),
       x = "% absolwentów grupy", y = NULL) +
  theme(panel.grid.major.y = element_blank(),
        legend.position = "bottom", legend.justification = "left",
        axis.text.y = element_text(size = 12, face = "bold"),
        plot.title.position = "plot",
        plot.margin = margin(10, 20, 10, 10))
zapisz("W2_zarobki_i_bezpieczenstwo.png", w2, h = 9)

# =====================================================================
#  W3. Start na rynku w kolejnych rocznikach (2014–2024)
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

w3 <- ggplot(roczniki, aes(P_ROKDYP, wwz_p1, colour = grupa)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey60") +
  geom_line(linewidth = 1.1) + geom_point(size = 2) +
  scale_colour_manual(values = kolory, labels = etykiety, name = NULL) +
  scale_x_continuous(breaks = 2014:2024) +
  labs(title = "Start na rynku pracy w kolejnych rocznikach",
       subtitle = "WWZ w 1. roku po magisterce", x = "Rok dyplomu", y = "WWZ w 1. roku")
zapisz("W3_roczniki_wwz_p1.png", w3)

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
#  Liczby pomocnicze do tekstu (bez wykresów)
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

cat("\nGotowe. Wykresy w folderze wykresy_robocze/\n")
